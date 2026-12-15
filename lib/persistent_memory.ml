(** Curated, human-readable persistent memory ([MEMORY.md]). *)

type scope = User | Project

let scope_to_string = function
  | User    -> "user"
  | Project -> "project"

let default_max_chars = 4000

let default_user_dir () =
  match Sys.getenv_opt "CARAVAN_MEMORY_DIR" with
  | Some d when String.trim d <> "" -> String.trim d
  | _ -> Config.caravan_dir ()

let path_for ?user_dir ?cwd = function
  | User ->
    let d = match user_dir with Some u -> u | None -> default_user_dir () in
    Filename.concat d "MEMORY.md"
  | Project ->
    let base = match cwd with Some d -> d | None -> (try Sys.getcwd () with _ -> ".") in
    Filename.concat (Filename.concat base ".caravan") "MEMORY.md"

let parse_entries raw =
  String.split_on_char '\n' (Types.parse_utf8 raw)
  |> List.filter_map (fun line ->
       let t = String.trim line in
       if t = "" || t.[0] = '#' then None
       else if String.length t >= 2 && (String.sub t 0 2 = "- " || String.sub t 0 2 = "* ") then
         let body = String.trim (String.sub t 2 (String.length t - 2)) in
         if body = "" then None else Some body
       else Some t)

let format_file ~scope entries =
  let title =
    match scope with
    | User    -> "# Caravan User Memory"
    | Project -> "# Caravan Project Memory"
  in
  match entries with
  | [] -> title ^ "\n"
  | es ->
    let bullets = List.map (fun e -> "- " ^ e) es |> String.concat "\n" in
    Printf.sprintf "%s\n\n%s\n" title bullets

let read_entries ?user_dir ?cwd scope =
  let p = path_for ?user_dir ?cwd scope in
  if not (Sys.file_exists p) || Sys.is_directory p then []
  else
    try
      let ic = open_in_bin p in
      let raw =
        Fun.protect
          ~finally:(fun () -> close_in_noerr ic)
          (fun () -> really_input_string ic (in_channel_length ic))
      in
      parse_entries raw
    with _ -> []

let write_atomic ~path content =
  Config.mkdir_p (Filename.dirname path);
  let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
  let wrote = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !wrote && Sys.file_exists tmp then
        (try Sys.remove tmp with _ -> ()))
    (fun () ->
       let oc = open_out_gen [Open_creat; Open_trunc; Open_wronly] 0o600 tmp in
       Fun.protect
         ~finally:(fun () -> close_out_noerr oc)
         (fun () ->
            output_string oc content;
            flush oc);
       Unix.rename tmp path;
       wrote := true)

let normalize_entry s =
  String.split_on_char '\n' (Types.parse_utf8 s)
  |> List.map String.trim
  |> List.filter (fun l -> l <> "")
  |> String.concat " "

let contains_ci ~needle haystack =
  let n = String.length needle in
  let h = String.length haystack in
  if n = 0 || n > h then false
  else
    let nl = String.lowercase_ascii needle in
    let hl = String.lowercase_ascii haystack in
    let rec go i =
      if i + n > h then false
      else if String.sub hl i n = nl then true
      else go (i + 1)
    in
    go 0

let save_entries ?user_dir ?cwd ~max_chars scope entries =
  let content = format_file ~scope entries in
  if String.length content > max_chars then
    Error
      (Printf.sprintf
         "%s memory budget exceeded (%d > %d chars). Remove or condense older entries first."
         (scope_to_string scope) (String.length content) max_chars)
  else
    let path = path_for ?user_dir ?cwd scope in
    try
      write_atomic ~path content;
      Ok path
    with exn ->
      Error (Caravan_error.humanize exn)

let add_entry ?user_dir ?cwd ?(max_chars = default_max_chars) scope raw_entry =
  let entry = normalize_entry raw_entry in
  if entry = "" then Error "Memory entry must not be empty."
  else
    let existing = read_entries ?user_dir ?cwd scope in
    if List.exists (fun e -> String.lowercase_ascii e = String.lowercase_ascii entry) existing then
      Ok (Printf.sprintf "Already remembered in %s memory." (scope_to_string scope))
    else
      match save_entries ?user_dir ?cwd ~max_chars scope (existing @ [entry]) with
      | Ok path -> Ok (Printf.sprintf "Saved to %s memory (%s)." (scope_to_string scope) path)
      | Error _ as e -> e

let replace_entry ?user_dir ?cwd ?(max_chars = default_max_chars) scope ~match_substr ~replacement =
  let needle = String.trim match_substr in
  let repl = normalize_entry replacement in
  if needle = "" then Error "'match' substring must not be empty."
  else if repl = "" then Error "'replacement' entry must not be empty."
  else
    let existing = read_entries ?user_dir ?cwd scope in
    let matches = List.filter (contains_ci ~needle) existing in
    match matches with
    | [] -> Error (Printf.sprintf "No %s memory entry matched '%s'." (scope_to_string scope) needle)
    | _ :: _ :: _ ->
      Error (Printf.sprintf "Ambiguous: %d entries matched '%s'. Provide a more specific substring."
               (List.length matches) needle)
    | [_] ->
      let updated =
        List.map (fun e -> if contains_ci ~needle e then repl else e) existing
      in
      (match save_entries ?user_dir ?cwd ~max_chars scope updated with
       | Ok path -> Ok (Printf.sprintf "Updated %s memory (%s)." (scope_to_string scope) path)
       | Error _ as e -> e)

let remove_entry ?user_dir ?cwd scope ~match_substr =
  let needle = String.trim match_substr in
  if needle = "" then Error "'match' substring must not be empty."
  else
    let existing = read_entries ?user_dir ?cwd scope in
    let matches = List.filter (contains_ci ~needle) existing in
    match matches with
    | [] -> Error (Printf.sprintf "No %s memory entry matched '%s'." (scope_to_string scope) needle)
    | _ :: _ :: _ ->
      Error (Printf.sprintf "Ambiguous: %d entries matched '%s'. Provide a more specific substring."
               (List.length matches) needle)
    | [_] ->
      let updated = List.filter (fun e -> not (contains_ci ~needle e)) existing in
      (match save_entries ?user_dir ?cwd ~max_chars:max_int scope updated with
       | Ok path -> Ok (Printf.sprintf "Removed matching entry from %s memory (%s)." (scope_to_string scope) path)
       | Error _ as e -> e)

let render_scope ~max_chars title entries =
  match entries with
  | [] -> None
  | es ->
    let body = List.map (fun e -> "- " ^ e) es |> String.concat "\n" in
    let body =
      if String.length body <= max_chars then body
      else String.sub body 0 max_chars ^ "\n[... truncated ...]"
    in
    Some (Printf.sprintf "### %s\n%s" title body)

let load_layer ?user_dir ?cwd ?(max_chars_per_scope = default_max_chars) () =
  let user_sec =
    read_entries ?user_dir ?cwd User
    |> render_scope ~max_chars:max_chars_per_scope "User memory (~/.caravan/MEMORY.md)"
  in
  let proj_sec =
    read_entries ?user_dir ?cwd Project
    |> render_scope ~max_chars:max_chars_per_scope "Project memory (.caravan/MEMORY.md)"
  in
  match List.filter_map Fun.id [user_sec; proj_sec] with
  | [] -> None
  | secs ->
    Some ("Persistent memory (curated across sessions; update with `memory` tool):\n\n"
          ^ String.concat "\n\n" secs)

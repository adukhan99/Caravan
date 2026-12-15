(** Progressive-disclosure Skills system ([SKILL.md]). *)

type scope = User | Project

type skill = {
  name        : string;
  description : string;
  triggers    : string list;
  scope       : scope;
  path        : string;
  body        : string;
}

let scope_to_string = function
  | User    -> "user"
  | Project -> "project"

let is_name_char = function
  | 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true
  | _ -> false

let validate_name name =
  let s = String.trim name in
  let len = String.length s in
  if len = 0 || len > 64 then
    Error "Skill name must be 1..64 characters"
  else if String.to_seq s |> Seq.for_all is_name_char then
    Ok s
  else
    Error (Printf.sprintf "Invalid skill name '%s': use lowercase [a-z0-9_-] only" s)

let user_dir () =
  match Sys.getenv_opt "CARAVAN_SKILLS_DIR" with
  | Some d when String.trim d <> "" -> String.trim d
  | _ -> Filename.concat (Config.caravan_dir ()) "skills"

let project_dir ?cwd () =
  let base = match cwd with Some d -> d | None -> (try Sys.getcwd () with _ -> ".") in
  Filename.concat (Filename.concat base ".caravan") "skills"

let strip_quotes s =
  let s = String.trim s in
  let n = String.length s in
  if n >= 2 && ((s.[0] = '"' && s.[n - 1] = '"') || (s.[0] = '\'' && s.[n - 1] = '\'')) then
    String.sub s 1 (n - 2)
  else s

let parse_inline_list s =
  let s = String.trim s in
  let inner =
    if String.length s >= 2 && s.[0] = '[' && s.[String.length s - 1] = ']' then
      String.sub s 1 (String.length s - 2)
    else s
  in
  String.split_on_char ',' inner
  |> List.map strip_quotes
  |> List.filter (fun x -> x <> "")

(** Parse simple YAML-style [---] frontmatter without external dependencies. *)
let parse_frontmatter raw =
  let lines = String.split_on_char '\n' raw in
  match lines with
  | first :: rest when String.trim first = "---" ->
    let rec split_fm acc = function
      | [] -> (None, raw)
      | line :: tl when String.trim line = "---" ->
        (Some (List.rev acc), String.concat "\n" tl)
      | line :: tl -> split_fm (line :: acc) tl
    in
    (match split_fm [] rest with
     | (Some fm_lines, body) ->
       let fields =
         List.filter_map
           (fun line ->
              match String.index_opt line ':' with
              | None -> None
              | Some i ->
                let k = String.lowercase_ascii (String.trim (String.sub line 0 i)) in
                let v = String.trim (String.sub line (i + 1) (String.length line - i - 1)) in
                if k = "" then None else Some (k, v))
           fm_lines
       in
       (fields, String.trim body)
     | (None, body) -> ([], String.trim body))
  | _ -> ([], String.trim raw)

let parse_markdown ~default_name ~scope ~path raw =
  let (fields, body) = parse_frontmatter (Types.parse_utf8 raw) in
  let name =
    match List.assoc_opt "name" fields with
    | Some n when strip_quotes n <> "" -> strip_quotes n
    | _ -> default_name
  in
  let description =
    match List.assoc_opt "description" fields with
    | Some d when strip_quotes d <> "" -> strip_quotes d
    | _ ->
      (* Fall back to first non-empty line of body *)
      String.split_on_char '\n' body
      |> List.map String.trim
      |> List.find_opt (fun l -> l <> "" && l.[0] <> '#')
      |> Option.value ~default:"(no description)"
  in
  let triggers =
    match List.assoc_opt "triggers" fields with
    | Some t -> parse_inline_list t
    | None -> []
  in
  { name; description; triggers; scope; path; body }

let format_markdown ~name ~description ?(triggers = []) ~body () =
  let trig_line =
    match triggers with
    | [] -> ""
    | ts ->
      let quoted = List.map (fun t -> Printf.sprintf "\"%s\"" t) ts |> String.concat ", " in
      Printf.sprintf "triggers: [%s]\n" quoted
  in
  Printf.sprintf "---\nname: %s\ndescription: %s\n%s---\n\n%s\n"
    name description trig_line (String.trim body)

let read_dir_skills ~scope dir =
  if not (Sys.file_exists dir && Sys.is_directory dir) then []
  else
    let entries = try Sys.readdir dir |> Array.to_list with _ -> [] in
    List.filter_map
      (fun entry ->
         let full = Filename.concat dir entry in
         let md_path =
           if Sys.file_exists full && Sys.is_directory full then
             let p = Filename.concat full "SKILL.md" in
             if Sys.file_exists p && not (Sys.is_directory p) then Some (entry, p) else None
           else if Filename.check_suffix entry ".md" then
             Some (Filename.chop_suffix entry ".md", full)
           else None
         in
         match md_path with
         | None -> None
         | Some (default_name, path) ->
           try
             let ic = open_in_bin path in
             let raw =
               Fun.protect
                 ~finally:(fun () -> close_in_noerr ic)
                 (fun () -> really_input_string ic (in_channel_length ic))
             in
             Some (parse_markdown ~default_name ~scope ~path raw)
           with _ -> None)
      entries

let discover ?user_dir:u_opt ?cwd () =
  let u_dir = match u_opt with Some d -> d | None -> user_dir () in
  let p_dir = project_dir ?cwd () in
  let by_name = Hashtbl.create 16 in
  List.iter (fun s -> Hashtbl.replace by_name s.name s) (read_dir_skills ~scope:User u_dir);
  (* Project skills override user skills of the same name. *)
  List.iter (fun s -> Hashtbl.replace by_name s.name s) (read_dir_skills ~scope:Project p_dir);
  Hashtbl.fold (fun _ s acc -> s :: acc) by_name []
  |> List.sort (fun a b -> String.compare a.name b.name)

let find ?user_dir ?cwd name =
  let target = String.trim name in
  discover ?user_dir ?cwd ()
  |> List.find_opt (fun s -> s.name = target)

let write_atomic ~path content =
  Config.mkdir_p (Filename.dirname path);
  let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
  let wrote = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !wrote && Sys.file_exists tmp then
        (try Sys.remove tmp with _ -> ()))
    (fun () ->
       let oc = open_out_gen [Open_creat; Open_trunc; Open_wronly] 0o644 tmp in
       Fun.protect
         ~finally:(fun () -> close_out_noerr oc)
         (fun () ->
            output_string oc content;
            flush oc);
       Unix.rename tmp path;
       wrote := true)

let save ?user_dir:u_opt ?cwd ~scope ~name ~description ?(triggers = []) ~body () =
  match validate_name name with
  | Error _ as e -> e
  | Ok clean_name ->
    let base =
      match scope with
      | User    -> (match u_opt with Some d -> d | None -> user_dir ())
      | Project -> project_dir ?cwd ()
    in
    let path = Filename.concat (Filename.concat base clean_name) "SKILL.md" in
    let md = format_markdown ~name:clean_name ~description ~triggers ~body () in
    try
      write_atomic ~path md;
      Ok { name = clean_name; description; triggers; scope; path; body = String.trim body }
    with exn ->
      Error (Printf.sprintf "Failed to save skill '%s': %s" clean_name (Caravan_error.humanize exn))

let delete ?user_dir:u_opt ?cwd ~scope name =
  match validate_name name with
  | Error _ as e -> e
  | Ok clean_name ->
    let base =
      match scope with
      | User    -> (match u_opt with Some d -> d | None -> user_dir ())
      | Project -> project_dir ?cwd ()
    in
    let skill_dir = Filename.concat base clean_name in
    let md_path = Filename.concat skill_dir "SKILL.md" in
    if not (Sys.file_exists md_path) then
      Error (Printf.sprintf "Skill '%s' not found in %s scope." clean_name (scope_to_string scope))
    else
      try
        Sys.remove md_path;
        (try Unix.rmdir skill_dir with _ -> ());
        Ok ()
      with exn ->
        Error (Caravan_error.humanize exn)

let render_index = function
  | [] -> None
  | skills ->
    let lines =
      List.map
        (fun s ->
           let trig =
             match s.triggers with
             | [] -> ""
             | ts -> Printf.sprintf " (triggers: %s)" (String.concat ", " ts)
           in
           Printf.sprintf "- %s [%s]: %s%s" s.name (scope_to_string s.scope) s.description trig)
        skills
    in
    Some
      ("Available skills (call `skill_load` with a skill name to read full instructions; \
        use `skill_manage` to save new reusable workflows):\n"
       ^ String.concat "\n" lines)

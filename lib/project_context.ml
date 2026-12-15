(** Hierarchical project instruction discovery ([CARAVAN.md], [AGENTS.md],
    [CLAUDE.md]). *)

type source = {
  path      : string;
  label     : string;
  content   : string;
  truncated : bool;
}

let instruction_filenames = ["CARAVAN.md"; "AGENTS.md"; "CLAUDE.md"]

let budget_for_capability (cap : Capability.t) =
  if cap.context_window >= 100_000 then 24_000
  else if cap.context_window >= 32_000 then 12_000
  else if cap.context_window >= 16_000 then 6_000
  else 2_500

let canonical_path p =
  try Unix.realpath p with _ -> p

let is_regular_file p =
  try
    let st = Unix.stat p in
    st.Unix.st_kind = Unix.S_REG
  with _ -> false

let find_git_root start_dir =
  let start = canonical_path start_dir in
  let rec climb dir =
    let marker = Filename.concat dir ".git" in
    if Sys.file_exists marker then Some dir
    else
      let parent = Filename.dirname dir in
      if parent = dir then None
      else climb parent
  in
  if Sys.file_exists start then climb start else None

(** Directories from [root] down to [target], inclusive. *)
let dirs_from_root_to ~root target =
  let root = canonical_path root in
  let target = canonical_path target in
  let rec climb cur acc =
    if cur = root then cur :: acc
    else
      let parent = Filename.dirname cur in
      if parent = cur then [target] (* target not inside root *)
      else climb parent (cur :: acc)
  in
  climb target []

let default_global_path () =
  match Sys.getenv_opt "HOME" with
  | Some h when h <> "" -> Filename.concat (Filename.concat h ".caravan") "CARAVAN.md"
  | _ -> ""

let read_file_text path =
  try
    let ic = open_in_bin path in
    let s =
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () -> really_input_string ic (in_channel_length ic))
    in
    if Path_filter.is_binary_bytes s then None
    else
      let trimmed = String.trim (Types.parse_utf8 s) in
      if trimmed = "" then None else Some trimmed
  with _ -> None

let relative_label ~base path =
  let base = canonical_path base in
  let path = canonical_path path in
  let prefix = base ^ "/" in
  if String.starts_with ~prefix path then
    String.sub path (String.length prefix) (String.length path - String.length prefix)
  else path

let discover ?(include_global = true) ?global_path ?(max_chars = 24_000) cwd =
  let cwd = canonical_path cwd in
  let root = Option.value ~default:cwd (find_git_root cwd) in
  let dirs = dirs_from_root_to ~root cwd in
  let candidates =
    let global_cand =
      if not include_global then []
      else
        let gp =
          match global_path with
          | Some p -> p
          | None -> default_global_path ()
        in
        if gp <> "" && is_regular_file gp then [(gp, "~/.caravan/CARAVAN.md")] else []
    in
    let dir_cands =
      List.concat_map
        (fun dir ->
           List.filter_map
             (fun fname ->
                let full = Filename.concat dir fname in
                if is_regular_file full then
                  Some (full, relative_label ~base:root full)
                else None)
             instruction_filenames)
        dirs
    in
    global_cand @ dir_cands
  in
  let seen_paths = Hashtbl.create 8 in
  let seen_digests = Hashtbl.create 8 in
  let remaining = ref (max 0 max_chars) in
  let acc = ref [] in
  List.iter
    (fun (path, label) ->
       let canon = canonical_path path in
       if !remaining > 0 && not (Hashtbl.mem seen_paths canon) then begin
         Hashtbl.replace seen_paths canon ();
         match read_file_text canon with
         | None -> ()
         | Some text ->
           let digest = Digest.string text in
           if not (Hashtbl.mem seen_digests digest) then begin
             Hashtbl.replace seen_digests digest ();
             let len = String.length text in
             if len <= !remaining then begin
               remaining := !remaining - len;
               acc := { path = canon; label; content = text; truncated = false } :: !acc
             end else if !remaining >= 200 then begin
               let slice = String.sub text 0 !remaining in
               let note =
                 Printf.sprintf
                   "\n[... truncated at %d chars (%d total); use read_file on %s for full guidelines ...]"
                   !remaining len label
               in
               remaining := 0;
               acc := { path = canon; label; content = slice ^ note; truncated = true } :: !acc
             end
           end
       end)
    candidates;
  List.rev !acc

let render = function
  | [] -> None
  | sources ->
    let sections =
      List.map
        (fun s ->
           Printf.sprintf "### %s\n%s" s.label s.content)
        sources
    in
    Some ("Project instructions (loaded automatically):\n\n" ^ String.concat "\n\n" sections)

let load_layer ?(include_global = true) ?cwd cap =
  let dir = match cwd with Some d -> d | None -> (try Sys.getcwd () with _ -> ".") in
  let max_chars = budget_for_capability cap in
  discover ~include_global ~max_chars dir |> render

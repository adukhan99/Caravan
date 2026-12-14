(** Pure-OCaml glob compilation, [.gitignore] filtering, binary detection,
    and deterministic recursive directory walking. *)

let default_ignored_dirs = [
  ".git"; "_build"; "node_modules"; ".opam"; "target";
  "__pycache__"; ".venv"; "venv"; ".dune"; ".hg"; ".svn";
]

(* ── Glob compilation ─────────────────────────────────────────────────── *)

let glob_to_re_ast (pat : string) : Re.t =
  let len = String.length pat in
  let rec parse i ~stop_at_brace acc =
    if i >= len then (List.rev acc, i)
    else
      match pat.[i] with
      | '}' when stop_at_brace -> (List.rev acc, i)
      | ',' when stop_at_brace -> (List.rev acc, i)
      | '*' ->
        if i + 1 < len && pat.[i + 1] = '*' then begin
          if i + 2 < len && pat.[i + 2] = '/' then
            (* "**/" matches zero or more leading path segments *)
            let seg = Re.opt (Re.seq [Re.rep Re.any; Re.char '/']) in
            parse (i + 3) ~stop_at_brace (seg :: acc)
          else
            parse (i + 2) ~stop_at_brace (Re.rep Re.any :: acc)
        end else
          parse (i + 1) ~stop_at_brace (Re.rep (Re.compl [Re.char '/']) :: acc)
      | '?' ->
        parse (i + 1) ~stop_at_brace (Re.compl [Re.char '/'] :: acc)
      | '[' ->
        let j = ref (i + 1) in
        let negated =
          if !j < len && (pat.[!j] = '!' || pat.[!j] = '^') then (incr j; true)
          else false
        in
        let chars = ref [] in
        while !j < len && pat.[!j] <> ']' do
          if !j + 2 < len && pat.[!j + 1] = '-' && pat.[!j + 2] <> ']' then begin
            chars := Re.rg pat.[!j] pat.[!j + 2] :: !chars;
            j := !j + 3
          end else begin
            chars := Re.char pat.[!j] :: !chars;
            incr j
          end
        done;
        if !j < len && pat.[!j] = ']' then
          let cls = Re.alt (List.rev !chars) in
          let node = if negated then Re.compl [cls; Re.char '/'] else cls in
          parse (!j + 1) ~stop_at_brace (node :: acc)
        else
          parse (i + 1) ~stop_at_brace (Re.char '[' :: acc)
      | '{' ->
        let rec parse_alts k alts =
          let (parts, next_k) = parse k ~stop_at_brace:true [] in
          let alt = Re.seq parts in
          if next_k < len && pat.[next_k] = ',' then
            parse_alts (next_k + 1) (alt :: alts)
          else if next_k < len && pat.[next_k] = '}' then
            (Some (Re.alt (List.rev (alt :: alts))), next_k + 1)
          else
            (None, i + 1)
        in
        (match parse_alts (i + 1) [] with
         | (Some alt, next_i) -> parse next_i ~stop_at_brace (alt :: acc)
         | (None, next_i) -> parse next_i ~stop_at_brace (Re.char '{' :: acc))
      | '\\' when i + 1 < len ->
        parse (i + 2) ~stop_at_brace (Re.char pat.[i + 1] :: acc)
      | c ->
        parse (i + 1) ~stop_at_brace (Re.char c :: acc)
  in
  let (parts, _) = parse 0 ~stop_at_brace:false [] in
  Re.whole_string (Re.seq parts)

let compile_glob pat = Re.compile (glob_to_re_ast pat)

let matches_glob ~pattern rel_path =
  let re = compile_glob pattern in
  if String.contains pattern '/' then
    Re.execp re rel_path
  else
    Re.execp re rel_path || Re.execp re (Filename.basename rel_path)

(* ── Binary detection ─────────────────────────────────────────────────── *)

let binary_probe_bytes = 8192

let is_binary_bytes s =
  let limit = min (String.length s) binary_probe_bytes in
  let rec check i =
    if i >= limit then false
    else if s.[i] = '\000' then true
    else check (i + 1)
  in
  check 0

let is_binary_file path =
  try
    let ic = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr ic)
      (fun () ->
         let buf = Bytes.create binary_probe_bytes in
         let n = input ic buf 0 binary_probe_bytes in
         let rec check i =
           if i >= n then false
           else if Bytes.get buf i = '\000' then true
           else check (i + 1)
         in
         check 0)
  with _ -> false

(* ── .gitignore rules ─────────────────────────────────────────────────── *)

type rule = {
  negated  : bool;
  dir_only : bool;
  anchored : bool;
  re       : Re.re;
}

type ignore_rules = rule list

let parse_rule line =
  let s = String.trim line in
  if s = "" || s.[0] = '#' then None
  else
    let negated, s =
      if s.[0] = '!' then (true, String.sub s 1 (String.length s - 1))
      else (false, s)
    in
    if s = "" then None
    else
      let dir_only, s =
        let n = String.length s in
        if n > 0 && s.[n - 1] = '/' then (true, String.sub s 0 (n - 1))
        else (false, s)
      in
      let anchored, s =
        if String.length s > 0 && s.[0] = '/' then
          (true, String.sub s 1 (String.length s - 1))
        else
          (String.contains s '/', s)
      in
      if s = "" then None
      else
        try Some { negated; dir_only; anchored; re = compile_glob s }
        with _ -> None

let parse_gitignore lines =
  List.filter_map parse_rule lines

let load_gitignore dir =
  let p = Filename.concat dir ".gitignore" in
  if Sys.file_exists p && not (Sys.is_directory p) then
    try
      let ic = open_in p in
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () ->
           let rec read acc =
             match input_line ic with
             | line -> read (line :: acc)
             | exception End_of_file -> List.rev acc
           in
           parse_gitignore (read []))
    with _ -> []
  else []

let rule_matches (r : rule) ~is_dir rel_path =
  if r.dir_only && not is_dir then false
  else if r.anchored then
    Re.execp r.re rel_path
  else
    Re.execp r.re rel_path || Re.execp r.re (Filename.basename rel_path)

let is_ignored rules ~is_dir rel_path =
  List.fold_left
    (fun ignored r ->
       if rule_matches r ~is_dir rel_path then not r.negated else ignored)
    false rules

(* ── Deterministic recursive walk ─────────────────────────────────────── *)

let walk_files
    ?(include_hidden = false)
    ?(respect_gitignore = true)
    ?(max_files = 10_000)
    root =
  let results = ref [] in
  let count = ref 0 in
  let truncated = ref false in
  let join_rel prefix name =
    if prefix = "" then name else prefix ^ "/" ^ name
  in
  let rec descend abs_dir rel_dir scoped_rules =
    if !count >= max_files then truncated := true
    else
      let local_rules =
        if respect_gitignore then load_gitignore abs_dir else []
      in
      let scoped_rules =
        if local_rules = [] then scoped_rules
        else (rel_dir, local_rules) :: scoped_rules
      in
      let is_path_ignored ~is_dir rel_path =
        (* Evaluate from outermost scope to innermost so deeper .gitignore
           files can override parent rules. *)
        List.fold_left
          (fun ignored (base_rel, rules) ->
             let sub =
               if base_rel = "" then Some rel_path
               else
                 let pref = base_rel ^ "/" in
                 if String.starts_with ~prefix:pref rel_path then
                   Some (String.sub rel_path (String.length pref)
                           (String.length rel_path - String.length pref))
                 else None
             in
             match sub with
             | None -> ignored
             | Some sub_rel ->
               List.fold_left
                 (fun acc r ->
                    if rule_matches r ~is_dir sub_rel then not r.negated else acc)
                 ignored rules)
          false (List.rev scoped_rules)
      in
      let entries =
        try
          Sys.readdir abs_dir |> Array.to_list |> List.sort String.compare
        with _ -> []
      in
      List.iter
        (fun entry ->
           if !count >= max_files then truncated := true
           else if entry = "." || entry = ".." then ()
           else if (not include_hidden) && String.length entry > 0 && entry.[0] = '.' then ()
           else begin
             let abs_path = Filename.concat abs_dir entry in
             let rel_path = join_rel rel_dir entry in
             let st_opt =
               try Some (Unix.lstat abs_path) with _ -> None
             in
             match st_opt with
             | None -> ()
             | Some st ->
               (match st.Unix.st_kind with
                | Unix.S_DIR ->
                  if List.mem entry default_ignored_dirs then ()
                  else if respect_gitignore && is_path_ignored ~is_dir:true rel_path then ()
                  else descend abs_path rel_path scoped_rules
                | Unix.S_REG ->
                  if respect_gitignore && is_path_ignored ~is_dir:false rel_path then ()
                  else begin
                    results := rel_path :: !results;
                    incr count
                  end
                | _ -> ())
           end)
        entries
  in
  if Sys.file_exists root && Sys.is_directory root then
    descend root "" [];
  (List.rev !results, !truncated)

(** Recursive [.gitignore]-aware regex search across files and directories. *)

open Caravan.Tool

type grep_input = {
  pattern          : string;
  path             : string;
  glob             : string option;
  case_insensitive : bool;
  context          : int;
  max_results      : int;
}

let max_file_bytes = 2_000_000
let max_match_line_chars = 500

let clip_text s =
  if String.length s <= max_match_line_chars then s
  else String.sub s 0 max_match_line_chars ^ " [...]"

let search_file ~rex ~label ~context ~remaining abs_path =
  if Caravan.Path_filter.is_binary_file abs_path then ([], 0, false)
  else
    try
      let st = Unix.stat abs_path in
      if st.Unix.st_size > max_file_bytes then ([], 0, false)
      else
        let ic = open_in_bin abs_path in
        let raw =
          Fun.protect
            ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic))
        in
        let lines = Caravan.Diff.split_lines raw in
        let n = Array.length lines in
        let match_indices = ref [] in
        let match_count = ref 0 in
        let truncated = ref false in
        let i = ref 0 in
        while !i < n && not !truncated do
          if Re.execp rex lines.(!i) then begin
            if !match_count >= remaining then
              truncated := true
            else begin
              match_indices := !i :: !match_indices;
              incr match_count
            end
          end;
          incr i
        done;
        let matches = List.rev !match_indices in
        if matches = [] then ([], 0, !truncated)
        else if context <= 0 then
          let out =
            List.map
              (fun idx -> Printf.sprintf "%s:%d:%s" label (idx + 1) (clip_text lines.(idx)))
              matches
          in
          (out, !match_count, !truncated)
        else begin
          let is_match = Array.make n false in
          List.iter (fun idx -> is_match.(idx) <- true) matches;
          let ranges =
            List.fold_left
              (fun acc idx ->
                 let lo = max 0 (idx - context) in
                 let hi = min (n - 1) (idx + context) in
                 match acc with
                 | (plo, phi) :: rest when lo <= phi + 1 -> (plo, max phi hi) :: rest
                 | _ -> (lo, hi) :: acc)
              [] matches
            |> List.rev
          in
          let out = ref [] in
          List.iteri
            (fun r_idx (lo, hi) ->
               if r_idx > 0 then out := "--" :: !out;
               for idx = lo to hi do
                 let sep = if is_match.(idx) then ':' else '-' in
                 out := Printf.sprintf "%s%c%d%c%s" label sep (idx + 1) sep (clip_text lines.(idx)) :: !out
               done)
            ranges;
          (List.rev !out, !match_count, !truncated)
        end
    with _ -> ([], 0, false)

module Grep : TOOL with type input = grep_input and type output = (string, string) result = struct
  let name = "grep"
  let aliases = ["rg"; "ripgrep"; "grep_search"; "search_files"]
  let description =
    "Search for a PCRE regex pattern in a file or recursively across a directory \
     (respects .gitignore and skips binary/build directories). Returns path:line:content."

  type input = grep_input
  type output = (string, string) result

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "pattern", `Assoc [
          "type", `String "string";
          "description", `String "The PCRE regex pattern to search for."
        ];
        "path", `Assoc [
          "type", `String "string";
          "description", `String "File or directory to search in (default \".\")."
        ];
        "glob", `Assoc [
          "type", `String "string";
          "description", `String "Optional filename glob filter when searching a directory (e.g. \"*.ml\")."
        ];
        "case_insensitive", `Assoc [
          "type", `String "boolean";
          "description", `String "Perform case-insensitive matching (default false)."
        ];
        "context", `Assoc [
          "type", `String "integer";
          "description", `String "Lines of surrounding context around each match (0-5, default 0)."
        ];
        "max_results", `Assoc [
          "type", `String "integer";
          "description", `String "Maximum number of matching lines to return (1-500, default 100)."
        ]
      ];
      "required", `List [`String "pattern"]
    ]

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let pattern = json |> member "pattern" |> to_string in
      let path =
        json |> member "path" |> to_string_option |> Option.value ~default:"."
      in
      let glob = json |> member "glob" |> to_string_option in
      let case_insensitive =
        json |> member "case_insensitive" |> to_bool_option |> Option.value ~default:false
      in
      let context =
        json |> member "context" |> to_int_option
        |> Option.value ~default:0
        |> fun n -> max 0 (min 5 n)
      in
      let max_results =
        json |> member "max_results" |> to_int_option
        |> Option.value ~default:100
        |> fun n -> max 1 (min 500 n)
      in
      Ok { pattern; path; glob; case_insensitive; context; max_results }
    with Type_error (s, _) -> Error s

  let format_output = function Ok s -> s | Error e -> e

  let is_mutating = false

  let describe_action args =
    Printf.sprintf "Grep '%s' in %s%s" args.pattern args.path
      (match args.glob with Some g -> Printf.sprintf " (%s)" g | None -> "")

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { pattern; path; glob; case_insensitive; context; max_results } =
    if pattern = "" then
      Error "Grep failed: pattern must not be empty"
    else if not (Sys.file_exists path) then
      Error (Printf.sprintf "Grep failed: path does not exist: %s" path)
    else
      try
        let flags = if case_insensitive then [`CASELESS] else [] in
        let rex = Re.Pcre.regexp ~flags pattern in
        if not (Sys.is_directory path) then
          let (out, count, truncated) =
            search_file ~rex ~label:path ~context ~remaining:max_results path
          in
          if count = 0 then Ok (Printf.sprintf "No matches for '%s' in %s." pattern path)
          else
            let suffix =
              if truncated then [Printf.sprintf "... (capped at %d matches)" max_results] else []
            in
            Ok (String.concat "\n" (out @ suffix))
        else begin
          let glob_filter =
            Option.map
              (fun g -> (String.contains g '/', Caravan.Path_filter.compile_glob g))
              glob
          in
          let (files, _) =
            Caravan.Path_filter.walk_files ~include_hidden:false ~respect_gitignore:true path
          in
          let files =
            match glob_filter with
            | None -> files
            | Some (match_full, gre) ->
              List.filter
                (fun rel ->
                   if match_full then Re.execp gre rel
                   else Re.execp gre rel || Re.execp gre (Filename.basename rel))
                files
          in
          let out_chunks = ref [] in
          let total_matches = ref 0 in
          let truncated = ref false in
          List.iter
            (fun rel ->
               if not !truncated then begin
                 let remaining = max_results - !total_matches in
                 if remaining <= 0 then truncated := true
                 else begin
                   let abs = Filename.concat path rel in
                   let label = if path = "." then rel else Filename.concat path rel in
                   let (lines, c, file_trunc) =
                     search_file ~rex ~label ~context ~remaining abs
                   in
                   if lines <> [] then out_chunks := lines :: !out_chunks;
                   total_matches := !total_matches + c;
                   if file_trunc || !total_matches >= max_results then truncated := true
                 end
               end)
            files;
          let all_lines = List.concat (List.rev !out_chunks) in
          if all_lines = [] then
            Ok (Printf.sprintf "No matches for '%s' in %s." pattern path)
          else
            let suffix =
              if !truncated then
                [Printf.sprintf "... (capped at %d matches; narrow path or pattern)" max_results]
              else []
            in
            Ok (String.concat "\n" (all_lines @ suffix))
        end
      with
      | Sys_error msg -> Error ("Grep failed: " ^ msg)
      | Re.Pcre.Parse_error -> Error "Grep failed: invalid regex pattern"
end

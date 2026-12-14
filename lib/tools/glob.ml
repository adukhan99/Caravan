(** Recursive [.gitignore]-aware file finder using pure-OCaml glob matching. *)

open Caravan.Tool

type glob_input = {
  pattern        : string;
  path           : string;
  include_hidden : bool;
  max_results    : int;
}

module Glob : TOOL with type input = glob_input and type output = (string, string) result = struct
  let name = "glob"
  let aliases = ["find_files"; "find"; "list_files_recursive"]
  let description =
    "Find files recursively matching a glob pattern (e.g. \"**/*.ml\", \"lib/**/*.mli\", \
     \"*.{ml,mli}\"). Respects .gitignore and skips build/VCS directories (.git, _build, \
     node_modules). Returns sorted relative paths."

  type input = glob_input
  type output = (string, string) result

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "pattern", `Assoc [
          "type", `String "string";
          "description", `String "Glob pattern to match file paths (e.g. \"**/*.ml\", \"test_*.ml\")."
        ];
        "path", `Assoc [
          "type", `String "string";
          "description", `String "Base directory to search from (default \".\")."
        ];
        "include_hidden", `Assoc [
          "type", `String "boolean";
          "description", `String "Include dotfiles and hidden directories (default false)."
        ];
        "max_results", `Assoc [
          "type", `String "integer";
          "description", `String "Maximum number of matching paths to return (1-1000, default 200)."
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
      let include_hidden =
        json |> member "include_hidden" |> to_bool_option |> Option.value ~default:false
      in
      let max_results =
        json |> member "max_results" |> to_int_option
        |> Option.value ~default:200
        |> fun n -> max 1 (min 1000 n)
      in
      Ok { pattern; path; include_hidden; max_results }
    with Type_error (s, _) -> Error s

  let format_output = function Ok s -> s | Error e -> "Glob failed: " ^ e

  let is_mutating = false

  let describe_action args =
    Printf.sprintf "Glob '%s' in %s" args.pattern args.path

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { pattern; path; include_hidden; max_results } =
    if String.trim pattern = "" then
      Error "pattern must not be empty"
    else if not (Sys.file_exists path) then
      Error (Printf.sprintf "path does not exist: %s (cwd: %s)" path (Sys.getcwd ()))
    else if not (Sys.is_directory path) then
      Error (Printf.sprintf "path is not a directory: %s" path)
    else
      try
        let re = Caravan.Path_filter.compile_glob pattern in
        let match_full = String.contains pattern '/' in
        let (all_files, walk_truncated) =
          Caravan.Path_filter.walk_files ~include_hidden ~respect_gitignore:true path
        in
        let matched =
          List.filter
            (fun rel ->
               if match_full then Re.execp re rel
               else Re.execp re rel || Re.execp re (Filename.basename rel))
            all_files
        in
        let total = List.length matched in
        if total = 0 then
          Ok (Printf.sprintf "No files matched '%s' under %s." pattern path)
        else begin
          let shown = List.filteri (fun i _ -> i < max_results) matched in
          let footer =
            if total > max_results then
              [Printf.sprintf "... (%d more matches omitted; narrow the pattern or increase max_results)" (total - max_results)]
            else if walk_truncated then
              ["... (directory walk reached file scan limit; narrow the base path)"]
            else []
          in
          Ok (String.concat "\n" (shown @ footer))
        end
      with exn ->
        Error (Printexc.to_string exn)
end

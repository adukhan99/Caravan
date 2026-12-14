(** Line-numbered, windowed file reader with binary and size guards. *)

open Caravan.Tool

type read_input = {
  path   : string;
  offset : int option;
  limit  : int option;
}

let default_limit = 250
let max_limit = 2000
let max_line_chars = 2000

let clip_line s =
  if String.length s <= max_line_chars then s
  else
    Printf.sprintf "%s [... %d chars omitted ...]"
      (String.sub s 0 max_line_chars) (String.length s - max_line_chars)

module Read_file : TOOL with type input = read_input and type output = (string, string) result = struct
  let name = "read_file"
  let aliases = ["open_file"; "view_file"; "read"; "cat"]
  let description =
    "Reads a file with 1-based line numbers. Supports optional 'offset' (1-based start line) \
     and 'limit' (max lines, default 250) to inspect large files in slices without flooding context."

  type input = read_input
  type output = (string, string) result

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "path", `Assoc [
          "type", `String "string";
          "description", `String "The file path to read from."
        ];
        "offset", `Assoc [
          "type", `String "integer";
          "description", `String "Optional 1-based line number to start reading from (default 1)."
        ];
        "limit", `Assoc [
          "type", `String "integer";
          "description", `String "Optional maximum number of lines to return (1-2000, default 250)."
        ]
      ];
      "required", `List [`String "path"]
    ]

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let path = json |> member "path" |> to_string in
      let offset = json |> member "offset" |> to_int_option in
      let limit = json |> member "limit" |> to_int_option in
      Ok { path; offset; limit }
    with Type_error (s, _) -> Error s

  let format_output = function Ok s -> s | Error e -> e

  let is_mutating = false

  let describe_action { path; offset; limit } =
    match offset, limit with
    | Some o, Some l -> Printf.sprintf "Read file: %s (lines %d..%d)" path o (o + l - 1)
    | Some o, None   -> Printf.sprintf "Read file: %s (from line %d)" path o
    | None,   Some l -> Printf.sprintf "Read file: %s (first %d lines)" path l
    | None,   None   -> Printf.sprintf "Read file: %s" path

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { path; offset; limit } =
    if not (Sys.file_exists path) then
      Error (Printf.sprintf "Failed to read file: %s does not exist (cwd: %s)" path (Sys.getcwd ()))
    else if Sys.is_directory path then
      Error (Printf.sprintf "Failed to read file: %s is a directory (use ls or glob instead)" path)
    else
      try
        let ic = open_in_bin path in
        let raw =
          Fun.protect
            ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic))
        in
        if Caravan.Path_filter.is_binary_bytes raw then
          Error (Printf.sprintf "Refusing to read binary file: %s (%d bytes)" path (String.length raw))
        else if String.length raw = 0 then
          Ok (Printf.sprintf "(empty file: %s)" path)
        else begin
          let lines = Caravan.Diff.split_lines raw in
          let total = Array.length lines in
          let start_line = max 1 (Option.value ~default:1 offset) in
          let take =
            Option.value ~default:default_limit limit
            |> fun n -> max 1 (min max_limit n)
          in
          if start_line > total then
            Error (Printf.sprintf "offset %d exceeds file length (%d lines) in %s"
                     start_line total path)
          else begin
            let end_line = min total (start_line + take - 1) in
            let width = max 3 (String.length (string_of_int end_line)) in
            let buf = Buffer.create 1024 in
            for ln = start_line to end_line do
              if ln > start_line then Buffer.add_char buf '\n';
              Buffer.add_string buf
                (Printf.sprintf "%*d | %s" width ln (clip_line lines.(ln - 1)))
            done;
            let sliced = start_line > 1 || end_line < total in
            if sliced then begin
              let next_hint =
                if end_line < total then
                  Printf.sprintf " Pass offset=%d to read more." (end_line + 1)
                else ""
              in
              Buffer.add_string buf
                (Printf.sprintf "\n[Showing lines %d-%d of %d in %s.%s]"
                   start_line end_line total path next_hint)
            end;
            Ok (Buffer.contents buf)
          end
        end
      with Sys_error msg ->
        Error (Printf.sprintf "Failed to read file: %s (cwd: %s)" msg (Sys.getcwd ()))
end

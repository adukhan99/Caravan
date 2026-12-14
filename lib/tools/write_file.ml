open Caravan.Tool

type write_input = { path : string; content : string }

let ensure_parent_dir path =
  let dir = Filename.dirname path in
  if dir <> "" && dir <> "." && not (Sys.file_exists dir) then
    Caravan.Config.mkdir_p dir

module Write_file : TOOL with type input = write_input and type output = (unit, string) result = struct
  let name = "write_file"
  let aliases = ["create_file"; "write"; "save_file"]
  let description =
    "Creates a new file or completely overwrites an existing file with the given content \
     (creating parent directories if needed). Prefer edit_file for surgical changes to existing files."
  type input = write_input
  type output = (unit, string) result

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "path", `Assoc [
          "type", `String "string";
          "description", `String "The file path to write to."
        ];
        "content", `Assoc [
          "type", `String "string";
          "description", `String "The content to write."
        ]
      ];
      "required", `List [`String "path"; `String "content"]
    ]

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      Ok {
        path = json |> member "path" |> to_string;
        content = json |> member "content" |> to_string;
      }
    with Type_error (s, _) -> Error s

  let format_output = function Ok () -> "File written successfully." | Error e -> e

  let is_mutating = true
  let describe_action input = Printf.sprintf "Write to file: %s" input.path

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { path; content } =
    try
      ensure_parent_dir path;
      let perm = try (Unix.stat path).Unix.st_perm with _ -> 0o644 in
      let dir = Filename.dirname path in
      let base = Filename.basename path in
      let tmp =
        Printf.sprintf "%s/.%s.caravan.%d.%d.tmp"
          dir base (Unix.getpid ()) (int_of_float (Unix.gettimeofday () *. 1000.) land 0xffff)
      in
      let wrote = ref false in
      Fun.protect
        ~finally:(fun () ->
          if not !wrote && Sys.file_exists tmp then
            (try Sys.remove tmp with _ -> ()))
        (fun () ->
           let fd = Unix.openfile tmp [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] perm in
           let ch = Unix.out_channel_of_descr fd in
           Fun.protect
             ~finally:(fun () -> close_out_noerr ch)
             (fun () ->
                output_string ch content;
                flush ch);
           Unix.rename tmp path;
           wrote := true);
      Ok ()
    with
    | Sys_error msg -> Error ("Failed to write file: " ^ msg)
    | Unix.Unix_error (err, fn, _) ->
      Error (Printf.sprintf "Failed to write file (%s): %s" fn (Unix.error_message err))
end

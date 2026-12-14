(** Surgical exact-match file editing with unified diff output and atomic writes. *)

open Caravan.Tool

type edit_input = {
  path        : string;
  old_string  : string;
  new_string  : string;
  replace_all : bool;
}

(** Find all non-overlapping byte offsets where [needle] occurs in [haystack]. *)
let find_occurrences ~needle haystack =
  let nlen = String.length needle in
  let hlen = String.length haystack in
  if nlen = 0 || nlen > hlen then []
  else
    let rec go i acc =
      if i + nlen > hlen then List.rev acc
      else if String.sub haystack i nlen = needle then
        go (i + nlen) (i :: acc)
      else
        go (i + 1) acc
    in
    go 0 []

(** 1-based line number of byte offset [pos] in [s]. *)
let line_of_offset s pos =
  let limit = min pos (String.length s) in
  let rec count i line =
    if i >= limit then line
    else count (i + 1) (if s.[i] = '\n' then line + 1 else line)
  in
  count 0 1

(** Replace every occurrence at [offsets] (sorted ascending, non-overlapping)
    of length [old_len] with [replacement]. *)
let replace_at_offsets ~old_len ~replacement haystack offsets =
  let buf = Buffer.create (String.length haystack) in
  let rec go cursor = function
    | [] ->
      Buffer.add_substring buf haystack cursor (String.length haystack - cursor)
    | pos :: rest ->
      Buffer.add_substring buf haystack cursor (pos - cursor);
      Buffer.add_string buf replacement;
      go (pos + old_len) rest
  in
  go 0 offsets;
  Buffer.contents buf

(** Check whether the first non-empty trimmed line of [old_string] appears
    somewhere in [content] — helps diagnose indentation/whitespace mismatches. *)
let find_near_match_line ~old_string content =
  let first_nonempty =
    String.split_on_char '\n' old_string
    |> List.map String.trim
    |> List.find_opt (fun l -> String.length l >= 4)
  in
  match first_nonempty with
  | None -> None
  | Some needle ->
    let lines = String.split_on_char '\n' content in
    let rec search idx = function
      | [] -> None
      | l :: rest ->
        if String.trim l = needle then Some idx
        else search (idx + 1) rest
    in
    search 1 lines

(** Write [content] atomically via a same-directory temp file + rename,
    preserving the original file's permission bits. *)
let write_atomic ~path content =
  let perm =
    try (Unix.stat path).Unix.st_perm with _ -> 0o644
  in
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
       let oc = Unix.out_channel_of_descr fd in
       Fun.protect
         ~finally:(fun () -> close_out_noerr oc)
         (fun () ->
            output_string oc content;
            flush oc);
       Unix.rename tmp path;
       wrote := true)

let max_diff_chars = 6000

module Edit_file : TOOL with type input = edit_input and type output = (string, string) result = struct
  let name = "edit_file"
  let aliases = ["str_replace"; "patch_file"; "modify_file"; "edit"]
  let description =
    "Performs an exact-string replacement in a file and returns a unified diff. \
     By default, old_string must match exactly once in the file (include a few \
     surrounding lines if needed to disambiguate). Set replace_all=true to \
     replace every occurrence. Prefer this over write_file for modifying existing files."

  type input = edit_input
  type output = (string, string) result

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "path", `Assoc [
          "type", `String "string";
          "description", `String "Path to the file to edit."
        ];
        "old_string", `Assoc [
          "type", `String "string";
          "description", `String "The exact literal text to find and replace (including indentation and newlines)."
        ];
        "new_string", `Assoc [
          "type", `String "string";
          "description", `String "The replacement text."
        ];
        "replace_all", `Assoc [
          "type", `String "boolean";
          "description", `String "If true, replace all occurrences instead of requiring a unique match (default false)."
        ]
      ];
      "required", `List [`String "path"; `String "old_string"; `String "new_string"]
    ]

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let path = json |> member "path" |> to_string in
      let old_string = json |> member "old_string" |> to_string in
      let new_string = json |> member "new_string" |> to_string in
      let replace_all =
        json |> member "replace_all" |> to_bool_option |> Option.value ~default:false
      in
      Ok { path; old_string; new_string; replace_all }
    with Type_error (s, _) -> Error s

  let format_output = function Ok s -> s | Error e -> "Edit failed: " ^ e

  let is_mutating = true

  let describe_action args =
    Printf.sprintf "Edit file: %s%s" args.path
      (if args.replace_all then " (replace all)" else "")

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { path; old_string; new_string; replace_all } =
    if old_string = "" then
      Error "old_string must not be empty. Use write_file to create or overwrite a file."
    else if old_string = new_string then
      Error "old_string and new_string are identical; no change to apply."
    else if not (Sys.file_exists path) then
      Error (Printf.sprintf "file does not exist: %s (cwd: %s)" path (Sys.getcwd ()))
    else if Sys.is_directory path then
      Error (Printf.sprintf "path is a directory, not a file: %s" path)
    else
      try
        let ic = open_in_bin path in
        let content =
          Fun.protect
            ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic))
        in
        if Caravan.Path_filter.is_binary_bytes content then
          Error (Printf.sprintf "refusing to edit binary file: %s" path)
        else
          let offsets = find_occurrences ~needle:old_string content in
          match offsets with
          | [] ->
            let hint =
              match find_near_match_line ~old_string content with
              | Some line ->
                Printf.sprintf " A similar trimmed line exists near line %d — check indentation/whitespace with read_file." line
              | None ->
                " Read the file with read_file and verify the exact text."
            in
            Error (Printf.sprintf "old_string not found in %s.%s" path hint)
          | _ :: _ :: _ when not replace_all ->
            let lines =
              List.map (fun off -> string_of_int (line_of_offset content off)) offsets
              |> String.concat ", "
            in
            Error
              (Printf.sprintf
                 "old_string matched %d times in %s (lines %s). \
                  Include more surrounding context so the match is unique, or pass replace_all=true."
                 (List.length offsets) path lines)
          | matches ->
            let updated =
              replace_at_offsets
                ~old_len:(String.length old_string)
                ~replacement:new_string
                content matches
            in
            write_atomic ~path updated;
            let hs = Caravan.Diff.hunks ~context:3 content updated in
            let stats = Caravan.Diff.stats_of_hunks hs in
            let diff_str =
              Caravan.Diff.unified ~context:3
                ~old_label:("a/" ^ path) ~new_label:("b/" ^ path)
                content updated
            in
            let diff_str =
              if String.length diff_str > max_diff_chars then
                String.sub diff_str 0 max_diff_chars ^ "\n[... diff truncated ...]"
              else diff_str
            in
            let n = List.length matches in
            let header =
              Printf.sprintf "Edited %s (%d replacement%s, +%d/-%d lines):"
                path n (if n = 1 then "" else "s") stats.added stats.removed
            in
            Ok (if diff_str = "" then header else header ^ "\n" ^ diff_str)
      with
      | Sys_error msg -> Error msg
      | Unix.Unix_error (err, fn, _) ->
        Error (Printf.sprintf "%s: %s" fn (Unix.error_message err))
end

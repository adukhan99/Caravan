(** Non-blocking, timeout-bounded, output-capped shell execution tool.

    When running inside Caravan's Eio runtime ([Effects.with_env]), spawns
    via [Eio.Process.spawn] under [Eio.Time.with_timeout] so fibers stay
    cooperative and [Eio.Cancel.Cancelled] (e.g. Ctrl-C) tears down the
    child cleanly. Falls back to a deadline-bounded [Unix.create_process] +
    [Unix.select] loop when invoked standalone outside Eio. *)

open Caravan.Tool

type bash_input = {
  command   : string;
  timeout_s : int;
  cwd       : string option;
}

(** Strict mode (read lazily so env/config changes are honoured):
    0 = permissive (any shell command), 1 = single-command discipline,
    2 = tool hidden entirely (filtered out by the front-end). *)
let strict_mode () =
  Caravan.Config.get_int_opt (Some "CARAVAN_STRICT_MODE") "strict_mode"
  |> Option.value ~default:0

let default_timeout_s = 120
let max_timeout_s = 600
let max_inline_bytes = 16_384
let head_bytes = 8_192
let tail_bytes = 6_144
let max_capture_bytes = 4 * 1024 * 1024

(** Cap huge command output with a head+tail preview and spill the full
    output to a temp log file so nothing is lost and memory stays bounded. *)
let format_capped_output raw =
  let len = String.length raw in
  if len <= max_inline_bytes then raw
  else
    let spill_path =
      let dir = Filename.get_temp_dir_name () in
      let name =
        Printf.sprintf "caravan-bash-%d-%d.log"
          (Unix.getpid ()) (int_of_float (Unix.gettimeofday () *. 1000.) land 0xfffff)
      in
      let p = Filename.concat dir name in
      try
        let oc = open_out_gen [Open_creat; Open_trunc; Open_wronly] 0o600 p in
        Fun.protect
          ~finally:(fun () -> close_out_noerr oc)
          (fun () -> output_string oc raw);
        Some p
      with _ -> None
    in
    let head = String.sub raw 0 head_bytes in
    let tail = String.sub raw (len - tail_bytes) tail_bytes in
    let omitted = len - head_bytes - tail_bytes in
    let spill_note =
      match spill_path with
      | Some p -> Printf.sprintf " Full output saved to: %s" p
      | None -> ""
    in
    Printf.sprintf "%s\n\n[... %d bytes omitted.%s ...]\n\n%s"
      head omitted spill_note tail

let build_shell_command ~cwd command =
  match cwd with
  | None -> command
  | Some dir -> Printf.sprintf "cd %s && ( %s )" (Filename.quote dir) command

let read_flow_bounded ~limit flow =
  let buf = Buffer.create 4096 in
  let r = Eio.Buf_read.of_flow flow ~max_size:65536 in
  let truncated = ref false in
  let rec loop () =
    if Eio.Buf_read.at_end_of_input r then ()
    else begin
      let avail = Eio.Buf_read.buffered_bytes r in
      let n = if avail > 0 then avail else 1 in
      let s = Eio.Buf_read.take n r in
      let cur = Buffer.length buf in
      if cur < limit then begin
        let take = min (String.length s) (limit - cur) in
        Buffer.add_substring buf s 0 take;
        if take < String.length s then truncated := true
      end else
        truncated := true;
      loop ()
    end
  in
  (try loop () with End_of_file -> ());
  (Buffer.contents buf, !truncated)

let run_eio ~proc_mgr ~clock ~timeout_s shell_cmd =
  let timed_out = ref false in
  let output_ref = ref "" in
  let status_ref = ref None in
  let run_child () =
    Eio.Switch.run @@ fun sw ->
    let (r, w) = Eio.Process.pipe ~sw proc_mgr in
    let proc =
      Eio.Process.spawn ~sw proc_mgr
        ~stdout:w ~stderr:w
        ["/bin/sh"; "-c"; shell_cmd]
    in
    (* Close parent's write end so [r] sees EOF once the child exits. *)
    Eio.Flow.close w;
    let (raw, cap_hit) = read_flow_bounded ~limit:max_capture_bytes r in
    let raw =
      if cap_hit then raw ^ "\n[... capture limit reached (4 MiB) ...]" else raw
    in
    output_ref := raw;
    status_ref := Some (Eio.Process.await proc)
  in
  (match Eio.Time.with_timeout clock (float_of_int timeout_s) (fun () ->
     run_child ();
     Ok ()) with
   | Ok () -> ()
   | Error `Timeout -> timed_out := true);
  let out = format_capped_output !output_ref in
  if !timed_out then
    Printf.sprintf "%s%s[timed out after %ds]"
      out (if out = "" then "" else "\n") timeout_s
  else
    match !status_ref with
    | Some (`Exited 0) -> if out = "" then "(no output, exit 0)" else out
    | Some (`Exited n) -> Printf.sprintf "%s\n[exit status %d]" out n
    | Some (`Signaled n) -> Printf.sprintf "%s\n[killed by signal %d]" out n
    | None -> if out = "" then "(no output)" else out

let run_unix ~timeout_s shell_cmd =
  let (r_fd, w_fd) = Unix.pipe ~cloexec:true () in
  let devnull = Unix.openfile "/dev/null" [Unix.O_RDONLY] 0 in
  let pid =
    Fun.protect
      ~finally:(fun () ->
        List.iter (fun fd -> try Unix.close fd with _ -> ()) [w_fd; devnull])
      (fun () ->
        Unix.create_process "/bin/sh" [| "/bin/sh"; "-c"; shell_cmd |]
          devnull w_fd w_fd)
  in
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let deadline = Unix.gettimeofday () +. float_of_int timeout_s in
  let timed_out = ref false in
  let eof = ref false in
  let cap_hit = ref false in
  Fun.protect
    ~finally:(fun () -> try Unix.close r_fd with _ -> ())
    (fun () ->
       while not !eof && not !timed_out do
         let rem = deadline -. Unix.gettimeofday () in
         if rem <= 0.0 then timed_out := true
         else
           match Unix.select [r_fd] [] [] (min rem 0.25) with
           | ([], _, _) -> ()
           | (_, _, _) ->
             (match Unix.read r_fd chunk 0 (Bytes.length chunk) with
              | 0 -> eof := true
              | n ->
                let cur = Buffer.length buf in
                if cur < max_capture_bytes then begin
                  let take = min n (max_capture_bytes - cur) in
                  Buffer.add_subbytes buf chunk 0 take;
                  if take < n then cap_hit := true
                end else
                  cap_hit := true
              | exception Unix.Unix_error (Unix.EINTR, _, _) -> ())
           | exception Unix.Unix_error (Unix.EINTR, _, _) -> ()
       done);
  if !timed_out then begin
    (try Unix.kill pid Sys.sigkill with _ -> ());
    (try ignore (Unix.waitpid [] pid) with _ -> ());
    let out = format_capped_output (Buffer.contents buf) in
    Printf.sprintf "%s%s[timed out after %ds]"
      out (if out = "" then "" else "\n") timeout_s
  end else begin
    let (_, status) = Unix.waitpid [] pid in
    let raw =
      let s = Buffer.contents buf in
      if !cap_hit then s ^ "\n[... capture limit reached (4 MiB) ...]" else s
    in
    let out = format_capped_output raw in
    match status with
    | Unix.WEXITED 0   -> if out = "" then "(no output, exit 0)" else out
    | Unix.WEXITED n   -> Printf.sprintf "%s\n[exit status %d]" out n
    | Unix.WSIGNALED n -> Printf.sprintf "%s\n[killed by signal %d]" out n
    | Unix.WSTOPPED n  -> Printf.sprintf "%s\n[stopped by signal %d]" out n
  end

module Bash : TOOL with type input = bash_input and type output = string = struct
  let name = "bash"
  let aliases = ["sh"; "shell"; "terminal"; "cmd"; "exec"; "run_command"]
  let description =
    "Executes a shell command with stdout and stderr merged, bounded by a timeout \
     (default 120s) and safe output capping. Supports optional 'cwd' and 'timeout_s'. \
     Prefer dedicated tools (read_file, edit_file, glob, grep) over shell commands for file work."

  type input = bash_input
  type output = string

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "command", `Assoc [
          "type", `String "string";
          "description", `String "The shell command to execute."
        ];
        "timeout_s", `Assoc [
          "type", `String "integer";
          "description", `String "Timeout in seconds (1-600, default 120)."
        ];
        "cwd", `Assoc [
          "type", `String "string";
          "description", `String "Optional working directory to run the command in."
        ]
      ];
      "required", `List [`String "command"]
    ]

  let has_delimiters s =
    String.contains s ';' || String.contains s '\n'

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let command = json |> member "command" |> to_string in
      let timeout_s =
        json |> member "timeout_s" |> to_int_option
        |> Option.value ~default:default_timeout_s
        |> fun t -> max 1 (min max_timeout_s t)
      in
      let cwd = json |> member "cwd" |> to_string_option in
      if strict_mode () = 1 && has_delimiters command then
        Error
          "Multiple commands detected (';' or newline). \
           Please issue each command as a separate tool call."
      else Ok { command; timeout_s; cwd }
    with Type_error (s, _) -> Error s

  let format_output s = s

  let is_mutating = true

  let describe_action { command; cwd; _ } =
    match cwd with
    | Some d -> Printf.sprintf "Execute command in %s: %s" d command
    | None   -> Printf.sprintf "Execute command: %s" command

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { command; timeout_s; cwd } =
    match cwd with
    | Some dir when not (Sys.file_exists dir && Sys.is_directory dir) ->
      Printf.sprintf "Error: cwd does not exist or is not a directory: %s" dir
    | _ ->
      let shell_cmd = build_shell_command ~cwd command in
      try
        match Caravan.Effects.get_proc_mgr (), Caravan.Effects.get_clock () with
        | proc_mgr, clock -> run_eio ~proc_mgr ~clock ~timeout_s shell_cmd
        | exception Effect.Unhandled _ -> run_unix ~timeout_s shell_cmd
      with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | e -> "Error executing command: " ^ Printexc.to_string e
end

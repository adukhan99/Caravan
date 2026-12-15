(** Lifecycle hooks built natively on {!Plugin.Event}. *)

type verdict =
  | Allow
  | Block of string

type pre_tool_event = {
  tool_name       : string;
  args            : string;
  mutable verdict : verdict;
}

type post_tool_event = {
  tool_name  : string;
  args       : string;
  output     : string;
  duration_s : float;
}

let pre_tool  : pre_tool_event  Plugin.Event.t = Plugin.Event.create "hooks.pre_tool"
let post_tool : post_tool_event Plugin.Event.t = Plugin.Event.create "hooks.post_tool"

let tool_matches ~pattern tool_name =
  let pat = String.trim pattern in
  if pat = "" || pat = "*" then true
  else Path_filter.matches_glob ~pattern:pat tool_name

let run_pre_tool ctx ~tool_name ~args =
  let ev = { tool_name; args; verdict = Allow } in
  (try Plugin.emit ctx pre_tool ev
   with exn ->
     Trace.log "warn" "hooks: pre_tool listener raised: %s" (Printexc.to_string exn));
  ev.verdict

let run_post_tool ctx ~tool_name ~args ~output ~duration_s =
  let ev = { tool_name; args; output; duration_s } in
  try Plugin.emit ctx post_tool ev
  with exn ->
    Trace.log "warn" "hooks: post_tool listener raised: %s" (Printexc.to_string exn)

let on_pre_tool ~name ?(tool_pattern = "*") f =
  Plugin.component ~name (fun ctx ->
    ignore
      (Plugin.on ~label:("pre_tool:" ^ name) ctx pre_tool (fun ev ->
         if ev.verdict = Allow && tool_matches ~pattern:tool_pattern ev.tool_name then
           match f ~tool_name:ev.tool_name ~args:ev.args with
           | Allow -> ()
           | Block reason -> ev.verdict <- Block reason)))

let on_post_tool ~name ?(tool_pattern = "*") f =
  Plugin.component ~name (fun ctx ->
    ignore
      (Plugin.on ~label:("post_tool:" ^ name) ctx post_tool (fun ev ->
         if tool_matches ~pattern:tool_pattern ev.tool_name then f ev)))

(* Run a shell hook with environment variables, capturing merged stdout+stderr
   and returning (exit_code, trimmed_output). *)
let run_shell_command ~env_vars command =
  let base_env = Unix.environment () |> Array.to_list in
  let merged_env =
    let override_keys = List.map fst env_vars in
    let filtered =
      List.filter
        (fun entry ->
           match String.index_opt entry '=' with
           | Some i -> not (List.mem (String.sub entry 0 i) override_keys)
           | None -> true)
        base_env
    in
    Array.of_list (filtered @ List.map (fun (k, v) -> k ^ "=" ^ v) env_vars)
  in
  let (r_fd, w_fd) = Unix.pipe ~cloexec:true () in
  let devnull = Unix.openfile "/dev/null" [Unix.O_RDONLY] 0 in
  let pid =
    Fun.protect
      ~finally:(fun () ->
        List.iter (fun fd -> try Unix.close fd with _ -> ()) [w_fd; devnull])
      (fun () ->
        Unix.create_process_env "/bin/sh" [| "/bin/sh"; "-c"; command |]
          merged_env devnull w_fd w_fd)
  in
  let buf = Buffer.create 256 in
  let chunk = Bytes.create 1024 in
  Fun.protect
    ~finally:(fun () -> try Unix.close r_fd with _ -> ())
    (fun () ->
       let rec drain () =
         match Unix.read r_fd chunk 0 (Bytes.length chunk) with
         | 0 -> ()
         | n ->
           if Buffer.length buf < 8192 then
             Buffer.add_subbytes buf chunk 0 (min n (8192 - Buffer.length buf));
           drain ()
         | exception Unix.Unix_error (Unix.EINTR, _, _) -> drain ()
       in
       drain ());
  let (_, status) = Unix.waitpid [] pid in
  let code =
    match status with
    | Unix.WEXITED c   -> c
    | Unix.WSIGNALED s -> 128 + s
    | Unix.WSTOPPED s  -> 128 + s
  in
  (code, String.trim (Buffer.contents buf))

let json_string json field =
  match Yojson.Safe.Util.member field json with
  | `String s -> Some s
  | _ -> None

let shell_hook_builder config =
  let event = Option.value ~default:"pre_tool" (json_string config "event") in
  let tool_pattern = Option.value ~default:"*" (json_string config "match") in
  let command =
    match json_string config "command" with
    | Some c when String.trim c <> "" -> c
    | _ -> failwith "hooks.shell: missing 'command' field"
  in
  let name = Printf.sprintf "hooks.shell:%s:%s" event tool_pattern in
  match String.lowercase_ascii (String.trim event) with
  | "pre_tool" | "pretooluse" ->
    on_pre_tool ~name ~tool_pattern (fun ~tool_name ~args ->
      let env_vars = [
        ("CARAVAN_HOOK_EVENT", "pre_tool");
        ("CARAVAN_TOOL_NAME",  tool_name);
        ("CARAVAN_TOOL_ARGS",  args);
      ] in
      let (code, out) = run_shell_command ~env_vars command in
      if code = 2 then
        let reason =
          if out = "" then Printf.sprintf "Blocked by hook '%s'" name else out
        in
        Block reason
      else begin
        if code <> 0 then
          Trace.log "warn" "hooks: '%s' exited %d: %s" name code out;
        Allow
      end)
  | "post_tool" | "posttooluse" ->
    on_post_tool ~name ~tool_pattern (fun ev ->
      let env_vars = [
        ("CARAVAN_HOOK_EVENT",  "post_tool");
        ("CARAVAN_TOOL_NAME",   ev.tool_name);
        ("CARAVAN_TOOL_ARGS",   ev.args);
        ("CARAVAN_TOOL_OUTPUT", ev.output);
      ] in
      let (code, out) = run_shell_command ~env_vars command in
      if code <> 0 then
        Trace.log "warn" "hooks: '%s' exited %d: %s" name code out)
  | other ->
    failwith (Printf.sprintf "hooks.shell: unknown event '%s' (expected pre_tool or post_tool)" other)

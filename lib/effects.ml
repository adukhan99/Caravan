type _ Effect.t +=
  | Exec_tool : { tool_name : string; args : string } -> string Effect.t
  | Ask_permission : { tool_name : string; args : string } -> bool Effect.t
  | Log_event : { level : string; message : string } -> unit Effect.t
  | Spawn_subagent : { role : string; task : string } -> (string, string) result Effect.t
  | Parse_warning : { field : string; message : string } -> unit Effect.t
  | Get_net : Eio_unix.Net.t Effect.t
      (** Request the ambient network capability. Handled by front-ends via
          [with_net] or [with_env]; network tools perform this instead of
          spawning their own event loop. *)
  | Get_clock : float Eio.Time.clock_ty Eio.Resource.t Effect.t
      (** Request the ambient Eio clock for non-blocking timeouts. *)
  | Get_proc_mgr : Eio_unix.Process.mgr_ty Eio.Resource.t Effect.t
      (** Request the ambient Eio process manager for non-blocking,
          cancellable subprocess execution. *)

let get_net () = Effect.perform Get_net
let get_clock () = Effect.perform Get_clock
let get_proc_mgr () = Effect.perform Get_proc_mgr

(** Run [f] with [Get_net] answered by [net]. Front-ends wrap their entire
    session in this so that tools (fetch, search, MCP over HTTP, ...) reuse
    the existing event loop instead of booting one per call. *)
let with_net (net : Eio_unix.Net.t) f =
  Effect.Deep.try_with f () {
    effc = fun (type a) (eff : a Effect.t) ->
      match eff with
      | Get_net ->
        Some (fun (k : (a, _) Effect.Deep.continuation) ->
          Effect.Deep.continue k net)
      | _ -> None
  }

let with_env env f =
  let net = (env#net :> Eio_unix.Net.t) in
  let clock = (env#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let proc_mgr = (env#process_mgr :> Eio_unix.Process.mgr_ty Eio.Resource.t) in
  Effect.Deep.try_with f () {
    effc = fun (type a) (eff : a Effect.t) ->
      match eff with
      | Get_net ->
        Some (fun (k : (a, _) Effect.Deep.continuation) ->
          Effect.Deep.continue k net)
      | Get_clock ->
        Some (fun (k : (a, _) Effect.Deep.continuation) ->
          Effect.Deep.continue k clock)
      | Get_proc_mgr ->
        Some (fun (k : (a, _) Effect.Deep.continuation) ->
          Effect.Deep.continue k proc_mgr)
      | _ -> None
  }

let exec_tool tool_name args =
  Effect.perform (Exec_tool { tool_name; args })

let ask_permission tool_name args =
  Effect.perform (Ask_permission { tool_name; args })

let log_event level message =
  Effect.perform (Log_event { level; message })

let spawn_subagent role task =
  Effect.perform (Spawn_subagent { role; task })

let parse_warning field message =
  Effect.perform (Parse_warning { field; message })

(** Handle the effects for which a handler was actually supplied; the rest
    are forwarded (and, if nothing outer handles them, the perform site's
    own [Effect.Unhandled] fallback applies). In particular, wrapping a
    session in [run_with_effects ~permission_policy] must NOT swallow
    [Exec_tool] — tools execute directly when no [on_exec] is given. *)
let run_with_effects
    ?(permission_policy = fun _ _ -> true)
    ?(on_log = fun _ _ -> ())
    ?(on_exec : (string -> string -> string) option)
    ?(on_spawn : (string -> string -> (string, string) result) option)
    ?(on_parse_warning = fun _ _ -> ())
    f =
  Effect.Deep.try_with f () {
    effc = fun (type a) (eff : a Effect.t) ->
      match eff with
      | Ask_permission { tool_name; args } ->
        Some (fun (k : (a, _) Effect.Deep.continuation) ->
          let granted = permission_policy tool_name args in
          Effect.Deep.continue k granted)
      | Log_event { level; message } ->
        Some (fun k ->
          on_log level message;
          Effect.Deep.continue k ())
      | Exec_tool { tool_name; args } ->
        (match on_exec with
         | None -> None
         | Some handler ->
           Some (fun k ->
             let res = handler tool_name args in
             Effect.Deep.continue k res))
      | Spawn_subagent { role; task } ->
        (match on_spawn with
         | None -> None
         | Some handler ->
           Some (fun k ->
             let res = handler role task in
             Effect.Deep.continue k res))
      | Parse_warning { field; message } ->
        Some (fun k ->
          on_parse_warning field message;
          Effect.Deep.continue k ())
      | _ -> None
  }

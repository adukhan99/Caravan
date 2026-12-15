(** Lifecycle hooks built natively on {!Plugin.Event}.

    Hooks are first-class {!Plugin.component} values whose listeners are
    tracked effects — enabling, disabling, or reloading a hook plugin
    automatically unsubscribes its listeners in LIFO order. *)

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

(** Typed plugin events fired before and after tool execution. *)
val pre_tool  : pre_tool_event Plugin.Event.t
val post_tool : post_tool_event Plugin.Event.t

(** Fire {!pre_tool} listeners on [ctx] and return the aggregated verdict.
    The first [Block reason] short-circuits further blocking overrides. *)
val run_pre_tool :
  Plugin.context ->
  tool_name:string ->
  args:string ->
  verdict

(** Fire {!post_tool} listeners on [ctx]. *)
val run_post_tool :
  Plugin.context ->
  tool_name:string ->
  args:string ->
  output:string ->
  duration_s:float ->
  unit

(** Build a pure-OCaml [pre_tool] hook component matching [tool_pattern]
    (glob over tool names, default ["*"]). *)
val on_pre_tool :
  name:string ->
  ?tool_pattern:string ->
  (tool_name:string -> args:string -> verdict) ->
  Plugin.component

(** Build a pure-OCaml [post_tool] hook component matching [tool_pattern]
    (glob over tool names, default ["*"]). *)
val on_post_tool :
  name:string ->
  ?tool_pattern:string ->
  (post_tool_event -> unit) ->
  Plugin.component

(** Declarative shell hook plugin builder for [config.toml]
    ([plugin = "hooks.shell"]).
    Config fields:
    - [event]: ["pre_tool"] or ["post_tool"]
    - [match]: optional glob pattern for tool names (default ["*"])
    - [command]: shell command executed with [CARAVAN_HOOK_EVENT],
      [CARAVAN_TOOL_NAME], [CARAVAN_TOOL_ARGS], and (for post_tool)
      [CARAVAN_TOOL_OUTPUT] in the environment.
    For [pre_tool], exit code [2] blocks the tool call using command output
    as the reason; exit code [0] allows it. *)
val shell_hook_builder : Yojson.Safe.t -> Plugin.component

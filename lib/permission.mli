(** Typed, rule-based tool permission engine and execution modes.

    Supports five modes ([auto], [accept-edits], [ask], [plan], [readonly])
    layered with explicit [allow] / [ask] / [deny] pattern rules.
    [Deny] rules always take precedence over [Allow] rules and [Auto] mode. *)

(** Legacy coarse permission mode (kept for backwards compatibility). *)
type permission_mode =
  | Always_allow
  | Ask_user
  | Deny_all
  | Custom of (string -> string -> bool)

(** Modern execution modes. *)
type mode =
  | Auto          (** Allow all tools unless matched by a [Deny]/[Ask] rule. *)
  | Accept_edits  (** Auto-allow file reads & edits; prompt on shell/delegate/MCP. *)
  | Ask           (** Auto-allow read-only tools; prompt on all mutating tools. *)
  | Plan          (** Read-only exploration & planning; mutating tools denied. *)
  | Readonly      (** Strictly read-only; all mutating tools denied. *)

val mode_of_string : string -> mode option
val mode_to_string : mode -> string
val all_modes : mode list

(** Typed classification of a tool invocation. *)
type action =
  | Read_file  of string
  | Write_file of string
  | Shell      of string
  | Network    of string
  | Mcp_tool   of { server : string; tool : string }
  | Delegate   of string
  | Other      of { tool : string; is_mutating : bool }

type rule_effect = Allow | Ask | Deny

type rule = {
  effect_ : rule_effect;
  pattern : string;
  note    : string option;
}

type decision =
  | Allowed
  | Needs_approval of { action : action; suggested_pattern : string }
  | Denied         of string

type prompt_choice =
  | Allow_once
  | Allow_session_pattern of string
  | Allow_all_session
  | Deny_action

(** Classify a tool invocation from its name, raw JSON args, and mutating flag. *)
val classify_action :
  is_mutating:bool ->
  tool_name:string ->
  args_json:string ->
  action

(** Whether an [action] can modify state or run arbitrary code. *)
val is_mutating_action : action -> bool

(** Derive a concise session-approval pattern for [action]
    (e.g. ["bash:dune *"], ["write:lib/foo.ml"]). *)
val suggested_pattern_of_action : action -> string

(** Pure rule matcher. Pattern syntax:
    - ["*"] matches every action;
    - ["bash:<glob>"] matches [Shell] commands;
    - ["write:<glob>"] matches [Write_file] paths;
    - ["read:<glob>"] matches [Read_file] paths;
    - ["net:<glob>"] matches [Network] URLs/queries;
    - ["delegate:<glob>"] matches [Delegate] targets;
    - ["mcp:<glob>"] matches [Mcp_tool];
    - ["<tool>:<glob>"] or ["<tool>"] matches by tool name. *)
val rule_matches : rule -> action -> bool

(** Pure policy evaluation. [Deny] rules unconditionally override [Allow]
    and [Auto]; [Plan]/[Readonly] deny all mutating actions. *)
val evaluate : rules:rule list -> mode:mode -> action -> decision

(** Build an [Effects.run_with_effects ~permission_policy] callback backed
    by {!evaluate}, session-scoped dynamic rules, and a custom prompt hook
    (e.g. an interactive TUI [Picker]). *)
val policy_of_engine :
  ?rules:rule list ->
  ?session_rules:rule list ref ->
  ?on_prompt:(desc:string -> suggested_pattern:string -> prompt_choice) ->
  ?on_deny:(string -> unit) ->
  ?is_mutating:(string -> bool) ->
  ?describe_action:(string -> string -> string) ->
  mode ->
  (string -> string -> bool)

(* ── Legacy helpers (preserved for existing callers & tests) ──────────── *)

val check : permission_mode -> is_mutating:bool -> desc:string -> bool
val ask_user_approval : string -> bool
val default_policy : unit -> permission_mode
val reset_session_override : unit -> unit

(** Map a config mode string ("auto" | "accept-edits" | "ask" | "plan" | "readonly")
    to a permission policy for [Effects.run_with_effects]. *)
val policy_of_mode :
  ?is_mutating:(string -> bool) ->
  ?describe_action:(string -> string -> string) ->
  string -> (string -> string -> bool)

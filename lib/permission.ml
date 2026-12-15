(** Typed, rule-based tool permission engine and execution modes. *)

type permission_mode =
  | Always_allow
  | Ask_user
  | Deny_all
  | Custom of (string -> string -> bool)

type mode =
  | Auto
  | Accept_edits
  | Ask
  | Plan
  | Readonly

let mode_of_string s =
  match String.lowercase_ascii (String.trim s) with
  | "auto"                                -> Some Auto
  | "accept-edits" | "accept_edits"       -> Some Accept_edits
  | "ask"                                 -> Some Ask
  | "plan"                                -> Some Plan
  | "readonly" | "read-only" | "ro"       -> Some Readonly
  | _                                     -> None

let mode_to_string = function
  | Auto         -> "auto"
  | Accept_edits -> "accept-edits"
  | Ask          -> "ask"
  | Plan         -> "plan"
  | Readonly     -> "readonly"

let all_modes = [Auto; Accept_edits; Ask; Plan; Readonly]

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

(* ── Wildcard matching for non-path strings (shell cmds, URLs, etc.) ─── *)

let compile_wildcard pat =
  let len = String.length pat in
  let rec go i acc =
    if i >= len then List.rev acc
    else
      match pat.[i] with
      | '*' -> go (i + 1) (Re.rep Re.any :: acc)
      | '?' -> go (i + 1) (Re.any :: acc)
      | c   -> go (i + 1) (Re.char c :: acc)
  in
  Re.compile (Re.whole_string (Re.seq (go 0 [])))

let wildcard_match ~pattern s =
  Re.execp (compile_wildcard pattern) s

(* ── Action classification ────────────────────────────────────────────── *)

let json_string_field json key =
  try
    match Yojson.Safe.Util.member key json with
    | `String s -> Some s
    | _ -> None
  with _ -> None

let parse_args_opt args_json =
  try Some (Yojson.Safe.from_string args_json)
  with _ -> None

let classify_action ~is_mutating ~tool_name ~args_json =
  let json = Option.value ~default:`Null (parse_args_opt args_json) in
  let field k default = Option.value ~default (json_string_field json k) in
  match tool_name with
  | "read_file" | "ls" | "glob" | "grep" ->
    Read_file (field "path" ".")
  | "edit_file" | "write_file" | "sed" | "touch" | "mkdir" ->
    Write_file (field "path" "")
  | "bash" | "sh" | "shell" | "run_command" ->
    Shell (String.trim (field "command" ""))
  | "web_fetch" ->
    Network (field "url" "")
  | "web_search" ->
    Network (field "query" "")
  | "delegate" ->
    Delegate (field "subagent" "batch")
  | other ->
    Other { tool = other; is_mutating }

let is_mutating_action = function
  | Read_file _ | Network _        -> false
  | Write_file _ | Shell _ | Delegate _ | Mcp_tool _ -> true
  | Other { is_mutating; _ }       -> is_mutating

let first_command_token cmd =
  let s = String.trim cmd in
  let len = String.length s in
  let rec stop i =
    if i >= len then len
    else match s.[i] with
      | ' ' | '\t' | '\n' | ';' | '|' | '&' -> i
      | _ -> stop (i + 1)
  in
  String.sub s 0 (stop 0)

let suggested_pattern_of_action = function
  | Shell cmd ->
    let bin = first_command_token cmd in
    if bin = "" then "bash:*" else Printf.sprintf "bash:%s *" bin
  | Write_file path ->
    if path = "" then "write:*" else Printf.sprintf "write:%s" path
  | Read_file path ->
    if path = "" then "read:*" else Printf.sprintf "read:%s" path
  | Network target ->
    if target = "" then "net:*" else Printf.sprintf "net:%s*" target
  | Mcp_tool { server; tool } ->
    Printf.sprintf "mcp:%s_%s" server tool
  | Delegate name ->
    Printf.sprintf "delegate:%s" name
  | Other { tool; _ } ->
    Printf.sprintf "%s:*" tool

(* ── Rule matching & evaluation ───────────────────────────────────────── *)

let split_rule_pattern pat =
  match String.index_opt pat ':' with
  | None -> (String.trim pat, None)
  | Some i ->
    let kind = String.lowercase_ascii (String.trim (String.sub pat 0 i)) in
    let rest = String.trim (String.sub pat (i + 1) (String.length pat - i - 1)) in
    (kind, Some rest)

let action_tool_label = function
  | Read_file _  -> "read"
  | Write_file _ -> "write"
  | Shell _      -> "bash"
  | Network _    -> "net"
  | Mcp_tool { server; tool } -> server ^ "_" ^ tool
  | Delegate _   -> "delegate"
  | Other { tool; _ } -> tool

let rule_matches (r : rule) (act : action) =
  let pat = String.trim r.pattern in
  if pat = "*" then true
  else
    match split_rule_pattern pat with
    | (kind, Some sub) ->
      (match kind, act with
       | ("bash" | "shell" | "sh"), Shell cmd ->
         (* Match "dune *" against both "dune build" and bare "dune". *)
         wildcard_match ~pattern:sub cmd
         || (String.ends_with ~suffix:" *" sub
             && cmd = String.sub sub 0 (String.length sub - 2))
       | ("write" | "edit"), Write_file p ->
         Path_filter.matches_glob ~pattern:sub p || wildcard_match ~pattern:sub p
       | "read", Read_file p ->
         Path_filter.matches_glob ~pattern:sub p || wildcard_match ~pattern:sub p
       | "net", Network u ->
         wildcard_match ~pattern:sub u
       | "delegate", Delegate d ->
         wildcard_match ~pattern:sub d
       | "mcp", Mcp_tool { server; tool } ->
         wildcard_match ~pattern:sub (server ^ ":" ^ tool)
         || wildcard_match ~pattern:sub (server ^ "_" ^ tool)
       | k, Other { tool; _ } ->
         String.lowercase_ascii tool = k && wildcard_match ~pattern:sub tool
       | _ -> false)
    | (exact, None) ->
      let e = String.lowercase_ascii exact in
      e = action_tool_label act
      || (match act with Other { tool; _ } -> String.lowercase_ascii tool = e | _ -> false)

let evaluate ~rules ~mode act =
  (* 1. Deny rules take unconditional precedence. *)
  match List.find_opt (fun r -> r.effect_ = Deny && rule_matches r act) rules with
  | Some r ->
    let reason =
      match r.note with
      | Some n -> Printf.sprintf "Blocked by permission rule '%s': %s" r.pattern n
      | None   -> Printf.sprintf "Blocked by permission deny rule '%s'." r.pattern
    in
    Denied reason
  | None ->
    (* 2. Plan & Readonly modes block all mutating actions. *)
    if (mode = Plan || mode = Readonly) && is_mutating_action act then
      let msg =
        if mode = Plan then
          "Plan mode is active (read-only). Explore the codebase and present your plan \
           to the user before making edits or running commands."
        else
          "Read-only mode is active; mutating tools are disabled."
      in
      Denied msg
    else
      (* 3. Explicit Ask rules override Allow / Auto. *)
      match List.find_opt (fun r -> r.effect_ = Ask && rule_matches r act) rules with
      | Some _ ->
        Needs_approval { action = act; suggested_pattern = suggested_pattern_of_action act }
      | None ->
        (* 4. Explicit Allow rules override mode defaults. *)
        if List.exists (fun r -> r.effect_ = Allow && rule_matches r act) rules then
          Allowed
        else
          (* 5. Mode defaults. *)
          match mode with
          | Auto -> Allowed
          | Accept_edits ->
            (match act with
             | Read_file _ | Write_file _ | Network _ -> Allowed
             | Other { is_mutating = false; _ } -> Allowed
             | _ -> Needs_approval { action = act; suggested_pattern = suggested_pattern_of_action act })
          | Ask ->
            if is_mutating_action act then
              Needs_approval { action = act; suggested_pattern = suggested_pattern_of_action act }
            else Allowed
          | Plan | Readonly -> Allowed

(* ── Legacy interactive state & helpers ──────────────────────────────── *)

let session_override = ref None

let reset_session_override () = session_override := None

let ask_user_approval desc =
  Printf.printf "\n[Permission Request] %s\nApprove? [y]es / [n]o / [a]lways: %!" desc;
  match read_line () with
  | input ->
    let input' = String.lowercase_ascii (String.trim input) in
    if input' = "a" || input' = "always" then begin
      session_override := Some Always_allow;
      true
    end else
      input' = "y" || input' = "yes"
  | exception _ -> false

let default_prompt ~desc ~suggested_pattern =
  Printf.printf "\n[Permission Request] %s\nApprove? [y]es / [s]ession (%s) / [a]ll / [n]o: %!"
    desc suggested_pattern;
  match read_line () with
  | input ->
    (match String.lowercase_ascii (String.trim input) with
     | "y" | "yes"     -> Allow_once
     | "s" | "session" -> Allow_session_pattern suggested_pattern
     | "a" | "always" | "all" -> Allow_all_session
     | _ -> Deny_action)
  | exception _ -> Deny_action

let policy_of_engine
    ?(rules = [])
    ?(session_rules = ref [])
    ?(on_prompt = default_prompt)
    ?(on_deny = fun _ -> ())
    ?(is_mutating = fun _ -> true)
    ?(describe_action = fun name _ -> Printf.sprintf "Use tool '%s'" name)
    mode : string -> string -> bool =
  fun tool_name args_json ->
    let effective_mode =
      match !session_override with
      | Some Always_allow -> Auto
      | _ -> mode
    in
    let is_mut = is_mutating tool_name in
    let act = classify_action ~is_mutating:is_mut ~tool_name ~args_json in
    let all_rules = rules @ !session_rules in
    match evaluate ~rules:all_rules ~mode:effective_mode act with
    | Allowed -> true
    | Denied reason ->
      on_deny reason;
      false
    | Needs_approval { suggested_pattern; _ } ->
      let desc = describe_action tool_name args_json in
      match on_prompt ~desc ~suggested_pattern with
      | Allow_once -> true
      | Allow_session_pattern pat ->
        session_rules := { effect_ = Allow; pattern = pat; note = Some "session approval" } :: !session_rules;
        true
      | Allow_all_session ->
        session_override := Some Always_allow;
        true
      | Deny_action -> false

let check mode ~is_mutating ~desc =
  let effective_mode = match !session_override with Some m -> m | None -> mode in
  match effective_mode with
  | Always_allow -> true
  | Ask_user ->
    if not is_mutating then true
    else ask_user_approval desc
  | Deny_all -> not is_mutating
  | Custom policy -> policy desc ""

let default_policy () = Always_allow

let policy_of_mode
    ?(is_mutating = fun _ -> true)
    ?(describe_action = fun name _ -> Printf.sprintf "Use tool '%s'" name)
    mode_str : string -> string -> bool =
  let mode = Option.value ~default:Auto (mode_of_string mode_str) in
  policy_of_engine ~is_mutating ~describe_action mode

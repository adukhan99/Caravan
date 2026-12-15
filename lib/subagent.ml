(** Subagent delegation — cold-start, provider-isolated workers. *)

(** System prompt suffix injected into every subagent to enforce compact,
    summary-first replies.  This keeps orchestrator context tight and
    prevents language-style bleed between different model families. *)
let compaction_suffix =
  "\n\n---\nOUTPUT RULES (mandatory):\n\
   1. Return ONLY your final result — no preamble, no meta-commentary.\n\
   2. If you performed multiple steps, summarise the outcome in ≤ 3 sentences\n\
      before any detailed content, then provide that content.\n\
   3. Do NOT reproduce the task description or these instructions in your output."

type subagent_spec = {
  name          : string;
  role          : string;
  system_prompt : string;
  tools         : Tool.packed_tool list;
  provider      : Provider.packed_provider option;
  model         : string option;
}

let resolve_tools registered names =
  let resolved = List.map (fun name -> (name, Tool.find_tool registered name)) names in
  let missing = List.filter_map (function (name, None) -> Some name | _ -> None) resolved in
  if missing <> [] then
    let known = List.map Tool.name_of_packed registered |> String.concat ", " in
    Error (Printf.sprintf "Tool(s) not found in registered tools: %s. Known tools: %s"
             (String.concat ", " missing) known)
  else
    Ok (List.filter_map (function (_, Some t) -> Some t | _ -> None) resolved)

let pick_available registered names =
  List.filter_map (fun n -> Tool.find_tool registered n) names

let builtin_presets ~provider ~model ~registered_tools =
  let explore_tools =
    pick_available registered_tools
      ["read_file"; "glob"; "grep"; "ls"; "session_search"; "skill_load"; "finish"]
  in
  let worker_tools =
    pick_available registered_tools
      ["read_file"; "edit_file"; "write_file"; "glob"; "grep"; "ls"; "bash"; "finish"]
  in
  [
    {
      name = "explore";
      role = "parallel";
      system_prompt =
        "You are a fast, read-only codebase explorer. Search files with glob/grep, \
         read relevant slices with read_file, and report concrete file paths, line \
         numbers, and verified findings. Never guess about code you did not read.";
      tools = explore_tools;
      provider = Some provider;
      model = Some model;
    };
    {
      name = "worker";
      role = "atomic";
      system_prompt =
        "You are a focused implementation worker. Execute the assigned change cleanly \
         using read_file, edit_file, write_file, and bash verification, then call \
         finish with a concise summary of files changed and test results.";
      tools = worker_tools;
      provider = Some provider;
      model = Some model;
    };
  ]

(** Build a fresh, isolated child session.
    - Always starts COLD: no parent conversation history is propagated.
    - Injects [compaction_suffix] into the system prompt.
    - Uses [spec.provider] if set, otherwise inherits from [parent_sess]. *)
let make_child_session parent_sess spec =
  let provider = match spec.provider with
    | Some p -> p
    | None   -> Session.provider parent_sess
  in
  let model = match spec.model with
    | Some m -> m
    | None   -> (Session.config parent_sess).model
  in
  let full_system = spec.system_prompt ^ compaction_suffix in
  let sess = Session.create ~tools:spec.tools model provider in
  let sess = Session.with_spinner_config { enabled = false; get_verb = (fun _ -> "") } sess in
  Session.set_system sess full_system

let delegate net clock parent_sess spec task =
  Trace.emit (Trace.Subagent_start { name = spec.name; task });
  let child_sess = make_child_session parent_sess spec in
  let res = Agent.run net clock child_sess task in
  (match res with
   | Ok (_, result) -> Trace.emit (Trace.Subagent_end { name = spec.name; summary = result.value.content })
   | Error err      -> Trace.emit (Trace.Subagent_end { name = spec.name; summary = "Error: " ^ err }));
  res

let delegate_parallel net clock parent_sess tasks =
  Eio.Fiber.List.map (fun (spec, task) ->
    delegate net clock parent_sess spec task
  ) tasks

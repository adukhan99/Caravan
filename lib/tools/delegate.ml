(** Delegate tool — lets the orchestrator spawn local subagent workers,
    honoring [Effects.Spawn_subagent], scoped spec tables, optional
    ephemeral git worktree isolation, and child token-usage rollups. *)

open Caravan.Tool
open Caravan.Types
open Yojson.Safe.Util

let validate_tool_names subagent_name (spec : Caravan.Subagent.subagent_spec) registered_tools =
  let names = List.map Caravan.Tool.name_of_packed spec.tools in
  match Caravan.Subagent.resolve_tools registered_tools names with
  | Ok _ -> ()
  | Error msg ->
    invalid_arg (Printf.sprintf "[Caravan] Subagent '%s': %s" subagent_name msg)

(** Legacy module-level registry (kept for backwards compatibility with any
    caller reading [Delegate.registry]; each [make] instance uses its own
    closure-scoped table so concurrent sessions never clobber each other). *)
let registry : (string, Caravan.Subagent.subagent_spec) Hashtbl.t = Hashtbl.create 8

module Delegate = struct
  let name    = "delegate"
  let aliases = ["subagent"; "spawn_worker"; "offload"; "delegate_batch"]

  let description_for tbl =
    let base =
      "Delegate one or more atomic, well-specified tasks to specialised local subagents in parallel. \
       Subagents start cold (no conversation history) and return concise final results, saving orchestrator tokens. \
       Pass a 'tasks' array of subagent/task pairs for parallel execution, or single 'subagent' and 'task'. \
       Optional 'worktree': true isolates a write worker in an ephemeral git worktree. "
    in
    if Hashtbl.length tbl = 0 then base ^ "(no subagents configured)"
    else
      let names =
        Hashtbl.fold (fun k _ acc -> k :: acc) tbl []
        |> List.sort String.compare
        |> String.concat ", "
      in
      base ^ "Available subagents: " ^ names ^ "."

  let description_now () = description_for registry
  let description = description_now ()

  type task_item = {
    subagent : string;
    task     : string;
    worktree : bool;
  }

  type input  =
    | Single of task_item
    | Batch of task_item list

  type output = string

  let json_schema_for tbl () =
    let enum_names =
      Hashtbl.fold (fun k _ acc -> k :: acc) tbl []
      |> List.sort String.compare
      |> List.map (fun k -> `String k)
    in
    let subagent_prop =
      [ ("type",        `String "string");
        ("description", `String "Name of the subagent to use.") ]
      @ if enum_names <> [] then [("enum", `List enum_names)] else []
    in
    let task_prop =
      [ ("type",        `String "string");
        ("description", `String
          "Complete, self-contained task description. Include ALL context \
           needed — the subagent has no memory of prior turns."); ]
    in
    let worktree_prop =
      [ ("type",        `String "boolean");
        ("description", `String
          "Optional: run the worker inside an isolated ephemeral git worktree (default false)."); ]
    in
    `Assoc [
      ("type", `String "object");
      ("properties", `Assoc [
        ("subagent", `Assoc subagent_prop);
        ("task",     `Assoc task_prop);
        ("worktree", `Assoc worktree_prop);
        ("tasks", `Assoc [
          ("type",        `String "array");
          ("description", `String "List of subagent tasks to run concurrently in parallel.");
          ("items", `Assoc [
            ("type",     `String "object");
            ("required", `List [`String "subagent"; `String "task"]);
            ("properties", `Assoc [
              ("subagent", `Assoc subagent_prop);
              ("task",     `Assoc task_prop);
              ("worktree", `Assoc worktree_prop);
            ]);
          ]);
        ]);
      ]);
    ]

  let json_schema () = json_schema_for registry ()

  let parse_item json =
    let subagent = json |> member "subagent" |> to_string in
    let task     = json |> member "task"     |> to_string in
    let worktree = json |> member "worktree" |> to_bool_option |> Option.value ~default:false in
    { subagent; task; worktree }

  let parse_args json =
    try
      let tasks_json = json |> member "tasks" in
      let tasks_resolved =
        match tasks_json with
        | `String s ->
          (try Yojson.Safe.from_string s with Yojson.Json_error _ -> tasks_json)
        | other -> other
      in
      if tasks_resolved <> `Null then
        match tasks_resolved with
        | `List l ->
          let items = l |> List.map parse_item in
          if items = [] then Error "delegate parse: 'tasks' array cannot be empty"
          else Ok (Batch items)
        | _ ->
          Error (Printf.sprintf
            "delegate parse: Expected array, got %s"
            (Yojson.Safe.to_string tasks_resolved))
      else
        Ok (Single (parse_item json))
    with Type_error (msg, _) -> Error ("delegate parse: " ^ msg)

  let format_output s = s

  type _ Effect.t += Exec : input -> output Effect.t

  let execute _input =
    "Error: delegate tool not initialised — call Delegate.make inside Eio_main.run."
end

let effective_spec ~live_tools (spec : Caravan.Subagent.subagent_spec) =
  match (live_tools spec.name : Caravan.Tool.packed_tool list) with
  | [] -> spec
  | extra ->
    let base_names = List.map Caravan.Tool.name_of_packed spec.tools in
    let extra =
      List.filter
        (fun t -> not (List.mem (Caravan.Tool.name_of_packed t) base_names))
        extra
    in
    { spec with tools = spec.tools @ extra }

let format_usage_suffix (result : chat_message result_with_meta) =
  match result.usage with
  | None -> ""
  | Some u ->
    Printf.sprintf "\n[subagent usage: %d in, %d out]" u.prompt_tokens u.completion_tokens

let make
    ~(net              : _ Eio.Net.t)
    ~(clock            : _ Eio.Time.clock)
    ~(registered_tools : Caravan.Tool.packed_tool list)
    ?(live_tools : string -> Caravan.Tool.packed_tool list = fun _ -> [])
    ~(subagent_specs   : Caravan.Subagent.subagent_spec list)
    ()
  : Caravan.Tool.packed_tool =
  List.iter (fun (spec : Caravan.Subagent.subagent_spec) ->
    validate_tool_names spec.name spec registered_tools
  ) subagent_specs;
  (* Instance-scoped table (prevents cross-session mutation interference). *)
  let local_tbl : (string, Caravan.Subagent.subagent_spec) Hashtbl.t =
    Hashtbl.create (max 4 (List.length subagent_specs))
  in
  Hashtbl.clear registry;
  List.iter (fun (spec : Caravan.Subagent.subagent_spec) ->
    Hashtbl.replace local_tbl spec.name spec;
    Hashtbl.replace registry spec.name spec
  ) subagent_specs;
  let available_subagents () =
    Hashtbl.fold (fun k _ a -> k :: a) local_tbl []
    |> List.sort String.compare
    |> String.concat ", "
  in
  let session_for (spec : Caravan.Subagent.subagent_spec) =
    let spec = effective_spec ~live_tools spec in
    let parent_provider =
      match spec.provider with
      | Some p -> p
      | None   -> failwith "delegate: subagent spec has no provider set"
    in
    let model =
      match spec.model with
      | Some m -> m
      | None   -> spec.name
    in
    (spec, Caravan.Session.create model parent_provider)
  in
  let run_spec ~worktree (spec : Caravan.Subagent.subagent_spec) task =
    (* First allow an enclosing OCaml 5 Spawn_subagent effect handler to
       intercept delegation; fall back cleanly to direct execution. *)
    try Caravan.Effects.spawn_subagent spec.name task
    with Effect.Unhandled _ ->
      let run_in_dir effective_task =
        let (spec, parent_sess) = session_for spec in
        match Caravan.Subagent.delegate net clock parent_sess spec effective_task with
        | Ok (_sess, result) -> Ok (result.value.content ^ format_usage_suffix result)
        | Error msg          -> Error (Printf.sprintf "Subagent '%s' error: %s" spec.name msg)
      in
      if not worktree then run_in_dir task
      else
        let cwd = try Sys.getcwd () with _ -> "." in
        match Caravan.Project_context.find_git_root cwd with
        | None ->
          Error "worktree=true requested, but current directory is not inside a git repository."
        | Some repo_root ->
          (match Caravan.Worktree.with_worktree ~repo_root ~label:spec.name (fun wt ->
             let wt_task =
               Printf.sprintf
                 "You are running inside an isolated ephemeral git worktree at: %s\n\
                  Perform all file reads, edits, and bash commands (using cwd=%s) inside that path.\n\n\
                  Task: %s" wt.path wt.path task
             in
             let res = run_in_dir wt_task in
             let diff_note = Caravan.Worktree.summary wt in
             match res with
             | Ok body -> Ok (Printf.sprintf "%s\n\n[worktree summary]:\n%s" body diff_note)
             | Error _ as e -> e) with
           | Ok r -> r
           | Error wt_err -> Error ("Failed to create worktree: " ^ wt_err))
  in
  let dispatch_single ({ subagent; task; worktree } : Delegate.task_item) =
    match Hashtbl.find_opt local_tbl subagent with
    | None ->
      Error (Printf.sprintf "Error: unknown subagent '%s'. Available: %s" subagent (available_subagents ()))
    | Some spec -> run_spec ~worktree spec task
  in
  let dispatch_batch (items : Delegate.task_item list) : string =
    match items with
    | [] -> "Error: empty subagent task list"
    | [single] ->
      (match dispatch_single single with
       | Ok res -> res
       | Error err -> err)
    | items ->
      let resolved =
        List.map (fun (it : Delegate.task_item) ->
          match Hashtbl.find_opt local_tbl it.subagent with
          | Some spec -> Ok (spec, it)
          | None -> Error it.subagent
        ) items
      in
      let unknown = List.filter_map (function Error s -> Some s | Ok _ -> None) resolved in
      if unknown <> [] then
        Printf.sprintf "Error: unknown subagent(s): %s. Available: %s"
          (String.concat ", " unknown) (available_subagents ())
      else
        let valid = List.filter_map (function Ok p -> Some p | Error _ -> None) resolved in
        let results =
          Eio.Fiber.List.map (fun ((spec : Caravan.Subagent.subagent_spec), (it : Delegate.task_item)) ->
            (spec.name, run_spec ~worktree:it.worktree spec it.task)
          ) valid
        in
        List.map (fun (name, res) ->
          match res with
          | Ok body  -> Printf.sprintf "[Subagent '%s']:\n%s" name body
          | Error msg -> Printf.sprintf "[Subagent '%s'] Error: %s" name msg
        ) results
        |> String.concat "\n\n"
  in
  let dispatch (inp : Delegate.input) : string =
    match inp with
    | Single it ->
      (match dispatch_single it with
       | Ok res -> res
       | Error err -> err)
    | Batch items -> dispatch_batch items
  in
  Tool (module struct
    let name          = Delegate.name
    let aliases       = Delegate.aliases
    let description   = Delegate.description_for local_tbl
    type input        = Delegate.input = Single of Delegate.task_item | Batch of Delegate.task_item list
    type output       = string
    type _ Effect.t  += Exec : input -> output Effect.t
    let json_schema   = Delegate.json_schema_for local_tbl
    let parse_args    = Delegate.parse_args
    let format_output = Delegate.format_output
    let is_mutating   = true
    let describe_action inp =
      match inp with
      | Single { subagent; task; worktree } ->
        Printf.sprintf "Delegate to subagent '%s'%s: %s"
          subagent (if worktree then " [worktree]" else "") task
      | Batch items ->
        Printf.sprintf "Delegate batch of %d subagent tasks" (List.length items)
    let execute inp   = dispatch inp
  end)

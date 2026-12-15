(** Curated persistent memory tool ([~/.caravan/MEMORY.md] & [.caravan/MEMORY.md]). *)

open Caravan.Tool

type memory_input = {
  action  : string;
  scope   : Caravan.Persistent_memory.scope;
  content : string option;
  match_  : string option;
}

module Memory_store : TOOL with type input = memory_input and type output = (string, string) result = struct
  let name = "memory"
  let aliases = ["remember"; "persistent_memory"; "save_memory"]
  let description =
    "Read or update curated persistent memory (MEMORY.md) that carries across sessions. \
     Store durable user preferences, architecture decisions, or environment quirks — not \
     ephemeral task logs. Actions: 'read', 'add', 'replace', 'remove'."

  type input = memory_input
  type output = (string, string) result

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "action", `Assoc [
          "type", `String "string";
          "enum", `List [`String "read"; `String "add"; `String "replace"; `String "remove"];
          "description", `String "Operation: 'read', 'add', 'replace', or 'remove'."
        ];
        "scope", `Assoc [
          "type", `String "string";
          "enum", `List [`String "user"; `String "project"];
          "description", `String "Memory scope: 'user' (~/.caravan/MEMORY.md) or 'project' (.caravan/MEMORY.md). Default 'project'."
        ];
        "content", `Assoc [
          "type", `String "string";
          "description", `String "Concise fact/preference to add, or replacement text for 'replace'."
        ];
        "match", `Assoc [
          "type", `String "string";
          "description", `String "Substring uniquely identifying the entry to replace or remove."
        ]
      ];
      "required", `List [`String "action"]
    ]

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let action = json |> member "action" |> to_string |> String.lowercase_ascii in
      let scope =
        match json |> member "scope" |> to_string_option with
        | Some s when String.lowercase_ascii s = "user" -> Caravan.Persistent_memory.User
        | _ -> Caravan.Persistent_memory.Project
      in
      let content = json |> member "content" |> to_string_option in
      let match_ = json |> member "match" |> to_string_option in
      Ok { action; scope; content; match_ }
    with Type_error (s, _) -> Error s

  let format_output = function Ok s -> s | Error e -> "Memory error: " ^ e

  let is_mutating = true

  let describe_action args =
    Printf.sprintf "Memory %s (%s scope)"
      args.action (Caravan.Persistent_memory.scope_to_string args.scope)

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { action; scope; content; match_ } =
    match action with
    | "read" | "list" ->
      let entries = Caravan.Persistent_memory.read_entries scope in
      if entries = [] then
        Ok (Printf.sprintf "No entries in %s memory yet."
              (Caravan.Persistent_memory.scope_to_string scope))
      else
        Ok (List.map (fun e -> "- " ^ e) entries |> String.concat "\n")
    | "add" ->
      let text = Option.value ~default:"" content in
      Caravan.Persistent_memory.add_entry scope text
    | "replace" ->
      let m = Option.value ~default:"" match_ in
      let text = Option.value ~default:"" content in
      Caravan.Persistent_memory.replace_entry scope ~match_substr:m ~replacement:text
    | "remove" | "delete" ->
      let m = Option.value ~default:"" match_ in
      Caravan.Persistent_memory.remove_entry scope ~match_substr:m
    | other ->
      Error (Printf.sprintf "Unknown memory action '%s' (expected read/add/replace/remove)." other)
end

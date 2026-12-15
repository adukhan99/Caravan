(** Hermes-style procedural learning tool: create, update, or delete reusable Skills. *)

open Caravan.Tool

type manage_input = {
  action      : string;
  name        : string;
  scope       : Caravan.Skills.scope;
  description : string option;
  triggers    : string list;
  body        : string option;
}

module Skill_manage : TOOL with type input = manage_input and type output = (string, string) result = struct
  let name = "skill_manage"
  let aliases = ["save_skill"; "create_skill"]
  let description =
    "Create, update, or delete a reusable procedural skill (SKILL.md). \
     When you solve a non-trivial or recurring workflow, codify it as a skill so \
     future sessions can load it on demand."

  type input = manage_input
  type output = (string, string) result

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "action", `Assoc [
          "type", `String "string";
          "enum", `List [`String "save"; `String "delete"];
          "description", `String "Action to perform: 'save' (create or overwrite) or 'delete'."
        ];
        "name", `Assoc [
          "type", `String "string";
          "description", `String "Lowercase skill identifier ([a-z0-9_-], e.g. 'dune-release')."
        ];
        "scope", `Assoc [
          "type", `String "string";
          "enum", `List [`String "user"; `String "project"];
          "description", `String "Where to store the skill: 'user' (~/.caravan/skills) or 'project' (.caravan/skills). Default 'project'."
        ];
        "description", `Assoc [
          "type", `String "string";
          "description", `String "One-line summary shown in the skill index (required for 'save')."
        ];
        "triggers", `Assoc [
          "type", `String "array";
          "items", `Assoc ["type", `String "string"];
          "description", `String "Optional keywords indicating when to load this skill."
        ];
        "body", `Assoc [
          "type", `String "string";
          "description", `String "Markdown instructions for the skill (required for 'save')."
        ]
      ];
      "required", `List [`String "action"; `String "name"]
    ]

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let action = json |> member "action" |> to_string |> String.lowercase_ascii in
      let name = json |> member "name" |> to_string in
      let scope =
        match json |> member "scope" |> to_string_option with
        | Some s when String.lowercase_ascii s = "user" -> Caravan.Skills.User
        | _ -> Caravan.Skills.Project
      in
      let description = json |> member "description" |> to_string_option in
      let triggers =
        match json |> member "triggers" with
        | `List l -> List.filter_map (function `String s -> Some s | _ -> None) l
        | _ -> []
      in
      let body = json |> member "body" |> to_string_option in
      Ok { action; name; scope; description; triggers; body }
    with Type_error (s, _) -> Error s

  let format_output = function Ok s -> s | Error e -> "Skill error: " ^ e

  let is_mutating = true

  let describe_action args =
    Printf.sprintf "Skill %s '%s' (%s scope)"
      args.action args.name (Caravan.Skills.scope_to_string args.scope)

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { action; name; scope; description; triggers; body } =
    match action with
    | "save" | "create" | "update" ->
      let desc = Option.value ~default:"" description |> String.trim in
      let body = Option.value ~default:"" body |> String.trim in
      if desc = "" then Error "'description' is required when saving a skill."
      else if body = "" then Error "'body' is required when saving a skill."
      else
        (match Caravan.Skills.save ~scope ~name ~description:desc ~triggers ~body () with
         | Ok s -> Ok (Printf.sprintf "Saved skill '%s' to %s" s.name s.path)
         | Error _ as e -> e)
    | "delete" | "remove" ->
      (match Caravan.Skills.delete ~scope name with
       | Ok () -> Ok (Printf.sprintf "Deleted skill '%s'." name)
       | Error _ as e -> e)
    | other ->
      Error (Printf.sprintf "Unknown action '%s' (expected 'save' or 'delete')." other)
end

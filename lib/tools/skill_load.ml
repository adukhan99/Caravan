(** Read-only tool for progressive disclosure of installed Skills ([SKILL.md]). *)

open Caravan.Tool

type load_input = {
  name : string option;
}

module Skill_load : TOOL with type input = load_input and type output = string = struct
  let name = "skill_load"
  let aliases = ["load_skill"; "use_skill"; "skills"]
  let description =
    "Load the full instructions of an installed skill by name (progressive disclosure), \
     or omit 'name' to list all available skills."

  type input = load_input
  type output = string

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "name", `Assoc [
          "type", `String "string";
          "description", `String "Skill name to load. Omit to list all available skills."
        ]
      ];
      "required", `List []
    ]

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let name =
        match json |> member "name" |> to_string_option with
        | Some s when String.trim s <> "" -> Some (String.trim s)
        | _ -> None
      in
      Ok { name }
    with Type_error (s, _) -> Error s

  let format_output s = s

  let is_mutating = false

  let describe_action = function
    | { name = Some n } -> Printf.sprintf "Load skill '%s'" n
    | { name = None }   -> "List installed skills"

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { name } =
    match name with
    | None ->
      (match Caravan.Skills.discover () with
       | [] -> "No skills installed yet. Use skill_manage to create one."
       | skills ->
         skills
         |> List.map (fun (s : Caravan.Skills.skill) ->
              Printf.sprintf "- %s [%s]: %s (%s)"
                s.name (Caravan.Skills.scope_to_string s.scope) s.description s.path)
         |> String.concat "\n")
    | Some n ->
      (match Caravan.Skills.find n with
       | None ->
         let avail =
           Caravan.Skills.discover ()
           |> List.map (fun (s : Caravan.Skills.skill) -> s.name)
           |> String.concat ", "
         in
         Printf.sprintf "Skill '%s' not found.%s" n
           (if avail = "" then "" else " Available: " ^ avail)
       | Some s ->
         Printf.sprintf "# Skill: %s (%s)\n%s\n\n%s"
           s.name s.path s.description s.body)
end

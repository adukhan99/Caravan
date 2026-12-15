(** Structured task-list tool for tracking multi-step plans. *)

open Caravan.Tool

type status =
  | Pending
  | In_progress
  | Done
  | Blocked

type item = {
  id     : string;
  title  : string;
  status : status;
}

type todo_input =
  | Set    of item list
  | Update of { id : string; status : status }
  | List_all
  | Clear

let status_of_string s =
  match String.lowercase_ascii (String.trim s) with
  | "pending" | "todo"           -> Ok Pending
  | "in_progress" | "active"     -> Ok In_progress
  | "done" | "completed"         -> Ok Done
  | "blocked" | "failed"         -> Ok Blocked
  | other -> Error (Printf.sprintf "Invalid todo status '%s' (expected pending|in_progress|done|blocked)" other)

let status_icon = function
  | Pending     -> "☐"
  | In_progress -> "◐"
  | Done        -> "☑"
  | Blocked     -> "⊘"

let status_label = function
  | Pending     -> "pending"
  | In_progress -> "in_progress"
  | Done        -> "done"
  | Blocked     -> "blocked"

let current_items : item list ref = ref []

let reset () = current_items := []
let snapshot () = !current_items

let render_list items =
  if items = [] then "Todo list is empty."
  else
    let done_count = List.length (List.filter (fun it -> it.status = Done) items) in
    let total = List.length items in
    let header = Printf.sprintf "Checklist (%d/%d done):" done_count total in
    let rows =
      List.map (fun it ->
        Printf.sprintf "  %s [%s] %s (%s)"
          (status_icon it.status) it.id it.title (status_label it.status)
      ) items
    in
    String.concat "\n" (header :: rows)

module Todo : TOOL with type input = todo_input and type output = (string, string) result = struct
  let name = "todo"
  let aliases = ["todo_write"; "checklist"; "tasks"]
  let description =
    "Maintain a structured checklist for multi-step work. Actions: 'set' (replace full \
     list of {id, title, status}), 'update' (change one item's status), 'list', or 'clear'. \
     Statuses: pending, in_progress, done, blocked."

  type input = todo_input
  type output = (string, string) result

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "action", `Assoc [
          "type", `String "string";
          "enum", `List [`String "set"; `String "update"; `String "list"; `String "clear"];
          "description", `String "Checklist operation."
        ];
        "items", `Assoc [
          "type", `String "array";
          "description", `String "Ordered list of checklist items (for action='set').";
          "items", `Assoc [
            "type", `String "object";
            "properties", `Assoc [
              "id",     `Assoc ["type", `String "string"];
              "title",  `Assoc ["type", `String "string"];
              "status", `Assoc ["type", `String "string";
                                "enum", `List [`String "pending"; `String "in_progress"; `String "done"; `String "blocked"]];
            ];
            "required", `List [`String "id"; `String "title"; `String "status"]
          ]
        ];
        "id", `Assoc [
          "type", `String "string";
          "description", `String "Item ID to update (for action='update')."
        ];
        "status", `Assoc [
          "type", `String "string";
          "enum", `List [`String "pending"; `String "in_progress"; `String "done"; `String "blocked"];
          "description", `String "New status (for action='update')."
        ]
      ];
      "required", `List [`String "action"]
    ]

  let parse_item json =
    let open Yojson.Safe.Util in
    try
      let id = json |> member "id" |> to_string in
      let title = json |> member "title" |> to_string in
      let st_str = json |> member "status" |> to_string in
      match status_of_string st_str with
      | Ok status -> Ok { id; title; status }
      | Error _ as e -> e
    with Type_error (s, _) -> Error s

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let action = json |> member "action" |> to_string |> String.lowercase_ascii in
      match action with
      | "list"  -> Ok List_all
      | "clear" -> Ok Clear
      | "update" ->
        let id = json |> member "id" |> to_string in
        let st_str = json |> member "status" |> to_string in
        (match status_of_string st_str with
         | Ok status -> Ok (Update { id; status })
         | Error _ as e -> e)
      | "set" ->
        (match json |> member "items" with
         | `List l ->
           let results = List.map parse_item l in
           (match List.find_opt Result.is_error results with
            | Some (Error e) -> Error e
            | _ -> Ok (Set (List.filter_map Result.to_option results)))
         | _ -> Error "'items' array is required for action='set'")
      | other -> Error (Printf.sprintf "Unknown todo action '%s'" other)
    with Type_error (s, _) -> Error s

  let format_output = function Ok s -> s | Error e -> "Todo error: " ^ e

  let is_mutating = false

  let describe_action = function
    | Set items -> Printf.sprintf "Set checklist (%d items)" (List.length items)
    | Update { id; status } -> Printf.sprintf "Mark task %s → %s" id (status_label status)
    | List_all -> "List checklist"
    | Clear -> "Clear checklist"

  type _ Effect.t += Exec : input -> output Effect.t

  let execute = function
    | List_all -> Ok (render_list !current_items)
    | Clear ->
      current_items := [];
      Ok "Checklist cleared."
    | Set items ->
      current_items := items;
      Ok (render_list items)
    | Update { id; status } ->
      if not (List.exists (fun it -> it.id = id) !current_items) then
        Error (Printf.sprintf "Todo item '%s' not found." id)
      else begin
        current_items :=
          List.map (fun it -> if it.id = id then { it with status } else it) !current_items;
        Ok (render_list !current_items)
      end
end

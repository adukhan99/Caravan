(** Pure-OCaml cross-session full-text search tool (BM25). *)

open Caravan.Tool

type search_input = {
  query    : string;
  limit    : int;
  cwd_only : bool;
}

module Session_search : TOOL with type input = search_input and type output = string = struct
  let name = "session_search"
  let aliases = ["recall"; "search_sessions"; "history_search"]
  let description =
    "Full-text search (BM25) over past Caravan sessions to recall earlier decisions, \
     debugging steps, commands, or fixes. Read-only."

  type input = search_input
  type output = string

  let json_schema () =
    `Assoc [
      "type", `String "object";
      "properties", `Assoc [
        "query", `Assoc [
          "type", `String "string";
          "description", `String "Keywords or phrase to search across previous sessions."
        ];
        "limit", `Assoc [
          "type", `String "integer";
          "description", `String "Maximum sessions to return (1-20, default 5)."
        ];
        "cwd_only", `Assoc [
          "type", `String "boolean";
          "description", `String "Restrict matches to sessions from the current working directory (default false)."
        ]
      ];
      "required", `List [`String "query"]
    ]

  let parse_args json =
    let open Yojson.Safe.Util in
    try
      let query = json |> member "query" |> to_string in
      let limit =
        json |> member "limit" |> to_int_option
        |> Option.value ~default:5
        |> fun n -> max 1 (min 20 n)
      in
      let cwd_only =
        json |> member "cwd_only" |> to_bool_option |> Option.value ~default:false
      in
      Ok { query; limit; cwd_only }
    with Type_error (s, _) -> Error s

  let format_output s = s

  let is_mutating = false

  let describe_action { query; _ } =
    Printf.sprintf "Search past sessions for: %s" query

  type _ Effect.t += Exec : input -> output Effect.t

  let execute { query; limit; cwd_only } =
    if String.trim query = "" then
      "Error: query must not be empty."
    else
      let cwd_filter =
        if cwd_only then (try Some (Sys.getcwd ()) with _ -> None) else None
      in
      match Caravan.Session_store.Index.search_store ?cwd_filter ~limit query with
      | [] -> Printf.sprintf "No matching past sessions found for '%s'." query
      | hits ->
        hits
        |> List.mapi (fun i (h : Caravan.Session_store.Index.hit) ->
             let age = Caravan.Session_store.format_age h.meta.updated_at in
             Printf.sprintf "[%d] %s (%s · %s · %s · score=%.2f)\n    title: %s\n    match: %s"
               (i + 1) h.meta.id age h.meta.model h.meta.cwd h.score
               h.meta.title h.snippet)
        |> String.concat "\n\n"
end

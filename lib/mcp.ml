(** MCP client and packed tool registry supporting stdio (Eio / Unix) and
    Streamable HTTP / SSE transports, tool annotations ([readOnlyHint]),
    and MCP resources & prompts. *)

open Tool

type mcp_tool_def = {
  name        : string;
  description : string;
  schema      : Yojson.Safe.t;
  read_only   : bool;
}

type mcp_resource = {
  uri         : string;
  name        : string;
  description : string option;
  mime_type   : string option;
}

type mcp_prompt = {
  name        : string;
  description : string option;
}

type mcp_client = {
  name            : string;
  write_line      : string -> unit;
  read_line       : unit -> string option;
  send_rpc        : int -> Yojson.Safe.t -> (Yojson.Safe.t, string) result;
  send_notif      : Yojson.Safe.t -> unit;
  close           : unit -> unit;
  mutable next_id : int;
  mutex           : Mutex.t;
}

type registry = {
  mutable clients : mcp_client list;
}

let global_registry = { clients = [] }

let parse_tool_def json =
  let open Yojson.Safe.Util in
  try
    let name = json |> member "name" |> to_string in
    let description =
      json |> member "description" |> to_string_option |> Option.value ~default:""
    in
    let schema =
      match json |> member "inputSchema" with
      | `Assoc _ as s -> s
      | _ -> `Assoc [("type", `String "object"); ("properties", `Assoc [])]
    in
    let read_only =
      match json |> member "annotations" with
      | `Assoc _ as ann ->
        (match ann |> member "readOnlyHint" |> to_bool_option with
         | Some b -> b
         | None -> false)
      | _ -> false
    in
    Some { name; description; schema; read_only }
  with _ -> None

let make_request id method_name params =
  let assoc = [
    ("jsonrpc", `String "2.0");
    ("id",      `Int id);
    ("method",  `String method_name);
  ] in
  let assoc =
    match params with
    | Some p -> ("params", p) :: assoc
    | None -> assoc
  in
  `Assoc assoc

let make_notification method_name params =
  let assoc = [
    ("jsonrpc", `String "2.0");
    ("method",  `String method_name);
  ] in
  let assoc =
    match params with
    | Some p -> ("params", p) :: assoc
    | None -> assoc
  in
  `Assoc assoc

let send_request client method_name params =
  Mutex.lock client.mutex;
  let id = client.next_id in
  client.next_id <- client.next_id + 1;
  let req = make_request id method_name params in
  Fun.protect
    ~finally:(fun () -> Mutex.unlock client.mutex)
    (fun () ->
       try client.send_rpc id req
       with
       | Eio.Cancel.Cancelled _ as exn -> raise exn
       | exn -> Error (Printexc.to_string exn))

let send_notification client method_name params =
  Mutex.lock client.mutex;
  let req = make_notification method_name params in
  Fun.protect
    ~finally:(fun () -> Mutex.unlock client.mutex)
    (fun () ->
       try client.send_notif req
       with
       | Eio.Cancel.Cancelled _ as exn -> raise exn
       | _ -> ())

(* ── Line-based stdio framing ─────────────────────────────────────────── *)

let rec read_response_matching ~name ~read_line expected_id =
  match read_line () with
  | None -> Error "Connection closed"
  | Some line ->
    if String.trim line = "" then
      read_response_matching ~name ~read_line expected_id
    else
      match Yojson.Safe.from_string line with
      | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
      | exception _ ->
        Trace.log "debug" "[MCP stdout] %s" line;
        read_response_matching ~name ~read_line expected_id
      | json ->
        let open Yojson.Safe.Util in
        match json |> member "id" with
        | `Int id when id = expected_id -> Ok json
        | _ ->
          (match json |> member "method" |> to_string_option with
           | Some "notifications/message"
           | Some "notifications/log" ->
             let params = json |> member "params" in
             let text = params |> member "text" |> to_string_option |> Option.value ~default:"" in
             let level = params |> member "level" |> to_string_option |> Option.value ~default:"info" in
             Trace.log level "[MCP %s] %s" name text
           | _ -> ());
          read_response_matching ~name ~read_line expected_id

let make_stdio_client ~name ~write_line ~read_line ~close =
  let send_rpc id req =
    write_line (Yojson.Safe.to_string req ^ "\n");
    read_response_matching ~name ~read_line id
  in
  let send_notif req =
    write_line (Yojson.Safe.to_string req ^ "\n")
  in
  { name; write_line; read_line; send_rpc; send_notif; close; next_id = 1; mutex = Mutex.create () }

let spawn_server_eio ~sw mgr name command args =
  try
    let cmd = command :: args in
    let (stdin_r, stdin_w) = Eio.Process.pipe ~sw mgr in
    let (stdout_r, stdout_w) = Eio.Process.pipe ~sw mgr in
    let proc = Eio.Process.spawn ~sw mgr ~stdin:stdin_r ~stdout:stdout_w cmd in
    Eio.Flow.close stdin_r;
    Eio.Flow.close stdout_w;
    let stdout_buf = Eio.Buf_read.of_flow ~max_size:1_048_576 stdout_r in
    let write_line str = Eio.Flow.copy_string str stdin_w in
    let read_line () =
      try Some (Eio.Buf_read.line stdout_buf)
      with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | _ -> None
    in
    let close () =
      (try Eio.Flow.close stdin_w with _ -> ());
      (try Eio.Process.await proc |> ignore with _ -> ())
    in
    Ok (make_stdio_client ~name ~write_line ~read_line ~close)
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error (Printf.sprintf "Failed to spawn Eio MCP server %s: %s" name (Printexc.to_string exn))

let make_line_reader ?(timeout = 0.) fd =
  let pending = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let eof = ref false in
  fun () ->
    let rec take () =
      let s = Buffer.contents pending in
      match String.index_opt s '\n' with
      | Some i ->
        Buffer.clear pending;
        Buffer.add_string pending (String.sub s (i + 1) (String.length s - i - 1));
        let line = String.sub s 0 i in
        let len = String.length line in
        Some (if len > 0 && line.[len - 1] = '\r' then String.sub line 0 (len - 1) else line)
      | None ->
        if !eof then (if s = "" then None
                      else (Buffer.clear pending; Some s))
        else fill ()
    and fill () =
      let ready =
        timeout <= 0. ||
        (match Unix.select [fd] [] [] timeout with
         | ([], _, _) -> false
         | _ -> true
         | exception Unix.Unix_error (Unix.EINTR, _, _) -> true)
      in
      if not ready then None
      else
        match Unix.read fd chunk 0 (Bytes.length chunk) with
        | 0 -> eof := true; take ()
        | n -> Buffer.add_subbytes pending chunk 0 n; take ()
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> fill ()
        | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
        | exception _ -> eof := true; take ()
    in
    take ()

let spawn_server_unix ?timeout name command args =
  try
    let (stdin_r,  stdin_w)  = Unix.pipe ~cloexec:true () in
    let (stdout_r, stdout_w) = Unix.pipe ~cloexec:true () in
    let (stderr_r, stderr_w) = Unix.pipe ~cloexec:true () in
    let argv = Array.of_list (command :: args) in
    let pid =
      Fun.protect
        ~finally:(fun () ->
          List.iter (fun fd -> try Unix.close fd with _ -> ())
            [stdin_r; stdout_w; stderr_w])
        (fun () -> Unix.create_process command argv stdin_r stdout_w stderr_w)
    in
    let err_chan = Unix.in_channel_of_descr stderr_r in
    ignore (Thread.create (fun () ->
      try
        while true do
          Trace.log "warn" "[MCP stderr %s] %s" name (input_line err_chan)
        done
      with _ -> (try close_in_noerr err_chan with _ -> ())) ());
    let write_line str =
      let b = Bytes.of_string str in
      let rec go off =
        if off < Bytes.length b then
          go (off + Unix.write stdin_w b off (Bytes.length b - off))
      in
      go 0
    in
    let read_line = make_line_reader ?timeout stdout_r in
    let close () =
      List.iter (fun fd -> try Unix.close fd with _ -> ()) [stdin_w; stdout_r];
      let reaped =
        try fst (Unix.waitpid [Unix.WNOHANG] pid) <> 0 with _ -> true
      in
      if not reaped then begin
        let deadline = Unix.gettimeofday () +. 1.0 in
        let rec wait () =
          match Unix.waitpid [Unix.WNOHANG] pid with
          | 0, _ when Unix.gettimeofday () < deadline ->
            Thread.delay 0.02; wait ()
          | 0, _ ->
            (try Unix.kill pid Sys.sigterm with _ -> ());
            (try ignore (Unix.waitpid [] pid) with _ -> ())
          | _ -> ()
          | exception _ -> ()
        in
        wait ()
      end
    in
    Ok (make_stdio_client ~name ~write_line ~read_line ~close)
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | Unix.Unix_error (Unix.ENOENT, _, _) ->
    Error (Printf.sprintf "'%s' not found in PATH" command)
  | exn ->
    Error (Printf.sprintf "Failed to spawn MCP server %s: %s" name (Printexc.to_string exn))

(* ── Streamable HTTP / SSE transport ──────────────────────────────────── *)

(** Extract the matching JSON-RPC response object from either a direct JSON
    body or an SSE ([text/event-stream]) body. Exposed for unit tests. *)
let parse_http_rpc_body ~expected_id body_str =
  let trimmed = String.trim body_str in
  if trimmed = "" then Error "Empty HTTP response from MCP server"
  else if trimmed.[0] = '{' then
    (try Ok (Yojson.Safe.from_string trimmed)
     with exn -> Error (Printexc.to_string exn))
  else
    (* Parse SSE data: lines and return the JSON-RPC object matching expected_id
       (or the last valid JSON-RPC payload if id is absent). *)
    let lines = String.split_on_char '\n' body_str in
    let fallback = ref None in
    let matched = ref None in
    List.iter (fun raw ->
      let l = String.trim raw in
      if String.length l > 6 && String.sub l 0 6 = "data: " then begin
        let payload = String.trim (String.sub l 6 (String.length l - 6)) in
        if payload <> "" && payload <> "[DONE]" then
          match Yojson.Safe.from_string payload with
          | exception _ -> ()
          | json ->
            fallback := Some json;
            (match Yojson.Safe.Util.member "id" json with
             | `Int id when id = expected_id -> matched := Some json
             | _ -> ())
      end
    ) lines;
    match !matched with
    | Some j -> Ok j
    | None ->
      (match !fallback with
       | Some j -> Ok j
       | None -> Error "No JSON-RPC payload found in SSE response")

let post_http_json ?net ~headers ~session_id_ref uri body_str =
  let do_post net =
    let client = Tls.make_client net uri in
    let req_headers =
      let base =
        ("Content-Type", "application/json")
        :: ("Accept", "application/json, text/event-stream")
        :: headers
      in
      let base =
        match !session_id_ref with
        | Some sid -> ("Mcp-Session-Id", sid) :: base
        | None -> base
      in
      Http.Header.of_list base
    in
    Eio.Switch.run @@ fun sw ->
    let (resp, body) =
      Cohttp_eio.Client.post client ~sw ~headers:req_headers
        ~body:(Cohttp_eio.Body.of_string body_str) uri
    in
    let resp_headers = Http.Response.headers resp in
    (match Http.Header.get resp_headers "mcp-session-id" with
     | Some sid when String.trim sid <> "" -> session_id_ref := Some (String.trim sid)
     | _ -> ());
    let status = Http.Response.status resp |> Http.Status.to_int in
    let resp_body = Eio.Buf_read.(of_flow body ~max_size:max_int |> take_all) in
    (status, resp_body)
  in
  match net with
  | Some n -> do_post n
  | None ->
    (match Effects.get_net () with
     | n -> do_post n
     | exception Effect.Unhandled _ ->
       Domain.join (Domain.spawn (fun () ->
         Eio_main.run (fun env -> do_post env#net))))

let handshake client =
  let init_params = `Assoc [
    ("protocolVersion", `String "2024-11-05");
    ("capabilities", `Assoc []);
    ("clientInfo", `Assoc [
      ("name", `String "Caravan");
      ("version", `String Version.v);
    ]);
  ] in
  match send_request client "initialize" (Some init_params) with
  | Error err -> Error (Printf.sprintf "Initialization failed for %s: %s" client.name err)
  | Ok _res ->
    send_notification client "notifications/initialized" None;
    Ok client

let connect_http ?net ?(headers = []) name url =
  try
    let uri = Uri.of_string url in
    let session_id_ref = ref None in
    let send_rpc id req =
      let body_str = Yojson.Safe.to_string req in
      let (status, resp_body) = post_http_json ?net ~headers ~session_id_ref uri body_str in
      if status >= 200 && status < 300 then
        parse_http_rpc_body ~expected_id:id resp_body
      else
        Error (Printf.sprintf "HTTP %d from MCP server '%s': %s" status name resp_body)
    in
    let send_notif req =
      let body_str = Yojson.Safe.to_string req in
      ignore (post_http_json ?net ~headers ~session_id_ref uri body_str)
    in
    let close () = () in
    let client = {
      name;
      write_line = (fun _ -> ());
      read_line = (fun () -> None);
      send_rpc;
      send_notif;
      close;
      next_id = 1;
      mutex = Mutex.create ();
    } in
    handshake client
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error (Printf.sprintf "Failed to connect HTTP MCP server %s: %s" name (Printexc.to_string exn))

let connect ?mgr ?sw ?timeout name command args =
  let client_res =
    match mgr, sw with
    | Some mgr, Some sw -> spawn_server_eio ~sw mgr name command args
    | _ -> spawn_server_unix ?timeout name command args
  in
  match client_res with
  | Error err -> Error err
  | Ok client -> handshake client

(* ── Tools, Resources, and Prompts ────────────────────────────────────── *)

let list_tools client =
  match send_request client "tools/list" (Some (`Assoc [])) with
  | Error err ->
    Trace.log "error" "MCP: failed to list tools for %s: %s" client.name err;
    []
  | Ok json ->
    let open Yojson.Safe.Util in
    try
      let tools_list = json |> member "result" |> member "tools" |> to_list in
      List.filter_map parse_tool_def tools_list
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn ->
      Trace.log "error" "MCP: error parsing tools for %s: %s" client.name (Printexc.to_string exn);
      []

let list_resources client =
  match send_request client "resources/list" (Some (`Assoc [])) with
  | Error _ -> []
  | Ok json ->
    let open Yojson.Safe.Util in
    try
      json |> member "result" |> member "resources" |> to_list
      |> List.filter_map (fun r ->
           try
             Some {
               uri         = r |> member "uri" |> to_string;
               name        = r |> member "name" |> to_string_option |> Option.value ~default:"";
               description = r |> member "description" |> to_string_option;
               mime_type   = r |> member "mimeType" |> to_string_option;
             }
           with _ -> None)
    with _ -> []

let read_resource client uri =
  match send_request client "resources/read" (Some (`Assoc [("uri", `String uri)])) with
  | Error err -> Error err
  | Ok json ->
    let open Yojson.Safe.Util in
    try
      let contents = json |> member "result" |> member "contents" |> to_list in
      let texts =
        List.filter_map (fun item ->
          match item |> member "text" |> to_string_option with
          | Some t -> Some t
          | None -> item |> member "blob" |> to_string_option
        ) contents
      in
      Ok (String.concat "\n" texts)
    with exn -> Error (Printexc.to_string exn)

let list_prompts client =
  match send_request client "prompts/list" (Some (`Assoc [])) with
  | Error _ -> []
  | Ok json ->
    let open Yojson.Safe.Util in
    try
      json |> member "result" |> member "prompts" |> to_list
      |> List.filter_map (fun p ->
           try
             Some {
               name        = p |> member "name" |> to_string;
               description = p |> member "description" |> to_string_option;
             }
           with _ -> None)
    with _ -> []

let get_prompt client ?(arguments = []) prompt_name =
  let args_json = `Assoc (List.map (fun (k, v) -> (k, `String v)) arguments) in
  let params = `Assoc [("name", `String prompt_name); ("arguments", args_json)] in
  match send_request client "prompts/get" (Some params) with
  | Error err -> Error err
  | Ok json ->
    let open Yojson.Safe.Util in
    try
      let msgs = json |> member "result" |> member "messages" |> to_list in
      let texts =
        List.filter_map (fun m ->
          match m |> member "content" with
          | `String s -> Some s
          | `Assoc _ as c -> c |> member "text" |> to_string_option
          | _ -> None) msgs
      in
      Ok (String.concat "\n" texts)
    with exn -> Error (Printexc.to_string exn)

let default_probe_timeout = 45.

let probe_server ?mgr ?sw ?(timeout = default_probe_timeout) name command args =
  let started = Unix.gettimeofday () in
  match connect ?mgr ?sw ~timeout name command args with
  | Error err ->
    if Unix.gettimeofday () -. started >= timeout then
      Error (Printf.sprintf
               "'%s' did not respond within %gs — add it with --no-probe if it \
                is just slow to start" name timeout)
    else Error err
  | Ok client ->
    let tools = list_tools client in
    Ok (client, tools)

let parse_call_response json =
  let open Yojson.Safe.Util in
  match json |> member "error" with
  | `Assoc err ->
    let msg =
      match List.assoc_opt "message" err with
      | Some (`String s) -> s
      | _ -> "Unknown error"
    in Error msg
  | _ ->
    match json |> member "result" with
    | `Null -> Error "Empty result from server"
    | result ->
      let content_list =
        match result |> member "content" with
        | `List l -> l
        | _ -> []
      in
      let text_contents = List.filter_map (fun item ->
        item |> member "text" |> to_string_option
      ) content_list in
      match result |> member "isError" |> to_bool_option with
      | Some true -> Error (String.concat "\n" text_contents)
      | _ -> Ok (String.concat "\n" text_contents)

let call_tool client original_name args =
  let params = `Assoc [
    ("name", `String original_name);
    ("arguments", args);
  ] in
  match send_request client "tools/call" (Some params) with
  | Error err -> Printf.sprintf "Error calling tool %s: %s" original_name err
  | Ok json ->
    match parse_call_response json with
    | Ok txt -> txt
    | Error err -> Printf.sprintf "Error: %s" err

let make_packed_tool (client : mcp_client) (tool_def : mcp_tool_def) =
  let caravan_name = client.name ^ "_" ^ tool_def.name in
  let module T = struct
    let name = caravan_name
    let aliases = [tool_def.name]
    let description = tool_def.description
    type input = Yojson.Safe.t
    type output = string

    let json_schema () = tool_def.schema
    let parse_args json = Ok json
    let format_output s = s

    (** Honour MCP [annotations.readOnlyHint]: read-only MCP tools are no
        longer falsely flagged as mutating in Plan / Ask / Readonly modes. *)
    let is_mutating = not tool_def.read_only
    let describe_action _args = Printf.sprintf "Execute MCP tool '%s'" caravan_name

    type _ Effect.t += Exec : input -> output Effect.t
    let execute args = call_tool client tool_def.name args
  end in
  Tool.Tool (module T)

let close_all () =
  List.iter (fun client -> try client.close () with _ -> ()) global_registry.clients;
  global_registry.clients <- []

let () =
  at_exit close_all

let init_mcp_servers ?mgr ?sw configs =
  close_all ();
  let clients = List.filter_map (fun (cfg : Config.mcp_server_config) ->
    let conn =
      match String.lowercase_ascii cfg.transport with
      | "http" | "sse" | "streamable-http" ->
        Trace.log "info" "MCP: connecting HTTP '%s' (%s)" cfg.name cfg.command;
        connect_http cfg.name cfg.command
      | _ ->
        Trace.log "info" "MCP: connecting stdio '%s' (%s %s)"
          cfg.name cfg.command (String.concat " " cfg.args);
        connect ?mgr ?sw cfg.name cfg.command cfg.args
    in
    match conn with
    | Ok client ->
      Trace.log "info" "MCP: connected to '%s'" cfg.name;
      Some client
    | Error err ->
      Trace.log "error" "MCP: failed to connect to '%s': %s" cfg.name err;
      None
  ) configs in
  global_registry.clients <- clients;
  List.concat_map (fun client ->
    let tools = list_tools client in
    Trace.log "info" "MCP: discovered %d tools from '%s'" (List.length tools) client.name;
    List.map (fun t ->
      let packed = make_packed_tool client t in
      Trace.log "info" "MCP: registered tool %s" (Tool.name_of_packed packed);
      packed
    ) tools
  ) clients

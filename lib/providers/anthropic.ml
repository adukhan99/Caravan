(** Native Anthropic Messages API ([/v1/messages]) provider with explicit
    prompt caching ([cache_control: {"type": "ephemeral"}]), native tool use,
    and SSE streaming (including extended-thinking deltas). *)

open Caravan.Types
open Caravan.Provider
open Caravan.Tool

type config = {
  base_url      : string;
  api_key       : string option;
  model         : string;
  options       : gen_options;
  api_version   : string;
  enable_cache  : bool;
  timeout       : float;
}

let name = "anthropic"

let default_max_tokens = 8192

let normalize_base_url url =
  let u = String.trim url in
  let n = String.length u in
  if n > 0 && u.[n - 1] = '/' then String.sub u 0 (n - 1) else u

let make_config
    ?(base_url = "https://api.anthropic.com/v1")
    ?(options = default_options)
    ?api_key
    ?(api_version = "2023-06-01")
    ?(enable_cache = true)
    ?(timeout = 120.)
    ~model
    () =
  { base_url = normalize_base_url base_url; api_key; model; options; api_version; enable_cache; timeout }

let cache_control_field =
  ("cache_control", `Assoc [("type", `String "ephemeral")])

let with_cache_control ~enabled = function
  | `Assoc fields when enabled ->
    if List.mem_assoc "cache_control" fields then `Assoc fields
    else `Assoc (fields @ [cache_control_field])
  | other -> other

let parse_tool_input args_str =
  match Caravan.Parser.permissive_json args_str with
  | Ok (`Assoc _ as obj) -> obj
  | _ -> `Assoc []

let anthropic_block_of_content_block = function
  | Text s ->
    Some (`Assoc [("type", `String "text"); ("text", `String s)])
  | Image (Base64 { media_type; data }) ->
    Some (`Assoc [
      ("type", `String "image");
      ("source", `Assoc [
        ("type", `String "base64");
        ("media_type", `String media_type);
        ("data", `String data);
      ]);
    ])
  | Image (Url url) ->
    Some (`Assoc [
      ("type", `String "image");
      ("source", `Assoc [
        ("type", `String "url");
        ("url", `String url);
      ]);
    ])
  | Thinking { text; signature = Some sig_ } ->
    Some (`Assoc [
      ("type", `String "thinking");
      ("thinking", `String text);
      ("signature", `String sig_);
    ])
  | Thinking { signature = None; _ } -> None

(** Convert a Caravan message into (anthropic_role, content_blocks). *)
let blocks_of_message (msg : chat_message) =
  match msg.role with
  | System -> None
  | User ->
    let blks =
      match msg.blocks with
      | Some bs when bs <> [] ->
        let converted = List.filter_map anthropic_block_of_content_block bs in
        if converted <> [] then converted
        else [`Assoc [("type", `String "text"); ("text", `String msg.content)]]
      | _ ->
        [`Assoc [("type", `String "text"); ("text", `String msg.content)]]
    in
    Some ("user", blks)
  | Tool call_id ->
    Some ("user", [
      `Assoc [
        ("type", `String "tool_result");
        ("tool_use_id", `String call_id);
        ("content", `String msg.content);
      ]
    ])
  | Assistant ->
    let thinking_blocks =
      match msg.blocks with
      | Some bs ->
        List.filter_map (function
          | Thinking _ as tb -> anthropic_block_of_content_block tb
          | _ -> None) bs
      | None -> []
    in
    let text_blocks =
      if msg.content = "" then []
      else [`Assoc [("type", `String "text"); ("text", `String msg.content)]]
    in
    let tool_blocks =
      match msg.tool_calls with
      | None -> []
      | Some tcs ->
        List.map (fun (tc : tool_call) ->
          `Assoc [
            ("type", `String "tool_use");
            ("id", `String tc.id);
            ("name", `String tc.name);
            ("input", parse_tool_input tc.args);
          ]
        ) tcs
    in
    let blocks = thinking_blocks @ text_blocks @ tool_blocks in
    let blocks =
      if blocks = [] then [`Assoc [("type", `String "text"); ("text", `String "")]]
      else blocks
    in
    Some ("assistant", blocks)

(** Merge consecutive messages of the same role (required by Anthropic's
    strict user/assistant alternation, e.g. parallel tool_result blocks). *)
let merge_consecutive_roles msgs =
  let rec go acc = function
    | [] -> List.rev acc
    | (role, blocks) :: rest ->
      (match acc with
       | (prev_role, prev_blocks) :: tl when prev_role = role ->
         go ((prev_role, prev_blocks @ blocks) :: tl) rest
       | _ ->
         go ((role, blocks) :: acc) rest)
  in
  go [] msgs

(** Attach an ephemeral cache breakpoint to the last content block of the
    final [user] message so the entire conversation prefix is cached. *)
let mark_last_user_cache ~enabled merged =
  if not enabled then merged
  else
    let rev = List.rev merged in
    let marked = ref false in
    let patched =
      List.map (fun (role, blocks) ->
        if (not !marked) && role = "user" && blocks <> [] then begin
          marked := true;
          let rblocks = List.rev blocks in
          let head = with_cache_control ~enabled:true (List.hd rblocks) in
          (role, List.rev (head :: List.tl rblocks))
        end else (role, blocks)
      ) rev
    in
    List.rev patched

(** Build the native [/v1/messages] JSON request body. Exposed for unit tests. *)
let build_request_body cfg ?model ?options ?tools msgs ~stream =
  let effective_model = Option.value ~default:cfg.model model in
  let effective_opts = Option.value ~default:cfg.options options in
  let max_tokens =
    Option.value ~default:default_max_tokens effective_opts.max_tokens
  in
  let system_texts =
    List.filter_map (fun (m : chat_message) ->
      match m.role with
      | System when String.trim m.content <> "" -> Some m.content
      | _ -> None) msgs
  in
  let conv_messages =
    msgs
    |> List.filter_map blocks_of_message
    |> merge_consecutive_roles
    |> mark_last_user_cache ~enabled:cfg.enable_cache
    |> List.map (fun (role, blocks) ->
         `Assoc [("role", `String role); ("content", `List blocks)])
  in
  let fields = ref [
    ("model",      `String effective_model);
    ("max_tokens", `Int max_tokens);
    ("messages",   `List conv_messages);
    ("stream",     `Bool stream);
  ] in
  (match system_texts with
   | [] -> ()
   | texts ->
     let combined = String.concat "\n\n" texts in
     let sys_block =
       with_cache_control ~enabled:cfg.enable_cache
         (`Assoc [("type", `String "text"); ("text", `String combined)])
     in
     fields := ("system", `List [sys_block]) :: !fields);
  (match tools with
   | None | Some [] -> ()
   | Some ts ->
     let n = List.length ts in
     let tools_json =
       List.mapi (fun i t ->
         let base = `Assoc [
           ("name",         `String (name_of_packed t));
           ("description",  `String (description_of_packed t));
           ("input_schema", schema_of_packed t);
         ] in
         if i = n - 1 then with_cache_control ~enabled:cfg.enable_cache base else base
       ) ts
     in
     fields := ("tools", `List tools_json) :: !fields);
  (match effective_opts.temperature with
   | Some v -> fields := ("temperature", `Float v) :: !fields
   | None -> ());
  (match effective_opts.top_p with
   | Some v -> fields := ("top_p", `Float v) :: !fields
   | None -> ());
  (match effective_opts.top_k with
   | Some v -> fields := ("top_k", `Int v) :: !fields
   | None -> ());
  (if effective_opts.stop <> [] then
     fields := ("stop_sequences", `List (List.map (fun s -> `String s) effective_opts.stop)) :: !fields);
  `Assoc (List.rev !fields)

let auth_headers cfg =
  let base = [
    ("Content-Type", "application/json");
    ("anthropic-version", cfg.api_version);
  ] in
  match cfg.api_key with
  | Some k when k <> "" -> ("x-api-key", k) :: base
  | _ -> base

let retry_hint resp =
  let headers = Http.Response.headers resp in
  Caravan.Caravan_error.retry_hint_of_headers
    (fun name -> Http.Header.get headers name)

let read_body (body : Cohttp_eio.Body.t) =
  Eio.Buf_read.(of_flow body ~max_size:max_int |> take_all)

(** Parse Anthropic [usage] object, rolling [cache_creation_input_tokens] and
    [cache_read_input_tokens] into [prompt_tokens] and recording
    [cache_read_input_tokens] in [cached_tokens]. *)
let parse_usage_json u =
  let open Yojson.Safe.Util in
  let base_in     = u |> member "input_tokens" |> to_int_option |> Option.value ~default:0 in
  let cache_write = u |> member "cache_creation_input_tokens" |> to_int_option |> Option.value ~default:0 in
  let cache_read  = u |> member "cache_read_input_tokens" |> to_int_option |> Option.value ~default:0 in
  let out_toks    = u |> member "output_tokens" |> to_int_option |> Option.value ~default:0 in
  let prompt_tokens = base_in + cache_write + cache_read in
  let cached_tokens = if cache_read > 0 then Some cache_read else None in
  {
    prompt_tokens;
    completion_tokens = out_toks;
    total_tokens = prompt_tokens + out_toks;
    total_duration = None;
    cached_tokens;
  }

let parse_complete_response body_str model =
  let json = Yojson.Safe.from_string body_str in
  let open Yojson.Safe.Util in
  let blocks =
    match json |> member "content" with
    | `List l -> l
    | _ -> []
  in
  let text_parts = ref [] in
  let thinking_rev = ref [] in
  let tool_calls_rev = ref [] in
  List.iter (fun blk ->
    match blk |> member "type" |> to_string_option with
    | Some "text" ->
      (match blk |> member "text" |> to_string_option with
       | Some t when t <> "" -> text_parts := t :: !text_parts
       | _ -> ())
    | Some "thinking" ->
      let text = blk |> member "thinking" |> to_string_option |> Option.value ~default:"" in
      let signature = blk |> member "signature" |> to_string_option in
      if text <> "" then
        thinking_rev := Thinking { text; signature } :: !thinking_rev
    | Some "tool_use" ->
      let id = blk |> member "id" |> to_string_option |> Option.value ~default:"toolu_0" in
      let tc_name = blk |> member "name" |> to_string in
      let input_json = blk |> member "input" in
      let args = Yojson.Safe.to_string input_json |> sanitize_json_args in
      tool_calls_rev := { id; name = tc_name; args; extra_content = None } :: !tool_calls_rev
    | _ -> ()
  ) blocks;
  let content = String.concat "" (List.rev !text_parts) in
  let tool_calls =
    match List.rev !tool_calls_rev with
    | [] -> None
    | tcs -> Some tcs
  in
  let saved_blocks =
    match List.rev !thinking_rev with
    | [] -> None
    | tbs -> Some tbs
  in
  let finish_reason = json |> member "stop_reason" |> to_string_option in
  let usage =
    match json |> member "usage" with
    | `Assoc _ as u -> Some (parse_usage_json u)
    | _ -> None
  in
  let reply = make_message ?tool_calls ?blocks:saved_blocks Assistant content in
  wrap_result ~raw_response:body_str ~model ~provider:name ?finish_reason ?usage reply

let complete net cfg ?model ?options ?tools msgs =
  let effective_model = Option.value ~default:cfg.model model in
  let uri = Uri.of_string (cfg.base_url ^ "/messages") in
  let body_str = Yojson.Safe.to_string (build_request_body cfg ?model ?options ?tools msgs ~stream:false) in
  let headers = Http.Header.of_list (auth_headers cfg) in
  let client = Caravan.Tls.make_client net uri in
  Eio.Switch.run @@ fun sw ->
  let (resp, body) =
    Cohttp_eio.Client.post client ~sw ~headers
      ~body:(Cohttp_eio.Body.of_string body_str) uri
  in
  let status = Http.Response.status resp |> Http.Status.to_int in
  let resp_body = read_body body in
  if status >= 200 && status < 300 then
    parse_complete_response resp_body effective_model
  else
    let retry_after = retry_hint resp in
    Caravan.Caravan_error.raise_provider_failure ?retry_after
      ~provider:name ~status ~body:resp_body ()

let stream net cfg ?model ?options ?tools msgs ~on_token =
  let effective_model = Option.value ~default:cfg.model model in
  let uri = Uri.of_string (cfg.base_url ^ "/messages") in
  let headers = Http.Header.of_list (("Accept", "text/event-stream") :: auth_headers cfg) in
  let body_str = Yojson.Safe.to_string (build_request_body cfg ?model ?options ?tools msgs ~stream:true) in
  let client = Caravan.Tls.make_client net uri in
  let stream_succeeded = ref false in
  let try_stream () =
    let text_buf = Buffer.create 4096 in
    let thinking_buf = Buffer.create 512 in
    let thinking_sig = ref None in
    let tool_acc : (int, string * string * Buffer.t) Hashtbl.t = Hashtbl.create 4 in
    let in_reasoning = ref false in
    let close_reasoning () =
      if !in_reasoning then begin
        in_reasoning := false;
        on_token "\n</thought>\n\n"
      end
    in
    let usage_in = ref 0 in
    let usage_cache_read = ref 0 in
    let usage_out = ref 0 in
    let has_usage = ref false in
    let stop_reason_ref = ref None in

    Eio.Switch.run @@ fun sw ->
    let (resp, body) =
      Cohttp_eio.Client.post client ~sw ~headers
        ~body:(Cohttp_eio.Body.of_string body_str) uri
    in
    let status = Http.Response.status resp |> Http.Status.to_int in
    if status < 200 || status >= 300 then begin
      let err = read_body body in
      let retry_after = retry_hint resp in
      Caravan.Caravan_error.raise_provider_failure ?retry_after
        ~provider:name ~status ~body:err ()
    end;
    stream_succeeded := true;
    let buf_r = Eio.Buf_read.of_flow body ~max_size:max_int in
    (try
       while true do
         let line = String.trim (Eio.Buf_read.line buf_r) in
         if String.length line > 6 && String.sub line 0 6 = "data: " then begin
           let data = String.sub line 6 (String.length line - 6) in
           (try
              let json = Yojson.Safe.from_string data in
              let open Yojson.Safe.Util in
              match json |> member "type" |> to_string_option with
              | Some "message_start" ->
                (match json |> member "message" |> member "usage" with
                 | `Assoc _ as u ->
                   has_usage := true;
                   let parsed = parse_usage_json u in
                   usage_in := parsed.prompt_tokens;
                   usage_cache_read := Option.value ~default:0 parsed.cached_tokens;
                   usage_out := parsed.completion_tokens
                 | _ -> ())
              | Some "content_block_start" ->
                let idx = json |> member "index" |> to_int_option |> Option.value ~default:0 in
                let cb = json |> member "content_block" in
                (match cb |> member "type" |> to_string_option with
                 | Some "tool_use" ->
                   close_reasoning ();
                   let id = cb |> member "id" |> to_string_option |> Option.value ~default:"toolu_0" in
                   let tc_name = cb |> member "name" |> to_string_option |> Option.value ~default:"" in
                   Hashtbl.replace tool_acc idx (id, tc_name, Buffer.create 64)
                 | _ -> ())
              | Some "content_block_delta" ->
                let idx = json |> member "index" |> to_int_option |> Option.value ~default:0 in
                let delta = json |> member "delta" in
                (match delta |> member "type" |> to_string_option with
                 | Some "thinking_delta" ->
                   (match delta |> member "thinking" |> to_string_option with
                    | Some t when t <> "" ->
                      if not !in_reasoning then begin
                        in_reasoning := true;
                        on_token "<thought>\n"
                      end;
                      Buffer.add_string thinking_buf t;
                      on_token t
                    | _ -> ())
                 | Some "signature_delta" ->
                   (match delta |> member "signature" |> to_string_option with
                    | Some s when s <> "" ->
                      let prev = Option.value ~default:"" !thinking_sig in
                      thinking_sig := Some (prev ^ s)
                    | _ -> ())
                 | Some "text_delta" ->
                   (match delta |> member "text" |> to_string_option with
                    | Some t when t <> "" ->
                      close_reasoning ();
                      Buffer.add_string text_buf t;
                      on_token t
                    | _ -> ())
                 | Some "input_json_delta" ->
                   (match delta |> member "partial_json" |> to_string_option,
                          Hashtbl.find_opt tool_acc idx with
                    | Some part, Some (_, _, abuf) -> Buffer.add_string abuf part
                    | _ -> ())
                 | _ -> ())
              | Some "message_delta" ->
                (match json |> member "delta" |> member "stop_reason" |> to_string_option with
                 | Some sr -> stop_reason_ref := Some sr
                 | None -> ());
                (match json |> member "usage" |> member "output_tokens" |> to_int_option with
                 | Some o -> has_usage := true; usage_out := o
                 | None -> ())
              | Some "message_stop" ->
                raise End_of_file
              | _ -> ()
            with
            | End_of_file as e -> raise e
            | Eio.Cancel.Cancelled _ as e -> raise e
            | exn ->
              Caravan.Trace.log "debug" "[anthropic stream parse] %s" (Printexc.to_string exn))
         end
       done
     with End_of_file -> ());
    close_reasoning ();
    let full = Buffer.contents text_buf in
    let tool_calls =
      if Hashtbl.length tool_acc = 0 then None
      else
        let pairs = Hashtbl.fold (fun idx v acc -> (idx, v) :: acc) tool_acc [] in
        let sorted = List.sort (fun (a, _) (b, _) -> compare a b) pairs in
        Some (List.map (fun (_, (id, tc_name, abuf)) ->
          let raw_args = Buffer.contents abuf in
          let args =
            if String.trim raw_args = "" then "{}" else sanitize_json_args raw_args
          in
          { id; name = tc_name; args; extra_content = None }
        ) sorted)
    in
    if full = "" && tool_calls = None then
      Caravan.Caravan_error.raise_provider_failure
        ~provider:name ~status:200
        ~body:"Anthropic stream closed without content or tool calls" ()
    else
      let usage =
        if not !has_usage then None
        else Some {
          prompt_tokens = !usage_in;
          completion_tokens = !usage_out;
          total_tokens = !usage_in + !usage_out;
          total_duration = None;
          cached_tokens = if !usage_cache_read > 0 then Some !usage_cache_read else None;
        }
      in
      let saved_blocks =
        let th = Buffer.contents thinking_buf in
        if th <> "" then Some [Thinking { text = th; signature = !thinking_sig }]
        else None
      in
      let reply = make_message ?tool_calls ?blocks:saved_blocks Assistant full in
      wrap_result ~raw_response:full ~model:effective_model ~provider:name
        ?finish_reason:(!stop_reason_ref) ?usage reply
  in
  try try_stream ()
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn when not !stream_succeeded ->
    Caravan.Trace.log "warn" "[anthropic] Streaming failed before connection; falling back to non-streaming... (%s)"
      (Caravan.Caravan_error.humanize exn);
    complete net cfg ?model ?options ?tools msgs

let list_models net cfg =
  let uri = Uri.of_string (cfg.base_url ^ "/models") in
  let client = Caravan.Tls.make_client net uri in
  Eio.Switch.run @@ fun sw ->
  let headers = Http.Header.of_list (auth_headers cfg) in
  let (resp, body) = Cohttp_eio.Client.get client ~sw ~headers uri in
  let status = Http.Response.status resp |> Http.Status.to_int in
  let body_str = read_body body in
  if status >= 200 && status < 300 then
    try
      let json = Yojson.Safe.from_string body_str in
      let open Yojson.Safe.Util in
      match json |> member "data" with
      | `List items ->
        List.filter_map (fun m -> m |> member "id" |> to_string_option) items
      | _ -> [cfg.model]
    with _ -> [cfg.model]
  else if status = 404 || status = 405 then
    [cfg.model]
  else
    Caravan.Caravan_error.raise_provider_failure
      ~provider:name ~status ~body:body_str ()

module Anthropic = struct
  type nonrec config = config
  let name = name
  let complete = complete
  let stream = stream
  let list_models = list_models
end

let make_provider
    ?(base_url = "https://api.anthropic.com/v1")
    ?(options = default_options)
    ?api_key
    ?(api_version = "2023-06-01")
    ?(enable_cache = true)
    ?(timeout = 120.)
    ~model
    () =
  let cfg = make_config ~base_url ~options ?api_key ~api_version ~enable_cache ~timeout ~model () in
  Provider ((module Anthropic), cfg)

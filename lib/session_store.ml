(** Pure-OCaml, type-safe multi-session persistence and BM25 full-text search. *)

open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type meta = {
  id            : string;
  title         : string;
  cwd           : string;
  provider      : string;
  model         : string;
  created_at    : float;
  updated_at    : float;
  message_count : int;
  turn_idx      : int;
} [@@deriving yojson]

let schema_version = 1

let default_dir () =
  match Sys.getenv_opt "CARAVAN_SESSIONS_DIR" with
  | Some d when String.trim d <> "" -> String.trim d
  | _ -> Filename.concat (Config.caravan_dir ()) "sessions"

let id_counter = ref 0

let generate_id () =
  incr id_counter;
  let now = Unix.gettimeofday () in
  let tm = Unix.localtime now in
  let mix =
    ((Unix.getpid () * 2654435761)
     lxor (int_of_float (now *. 1000.) * 40503)
     lxor (!id_counter * 65537))
    land 0xffff
  in
  Printf.sprintf "%04d%02d%02d-%02d%02d%02d-%04x"
    (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
    tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec mix

let is_id_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' -> true
  | _ -> false

let validate_id id =
  let len = String.length id in
  if len = 0 || len > 80 then
    Error "Invalid session id: must be 1..80 characters"
  else if String.to_seq id |> Seq.for_all is_id_char then
    Ok id
  else
    Error (Printf.sprintf "Invalid session id '%s': only [A-Za-z0-9_-] allowed" id)

let path_for ~dir id =
  Filename.concat dir (id ^ ".json")

let derive_title sess =
  let hist = Session.history sess in
  match
    List.find_opt
      (fun (m : Types.chat_message) ->
         m.role = Types.User && String.trim m.content <> "")
      hist
  with
  | None -> "(untitled session)"
  | Some m ->
    let first_line =
      let s = String.trim m.content in
      match String.index_opt s '\n' with
      | Some i -> String.trim (String.sub s 0 i)
      | None -> s
    in
    if String.length first_line <= 72 then first_line
    else String.sub first_line 0 69 ^ "..."

let write_atomic_0600 ~path content =
  let dir = Filename.dirname path in
  Config.mkdir_p dir;
  let tmp = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
  let wrote = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !wrote && Sys.file_exists tmp then
        (try Sys.remove tmp with _ -> ()))
    (fun () ->
       let oc = open_out_gen [Open_creat; Open_trunc; Open_wronly] 0o600 tmp in
       Fun.protect
         ~finally:(fun () -> close_out_noerr oc)
         (fun () ->
            output_string oc content;
            output_char oc '\n';
            flush oc);
       Unix.rename tmp path;
       wrote := true)

let read_envelope_meta path =
  try
    let json = Yojson.Safe.from_file path in
    let open Yojson.Safe.Util in
    match json |> member "meta" with
    | `Assoc _ as m -> Some (meta_of_yojson m)
    | _ -> None
  with _ -> None

let save ?dir ?id ?cwd ~provider_name sess =
  let dir = Option.value ~default:(default_dir ()) dir in
  let raw_id = Option.value ~default:(generate_id ()) id in
  match validate_id raw_id with
  | Error _ as e -> e
  | Ok id ->
    let path = path_for ~dir id in
    let now = Unix.gettimeofday () in
    let existing = if Sys.file_exists path then read_envelope_meta path else None in
    let created_at =
      match existing with Some m -> m.created_at | None -> now
    in
    let cwd =
      match cwd with
      | Some c -> c
      | None ->
        match existing with
        | Some m -> m.cwd
        | None -> (try Sys.getcwd () with _ -> ".")
    in
    let cfg = Session.config sess in
    let hist = Session.history sess in
    let meta = {
      id;
      title = derive_title sess;
      cwd;
      provider = provider_name;
      model = cfg.model;
      created_at;
      updated_at = now;
      message_count = List.length hist;
      turn_idx = Session.turn_idx sess;
    } in
    let envelope = `Assoc [
      ("version", `Int schema_version);
      ("meta",    yojson_of_meta meta);
      ("session", Session.export_json sess);
    ] in
    try
      write_atomic_0600 ~path (Yojson.Safe.pretty_to_string envelope);
      Ok meta
    with exn ->
      Error (Printf.sprintf "Failed to save session '%s': %s" id (Caravan_error.humanize exn))

let load ?dir ~provider ?tools id =
  let dir = Option.value ~default:(default_dir ()) dir in
  match validate_id id with
  | Error _ as e -> e
  | Ok id ->
    let path = path_for ~dir id in
    if not (Sys.file_exists path) then
      Error (Printf.sprintf "Session '%s' not found." id)
    else
      try
        let json = Yojson.Safe.from_file path in
        let open Yojson.Safe.Util in
        let meta = json |> member "meta" |> meta_of_yojson in
        let sess_json = json |> member "session" in
        match Session.of_json ~provider ?tools sess_json with
        | Ok sess -> Ok (meta, sess)
        | Error err -> Error err
      with exn ->
        Error (Printf.sprintf "Failed to load session '%s': %s" id (Caravan_error.humanize exn))

let list ?dir () =
  let dir = Option.value ~default:(default_dir ()) dir in
  if not (Sys.file_exists dir && Sys.is_directory dir) then []
  else
    let entries = try Sys.readdir dir |> Array.to_list with _ -> [] in
    entries
    |> List.filter (fun f -> Filename.check_suffix f ".json")
    |> List.filter_map (fun f -> read_envelope_meta (Filename.concat dir f))
    |> List.sort (fun a b -> Float.compare b.updated_at a.updated_at)

let delete ?dir id =
  let dir = Option.value ~default:(default_dir ()) dir in
  match validate_id id with
  | Error _ as e -> e
  | Ok id ->
    let path = path_for ~dir id in
    if not (Sys.file_exists path) then
      Error (Printf.sprintf "Session '%s' not found." id)
    else
      try Sys.remove path; Ok ()
      with exn -> Error (Caravan_error.humanize exn)

let fork ?dir ~provider ?tools ~source_id ?new_id () =
  match load ?dir ~provider ?tools source_id with
  | Error _ as e -> e
  | Ok (src_meta, sess) ->
    let id = Option.value ~default:(generate_id ()) new_id in
    match save ?dir ~id ~cwd:src_meta.cwd ~provider_name:src_meta.provider sess with
    | Ok meta -> Ok (meta, sess)
    | Error _ as e -> e

let format_age ?now ts =
  let now = match now with Some t -> t | None -> Unix.gettimeofday () in
  let dt = max 0.0 (now -. ts) in
  if dt < 60.0 then Printf.sprintf "%ds ago" (int_of_float dt)
  else if dt < 3600.0 then Printf.sprintf "%dm ago" (int_of_float (dt /. 60.0))
  else if dt < 86400.0 then Printf.sprintf "%dh ago" (int_of_float (dt /. 3600.0))
  else Printf.sprintf "%dd ago" (int_of_float (dt /. 86400.0))

(* ── Pure Functional BM25 Search Index ────────────────────────────────── *)

module Index = struct
  module StringMap = Map.Make (String)
  module StringSet = Set.Make (String)

  type doc = {
    meta   : meta;
    chunks : string list;
  }

  type hit = {
    meta          : meta;
    score         : float;
    snippet       : string;
    matched_terms : string list;
  }

  type indexed_doc = {
    doc    : doc;
    tf     : int StringMap.t;
    length : int;
  }

  type t = {
    docs  : indexed_doc array;
    df    : int StringMap.t;
    avgdl : float;
  }

  let stopwords =
    StringSet.of_list [
      "a"; "an"; "and"; "are"; "as"; "at"; "be"; "by"; "for"; "from";
      "in"; "is"; "it"; "of"; "on"; "or"; "that"; "the"; "this"; "to"; "with";
    ]

  let is_word_char = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
    | _ -> false

  let tokenize s =
    let lower = String.lowercase_ascii s in
    let len = String.length lower in
    let rec scan i acc =
      if i >= len then List.rev acc
      else if not (is_word_char lower.[i]) then scan (i + 1) acc
      else begin
        let j = ref i in
        while !j < len && is_word_char lower.[!j] do incr j done;
        let tok = String.sub lower i (!j - i) in
        let acc =
          if String.length tok >= 2 && not (StringSet.mem tok stopwords) then
            let acc = tok :: acc in
            (* Also split snake_case identifiers into sub-tokens *)
            if String.contains tok '_' then
              let parts =
                String.split_on_char '_' tok
                |> List.filter (fun p ->
                     String.length p >= 2 && not (StringSet.mem p stopwords))
              in
              List.rev_append parts acc
            else acc
          else acc
        in
        scan !j acc
      end
    in
    scan 0 []

  let build (docs : doc list) =
    let df_ref = ref StringMap.empty in
    let total_len = ref 0 in
    let arr =
      Array.of_list
        (List.map
           (fun (d : doc) ->
              let all_tokens =
                tokenize d.meta.title
                @ List.concat_map tokenize d.chunks
              in
              let len = List.length all_tokens in
              total_len := !total_len + len;
              let tf =
                List.fold_left
                  (fun m tok ->
                     let cur = Option.value ~default:0 (StringMap.find_opt tok m) in
                     StringMap.add tok (cur + 1) m)
                  StringMap.empty all_tokens
              in
              StringMap.iter
                (fun tok _ ->
                   let cur = Option.value ~default:0 (StringMap.find_opt tok !df_ref) in
                   df_ref := StringMap.add tok (cur + 1) !df_ref)
                tf;
              { doc = d; tf; length = len })
           docs)
    in
    let n = Array.length arr in
    let avgdl =
      if n = 0 then 1.0 else max 1.0 (float_of_int !total_len /. float_of_int n)
    in
    { docs = arr; df = !df_ref; avgdl }

  let contains_ci ~needle haystack =
    let n = String.length needle in
    let h = String.length haystack in
    if n = 0 || n > h then false
    else
      let nl = String.lowercase_ascii needle in
      let hl = String.lowercase_ascii haystack in
      let rec go i =
        if i + n > h then false
        else if String.sub hl i n = nl then true
        else go (i + 1)
      in
      go 0

  let find_first_pos_ci ~needle haystack =
    let n = String.length needle in
    let h = String.length haystack in
    if n = 0 || n > h then None
    else
      let nl = String.lowercase_ascii needle in
      let hl = String.lowercase_ascii haystack in
      let rec go i =
        if i + n > h then None
        else if String.sub hl i n = nl then Some i
        else go (i + 1)
      in
      go 0

  let collapse_ws s =
    let buf = Buffer.create (min 240 (String.length s)) in
    let prev_space = ref false in
    String.iter
      (fun c ->
         if c = '\n' || c = '\r' || c = '\t' || c = ' ' then begin
           if not !prev_space then begin
             Buffer.add_char buf ' ';
             prev_space := true
           end
         end else begin
           Buffer.add_char buf c;
           prev_space := false
         end)
      s;
    String.trim (Buffer.contents buf)

  let extract_snippet ~query ~terms chunks =
    let best_chunk =
      List.fold_left
        (fun best chunk ->
           let score =
             (if contains_ci ~needle:query chunk then 10 else 0)
             + List.fold_left
                 (fun acc t -> if contains_ci ~needle:t chunk then acc + 1 else acc)
                 0 terms
           in
           match best with
           | None -> Some (score, chunk)
           | Some (bs, _) when score > bs -> Some (score, chunk)
           | Some _ -> best)
        None chunks
    in
    match best_chunk with
    | None -> ""
    | Some (_, chunk) ->
      let flat = collapse_ws chunk in
      let max_len = 180 in
      if String.length flat <= max_len then flat
      else
        let anchor =
          match find_first_pos_ci ~needle:query flat with
          | Some p -> p
          | None ->
            List.find_map (fun t -> find_first_pos_ci ~needle:t flat) terms
            |> Option.value ~default:0
        in
        let start = max 0 (anchor - 50) in
        let avail = min max_len (String.length flat - start) in
        let prefix = if start > 0 then "..." else "" in
        let suffix = if start + avail < String.length flat then "..." else "" in
        prefix ^ String.sub flat start avail ^ suffix

  (* Standard Okapi BM25 parameters *)
  let k1 = 1.5
  let b  = 0.75

  let search ?(limit = 10) idx query =
    let q_trimmed = String.trim query in
    let q_terms =
      tokenize q_trimmed
      |> List.fold_left (fun acc t -> StringSet.add t acc) StringSet.empty
      |> StringSet.elements
    in
    if q_terms = [] || Array.length idx.docs = 0 then []
    else begin
      let n_docs = float_of_int (Array.length idx.docs) in
      let scored = ref [] in
      Array.iter
        (fun d ->
           let dl = float_of_int d.length in
           let score = ref 0.0 in
           let matched = ref [] in
           List.iter
             (fun term ->
                match StringMap.find_opt term d.tf with
                | None -> ()
                | Some tf_i ->
                  matched := term :: !matched;
                  let df_i = float_of_int (Option.value ~default:0 (StringMap.find_opt term idx.df)) in
                  let idf = log (((n_docs -. df_i +. 0.5) /. (df_i +. 0.5)) +. 1.0) in
                  let tf = float_of_int tf_i in
                  let denom = tf +. k1 *. (1.0 -. b +. b *. (dl /. idx.avgdl)) in
                  score := !score +. (idf *. (tf *. (k1 +. 1.0)) /. denom))
             q_terms;
           if !matched <> [] then begin
             let exact_bonus =
               if String.length q_trimmed >= 3
                  && (contains_ci ~needle:q_trimmed d.doc.meta.title
                      || List.exists (contains_ci ~needle:q_trimmed) d.doc.chunks)
               then 1.5
               else 0.0
             in
             let total_score = !score +. exact_bonus in
             let matched_terms = List.rev !matched in
             let snippet = extract_snippet ~query:q_trimmed ~terms:matched_terms d.doc.chunks in
             scored := { meta = d.doc.meta; score = total_score; snippet; matched_terms } :: !scored
           end)
        idx.docs;
      !scored
      |> List.sort (fun a b ->
           let c = Float.compare b.score a.score in
           if c <> 0 then c else Float.compare b.meta.updated_at a.meta.updated_at)
      |> List.filteri (fun i _ -> i < max 1 limit)
    end

  let load_doc path =
    try
      let json = Yojson.Safe.from_file path in
      let open Yojson.Safe.Util in
      let meta = json |> member "meta" |> meta_of_yojson in
      let history =
        match json |> member "session" |> member "history" with
        | `List l -> l
        | _ -> []
      in
      let chunks =
        List.filter_map
          (fun msg_json ->
             match Types.chat_message_of_json_result msg_json with
             | Ok m when m.role <> Types.System && String.trim m.content <> "" ->
               Some m.content
             | _ -> None)
          history
      in
      Some { meta; chunks }
    with _ -> None

  let search_store ?dir ?cwd_filter ?(limit = 10) query =
    let dir = Option.value ~default:(default_dir ()) dir in
    if not (Sys.file_exists dir && Sys.is_directory dir) then []
    else
      let entries = try Sys.readdir dir |> Array.to_list with _ -> [] in
      let docs =
        entries
        |> List.filter (fun f -> Filename.check_suffix f ".json")
        |> List.filter_map (fun f -> load_doc (Filename.concat dir f))
        |> List.filter (fun (d : doc) ->
             match cwd_filter with
             | None -> true
             | Some c -> d.meta.cwd = c)
      in
      let idx = build docs in
      search ~limit idx query
end

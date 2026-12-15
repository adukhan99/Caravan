(** Pure-OCaml turn checkpointing and filesystem rewind ([/rewind]). *)

type file_state =
  | Existed of { content : string; perm : int }
  | Absent

type checkpoint = {
  id        : int;
  label     : string;
  session   : Session.t;
  files     : (string * file_state) list;
  timestamp : float;
}

type t = {
  next_id     : int;
  checkpoints : checkpoint list; (** newest first *)
}

let empty = { next_id = 1; checkpoints = [] }

let length t = List.length t.checkpoints

let list t = t.checkpoints

let max_snapshot_bytes = 4 * 1024 * 1024

let snapshot_file path =
  if not (Sys.file_exists path) then Some Absent
  else if Sys.is_directory path then None
  else
    try
      let st = Unix.stat path in
      if st.Unix.st_size > max_snapshot_bytes then None
      else
        let ic = open_in_bin path in
        let content =
          Fun.protect
            ~finally:(fun () -> close_in_noerr ic)
            (fun () -> really_input_string ic (in_channel_length ic))
        in
        Some (Existed { content; perm = st.Unix.st_perm })
    with _ -> None

let target_path_of_tool ~tool_name ~args_json =
  match tool_name with
  | "edit_file" | "write_file" | "sed" | "touch" ->
    (try
       let json = Yojson.Safe.from_string args_json in
       match Yojson.Safe.Util.member "path" json with
       | `String p when String.trim p <> "" -> Some p
       | _ -> None
     with _ -> None)
  | _ -> None

let push ?(max_depth = 20) t ~label ~session ~files =
  let cp = {
    id = t.next_id;
    label;
    session;
    files;
    timestamp = Unix.gettimeofday ();
  } in
  let checkpoints =
    cp :: t.checkpoints
    |> List.filteri (fun i _ -> i < max 1 max_depth)
  in
  { next_id = t.next_id + 1; checkpoints }

let write_atomic ~path ~perm content =
  let dir = Filename.dirname path in
  if dir <> "" && dir <> "." && not (Sys.file_exists dir) then
    Config.mkdir_p dir;
  let base = Filename.basename path in
  let tmp = Printf.sprintf "%s/.%s.rewind.%d.tmp" dir base (Unix.getpid ()) in
  let wrote = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !wrote && Sys.file_exists tmp then
        (try Sys.remove tmp with _ -> ()))
    (fun () ->
       let fd = Unix.openfile tmp [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] perm in
       let oc = Unix.out_channel_of_descr fd in
       Fun.protect
         ~finally:(fun () -> close_out_noerr oc)
         (fun () ->
            output_string oc content;
            flush oc);
       Unix.rename tmp path;
       wrote := true)

let apply_file_state path = function
  | Existed { content; perm } ->
    write_atomic ~path ~perm content
  | Absent ->
    if Sys.file_exists path && not (Sys.is_directory path) then
      Sys.remove path

let restore_to t ~id =
  let rec split acc = function
    | [] -> None
    | cp :: rest when cp.id = id -> Some (List.rev (cp :: acc), cp, rest)
    | cp :: rest -> split (cp :: acc) rest
  in
  match split [] t.checkpoints with
  | None -> Error (Printf.sprintf "Checkpoint #%d not found." id)
  | Some (to_undo, target_cp, remaining) ->
    (* [to_undo] is ordered newest -> oldest (ending at [target_cp]).
       Replaying each checkpoint's pre-turn file states in this order
       converges every touched path to its exact pre-[target_cp] state. *)
    let restored_paths = ref [] in
    try
      List.iter
        (fun cp ->
           List.iter
             (fun (path, st) ->
                apply_file_state path st;
                if not (List.mem path !restored_paths) then
                  restored_paths := path :: !restored_paths)
             cp.files)
        to_undo;
      Ok ({ t with checkpoints = remaining }, target_cp.session, List.rev !restored_paths)
    with exn ->
      Error (Printf.sprintf "Rewind failed: %s" (Caravan_error.humanize exn))

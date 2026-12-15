(** Pure-OCaml turn checkpointing and filesystem rewind ([/rewind]).

    Pairs immutable {!Session.t} turn snapshots with pre-modification file
    states captured before mutating file tools execute, allowing atomic
    rollback of both conversation state and edited/created files. *)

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

type t

val empty : t

(** Number of stored checkpoints. *)
val length : t -> int

(** Checkpoints ordered newest-first. *)
val list : t -> checkpoint list

(** Capture the current on-disk state of [path]. Files larger than
    4 MiB are skipped ([None]) to keep memory bounded. *)
val snapshot_file : string -> file_state option

(** Extract the target file path for mutating file tools
    ([edit_file], [write_file], [sed], [touch]), or [None]. *)
val target_path_of_tool : tool_name:string -> args_json:string -> string option

(** Record a turn checkpoint. [files] holds pre-turn states of paths
    modified during the turn. Retains at most [max_depth] checkpoints
    (default [20]). *)
val push :
  ?max_depth:int ->
  t ->
  label:string ->
  session:Session.t ->
  files:(string * file_state) list ->
  t

(** Rewind both conversation state and modified files back to the state
    immediately {b before} checkpoint [id] ran. Replays file restorations
    from newest down to [id] inclusive and drops rewound checkpoints from
    the stack. Returns [(updated_stack, restored_session, restored_paths)]. *)
val restore_to :
  t ->
  id:int ->
  (t * Session.t * string list, string) result

(** Ephemeral Git worktree isolation for parallel write subagents.

    Runs [git] directly via [Unix.create_process] (argv array, zero shell
    interpolation) and cleans up detached worktrees via [Fun.protect]. *)

type t = {
  repo_root : string;
  path      : string;
}

(** Sanitize an arbitrary label into a safe directory-name component. *)
val sanitize_label : string -> string

(** Create a detached ephemeral git worktree of [repo_root] at [HEAD]. *)
val create : repo_root:string -> label:string -> unit -> (t, string) result

(** Summarize uncommitted changes inside [wt] ([git status --short] +
    [git diff --stat]). *)
val summary : t -> string

(** Force-remove the ephemeral worktree and prune metadata. *)
val remove : t -> (unit, string) result

(** Bracket: create a worktree, run [f wt], and always remove the worktree
    on exit (unless [keep = true]). *)
val with_worktree :
  ?keep:bool ->
  repo_root:string ->
  label:string ->
  (t -> 'a) ->
  ('a, string) result

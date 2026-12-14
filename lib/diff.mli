(** Pure-OCaml line diffing and unified diff formatting.

    Used by [Edit_file] to return verifiable diffs to both the model and
    terminal renderer, and reusable by checkpointing/rewind flows. *)

type op =
  | Equal  of string
  | Delete of string
  | Insert of string

type stats = {
  added   : int;
  removed : int;
}

type hunk = {
  old_start : int;
  old_count : int;
  new_start : int;
  new_count : int;
  ops       : op list;
}

(** Split text into logical lines, treating [""] as zero lines and
    stripping a single trailing ['\n'] (so ["a\nb\n"] has 2 lines). *)
val split_lines : string -> string array

(** Compute the line-level edit script transforming [before] into [after].
    Trims common prefix/suffix in O(N) before running exact LCS on the
    differing middle region (falling back to block replace only when the
    middle DP table would exceed its memory cap). *)
val diff_lines : string array -> string array -> op list

(** Group line edits into unified-diff hunks with [context] surrounding
    unchanged lines (default [3]). Returns [[]] when inputs are identical. *)
val hunks : ?context:int -> string -> string -> hunk list

(** Count inserted and deleted lines across a list of hunks. *)
val stats_of_hunks : hunk list -> stats

(** Format a standard unified diff (["--- ..."], ["+++ ..."], ["@@ ... @@"]).
    Returns [""] when [before = after]. *)
val unified :
  ?context:int ->
  ?old_label:string ->
  ?new_label:string ->
  string ->
  string ->
  string

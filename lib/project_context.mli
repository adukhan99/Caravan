(** Hierarchical project instruction discovery ([CARAVAN.md], [AGENTS.md],
    [CLAUDE.md]).

    Walks from the repository root (detected via [.git]) down to [cwd],
    optionally prepending global user instructions ([~/.caravan/CARAVAN.md]),
    deduplicating symlinks/identical files, and respecting a capability-scaled
    character budget so small-context models are never swamped. *)

type source = {
  path      : string;
  label     : string;
  content   : string;
  truncated : bool;
}

(** Ordered instruction filenames checked in each directory. *)
val instruction_filenames : string list

(** Recommended total instruction character budget for a given capability. *)
val budget_for_capability : Capability.t -> int

(** Locate the nearest ancestor directory containing [.git], or [None]. *)
val find_git_root : string -> string option

(** Discover instruction files in precedence order (outermost to innermost:
    optional global file, then repo root down to [cwd]). *)
val discover :
  ?include_global:bool ->
  ?global_path:string ->
  ?max_chars:int ->
  string ->
  source list

(** Render discovered instruction sources into a single system-prompt layer,
    or [None] when no instruction files are present. *)
val render : source list -> string option

(** Convenience wrapper: discover for [cwd] (default [Sys.getcwd ()]) using
    [budget_for_capability capability] and render into a prompt layer. *)
val load_layer :
  ?include_global:bool ->
  ?cwd:string ->
  Capability.t ->
  string option

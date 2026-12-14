(** Pure-OCaml glob compilation, [.gitignore] filtering, binary detection,
    and deterministic recursive directory walking.

    Shared by [Glob], [Grep], and future project/skill discovery so every
    filesystem search follows identical ignore and safety rules. *)

(** Directory names skipped by default when traversing repositories. *)
val default_ignored_dirs : string list

(** Compile a glob pattern ([*], [**], [?], [{a,b}], [[abc]]) into an
    anchored regular expression over slash-separated relative paths.

    - [*] matches any characters except ['/'].
    - [**/] matches zero or more directory segments (so ["**/*.ml"] matches
      both ["foo.ml"] and ["lib/tools/foo.ml"]).
    - [**] matches any characters including ['/'].
    - [?] matches any single character except ['/'].
    - [{a,b}] matches any comma-separated alternative. *)
val compile_glob : string -> Re.re

(** Match a slash-separated relative path against a glob pattern.
    Patterns without ['/'] (e.g. ["*.ml"]) match against either the full
    path or its basename, matching standard [ripgrep]/[.gitignore] UX. *)
val matches_glob : pattern:string -> string -> bool

(** Heuristic binary check: [true] if the prefix (up to 8192 bytes)
    contains a NUL byte. *)
val is_binary_bytes : string -> bool

(** Heuristic binary check on a file path (reads at most 8192 bytes). *)
val is_binary_file : string -> bool

(** A parsed [.gitignore]-style rule set. *)
type ignore_rules

(** Parse [.gitignore] lines into a rule set. *)
val parse_gitignore : string list -> ignore_rules

(** [is_ignored rules ~is_dir rel_path] returns [true] when [rel_path]
    (relative to the rule set's base directory, slash-separated) should be
    skipped. *)
val is_ignored : ignore_rules -> is_dir:bool -> string -> bool

(** Deterministic, [.gitignore]-aware recursive file walk under [root].
    Returns relative paths (slash-separated, sorted lexicographically)
    plus a boolean indicating whether traversal was capped at [max_files].

    - [include_hidden]: include dot-files/dot-dirs (default [false]).
    - [respect_gitignore]: apply [.gitignore] files found at [root] and
      in subdirectories (default [true]).
    - [max_files]: upper bound on returned files (default [10_000]). *)
val walk_files :
  ?include_hidden:bool ->
  ?respect_gitignore:bool ->
  ?max_files:int ->
  string ->
  string list * bool

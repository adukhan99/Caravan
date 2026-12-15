(** Curated, human-readable persistent memory ([MEMORY.md]).

    Maintains bounded bullet-list memory files at user scope
    ([~/.caravan/MEMORY.md], overridable via [$CARAVAN_MEMORY_DIR]) and
    project scope ([.caravan/MEMORY.md]), injected into {!System_prompt}
    so preferences, conventions, and hard-won facts survive across sessions. *)

type scope = User | Project

val scope_to_string : scope -> string

(** Path to the [MEMORY.md] file for [scope]. *)
val path_for : ?user_dir:string -> ?cwd:string -> scope -> string

(** Default character cap per memory file ([4000] chars). *)
val default_max_chars : int

(** Read all entries (bullet lines) from a memory file. *)
val read_entries : ?user_dir:string -> ?cwd:string -> scope -> string list

(** Append a deduplicated entry to [scope]'s [MEMORY.md] atomically,
    refusing additions that would exceed [max_chars]. *)
val add_entry :
  ?user_dir:string ->
  ?cwd:string ->
  ?max_chars:int ->
  scope ->
  string ->
  (string, string) result

(** Replace the unique entry containing [match_substr] with [replacement]. *)
val replace_entry :
  ?user_dir:string ->
  ?cwd:string ->
  ?max_chars:int ->
  scope ->
  match_substr:string ->
  replacement:string ->
  (string, string) result

(** Remove the unique entry containing [match_substr]. *)
val remove_entry :
  ?user_dir:string ->
  ?cwd:string ->
  scope ->
  match_substr:string ->
  (string, string) result

(** Load user and project memory files and render them into a single
    system-prompt layer, or [None] when both are empty. *)
val load_layer :
  ?user_dir:string ->
  ?cwd:string ->
  ?max_chars_per_scope:int ->
  unit ->
  string option

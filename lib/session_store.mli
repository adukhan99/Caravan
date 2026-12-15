(** Pure-OCaml, type-safe multi-session persistence and BM25 full-text search.

    Replaces single-file checkpointing with named, resumable, forkable
    sessions stored atomically as versioned JSON under
    [~/.caravan/sessions/] (or [$CARAVAN_SESSIONS_DIR]), paired with a
    pure functional Okapi BM25 inverted index — zero C bindings and zero
    raw SQL strings. *)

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

(** Default sessions directory: [$CARAVAN_SESSIONS_DIR] when set, else
    [~/.caravan/sessions]. *)
val default_dir : unit -> string

(** Generate a sortable, collision-resistant session ID
    ([YYYYMMDD-HHMMSS-<hex>]). *)
val generate_id : unit -> string

(** Validate a session ID (alphanumeric, ['-'], ['_'] only; rejects path
    separators and traversal). *)
val validate_id : string -> (string, string) result

(** Persist [sess] atomically under [id] (generating one if omitted).
    Preserves [created_at] when updating an existing session. *)
val save :
  ?dir:string ->
  ?id:string ->
  ?cwd:string ->
  provider_name:string ->
  Session.t ->
  (meta, string) result

(** Load a stored session and its metadata by ID. *)
val load :
  ?dir:string ->
  provider:Provider.packed_provider ->
  ?tools:Tool.packed_tool list ->
  string ->
  (meta * Session.t, string) result

(** List all stored session metadata, sorted newest-first ([updated_at]). *)
val list : ?dir:string -> unit -> meta list

(** Delete a stored session by ID. *)
val delete : ?dir:string -> string -> (unit, string) result

(** Fork an existing session into a fresh session ID, saving the clone
    immediately. *)
val fork :
  ?dir:string ->
  provider:Provider.packed_provider ->
  ?tools:Tool.packed_tool list ->
  source_id:string ->
  ?new_id:string ->
  unit ->
  (meta * Session.t, string) result

(** Format a short human-readable relative age (e.g. ["3m ago"], ["2d ago"]). *)
val format_age : ?now:float -> float -> string

(** Pure functional Okapi BM25 full-text search index over sessions. *)
module Index : sig
  type t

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

  (** Lowercase, split into alphanumeric tokens, and expand [snake_case]
      identifiers into both compound and component terms. *)
  val tokenize : string -> string list

  (** Build an immutable BM25 index over [docs]. *)
  val build : doc list -> t

  (** Rank matching documents for [query] using Okapi BM25 ([k1=1.5, b=0.75])
      plus an exact-phrase boost, returning up to [limit] hits (default [10]). *)
  val search : ?limit:int -> t -> string -> hit list

  (** Load all stored sessions in [dir] (ignoring system prompts so harness
      boilerplate does not pollute term frequencies) and run {!search}. *)
  val search_store :
    ?dir:string ->
    ?cwd_filter:string ->
    ?limit:int ->
    string ->
    hit list
end

(** Progressive-disclosure Skills system ([SKILL.md]).

    Skills live in [~/.caravan/skills/<name>/SKILL.md] (user scope) and
    [.caravan/skills/<name>/SKILL.md] (project scope; overrides user scope
    on name collision). Only a compact one-line-per-skill index is injected
    into the system prompt; the model loads full instructions on demand via
    [skill_load] and can author or refine skills via [skill_manage]. *)

type scope = User | Project

type skill = {
  name        : string;
  description : string;
  triggers    : string list;
  scope       : scope;
  path        : string;
  body        : string;
}

val scope_to_string : scope -> string

(** Validate a skill name (lowercase letters, digits, ['-'], ['_']; 1..64 chars). *)
val validate_name : string -> (string, string) result

(** User-global skills directory: [$CARAVAN_SKILLS_DIR] when set, else
    [~/.caravan/skills]. *)
val user_dir : unit -> string

(** Project-local skills directory relative to [cwd]: [<cwd>/.caravan/skills]. *)
val project_dir : ?cwd:string -> unit -> string

(** Parse a [SKILL.md] file with optional YAML-style [---] frontmatter. *)
val parse_markdown :
  default_name:string ->
  scope:scope ->
  path:string ->
  string ->
  skill

(** Render a [SKILL.md] document with YAML-style [---] frontmatter. *)
val format_markdown :
  name:string ->
  description:string ->
  ?triggers:string list ->
  body:string ->
  unit ->
  string

(** Discover all skills across user and project directories (project overrides
    user on collision), sorted alphabetically by name. *)
val discover : ?user_dir:string -> ?cwd:string -> unit -> skill list

(** Find a skill by exact name. *)
val find : ?user_dir:string -> ?cwd:string -> string -> skill option

(** Create or overwrite a skill atomically at [<dir>/<name>/SKILL.md]. *)
val save :
  ?user_dir:string ->
  ?cwd:string ->
  scope:scope ->
  name:string ->
  description:string ->
  ?triggers:string list ->
  body:string ->
  unit ->
  (skill, string) result

(** Remove a skill by name from the specified scope. *)
val delete :
  ?user_dir:string ->
  ?cwd:string ->
  scope:scope ->
  string ->
  (unit, string) result

(** Render the compact progressive-disclosure index for {!System_prompt},
    or [None] when no skills exist. *)
val render_index : skill list -> string option

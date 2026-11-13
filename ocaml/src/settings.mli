(** The settings of this browser (the ⚙ dialog), kept in localStorage as
    JSON ("texpresso.settings"): the place of the cursor in the preview,
    the preview on the left, Vim keys, the theme, crash reports, the topics
    open in the dialog, AI assistance (see ai.ml, which keeps the keys),
    the spelling. Their fields typed, in the order they came (the defaults,
    then those set: the order of the JSON kept), with those this version
    does not know (or of another type: then None) kept as they are. *)

(** AI assistance: on or off, the provider, the model chosen for each
    provider, the endpoint of a custom provider. *)
type ai = private {
  mutable enabled : bool option;
  mutable provider : Jstr.t option;
  mutable models : (Jstr.t * Jstr.t) list option;
  mutable url : Jstr.t option;
  mutable format : Jstr.t option;
  ai_fields : fields;
}

and fields

(** The spelling: a mode ("off", "browser", "custom"), or a boolean (the
    settings of former versions). *)
type spell = Spell_bool of bool | Spell_mode of Jstr.t

type t = private {
  mutable cursor : bool option;     (** the cursor shown in the preview (None: null, not set) *)
  mutable swap : bool option;       (** the preview on the left *)
  mutable vim : bool option;
  mutable theme : Jstr.t option;    (** "auto" (the system's), "light", "dark" *)
  mutable dark_pages : bool option; (** the theme applies to the pages *)
  mutable crashes : bool option;    (** crash reports sent *)
  mutable low_power : bool option;
  mutable open_ : Jstr.t list option;  (** the topics open in the dialog *)
  mutable ai : ai option;
  mutable predict : bool option;    (** typing shown at the cursor (None: not set) *)
  mutable justify : bool option;    (** typing shown keeps the width of its line (None: not set) *)
  mutable spell : spell option;
  mutable spell_auto : bool option; (** the languages of the document *)
  mutable spell_langs : Jstr.t list option;  (** the dictionaries chosen *)
  fields : fields;
}

val load : provider:Jstr.t -> t
(** The defaults (AI with this provider), and what localStorage keeps
    ([Object.assign]); the defaults when it keeps nothing or no JSON. *)

val save : t -> unit
(** Into localStorage (nothing when it fails). *)

val live : t -> Json_value.t
(** As an object read and written by the console (texpresso.settings):
    its fields set as [o.k = x] would. *)

val ai_or_new : t -> ai
(** The settings of AI assistance; new ones, empty, if those kept are not
    an object (as a field set). *)

val ai_json : ai option -> Json_value.t
(** The settings of AI assistance as JSON (undefined for None), for
    {!Ai.settings_config} *)

(** {1 Changes} (as [o.k = x]: a field set the first time comes last) *)

val set_cursor : t -> bool -> unit
val set_predict : t -> bool -> unit
val set_justify : t -> bool -> unit
val set_swap : t -> bool -> unit
val set_vim : t -> bool -> unit
val set_spell : t -> Jstr.t -> unit
val set_spell_auto : t -> bool -> unit
val set_spell_langs : t -> Jstr.t list -> unit
val set_crashes : t -> bool -> unit
val set_low_power : t -> bool -> unit
val set_theme : t -> Jstr.t -> unit
val set_dark_pages : t -> bool -> unit
val set_open : t -> Jstr.t list -> unit

val set_ai_enabled : ai -> bool -> unit
val set_ai_provider : ai -> Jstr.t -> unit
val set_ai_models : ai -> (Jstr.t * Jstr.t) list -> unit
val set_ai_url : ai -> Jstr.t -> unit
val set_ai_format : ai -> Jstr.t -> unit

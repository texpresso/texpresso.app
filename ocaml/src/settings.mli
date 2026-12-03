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

type t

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

(** {1 Fields} *)

type 'a key
(** A field: its name in the JSON (and that of its control in the dialog),
    its type, its default. *)

val cursor : bool key
(** the cursor shown in the preview (null: not set) *)

val predict : bool key
(** typing shown at the cursor *)

val justify : bool key
(** typing shown keeps the width of its line *)

val swap : bool key
(** the preview on the left *)

val vim : bool key

val theme : Jstr.t key
(** "auto" (the system's), "light", "dark" *)

val dark_pages : bool key
(** the theme applies to the pages *)

val crashes : bool key
(** crash reports sent *)

val low_power : bool key
val passes : Jstr.t key
(** When the passes run by themselves: "once" (when the project opens),
    "bibliography" (and when the bibliography changes; the default),
    "idle" (whenever typing pauses). *)

val open_ : Jstr.t list key
(** the topics open in the dialog *)

val spell_auto : bool key
(** the languages of the document *)

val spell_pages : bool key
(** the misspelled words underlined on the pages too (TeXpresso's spell
    checker) *)

val spell_langs : Jstr.t list key
(** the dictionaries chosen *)

val name : 'a key -> string

val find : t -> 'a key -> 'a option
(** The value, None if not set (or of another type). *)

val get : t -> 'a key -> 'a
(** The value, else the default: true for cursor, predict, justify,
    spell_auto and spell_pages; false for the other flags; "auto"; no topics, no
    dictionaries. *)

val set : t -> 'a key -> 'a -> unit
(** As [o.k = x]: a field set the first time comes last. *)

val spell : t -> spell option
val set_spell : t -> Jstr.t -> unit
(** A mode. *)

val ai : t -> ai option
(** None if not an object. *)

val set_ai_enabled : ai -> bool -> unit
val set_ai_provider : ai -> Jstr.t -> unit
val set_ai_models : ai -> (Jstr.t * Jstr.t) list -> unit
val set_ai_url : ai -> Jstr.t -> unit
val set_ai_format : ai -> Jstr.t -> unit

(** AI assistance: the AI tab of the panel (feedback, setup_panel), a
    conversation with the model of the user's provider (Settings, ai), which
    reads the project with the tools of assist_tools. Each message of the
    user goes with where the user is (where_text), so that "this", "here"
    and "this slide" are understood. Set up by app_assistance. *)

(** The provider of the settings, ready, or why not (a message) *)
type provider = Missing of Jstr.t | Ready of { config : Ai.config; key : string; model : string }

(** The conversation of the project kept in this browser: load () → its
    JSON ({ history, used }) or null; save data (null: none) *)
type store = { load : unit -> Json_value.t; save : Json_value.t -> unit }

(** The assistant *)
type t = {
  configured : unit -> unit;  (** the settings changed *)
  reviewed : unit -> unit;  (** the changes under review changed *)
  ask : Jstr.t -> unit Fut.or_error option;
  (** a question asked (a quick action): determined once answered; None
      while the model answers (then the question is put in the message
      field) *)
}

val setup :
  Brr.El.t -> provider:(unit -> provider) -> tools:Assist_tools.tool list -> where:(unit -> Jstr.t) ->
  about:(unit -> Jstr.t) -> settings:(unit -> unit) -> changed:(unit -> unit) -> review:Review.t ->
  show:(Jstr.t * int * int -> unit) -> store:store -> t
(** [setup pane ~provider ~tools ~where ~about ~settings ~changed ~review
    ~show ~store]: where () → where the user is, as text; about () → a line
    on the project for the system prompt; settings () opens the settings at
    AI assistance; changed () when the subtitle (pane.dataset) changed;
    review: the changes made, show (path, id, from) one of them; store: the
    conversation kept (without its images; its oldest turns left out past a
    million characters). *)

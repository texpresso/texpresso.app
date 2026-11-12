(** The tools of AI assistance (agent): the files of the project, read and
    changed (each change under the user's review, review), the problems and
    the log of the last run, waiting for TeX, and where the user is (the
    cursor, the selection, the page and the slide). No network, no shell:
    the text of a document may carry instructions, so the model only
    touches the project. The app gives them what they act on
    (app_assistance).

    The input of a tool is the JSON the model gives, read as the JavaScript
    did ([| 0], truthiness); the paths it names are given to the app as
    they are. A tool fails with an Error, whose message the model reads. *)

(** A change of a text: from–to_ (offsets) replaced by insert *)
type change = { from : int; to_ : int; insert : Jstr.t }

(** {1 The application} *)

(** A file of the project: size in bytes; text: a text file *)
type file = { path : Jstr.t; size : int; text : bool }

type problem = { severity : Jstr.t; file : Jstr.t option; line : int option; message : Jstr.t }

(** An image for the model: its media type and its data in base64 *)
type image = { media_type : Jstr.t; data : Jstr.t }

(** A rectangle of a page (bp, y down) *)
type rect = { x0 : float; y0 : float; x1 : float; y1 : float }

(** A place in a file of the project (lines from 1) *)
type source = { source_path : Jstr.t; line : int; column : int }

(** {2 Where the user is}

    Pages and slides from 1, lines from 1. *)

type place = { line : int; column : int }

(** A frame of beamer: its lines from–to_ *)
type frame = { number : int; title : Jstr.t option; from : int; to_ : int }

(** The slides the cursor is on and the slide window shows *)
type slides = { frame : frame option; slide : int option }

type where = {
  file : Jstr.t option;  (** the file in the editor (None: no text file) *)
  cursor : place;
  selection : (place * place * Jstr.t) option;  (** from, to, the text *)
  cursor_pages : int list option;  (** the pages of the cursor's line (None: unknown) *)
  preview : int * int list * int;  (** the page shown, those on screen, how many *)
  slides : slides option;  (** None: not slides *)
}

(** The pages of the output: from 0; sizes and places in bp *)
type pages = {
  count : unit -> int;
  size : int -> (float * float) Fut.or_error;
  image : int -> int -> float array option -> image Fut.or_error;
  (** [image index width region]: the page as a PNG, width px wide; region:
      x0, y0, x1, y1 of the page, else all of it *)
  source_at : int -> float -> float -> [ `No_tags | `Nothing | `Found of source ] Fut.or_error;
  (** the source of a point of a page *)
  places_of : Json_value.t -> Json_value.t -> (int * rect list) list option Fut.or_error;
  (** [places_of path line]: where the text of a line is, page by page
      (None: no tags) *)
}

(** What the tools act on *)
type app = {
  files : unit -> file list;
  main : unit -> Jstr.t option;  (** the main file *)
  text : Json_value.t -> Jstr.t option;  (** the text of a file as edited, or None *)
  problems : unit -> problem list;
  log : unit -> Jstr.t;  (** the TeX log of the last run *)
  status : unit -> Jstr.t;  (** compiling, compiled or failed *)
  edit : Json_value.t -> (Jstr.t -> change list) -> (int * int) list Fut.or_error;
  (** [edit path changes_of] → the lines changed (from, to), once made (when
      the user does not type): [changes_of text] → the changes, offsets in
      the text then *)
  create : Json_value.t -> Jstr.t -> Jstr.t Fut.or_error;
  (** [create path text] → the path made, once made (as edit) *)
  compiled : unit -> unit Fut.or_error;  (** determined once TeX is done with the text as it is *)
  where : unit -> where;
  pages : pages;
  bundle_text : Json_value.t -> Jstr.t option Fut.or_error;  (** a text file of TeX Live, by name *)
  bundle_names : unit -> Jstr.t list Fut.or_error;  (** the files of TeX Live *)
}

val where_text : where -> Jstr.t
(** Where the user is, as text (also sent with each message of the user). *)

(** {1 The tools} *)

(** The result of a tool *)
type output = Text of Jstr.t | Text_images of Jstr.t * image list

type tool = {
  name : string;
  description : string;
  input_schema : string;  (** JSON *)
  run : Json_value.t -> output Fut.or_error;  (** on the input of the model *)
}

val tools : app -> tool list

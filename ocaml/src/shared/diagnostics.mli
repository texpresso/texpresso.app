(** The problems of a compilation, for the problems pane (app_problems.ml),
    the status and the assistant:

    - errors and some warnings come from the diagnostics channel of the
      engine (CHAN_DIAG in rmain.c): records 'E' or 'W', "#N#" (an error
      the clock recorded), "file:line:column: message", '\0';
    - LaTeX, package and class warnings, and bad boxes, are found in the
      log. Their file is the innermost one open at that point: TeX prints
      "(name" when it opens a file and ")" when it closes it. *)

type severity = Error | Warning | Info

(** "error", "warning" or "info". *)
val severity_name : severity -> string

(** A problem; file, line and column None when unknown. Those of the log
    have no column nor error (undefined in JavaScript, null for those of
    the diagnostics): [of_log]. *)
type problem = {
  severity : severity;
  file : Jstr.t option;
  line : int option;
  column : int option;      (** in bytes from 1, where the engine places an error *)
  mutable message : Jstr.t;
  error : int option;       (** the index of an error in the clock of the engine (its trace) *)
  of_log : bool;
}

(** The warnings of the text of a log. *)
val parse_log : Jstr.t -> problem list

(** The problems of the bytes of the diagnostics channel. *)
val parse_diagnostics : Brr.Tarray.uint8 -> problem list

(** As JavaScript prints a field of a problem: null, undefined (of_log) or
    the number. *)
val field_text : bool -> int option -> string

(** [collect_problems diag log fatal]: the problems of the diagnostics
    channel and of the log, and the fatal error of the engine if no other
    error, without duplicates, numbered, errors first, then warnings and
    bad boxes, in order of position. *)
val collect_problems : Brr.Tarray.uint8 -> Jstr.t -> Jstr.t option -> (int * problem) list

(** [order problems fatal]: as {!collect_problems}, of problems parsed. *)
val order : problem list -> Jstr.t option -> (int * problem) list

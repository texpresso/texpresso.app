(** highlight.js (vendor/highlight), loaded as a script: its global
    [hljs], the languages it has, and the tree of scopes it makes of a
    code. *)

type t
(** [hljs] *)

val get : unit -> t
(** The global [hljs] (once its script ran). *)

val has_language : t -> Jstr.t -> bool
(** Whether [hljs.getLanguage(name)] (a language registered). *)

(** A node of the tree of a highlight: text, or a scope (its name, None if
    it has none) and its children. *)
type node = Text of Jstr.t | Scope of { scope : string option; children : node list }

val highlight : t -> Jstr.t -> language:Jstr.t -> node
(** The root of the tree of [hljs.highlight(code, { language,
    ignoreIllegals: true })] (its _emitter.rootNode). *)

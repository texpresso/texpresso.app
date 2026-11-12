(** A project committed to a GitHub repository and pulled from it, on
    demand (not as it changes, like sync.ml: a commit is a step of its
    own), and the GitHub account of this browser, for app_github.ml.

    The link of a repository ([{ repo: 'owner/name', branch, dir, head,
    tree, base, prefer }]) is kept with the project
    (Project.set_state ("github:" ^ id)). dir: the folder of the
    repository the project is ("" for all of it). head: the commit last
    pulled or made (null before the first), tree its tree. base: path (in
    the project) → [{ sha, mode? }] of the files of head, sha their git
    blob SHA-1: computed here for the project's files too, a file has
    changed when its sha has.

    A pull takes what changed in the repository since head; a file changed
    on both sides, the repository's (the project's saved next to it as
    NAME.conflict.EXT, in the project only); on the first pull, link.prefer
    ("folder" or "project") decides, with no copy. A commit sends what
    changed in the project as one commit, after a pull if the branch moved
    (with a conflict: no commit, to resolve first).

    Access is a personal access token (fine-grained: Contents read and
    write, on the repositories of the projects), kept in this browser, for
    all its projects. The errors: GitHubError, an Error with status
    (Js_exn.status). *)

(** {1 The account} *)

val connect : Jstr.t -> Jstr.t Fut.or_error
(** [connect token]: the token (a personal access token) checked, then
    kept: the login of its user. *)

val connected : unit -> bool Fut.or_error

val login : unit -> Jstr.t option Fut.or_error
(** The login of the account, if any. *)

val disconnect : unit -> unit Fut.or_error
(** Forget the token. *)

(** {1 Repositories} *)

(** A repository: owner/name, its default branch *)
type repo = { name : Jstr.t; branch : Jstr.t }

val repos : unit -> repo list Fut.or_error
(** The repositories the token reaches, last pushed first. *)

(** A repository: owner/name, its default branch, whether the token may
    push to it *)
type repo_info = { full_name : Jstr.t; default_branch : Jstr.t; push : bool }

val repo_info : Jstr.t -> repo_info Fut.or_error
(** Of "owner/name". *)

val branches : Jstr.t -> Jstr.t list Fut.or_error
(** The names of the branches of a repository. *)

val head : Jstr.t -> Jstr.t -> Jstr.t option Fut.or_error
(** [head repo branch]: the commit at the head of a branch, or None (no
    such branch; an empty repository). *)

val create_branch : Jstr.t -> Jstr.t -> Jstr.t -> unit Fut.or_error
(** [create_branch repo branch sha]: a new branch, at the commit sha. *)

(** {1 The repository of a project} *)

type t
(** A project and its link. *)

val make : Project.t -> Brr.Json.t -> Sync.hooks -> t
(** [make project link hooks]: link as stored (JSON, see above); hooks as
    those of sync.ml: before, apply, remove_paths. *)

val where : t -> Jstr.t
(** "owner/name/dir (branch)", in sentences. *)

(** A file of a commit. *)
type entry = { sha : Jstr.t; mode : Jstr.t }

val list : t -> Jstr.t -> (Jstr.t * (Jstr.t * entry) list) Fut.or_error
(** [list repo commit]: the tree of a commit, and its files under dir that
    are synced (path in the project, entry), in the order of the tree. *)

(** A change of the project since head. *)
type change = {
  path : Jstr.t;
  kind : string;  (** "added", "modified" or "deleted" *)
  data : Brr.Tarray.uint8 option;
}

val changes : t -> change list Fut.or_error

val behind : t -> bool Fut.or_error
(** Whether the branch moved since the last pull or commit. *)

(** What a pull did: files written, removed, and in conflict. *)
type pulled = { applied : int; removed : int; conflicts : int }

val pull : t -> pulled Fut.or_error

val commit : t -> Jstr.t -> (Jstr.t option * int * pulled option) Fut.or_error
(** [commit repo message]: the project's changes as one commit on the
    branch (pulled first if it moved; a conflict then: no commit): the sha
    of the commit (None: none made), the number of files, the pull. *)

(** {1 For the other modules} *)

val js_compare : Jstr.t -> Jstr.t -> int
(** The order of [<] on strings of JavaScript (UTF-16 units). *)

(** fetch, as it is when called: [globalThis.fetch] looked up at each
    call, unlike {!Brr_io.Fetch.url}, which keeps the one of the page's
    load (a fetch replaced later, by a test or an extension, would be
    missed). *)

val url : Jstr.t -> Brr_io.Fetch.Response.t Fut.or_error
(** [fetch(url)]; a synchronous throw, as an error. *)

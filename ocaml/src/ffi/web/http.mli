(** fetch, as window.fetch is at each call (Brr_io.Fetch.url takes it once,
    as the page loads: a page or a test may replace it after), with a
    request of plain values. The answer: Brr_io.Fetch.Response. *)

val fetch :
  ?meth:string -> ?headers:(string * string) list -> ?cache:string -> ?body:Jstr.t ->
  ?signal:Brr.Abort.Signal.t -> Jstr.t -> Brr_io.Fetch.Response.t Fut.or_error
(** [fetch(url, { method, signal, headers, cache, body })] (the headers an
    object); what it throws at once, as an error too. *)

val json : Brr_io.Fetch.Response.t -> Json_value.t Fut.or_error
(** [response.json()] *)

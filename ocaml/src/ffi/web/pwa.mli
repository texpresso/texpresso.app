(** The page as an installable app: its service worker (offline), the
    links the system opens in it (launchQueue), the offer to install it
    (beforeinstallprompt). *)

val register_service_worker : string -> on_error:(Js_error.t -> unit) -> unit
(** [navigator.serviceWorker.register(path)], nothing when the browser has
    no service workers; [on_error] if it fails. *)

val isolate_once : string -> bool
(** Without JSPI: the page reloaded once (per tab) when the service worker
    [path] (registered here if need be) controls it, as it adds the
    headers of a cross-origin isolated page (sw.js). false: no service
    worker, or tried already (the page stays as it is). *)

val on_launch : (Jstr.t option -> unit) -> unit
(** [launchQueue.setConsumer]: [f url] for each launch (url: its
    targetURL, if any), nothing when the browser has no launchQueue. *)

type offer
(** The offer to install the app (a BeforeInstallPromptEvent) *)

val on_offer : (offer -> unit) -> unit
(** [f offer] at each beforeinstallprompt of the window, the browser's own
    offer prevented. *)

val prompt : offer option -> unit Fut.or_error
(** [Promise.resolve(offer?.prompt())]: the offer shown (an exception of
    prompt raised). *)

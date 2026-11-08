(** Runs {!Imgur.Request.t} calls with [cohttp-lwt-unix].

    HTTPS needs a TLS backend for conduit. The [imgur] opam package depends on
    [tls-lwt] for this. *)

val run :
  Imgur.Connection.t -> 'a Imgur.Request.t -> ('a, Imgur.error) result Lwt.t
(** [run conn r] sends [r] and parses the response. Network failures surface as
    Lwt exceptions. *)

val transport : Imgur.Http.request -> Imgur.Http.response Lwt.t
(** Sends a request with [Cohttp_lwt_unix.Client.call]. *)

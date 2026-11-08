(** A {!Imgur.Connection.transport} backed by [cohttp-lwt-unix].

    HTTPS needs a TLS backend for conduit. The [imgur] opam package depends on
    [tls-lwt] for this. *)

val transport : Imgur.Connection.transport
(** Sends a request with [Cohttp_lwt_unix.Client.call]. *)

val load_file : string -> string
(** Returns the entire contents of a file (absolute or relative path) as a
    string *)

(** Abstraction for interfacing with Cohttp to perform Imgur API REST calls *)
module Connection : sig
  type meth = [ `GET | `POST | `PUT | `DELETE ]

  type request = {
    meth : meth;
    uri : Uri.t;
    headers : Cohttp.Header.t;
    body : string;
  }
  (** An HTTP request as handed to a {!transport} *)

  type response = { status : int; body : string }
  (** An HTTP response as returned by a {!transport} *)

  type transport = request -> response Lwt.t
  (** Sends a request and returns the response. Swap this out to use a different
      HTTP client or to mock requests in tests. *)

  type t
  (** Connection context *)

  val imgur_api_version : string
  (** The current Imgur API version *)

  val cohttp_transport : transport
  (** The default transport, backed by [cohttp-lwt-unix] *)

  val make : ?transport:transport -> string option -> t
  (** Builds a connection context from a client ID. If [None], the client ID is
      read from the [IMGUR_KEY] environment variable. *)

  val make_request :
    string ->
    bool ->
    ?data:string ->
    ?meth:meth ->
    ?expect:int ->
    t ->
    Yojson.Basic.t Lwt.t
  (** Wrapper for sending HTTP requests and returning JSON *)
end

(** Abstraction for uploading image files *)
module Image : sig
  val upload : string -> ?anon:bool -> Connection.t -> Yojson.Basic.t Lwt.t
  (** Upload image data to Imgur *)

  val upload_path : string -> ?anon:bool -> Connection.t -> Yojson.Basic.t Lwt.t
  (** Upload image file to Imgur *)

  val upload_url : string -> ?anon:bool -> Connection.t -> Yojson.Basic.t Lwt.t
  (** Upload image URL to Imgur *)

  val delete : string -> Connection.t -> Yojson.Basic.t Lwt.t
  (** Delete image from Imgur (must be authenticated) *)

  val favorite : string -> Connection.t -> Yojson.Basic.t Lwt.t
  (** Favorite image on Imgur (must be authenticated) *)
end

module Conversation : sig end
module Notifications : sig end
module Meme : sig end
module Gallery : sig end
module Comment : sig end
module Album : sig end
module Account : sig end
module Search : sig end

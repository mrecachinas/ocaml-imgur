(** OCaml bindings for the {{:https://apidocs.imgur.com/} Imgur API} (v3).

    The library builds requests and decodes responses, but doesn't send anything
    itself. HTTP goes through a {!Connection.transport} function, so you can use
    any client. [Imgur_unix.transport] (in the [imgur.unix] library) is a
    ready-made one backed by [cohttp-lwt-unix].

    {[
    let upload path =
      let conn =
        Imgur.Connection.make ~transport:Imgur_unix.transport
          (`Client_id "YOUR_CLIENT_ID")
      in
      Lwt.map
        (function
          | Ok (img : Imgur.Image.t) -> print_endline img.link
          | Error e -> prerr_endline (Imgur.error_to_string e))
        (Imgur.Image.upload_path path conn)
    ]} *)

type auth = [ `Client_id of string | `Bearer of string ]
(** How requests are authenticated.

    - [`Client_id id] sends [Authorization: Client-ID id]. This is enough for
      anonymous uploads and for public reads.
    - [`Bearer token] sends [Authorization: Bearer token] with an OAuth 2 access
      token. Use this for anything that acts on a user's account. *)

type error =
  [ `Http of int * string
    (** The response had an unexpected status and no recognisable Imgur error
        body. Carries the status and the raw body. *)
  | `Api of int * string
    (** Imgur reported an error. Carries the HTTP status and Imgur's message. *)
  | `Json of string
    (** The response had the expected status but couldn't be parsed or decoded.
    *) ]
(** Errors returned by API calls. Failures inside the transport itself (for
    example DNS or TLS errors) are not caught, and surface as Lwt exceptions. *)

val error_to_string : error -> string
(** A human-readable description of an error. *)

val pp_error : Format.formatter -> error -> unit
(** Pretty-printer for {!error}. *)

(** Connection settings and the low-level request function. *)
module Connection : sig
  type meth = [ `GET | `POST | `PUT | `DELETE ]

  type request = {
    meth : meth;
    uri : Uri.t;
    headers : (string * string) list;
    body : string;  (** Empty when the request has no body. *)
  }
  (** An HTTP request as handed to a {!transport}. *)

  type response = { status : int; body : string }
  (** An HTTP response as returned by a {!transport}. *)

  type transport = request -> response Lwt.t
  (** Sends a request and returns the response. Swap this out to use a different
      HTTP client or to mock requests in tests. *)

  type body = { content_type : string; contents : string }
  (** A request body and its [Content-Type]. *)

  type t
  (** Connection context. *)

  val imgur_api_version : string
  (** The Imgur API version used in request URLs. *)

  val make : ?user_agent:string -> transport:transport -> auth -> t
  (** [make ~transport auth] builds a connection context. [user_agent] defaults
      to ["ocaml-imgur"]. *)

  val json_body : Yojson.Safe.t -> body
  (** A JSON request body. *)

  val make_request :
    ?meth:meth ->
    ?body:body ->
    ?expect:int ->
    string ->
    t ->
    (Yojson.Safe.t, error) result Lwt.t
  (** [make_request endpoint conn] sends a request to [endpoint] (relative to
      the API root, for example ["image/abc"]) and returns the parsed JSON
      response.

      [meth] defaults to [`GET]. [Content-Type] is only sent when there is a
      [body]. The call fails unless the status is [expect] (default [200]) and
      the body is JSON without ["success": false]. *)

  val decode_data : (Yojson.Safe.t -> 'a) -> Yojson.Safe.t -> ('a, error) result
  (** [decode_data f json] applies [f] to the ["data"] field of an Imgur
      response. A missing ["data"] field, and the exceptions [f] raises for
      malformed input ([Of_yojson_error] from [ppx_yojson_conv],
      [Yojson.Safe.Util.Type_error], [Failure], [Invalid_argument] and
      [Not_found]), are returned as [`Json]. Other exceptions propagate. *)
end

(** Image upload and management. *)
module Image : sig
  type t = {
    id : string;
    title : string option;
    description : string option;
    datetime : int;  (** Upload time, in seconds since the Unix epoch. *)
    mime_type : string;  (** The ["type"] field, e.g. ["image/gif"]. *)
    animated : bool;
    width : int;
    height : int;
    size : int;  (** Size in bytes. *)
    views : int;
    deletehash : string option;
        (** Present for images you uploaded. Use it to {!delete} anonymous
            uploads. *)
    name : string option;
    link : string;  (** Direct link to the image. *)
    mp4 : string option;
    gifv : string option;
    favorite : bool;
    nsfw : bool option;
  }
  (** An image, as returned by Imgur. Unknown fields are ignored.

      Integer fields use OCaml's native [int], so decoding assumes a 64-bit
      platform. On 32-bit targets, current timestamps overflow [int]. *)

  val t_of_yojson : Yojson.Safe.t -> t
  val yojson_of_t : t -> Yojson.Safe.t

  val upload :
    ?filename:string -> string -> Connection.t -> (t, error) result Lwt.t
  (** [upload data conn] uploads raw image bytes as [multipart/form-data]. With
      [`Client_id] auth the upload is anonymous. With [`Bearer] auth it's added
      to the user's account. [filename] defaults to ["image"]. *)

  val upload_path : string -> Connection.t -> (t, error) result Lwt.t
  (** [upload_path path conn] reads [path] and uploads it like {!upload}. Raises
      [Sys_error] if the file can't be read. *)

  val upload_url : string -> Connection.t -> (t, error) result Lwt.t
  (** [upload_url url conn] asks Imgur to fetch and store the image at [url]. *)

  val delete : string -> Connection.t -> (unit, error) result Lwt.t
  (** [delete id conn] deletes an image. Pass the image's [deletehash] to delete
      an anonymous upload (any auth works), or its [id] with [`Bearer] auth to
      delete an image on the user's account. Succeeds only when Imgur
      acknowledges the deletion with ["data": true]. Any other ["data"] value is
      a [`Json] error. *)

  val favorite :
    string ->
    Connection.t ->
    ([ `Favorited | `Unfavorited ], error) result Lwt.t
  (** [favorite id conn] toggles the favorite flag on an image and returns the
      new state. Requires [`Bearer] auth. *)
end

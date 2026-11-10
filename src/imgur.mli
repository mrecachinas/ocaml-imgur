(** OCaml bindings for the {{:https://apidocs.imgur.com/} Imgur API} (v3).

    The core library does no network I/O. An API call is a value of type
    {!Request.t}, which you can turn into an HTTP request with
    {!Request.to_http} and decode a response for with {!Request.parse}.
    [Imgur_unix.run] (in the [imgur.unix] library) does both over
    [cohttp-lwt-unix].

    {[
    let upload path =
      let conn = Imgur.Connection.make (`Client_id "YOUR_CLIENT_ID") in
      Lwt.map
        (function
          | Ok (img : Imgur.Image.t) -> print_endline img.link
          | Error e -> prerr_endline (Imgur.error_to_string e))
        (Imgur_unix.run conn (Imgur.Image.upload_path path))
    ]}

    To use another HTTP client or concurrency library, send
    [Request.to_http conn r] yourself and pass the response to
    [Request.parse r]. *)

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
(** Errors returned by API calls. Failures in sending the request (for example
    DNS or TLS errors) are up to the HTTP client, and aren't represented here.
*)

val error_to_string : error -> string
(** A human-readable description of an error. *)

val pp_error : Format.formatter -> error -> unit
(** Pretty-printer for {!error}. *)

(** Plain HTTP requests and responses. *)
module Http : sig
  type meth = [ `GET | `POST | `PUT | `DELETE ]

  type request = {
    meth : meth;
    uri : Uri.t;
    headers : (string * string) list;
    body : string;  (** Empty when the request has no body. *)
  }

  type response = { status : int; body : string }
end

(** Credentials and client settings. *)
module Connection : sig
  type t

  val imgur_api_version : string
  (** The Imgur API version used in request URLs. *)

  val make : ?user_agent:string -> auth -> t
  (** [make auth] builds a connection. [user_agent] defaults to ["ocaml-imgur"].
  *)
end

(** API calls as values. *)
module Request : sig
  type 'a t
  (** An API call that produces an ['a] when it succeeds. *)

  type body = { content_type : string; contents : string }
  (** A request body and its [Content-Type]. *)

  val json_body : Yojson.Safe.t -> body
  (** A JSON request body. *)

  val form_body : (string * string) list -> body
  (** A URL-encoded form body. *)

  val make :
    ?meth:Http.meth -> ?body:body -> ?expect:int -> string -> Yojson.Safe.t t
  (** [make endpoint] calls [endpoint] (relative to the API root, for example
      ["image/abc"]) and produces the parsed JSON response.

      [meth] defaults to [`GET]. [Content-Type] is only sent when there is a
      [body]. The call fails unless the status is [expect] (default [200]) and
      the body is JSON without ["success": false]. *)

  val map : ('a -> 'b) -> 'a t -> 'b t
  (** [map f r] applies [f] to the result of [r]. *)

  val data : (Yojson.Safe.t -> 'a) -> Yojson.Safe.t t -> 'a t
  (** [data decode r] applies [decode] to the ["data"] field of the response. A
      missing ["data"] field, and the exceptions [decode] raises for malformed
      input ([Of_yojson_error] from [ppx_yojson_conv],
      [Yojson.Safe.Util.Type_error], [Failure], [Invalid_argument] and
      [Not_found]), become [`Json]. Other exceptions propagate. *)

  val to_http : Connection.t -> _ t -> Http.request
  (** The HTTP request to send for a call. *)

  val parse : 'a t -> Http.response -> ('a, error) result
  (** Interprets the HTTP response to a call. *)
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
    bandwidth : int option;
    section : string option;
    mp4_size : int option;
    looping : bool option;
    vote : string option;
    in_gallery : bool option;
  }
  (** An image, as returned by Imgur. Unknown fields are ignored.

      Integer fields use OCaml's native [int], so decoding assumes a 64-bit
      platform. On 32-bit targets, current timestamps overflow [int]. *)

  val t_of_yojson : Yojson.Safe.t -> t
  val yojson_of_t : t -> Yojson.Safe.t

  val upload :
    ?filename:string ->
    ?title:string ->
    ?description:string ->
    string ->
    t Request.t
  (** [upload data] uploads raw image bytes as [multipart/form-data]. With
      [`Client_id] auth the upload is anonymous. With [`Bearer] auth it's added
      to the user's account. [filename] defaults to ["image"]. *)

  val upload_path :
    ?title:string -> ?description:string -> string -> t Request.t
  (** [upload_path path] reads [path] and uploads it like {!upload}. The file is
      read immediately; raises [Sys_error] if it can't be. *)

  val upload_url : ?title:string -> ?description:string -> string -> t Request.t
  (** [upload_url url] asks Imgur to fetch and store the image at [url]. *)

  val get : string -> t Request.t
  (** Fetch an image by ID. *)

  val update : ?title:string -> ?description:string -> string -> unit Request.t
  (** Update metadata using an image ID with OAuth, or an anonymous delete hash.
      Omitted fields are left unchanged; an empty string clears a field. *)

  val delete : string -> unit Request.t
  (** [delete id] deletes an image. Pass the image's [deletehash] to delete an
      anonymous upload (any auth works), or its [id] with [`Bearer] auth to
      delete an image on the user's account. Succeeds only when Imgur
      acknowledges the deletion with ["data": true]. Any other ["data"] value is
      a [`Json] error. *)

  val favorite : string -> [ `Favorited | `Unfavorited ] Request.t
  (** [favorite id] toggles the favorite flag on an image and returns the new
      state. Requires [`Bearer] auth. *)
end

(** Albums and their images. IDs may be anonymous delete hashes for writes. *)
module Album : sig
  type t = {
    id : string;
    title : string option;
    description : string option;
    datetime : int;
    cover : string option;
    cover_width : int option;
    cover_height : int option;
    account_url : string option;
    account_id : int option;
    privacy : string option;
    layout : string option;
    views : int;
    link : string;
    favorite : bool;
    nsfw : bool option;
    section : string option;
    order : int option;
    deletehash : string option;
    images_count : int;
    images : Image.t list;
    in_gallery : bool option;
  }

  val t_of_yojson : Yojson.Safe.t -> t
  val yojson_of_t : t -> Yojson.Safe.t

  type created = { id : string; deletehash : string option }

  val created_of_yojson : Yojson.Safe.t -> created
  val yojson_of_created : created -> Yojson.Safe.t
  val get : string -> t Request.t
  val images : string -> Image.t list Request.t

  val create :
    ?ids:string list ->
    ?deletehashes:string list ->
    ?title:string ->
    ?description:string ->
    ?privacy:string ->
    ?layout:string ->
    ?cover:string ->
    unit ->
    created Request.t
  (** Use [ids] for owned images, or [deletehashes] for anonymous images.
      [privacy] is ["public"], ["hidden"] or ["secret"]; [layout] is ["blog"],
      ["grid"], ["horizontal"] or ["vertical"]. *)

  val update :
    ?ids:string list ->
    ?deletehashes:string list ->
    ?title:string ->
    ?description:string ->
    ?privacy:string ->
    ?layout:string ->
    ?cover:string ->
    string ->
    unit Request.t
  (** Omitted fields are left unchanged. *)

  val delete : string -> unit Request.t

  val favorite : string -> [ `Favorited | `Unfavorited ] Request.t
  (** Toggling favorites requires OAuth. *)

  val add_images :
    ?ids:string list -> ?deletehashes:string list -> string -> unit Request.t

  val set_images :
    ?ids:string list -> ?deletehashes:string list -> string -> unit Request.t
  (** Replaces the album's images. Pass an empty list to clear it. *)

  val remove_images : string -> string list -> unit Request.t
  (** [remove_images album ids] takes image IDs, including for anonymous albums.
  *)
end

(** Public gallery reads, including search. *)
module Gallery : sig
  type tag = {
    name : string;
    display_name : string option;
    followers : int option;
    total_items : int option;
    following : bool option;
    is_whitelisted : bool option;
    background_hash : string option;
    thumbnail_hash : string option;
    accent : string option;
    is_promoted : bool option;
    description : string option;
    logo_hash : string option;
    logo_destination_url : string option;
  }

  val tag_of_yojson : Yojson.Safe.t -> tag
  val yojson_of_tag : tag -> Yojson.Safe.t

  type metadata = {
    account_url : string option;
    account_id : int option;
    ups : int option;
    downs : int option;
    points : float option;
    score : float option;
    comment_count : int option;
    topic : string option;
    topic_id : int option;
    tags : tag list;
  }
  (** Fields shared by gallery images and albums. Numeric scores accept both
      integer and floating-point JSON values. *)

  val metadata_of_yojson : Yojson.Safe.t -> metadata
  val yojson_of_metadata : metadata -> Yojson.Safe.t

  type item =
    | Image of Image.t * metadata
    | Album of Album.t * metadata
        (** Decoded using the response's [is_album] discriminator. *)

  val item_of_yojson : Yojson.Safe.t -> item
  val yojson_of_item : item -> Yojson.Safe.t

  type section = [ `Hot | `Top | `User ]
  type sort = [ `Viral | `Top | `Time | `Rising ]
  type window = [ `Day | `Week | `Month | `Year | `All ]

  val list :
    ?section:section ->
    ?sort:sort ->
    ?window:window ->
    ?page:int ->
    ?show_viral:bool ->
    ?mature:bool ->
    ?album_previews:bool ->
    unit ->
    item list Request.t
  (** Defaults to hot/viral/day, page 0. [Rising] is for the user section.
      Boolean filters are omitted unless explicitly supplied. *)

  val search :
    ?sort:sort -> ?window:window -> ?page:int -> string -> item list Request.t
  (** Search by query, defaulting to time/all, page 0. *)

  val image : string -> item Request.t
  val album : string -> item Request.t
  val tags : unit -> tag list Request.t

  type tag_page = { tag : tag; items : item list }

  val tag :
    ?sort:sort -> ?window:window -> ?page:int -> string -> tag_page Request.t
  (** A tag and its gallery items, defaulting to viral/week, page 0. *)
end

(** Comment threads and authenticated comment management. *)
module Comment : sig
  type t = {
    id : int;
    image_id : string;
    comment : string;
    author : string;
    author_id : int;
    on_album : bool;
    album_cover : string option;
    ups : int;
    downs : int;
    points : float;
    datetime : int;
    parent_id : int;
    deleted : bool;
    vote : string option;
    children : t list;
  }

  val t_of_yojson : Yojson.Safe.t -> t
  val yojson_of_t : t -> Yojson.Safe.t
  val get : int -> t Request.t

  val replies : int -> t Request.t
  (** Returns the parent comment with replies in [children]. *)

  val create : ?parent_id:int -> image_id:string -> string -> int Request.t
  (** Create a comment or reply and return its ID. Requires OAuth. *)

  val delete : int -> unit Request.t

  type vote = [ `Up | `Down | `Veto ]

  val vote : int -> vote -> unit Request.t
  (** Delete and vote require OAuth. [Veto] removes the current vote. *)
end

(** Account reads. Use ["me"] for the authenticated account. *)
module Account : sig
  type pro_expiration =
    | Timestamp of int
    | Flag of bool
        (** The API returns either an expiration timestamp or a boolean. *)

  val pro_expiration_of_yojson : Yojson.Safe.t -> pro_expiration
  val yojson_of_pro_expiration : pro_expiration -> Yojson.Safe.t

  type t = {
    id : int;
    url : string;
    bio : string option;
    avatar : string option;
    avatar_name : string option;
    cover : string option;
    cover_name : string option;
    reputation : float;
    reputation_name : string option;
    created : int;
    pro_expiration : pro_expiration option;
  }
  (** Reputation accepts integer or floating-point JSON values. *)

  val t_of_yojson : Yojson.Safe.t -> t
  val yojson_of_t : t -> Yojson.Safe.t

  type blocked_user = { blocked_id : int; blocked_url : string }

  val blocked_user_of_yojson : Yojson.Safe.t -> blocked_user
  val yojson_of_blocked_user : blocked_user -> Yojson.Safe.t

  type settings = {
    account_url : string option;
    email : string option;
    high_quality : bool option;
    album_privacy : string option;
    public_images : bool option;
    show_mature : bool option;
    first_party : bool option;
    pro_expiration : pro_expiration option;
    active_emails : string list;
    messaging_enabled : bool option;
    blocked_users : blocked_user list;
    accepted_gallery_terms : bool option;
    show_viral : bool option;
  }

  val settings_of_yojson : Yojson.Safe.t -> settings
  val yojson_of_settings : settings -> Yojson.Safe.t
  val get : string -> t Request.t
  val images : ?page:int -> string -> Image.t list Request.t

  val albums : ?page:int -> string -> Album.t list Request.t
  (** Image and album lists require OAuth for the account being read. *)

  type sort = [ `Oldest | `Newest ]

  val favorites :
    ?page:int -> ?sort:sort -> string -> Gallery.item list Request.t
  (** Defaults to page 0, newest first. *)

  val settings : unit -> settings Request.t
  (** Settings for the authenticated account; requires OAuth. *)
end

(** OAuth 2 token refresh. Tokens are returned, never persisted automatically.
*)
module OAuth : sig
  type token = {
    access_token : string;
    expires_in : int;
    token_type : string;
    refresh_token : string;
    account_username : string option;
    account_id : int option;
  }

  val token_of_yojson : Yojson.Safe.t -> token
  val yojson_of_token : token -> Yojson.Safe.t

  val refresh :
    client_id:string ->
    client_secret:string ->
    refresh_token:string ->
    unit ->
    token Request.t
  (** Posts a form to [/oauth2/token], outside the v3 API root. The connection's
      Authorization header is not sent. Use the returned access token with
      [Connection.make] and OAuth authentication. *)
end

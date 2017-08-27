(** Returns the entire conents of a file (absolute or relative path) as a string *)
val load_file : string -> string

(** Abstraction for interfacing with Cohttp to perform Imgur API REST calls *)
module Connection : sig
  (** Connection context *)
  type t

  (** The current Imgur API version *)
  val imgur_api_version : string

  (** Builds a connection context *)
  val make : string option -> t

  (** Wrapper for sending HTTP requests and returning JSON *)
  val make_request :
    string
    -> bool
    -> ?data : string
    -> ?meth : [ | `POST | `GET | `PUT | `DELETE ]
    -> ?expect : int
    -> t
    -> Yojson.Basic.json Lwt.t
end

(** Abstraction for uploading image files *)
module Image : sig

  (** Upload image data to Imgur *)
  val upload :
    string
    -> ?anon : bool
    -> Connection.t
    -> Yojson.Basic.json Lwt.t

  (** Upload image file to Imgur *)
  val upload_path :
    string
    -> ?anon : bool
    -> Connection.t
    -> Yojson.Basic.json Lwt.t

  (** Upload image URL to Imgur *)
  val upload_url :
    string
    -> ?anon : bool
    -> Connection.t
    -> Yojson.Basic.json Lwt.t

  (** Delete image from Imgur (must be authenticated) *)
  val delete :
    string
    -> Connection.t
    -> Yojson.Basic.json Lwt.t

  (** Favorite image on Imgur (must be authenticated) *)
  val favorite :
    string
    -> Connection.t
    -> Yojson.Basic.json Lwt.t
end

module Conversation : sig

end

module Notifications : sig

end

module Meme : sig

end

module Gallery : sig

end

module Comment : sig

end

module Album : sig

end

module Account : sig

end

module Search : sig

end

(** 
 *)

open Lwt
open Yojson
open B64

let load_file path =
  let input_channel = open_in path in
  let file_size = in_channel_length input_channel in
  let file_str = Bytes.create file_size in
  really_input input_channel file_str 0 file_size;
  close_in input_channel;
  (file_str)

module Connection = struct
  type t = { auth: Cohttp.Header.t;
             uri: string;
             user_agent: string;
             content_type: string; }

  let imgur_api_version = "3"

  let make a_key =
    let auth_me k =
      let starter = Cohttp.Header.init () in
      Cohttp.Auth.credential_of_string ("Client-ID " ^ k)
      |> Cohttp.Header.add_authorization starter
    in
    match a_key with
    | Some key ->
      { auth = auth_me key;
        uri = "https://api.imgur.com/" ^ imgur_api_version ^ "/";
        user_agent = "ocaml-imgur";
        content_type = "application/json" }
    | None ->
      { auth =
          (try Sys.getenv "IMGUR_KEY" with Not_found ->
            failwith "Can't get environment variable IMGUR_KEY")
          |> auth_me;
        uri = "https://api.imgur.com/" ^ imgur_api_version ^ "/";
        user_agent = "ocaml-imgur";
        content_type = "application/json" }

  let make_request 
      endpoint
      anon
      ?data:(data="")
      ?meth:(meth=Cohttp.Code.(`GET))
      ?expect:(expect=200)
      handle =
    let uri = Uri.of_string (handle.uri ^ endpoint) in
    let headers = Cohttp.Header.prepend_user_agent handle.auth handle.user_agent in
    let headers = Cohttp.Header.add headers "Content-type" handle.content_type in
    (match meth with
    | `GET  ->
      Cohttp_lwt_unix.Client.get ~headers:headers uri 
    | `POST ->
            Cohttp_lwt_unix.Client.post ~headers:headers ~chunked:false ~body:(Cohttp_lwt_body.of_string data) uri
    | `PUT ->
            Cohttp_lwt_unix.Client.post ~headers:headers ~chunked:false ~body:(Cohttp_lwt_body.of_string data) uri
    | `DELETE ->
            Cohttp_lwt_unix.Client.post ~headers:headers ~chunked:false ~body:(Cohttp_lwt_body.of_string data) uri)
    >>= fun (resp, body) ->
      Cohttp_lwt_body.to_string body >|= Yojson.Basic.from_string

end

module Image = struct
  let upload image_data ?anon:(anon=true) handle =
    let encoded_img = B64.encode image_data in
    let json = `Assoc [ ("image", `String encoded_img); ("type", `String "base64") ] in
    let json_string = Yojson.to_string json in
    Connection.make_request "upload" anon ~data:json_string ~meth:Cohttp.Code.(`POST) ~expect:200 handle

  let upload_path path ?anon:(anon=true) handle =
    upload (load_file path) ~anon:anon handle 

  let upload_url url ?anon:(anon=true) handle =
    let json = `Assoc [ ("image", `String url); ("type", `String "url") ] in
    let json_string = Yojson.to_string json in
    Connection.make_request "upload" anon ~data:json_string ~meth:Cohttp.Code.(`POST) ~expect:200 handle

  let delete image_id handle =
    Connection.make_request ("image/" ^ image_id) false ~meth:Cohttp.Code.(`DELETE) ~expect:200 handle

  let favorite image_id handle =
    Connection.make_request ("image/" ^ image_id ^ "/favorite") false ~meth:Cohttp.Code.(`POST) ~expect:200 handle
end

module Conversation = struct

end

module Notifications = struct

end

module Meme = struct

end

module Gallery = struct

end

module Comment = struct

end

module Album = struct

end

module Account = struct

end

module Search = struct

end

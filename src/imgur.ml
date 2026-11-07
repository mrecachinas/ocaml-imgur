let load_file path = In_channel.with_open_bin path In_channel.input_all

module Connection = struct
  type meth = [ `GET | `POST | `PUT | `DELETE ]

  type request = {
    meth : meth;
    uri : Uri.t;
    headers : Cohttp.Header.t;
    body : string;
  }

  type response = { status : int; body : string }
  type transport = request -> response Lwt.t

  type t = {
    client_id : string;
    base_uri : string;
    user_agent : string;
    content_type : string;
    transport : transport;
  }

  let imgur_api_version = "3"

  let cohttp_transport (req : request) =
    let open Lwt.Syntax in
    let body = Cohttp_lwt.Body.of_string req.body in
    let* resp, body =
      Cohttp_lwt_unix.Client.call ~headers:req.headers ~body ~chunked:false
        (req.meth :> Cohttp.Code.meth)
        req.uri
    in
    let+ body = Cohttp_lwt.Body.to_string body in
    { status = Cohttp.Response.status resp |> Cohttp.Code.code_of_status; body }

  let make ?(transport = cohttp_transport) key =
    let client_id =
      match key with
      | Some key -> key
      | None -> (
          try Sys.getenv "IMGUR_KEY"
          with Not_found ->
            failwith "Can't get environment variable IMGUR_KEY")
    in
    {
      client_id;
      base_uri = "https://api.imgur.com/" ^ imgur_api_version ^ "/";
      user_agent = "ocaml-imgur";
      content_type = "application/json";
      transport;
    }

  (* TODO(#1): honour [anon] (OAuth) and check the status against [expect]. *)
  let make_request endpoint _anon ?(data = "") ?(meth = `GET) ?expect:(_ = 200)
      handle =
    let headers =
      Cohttp.Header.of_list
        [
          ("Authorization", "Client-ID " ^ handle.client_id);
          ("User-Agent", handle.user_agent);
          ("Content-Type", handle.content_type);
        ]
    in
    let uri = Uri.of_string (handle.base_uri ^ endpoint) in
    Lwt.map
      (fun (resp : response) -> Yojson.Basic.from_string resp.body)
      (handle.transport { meth; uri; headers; body = data })
end

module Image = struct
  let upload_json ~image ~type_ ~anon handle =
    let data =
      Yojson.Basic.to_string
        (`Assoc [ ("image", `String image); ("type", `String type_) ])
    in
    Connection.make_request "upload" anon ~data ~meth:`POST ~expect:200 handle

  let upload image_data ?(anon = true) handle =
    upload_json
      ~image:(Base64.encode_exn image_data)
      ~type_:"base64" ~anon handle

  let upload_path path ?(anon = true) handle =
    upload (load_file path) ~anon handle

  let upload_url url ?(anon = true) handle =
    upload_json ~image:url ~type_:"url" ~anon handle

  let delete image_id handle =
    Connection.make_request ("image/" ^ image_id) false ~meth:`DELETE
      ~expect:200 handle

  let favorite image_id handle =
    Connection.make_request
      ("image/" ^ image_id ^ "/favorite")
      false ~meth:`POST ~expect:200 handle
end

module Conversation = struct end
module Notifications = struct end
module Meme = struct end
module Gallery = struct end
module Comment = struct end
module Album = struct end
module Account = struct end
module Search = struct end

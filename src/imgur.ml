type auth = [ `Client_id of string | `Bearer of string ]
type error = [ `Http of int * string | `Api of int * string | `Json of string ]

let error_to_string : error -> string = function
  | `Http (status, body) -> Printf.sprintf "HTTP %d: %s" status body
  | `Api (status, msg) ->
      Printf.sprintf "Imgur API error (HTTP %d): %s" status msg
  | `Json msg -> "unexpected response: " ^ msg

let pp_error ppf e = Format.pp_print_string ppf (error_to_string e)
let load_file path = In_channel.with_open_bin path In_channel.input_all

let field name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

module Connection = struct
  type meth = [ `GET | `POST | `PUT | `DELETE ]

  type request = {
    meth : meth;
    uri : Uri.t;
    headers : (string * string) list;
    body : string;
  }

  type response = { status : int; body : string }
  type transport = request -> response Lwt.t
  type body = { content_type : string; contents : string }

  type t = {
    auth : auth;
    base_uri : string;
    user_agent : string;
    transport : transport;
  }

  let imgur_api_version = "3"

  let make ?(user_agent = "ocaml-imgur") ~transport auth =
    {
      auth;
      base_uri = "https://api.imgur.com/" ^ imgur_api_version ^ "/";
      user_agent;
      transport;
    }

  let json_body json =
    { content_type = "application/json"; contents = Yojson.Safe.to_string json }

  let auth_header = function
    | `Client_id id -> "Client-ID " ^ id
    | `Bearer token -> "Bearer " ^ token

  let parse_json body =
    match Yojson.Safe.from_string body with
    | json -> Ok json
    | exception Yojson.Json_error msg -> Error msg

  (* Imgur reports errors either as {"data": {"error": ...}, "success": false}
     or, from its edge layer (e.g. rate limiting), as {"errors": [{"detail": ...}]}. *)
  let error_message json =
    let as_string = function Some (`String s) -> Some s | _ -> None in
    match Option.bind (field "data" json) (field "error") with
    | Some (`String s) -> Some s
    | Some (`Assoc _ as e) -> as_string (field "message" e)
    | _ -> (
        match field "errors" json with
        | Some (`List (e :: _)) -> as_string (field "detail" e)
        | _ -> None)

  let check_response ~expect (resp : response) =
    let api_error json =
      Option.map (fun msg -> `Api (resp.status, msg)) (error_message json)
    in
    match parse_json resp.body with
    | Ok json when resp.status = expect -> (
        match field "success" json with
        | Some (`Bool false) ->
            Error
              (Option.value (api_error json)
                 ~default:(`Http (resp.status, resp.body)))
        | _ -> Ok json)
    | Ok json ->
        Error
          (Option.value (api_error json)
             ~default:(`Http (resp.status, resp.body)))
    | Error msg when resp.status = expect -> Error (`Json msg)
    | Error _ -> Error (`Http (resp.status, resp.body))

  let make_request ?(meth = `GET) ?body ?(expect = 200) endpoint handle =
    let content_type, contents =
      match body with
      | Some { content_type; contents } ->
          ([ ("Content-Type", content_type) ], contents)
      | None -> ([], "")
    in
    let headers =
      ("Authorization", auth_header handle.auth)
      :: ("User-Agent", handle.user_agent)
      :: content_type
    in
    let uri = Uri.of_string (handle.base_uri ^ endpoint) in
    Lwt.map (check_response ~expect)
      (handle.transport { meth; uri; headers; body = contents })

  let decode_data decode json =
    match field "data" json with
    | None -> Error (`Json "response has no \"data\" field")
    | Some data -> (
        match decode data with
        | v -> Ok v
        | exception
            Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error (Failure msg, _) ->
            Error (`Json msg)
        | exception Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error (exn, _) ->
            Error (`Json (Printexc.to_string exn))
        | exception Yojson.Safe.Util.Type_error (msg, _) -> Error (`Json msg)
        | exception Failure msg -> Error (`Json msg)
        | exception Invalid_argument msg -> Error (`Json msg)
        | exception Not_found -> Error (`Json "missing value in \"data\""))
end

module Multipart = struct
  type part = {
    name : string;
    filename : string option;
    content_type : string option;
    contents : string;
  }

  let contains ~sub s =
    let n = String.length sub and m = String.length s in
    let rec matches i j = j = n || (s.[i + j] = sub.[j] && matches i (j + 1)) in
    let rec go i = i + n <= m && (matches i 0 || go (i + 1)) in
    go 0

  let rec boundary state parts =
    let b =
      "ocaml-imgur-"
      ^ String.init 24 (fun _ -> "0123456789abcdef".[Random.State.int state 16])
    in
    if List.exists (fun p -> contains ~sub:b p.contents) parts then
      boundary state parts
    else b

  (* Keep header values on one line and inside their quotes. *)
  let sanitize =
    String.map (function '"' | '\r' | '\n' | '\\' -> '_' | c -> c)

  let encode parts : Connection.body =
    let b = boundary (Random.State.make_self_init ()) parts in
    let size =
      List.fold_left (fun n p -> n + String.length p.contents + 200) 0 parts
    in
    let buf = Buffer.create size in
    let add = Buffer.add_string buf in
    List.iter
      (fun p ->
        add ("--" ^ b ^ "\r\n");
        add ("Content-Disposition: form-data; name=\"" ^ sanitize p.name ^ "\"");
        Option.iter
          (fun f -> add ("; filename=\"" ^ sanitize f ^ "\""))
          p.filename;
        add "\r\n";
        Option.iter
          (fun ct -> add ("Content-Type: " ^ ct ^ "\r\n"))
          p.content_type;
        add "\r\n";
        add p.contents;
        add "\r\n")
      parts;
    add ("--" ^ b ^ "--\r\n");
    {
      content_type = "multipart/form-data; boundary=" ^ b;
      contents = Buffer.contents buf;
    }
end

module Image = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives

  type t = {
    id : string;
    title : string option; [@default None]
    description : string option; [@default None]
    datetime : int;
    mime_type : string; [@key "type"]
    animated : bool;
    width : int;
    height : int;
    size : int;
    views : int; [@default 0]
    deletehash : string option; [@default None]
    name : string option; [@default None]
    link : string;
    mp4 : string option; [@default None]
    gifv : string option; [@default None]
    favorite : bool; [@default false]
    nsfw : bool option; [@default None]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  let upload_body body handle =
    Lwt.map
      (fun r -> Result.bind r (Connection.decode_data t_of_yojson))
      (Connection.make_request ~meth:`POST ~body "upload" handle)

  let upload ?(filename = "image") data handle =
    upload_body
      (Multipart.encode
         [
           {
             name = "image";
             filename = Some filename;
             content_type = Some "application/octet-stream";
             contents = data;
           };
           {
             name = "type";
             filename = None;
             content_type = None;
             contents = "file";
           };
         ])
      handle

  let upload_path path handle =
    upload ~filename:(Filename.basename path) (load_file path) handle

  let upload_url url handle =
    upload_body
      (Connection.json_body
         (`Assoc [ ("image", `String url); ("type", `String "url") ]))
      handle

  let delete id handle =
    let decode = function
      | `Bool true -> ()
      | json ->
          failwith ("unexpected delete result: " ^ Yojson.Safe.to_string json)
    in
    Lwt.map
      (fun r -> Result.bind r (Connection.decode_data decode))
      (Connection.make_request ~meth:`DELETE ("image/" ^ id) handle)

  let favorite id handle =
    let decode = function
      | `String "favorited" -> `Favorited
      | `String "unfavorited" -> `Unfavorited
      | json ->
          failwith ("unexpected favorite result: " ^ Yojson.Safe.to_string json)
    in
    Lwt.map
      (fun r -> Result.bind r (Connection.decode_data decode))
      (Connection.make_request ~meth:`POST ("image/" ^ id ^ "/favorite") handle)
end

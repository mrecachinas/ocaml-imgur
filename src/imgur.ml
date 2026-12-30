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

let path_segment = Uri.pct_encode ~component:(`Custom (`Path, "", "/?#"))

let string_fields fields =
  List.filter_map
    (fun (name, value) -> Option.map (fun v -> (name, `String v)) value)
    fields

let confirmed = function
  | `Bool true -> ()
  | json -> failwith ("unexpected result: " ^ Yojson.Safe.to_string json)

let favorite_result = function
  | `String "favorited" -> `Favorited
  | `String "unfavorited" -> `Unfavorited
  | json ->
      failwith ("unexpected favorite result: " ^ Yojson.Safe.to_string json)

module Http = struct
  type meth = [ `GET | `POST | `PUT | `DELETE ]

  type request = {
    meth : meth;
    uri : Uri.t;
    headers : (string * string) list;
    body : string;
  }

  type response = { status : int; body : string }
end

module Connection = struct
  type t = { auth : auth; base_uri : string; user_agent : string }

  let imgur_api_version = "3"

  let make ?(user_agent = "ocaml-imgur") auth =
    {
      auth;
      base_uri = "https://api.imgur.com/" ^ imgur_api_version ^ "/";
      user_agent;
    }
end

module Request = struct
  type body = { content_type : string; contents : string }

  type 'a t = {
    meth : Http.meth;
    endpoint : string;
    body : body option;
    oauth : bool;
    parse : Http.response -> ('a, error) result;
  }

  let json_body json =
    { content_type = "application/json"; contents = Yojson.Safe.to_string json }

  let form_body fields =
    {
      content_type = "application/x-www-form-urlencoded";
      contents =
        Uri.encoded_of_query (List.map (fun (k, v) -> (k, [ v ])) fields);
    }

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

  let check_response ~expect (resp : Http.response) =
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

  let decode_json decode json =
    match decode json with
    | v -> Ok v
    | exception Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error (Failure msg, _)
      ->
        Error (`Json msg)
    | exception Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error (exn, _) ->
        Error (`Json (Printexc.to_string exn))
    | exception Yojson.Safe.Util.Type_error (msg, _) -> Error (`Json msg)
    | exception Failure msg -> Error (`Json msg)
    | exception Invalid_argument msg -> Error (`Json msg)
    | exception Not_found -> Error (`Json "missing value in \"data\"")

  let decode_data decode json =
    match field "data" json with
    | None -> Error (`Json "response has no \"data\" field")
    | Some data -> decode_json decode data

  let make ?(meth = `GET) ?body ?(expect = 200) endpoint =
    { meth; endpoint; body; oauth = false; parse = check_response ~expect }

  let oauth body decode =
    let r = make ~meth:`POST ~body "oauth2/token" in
    {
      r with
      oauth = true;
      parse = (fun resp -> Result.bind (r.parse resp) (decode_json decode));
    }

  let map f r = { r with parse = (fun resp -> Result.map f (r.parse resp)) }

  let data decode r =
    {
      r with
      parse = (fun resp -> Result.bind (r.parse resp) (decode_data decode));
    }

  let to_http (conn : Connection.t) r : Http.request =
    let content_type, contents =
      match r.body with
      | Some { content_type; contents } ->
          ([ ("Content-Type", content_type) ], contents)
      | None -> ([], "")
    in
    {
      meth = r.meth;
      uri =
        Uri.of_string
          ((if r.oauth then "https://api.imgur.com/" else conn.base_uri)
          ^ r.endpoint);
      headers =
        (if r.oauth then [] else [ ("Authorization", auth_header conn.auth) ])
        @ (("User-Agent", conn.user_agent) :: content_type);
      body = contents;
    }

  let parse r resp = r.parse resp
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

  let encode parts : Request.body =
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
    bandwidth : int option; [@default None]
    section : string option; [@default None]
    mp4_size : int option; [@default None]
    looping : bool option; [@default None]
    vote : string option; [@default None]
    in_gallery : bool option; [@default None]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  let upload_body body =
    Request.make ~meth:`POST ~body "image" |> Request.data t_of_yojson

  let upload ?(filename = "image") ?title ?description data =
    upload_body
      (Multipart.encode
         ([
            {
              Multipart.name = "image";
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
          ]
         @ List.map
             (fun (name, contents) ->
               {
                 Multipart.name;
                 filename = None;
                 content_type = None;
                 contents;
               })
             (List.filter_map
                (fun (name, value) -> Option.map (fun v -> (name, v)) value)
                [ ("title", title); ("description", description) ])))

  let upload_path ?title ?description path =
    upload ~filename:(Filename.basename path) ?title ?description
      (load_file path)

  let upload_url ?title ?description url =
    upload_body
      (Request.json_body
         (`Assoc
            ([ ("image", `String url); ("type", `String "url") ]
            @ string_fields [ ("title", title); ("description", description) ])))

  let get id =
    Request.make ("image/" ^ path_segment id) |> Request.data t_of_yojson

  let update ?title ?description id =
    Request.make ~meth:`POST
      ~body:
        (Request.json_body
           (`Assoc
              (string_fields [ ("title", title); ("description", description) ])))
      ("image/" ^ path_segment id)
    |> Request.data confirmed

  let delete id =
    Request.make ~meth:`DELETE ("image/" ^ path_segment id)
    |> Request.data confirmed

  let favorite id =
    Request.make ~meth:`POST ("image/" ^ path_segment id ^ "/favorite")
    |> Request.data favorite_result
end

module Album = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives

  type t = {
    id : string;
    title : string option; [@default None]
    description : string option; [@default None]
    datetime : int;
    cover : string option; [@default None]
    cover_width : int option; [@default None]
    cover_height : int option; [@default None]
    account_url : string option; [@default None]
    account_id : int option; [@default None]
    privacy : string option; [@default None]
    layout : string option; [@default None]
    views : int; [@default 0]
    link : string;
    favorite : bool; [@default false]
    nsfw : bool option; [@default None]
    section : string option; [@default None]
    order : int option; [@default None]
    deletehash : string option; [@default None]
    images_count : int; [@default 0]
    images : Image.t list; [@default []]
    in_gallery : bool option; [@default None]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  type created = { id : string; deletehash : string option [@default None] }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  let endpoint id = "album/" ^ path_segment id
  let get id = Request.make (endpoint id) |> Request.data t_of_yojson

  let images id =
    Request.make (endpoint id ^ "/images")
    |> Request.data (list_of_yojson Image.t_of_yojson)

  let fields ?ids ?deletehashes ?title ?description ?privacy ?layout ?cover () =
    List.filter_map
      (fun (name, value) -> Option.map (fun v -> (name, v)) value)
      [
        ("ids", Option.map (String.concat ",") ids);
        ("deletehashes", Option.map (String.concat ",") deletehashes);
        ("title", title);
        ("description", description);
        ("privacy", privacy);
        ("layout", layout);
        ("cover", cover);
      ]

  let create ?ids ?deletehashes ?title ?description ?privacy ?layout ?cover () =
    Request.make ~meth:`POST
      ~body:
        (Request.form_body
           (fields ?ids ?deletehashes ?title ?description ?privacy ?layout
              ?cover ()))
      "album"
    |> Request.data created_of_yojson

  let update ?ids ?deletehashes ?title ?description ?privacy ?layout ?cover id =
    Request.make ~meth:`PUT
      ~body:
        (Request.form_body
           (fields ?ids ?deletehashes ?title ?description ?privacy ?layout
              ?cover ()))
      (endpoint id)
    |> Request.data confirmed

  let delete id =
    Request.make ~meth:`DELETE (endpoint id) |> Request.data confirmed

  let favorite id =
    Request.make ~meth:`POST (endpoint id ^ "/favorite")
    |> Request.data favorite_result

  let change_images suffix ?ids ?deletehashes id =
    Request.make ~meth:`POST
      ~body:(Request.form_body (fields ?ids ?deletehashes ()))
      (endpoint id ^ suffix)
    |> Request.data confirmed

  let add_images ?ids ?deletehashes id =
    change_images "/add" ?ids ?deletehashes id

  let set_images ?ids ?deletehashes id = change_images "" ?ids ?deletehashes id
  let remove_images id ids = change_images "/remove_images" ~ids id
end

module Gallery = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives

  type tag = {
    name : string;
    display_name : string option; [@default None]
    followers : int option; [@default None]
    total_items : int option; [@default None]
    following : bool option; [@default None]
    is_whitelisted : bool option; [@default None]
    background_hash : string option; [@default None]
    thumbnail_hash : string option; [@default None]
    accent : string option; [@default None]
    is_promoted : bool option; [@default None]
    description : string option; [@default None]
    logo_hash : string option; [@default None]
    logo_destination_url : string option; [@default None]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  type metadata = {
    account_url : string option; [@default None]
    account_id : int option; [@default None]
    ups : int option; [@default None]
    downs : int option; [@default None]
    points : float option; [@default None]
    score : float option; [@default None]
    comment_count : int option; [@default None]
    topic : string option; [@default None]
    topic_id : int option; [@default None]
    tags : tag list; [@default []]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  type item = Image of Image.t * metadata | Album of Album.t * metadata

  let item_of_yojson json =
    let metadata = metadata_of_yojson json in
    match field "is_album" json with
    | Some (`Bool true) -> Album (Album.t_of_yojson json, metadata)
    | Some (`Bool false) -> Image (Image.t_of_yojson json, metadata)
    | _ -> failwith "gallery item must have a boolean is_album field"

  let yojson_of_item item =
    let is_album, data, metadata =
      match item with
      | Image (image, metadata) -> (false, Image.yojson_of_t image, metadata)
      | Album (album, metadata) -> (true, Album.yojson_of_t album, metadata)
    in
    match (data, yojson_of_metadata metadata) with
    | `Assoc data, `Assoc metadata ->
        `Assoc
          ((("is_album", `Bool is_album) :: metadata)
          @ List.filter (fun (k, _) -> not (List.mem_assoc k metadata)) data)
    | _ -> assert false

  type section = [ `Hot | `Top | `User ]
  type sort = [ `Viral | `Top | `Time | `Rising ]
  type window = [ `Day | `Week | `Month | `Year | `All ]

  let section_path = function `Hot -> "hot" | `Top -> "top" | `User -> "user"

  let sort_path = function
    | `Viral -> "viral"
    | `Top -> "top"
    | `Time -> "time"
    | `Rising -> "rising"

  let window_path = function
    | `Day -> "day"
    | `Week -> "week"
    | `Month -> "month"
    | `Year -> "year"
    | `All -> "all"

  let query endpoint fields =
    Uri.with_query (Uri.of_string endpoint) fields |> Uri.to_string

  let list ?(section = `Hot) ?(sort = `Viral) ?(window = `Day) ?(page = 0)
      ?show_viral ?mature ?album_previews () =
    let endpoint =
      Printf.sprintf "gallery/%s/%s/%s/%d" (section_path section)
        (sort_path sort) (window_path window) page
    in
    let fields =
      List.filter_map
        (fun (name, value) ->
          Option.map (fun v -> (name, [ string_of_bool v ])) value)
        [
          ("showViral", show_viral);
          ("mature", mature);
          ("album_previews", album_previews);
        ]
    in
    Request.make (query endpoint fields)
    |> Request.data (list_of_yojson item_of_yojson)

  let search ?(sort = `Time) ?(window = `All) ?(page = 0) q =
    let endpoint =
      Printf.sprintf "gallery/search/%s/%s/%d" (sort_path sort)
        (window_path window) page
    in
    Request.make (query endpoint [ ("q", [ q ]) ])
    |> Request.data (list_of_yojson item_of_yojson)

  let image id =
    Request.make ("gallery/image/" ^ path_segment id)
    |> Request.data item_of_yojson

  let album id =
    Request.make ("gallery/album/" ^ path_segment id)
    |> Request.data item_of_yojson

  let tags () =
    Request.make "tags"
    |> Request.data (fun json ->
        match field "tags" json with
        | Some tags -> list_of_yojson tag_of_yojson tags
        | None -> failwith "tags response has no tags field")

  type tag_page = { tag : tag; items : item list }

  let tag ?(sort = `Viral) ?(window = `Week) ?(page = 0) name =
    let endpoint =
      Printf.sprintf "gallery/t/%s/%s/%s/%d" (path_segment name)
        (sort_path sort) (window_path window) page
    in
    Request.make endpoint
    |> Request.data (fun json ->
        let tag = tag_of_yojson json in
        let items =
          match field "items" json with
          | Some items -> list_of_yojson item_of_yojson items
          | None -> failwith "tag response has no items field"
        in
        { tag; items })
end

module Comment = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives

  type t = {
    id : int;
    image_id : string;
    comment : string;
    author : string;
    author_id : int;
    on_album : bool; [@default false]
    album_cover : string option; [@default None]
    ups : int; [@default 0]
    downs : int; [@default 0]
    points : float; [@default 0.]
    datetime : int;
    parent_id : int; [@default 0]
    deleted : bool; [@default false]
    vote : string option; [@default None]
    children : t list; [@default []]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  type created = { id : int } [@@deriving yojson] [@@yojson.allow_extra_fields]

  let endpoint id = "comment/" ^ string_of_int id
  let get id = Request.make (endpoint id) |> Request.data t_of_yojson

  let replies id =
    Request.make (endpoint id ^ "/replies") |> Request.data t_of_yojson

  let create ?parent_id ~image_id comment =
    let fields = [ ("image_id", image_id); ("comment", comment) ] in
    let fields =
      match parent_id with
      | None -> fields
      | Some id -> fields @ [ ("parent_id", string_of_int id) ]
    in
    Request.make ~meth:`POST ~body:(Request.form_body fields) "comment"
    |> Request.data created_of_yojson
    |> Request.map (fun created -> created.id)

  let delete id =
    Request.make ~meth:`DELETE (endpoint id) |> Request.data confirmed

  type vote = [ `Up | `Down | `Veto ]

  let vote id vote =
    let vote =
      match vote with `Up -> "up" | `Down -> "down" | `Veto -> "veto"
    in
    Request.make ~meth:`POST (endpoint id ^ "/vote/" ^ vote)
    |> Request.data confirmed
end

module Account = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives

  type pro_expiration = Timestamp of int | Flag of bool

  let pro_expiration_of_yojson = function
    | `Int timestamp -> Timestamp timestamp
    | `Bool flag -> Flag flag
    | _ -> failwith "pro_expiration must be an integer or boolean"

  let yojson_of_pro_expiration = function
    | Timestamp timestamp -> `Int timestamp
    | Flag flag -> `Bool flag

  type t = {
    id : int;
    url : string;
    bio : string option; [@default None]
    avatar : string option; [@default None]
    avatar_name : string option; [@default None]
    cover : string option; [@default None]
    cover_name : string option; [@default None]
    reputation : float;
    reputation_name : string option; [@default None]
    created : int;
    pro_expiration : pro_expiration option; [@default None]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  type blocked_user = { blocked_id : int; blocked_url : string }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  type settings = {
    account_url : string option; [@default None]
    email : string option; [@default None]
    high_quality : bool option; [@default None]
    album_privacy : string option; [@default None]
    public_images : bool option; [@default None]
    show_mature : bool option; [@default None]
    first_party : bool option; [@default None]
    pro_expiration : pro_expiration option; [@default None]
    active_emails : string list; [@default []]
    messaging_enabled : bool option; [@default None]
    blocked_users : blocked_user list; [@default []]
    accepted_gallery_terms : bool option; [@default None]
    show_viral : bool option; [@default None]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  let endpoint username = "account/" ^ path_segment username

  let get username =
    Request.make (endpoint username) |> Request.data t_of_yojson

  let images ?(page = 0) username =
    Request.make (Printf.sprintf "%s/images/%d" (endpoint username) page)
    |> Request.data (list_of_yojson Image.t_of_yojson)

  let albums ?(page = 0) username =
    Request.make (Printf.sprintf "%s/albums/%d" (endpoint username) page)
    |> Request.data (list_of_yojson Album.t_of_yojson)

  type sort = [ `Oldest | `Newest ]

  let favorites ?(page = 0) ?(sort = `Newest) username =
    let sort = match sort with `Oldest -> "oldest" | `Newest -> "newest" in
    Request.make
      (Printf.sprintf "%s/favorites/%d/%s" (endpoint username) page sort)
    |> Request.data (list_of_yojson Gallery.item_of_yojson)

  let settings () =
    Request.make "account/me/settings" |> Request.data settings_of_yojson
end

module OAuth = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives

  type token = {
    access_token : string;
    expires_in : int;
    token_type : string;
    refresh_token : string;
    account_username : string option; [@default None]
    account_id : int option; [@default None]
  }
  [@@deriving yojson] [@@yojson.allow_extra_fields]

  let refresh ~client_id ~client_secret ~refresh_token () =
    Request.oauth
      (Request.form_body
         [
           ("refresh_token", refresh_token);
           ("client_id", client_id);
           ("client_secret", client_secret);
           ("grant_type", "refresh_token");
         ])
      token_of_yojson
end

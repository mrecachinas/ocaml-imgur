open Imgur

(* Trimmed from a real upload response; includes nulls and fields Image.t
   doesn't model. *)
let image_json =
  {|{"id":"lwyNSJO","title":null,"description":null,"datetime":1503860087,
     "type":"image/gif","animated":true,"width":400,"height":250,"size":232145,
     "views":0,"bandwidth":0,"vote":null,"favorite":false,"nsfw":null,
     "account_url":null,"tags":[],"in_gallery":false,"deletehash":"qZGLUn7766XT6xE",
     "name":"","mp4":"http://i.imgur.com/lwyNSJO.mp4",
     "gifv":"http://i.imgur.com/lwyNSJO.gifv","link":"http://i.imgur.com/lwyNSJO.gif",
     "looping":true}|}

let envelope data =
  Printf.sprintf {|{"data":%s,"success":true,"status":200}|} data

let ok_body = envelope image_json
let conn ?(auth = `Client_id "client-123") () = Connection.make auth
let to_http ?auth r = Request.to_http (conn ?auth ()) r

let parse ?(status = 200) ?(body = ok_body) r =
  Request.parse r { Http.status; body }

let header name (req : Http.request) = List.assoc_opt name req.headers

let meth_to_string : Http.meth -> string = function
  | `GET -> "GET"
  | `POST -> "POST"
  | `PUT -> "PUT"
  | `DELETE -> "DELETE"

let check_meth expected (req : Http.request) =
  Alcotest.(check string) "method" expected (meth_to_string req.meth)

let check_uri expected (req : Http.request) =
  Alcotest.(check string) "uri" expected (Uri.to_string req.uri)

let api = "https://api.imgur.com/3/"
let error_t = Alcotest.testable pp_error (fun (a : error) (b : error) -> a = b)
let result_t ok = Alcotest.result ok error_t
let json_t = Alcotest.testable Yojson.Safe.pp Yojson.Safe.equal
let unit_result = result_t Alcotest.unit

let get_ok = function
  | Ok v -> v
  | Error e -> Alcotest.failf "unexpected error: %s" (error_to_string e)

(* Splits a multipart body into (headers, contents) pairs. *)
let multipart_parts (req : Http.request) =
  let content_type = Option.get (header "Content-Type" req) in
  let prefix = "multipart/form-data; boundary=" in
  let plen = String.length prefix in
  Alcotest.(check string) "content type" prefix (String.sub content_type 0 plen);
  let boundary =
    String.sub content_type plen (String.length content_type - plen)
  in
  let delim = "--" ^ boundary in
  let terminator = delim ^ "--\r\n" in
  let body = req.body in
  let tlen = String.length terminator in
  Alcotest.(check string)
    "terminator" terminator
    (String.sub body (String.length body - tlen) tlen);
  let rec split acc pos =
    let start = pos + String.length delim + 2 in
    let next = ref start in
    let found = ref false in
    while not !found do
      if String.sub body !next (String.length delim + 2) = "\r\n" ^ delim then
        found := true
      else incr next
    done;
    let part = String.sub body start (!next - start) in
    let sep =
      let rec find i =
        if String.sub part i 4 = "\r\n\r\n" then i else find (i + 1)
      in
      find 0
    in
    let headers = String.sub part 0 sep in
    let contents = String.sub part (sep + 4) (String.length part - sep - 4) in
    let acc = (headers, contents) :: acc in
    let after = !next + 2 in
    if after + tlen = String.length body then List.rev acc else split acc after
  in
  split [] 0

(* Connection *)

let test_client_id_headers () =
  let req = to_http (Request.make "image/abc") in
  Alcotest.(check (option string))
    "authorization" (Some "Client-ID client-123")
    (header "Authorization" req);
  Alcotest.(check (option string))
    "user-agent" (Some "ocaml-imgur") (header "User-Agent" req);
  check_meth "GET" req;
  check_uri (api ^ "image/abc") req

(* Regression (bug 3): there was no way to send an OAuth token. *)
let test_bearer_header () =
  let req = to_http ~auth:(`Bearer "token-456") (Request.make "account/me") in
  Alcotest.(check (option string))
    "authorization" (Some "Bearer token-456")
    (header "Authorization" req)

let test_no_content_type_without_body () =
  let req = to_http (Request.make "image/abc") in
  Alcotest.(check (option string))
    "content-type" None
    (header "Content-Type" req);
  Alcotest.(check string) "body" "" req.body

let test_json_body () =
  let req =
    to_http
      (Request.make ~meth:`PUT
         ~body:(Request.json_body (`Assoc [ ("a", `Int 1) ]))
         "x")
  in
  check_meth "PUT" req;
  Alcotest.(check (option string))
    "content-type" (Some "application/json")
    (header "Content-Type" req);
  Alcotest.(check string) "body" {|{"a":1}|} req.body

let test_parses_response () =
  let json = get_ok (parse (Request.make "image/abc")) in
  Alcotest.(check (option json_t))
    "id"
    (Some (`String "lwyNSJO"))
    Yojson.Safe.Util.(json |> member "data" |> member "id" |> fun j -> Some j)

let check_error name ?expect ~status ~body expected =
  Alcotest.(check (result_t json_t))
    name (Error expected)
    (parse ~status ~body (Request.make ?expect "image/abc"))

(* Regression (bug 2): errors used to come back looking like successes. *)
let test_api_error () =
  check_error "data.error" ~status:403
    ~body:
      {|{"data":{"error":"Permission denied","request":"/3/image/abc","method":"GET"},"success":false,"status":403}|}
    (`Api (403, "Permission denied"))

let test_api_error_object () =
  check_error "data.error.message" ~status:400
    ~body:
      {|{"data":{"error":{"code":1003,"message":"File type invalid","type":"ImgurException"}},"success":false,"status":400}|}
    (`Api (400, "File type invalid"))

let test_rate_limit_error () =
  check_error "errors[].detail" ~status:429
    ~body:
      {|{"errors":[{"id":"x","code":"429","status":"Too Many Requests","detail":"Too Many Requests"}]}|}
    (`Api (429, "Too Many Requests"))

let test_success_false () =
  check_error "success false" ~status:200
    ~body:{|{"data":{"error":"Nope"},"success":false,"status":200}|}
    (`Api (200, "Nope"))

let test_http_error () =
  check_error "html error page" ~status:502 ~body:"<html>Bad Gateway</html>"
    (`Http (502, "<html>Bad Gateway</html>"))

let test_unexpected_status () =
  check_error "expect" ~expect:201 ~status:200 ~body:{|{"data":{}}|}
    (`Http (200, {|{"data":{}}|}))

let test_invalid_json () =
  match parse ~body:"not json" (Request.make "image/abc") with
  | Error (`Json _) -> ()
  | _ -> Alcotest.fail "expected a `Json error"

(* Request combinators *)

let test_map () =
  let r = Request.make "x" |> Request.map (fun _ -> 1) |> Request.map succ in
  Alcotest.(check (result_t int)) "map" (Ok 2) (parse r)

let test_map_keeps_error () =
  let r = Request.make "x" |> Request.map (fun _ -> 1) in
  Alcotest.(check (result_t int))
    "error"
    (Error (`Http (500, "oops")))
    (parse ~status:500 ~body:"oops" r)

let test_data_missing () =
  match parse ~body:"{}" (Request.make "x" |> Request.data Fun.id) with
  | Error (`Json _) -> ()
  | _ -> Alcotest.fail "expected a `Json error"

let test_data_exceptions () =
  let body = envelope {|{"a":1}|} in
  let assoc key = function
    | `Assoc fields -> List.assoc key fields
    | _ -> raise Not_found
  in
  let data decode = parse ~body (Request.make "x" |> Request.data decode) in
  Alcotest.(check (result_t json_t)) "present" (Ok (`Int 1)) (data (assoc "a"));
  (match data (assoc "missing") with
  | Error (`Json _) -> ()
  | _ -> Alcotest.fail "Not_found: expected a `Json error");
  match data (fun _ -> Option.get None) with
  | Error (`Json _) -> ()
  | _ -> Alcotest.fail "Invalid_argument: expected a `Json error"

(* Image *)

let test_decode_image () =
  let image = Image.t_of_yojson (Yojson.Safe.from_string image_json) in
  Alcotest.(check string) "id" "lwyNSJO" image.id;
  Alcotest.(check (option string)) "title" None image.title;
  Alcotest.(check string) "type" "image/gif" image.mime_type;
  Alcotest.(check bool) "animated" true image.animated;
  Alcotest.(check int) "width" 400 image.width;
  Alcotest.(check (option string))
    "deletehash" (Some "qZGLUn7766XT6xE") image.deletehash;
  Alcotest.(check string) "link" "http://i.imgur.com/lwyNSJO.gif" image.link

let test_decode_error () =
  let r = Image.upload_url "https://example.com/cat.gif" in
  match parse ~body:(envelope {|{"id":"abc"}|}) r with
  | Error (`Json _) -> ()
  | _ -> Alcotest.fail "expected a `Json error"

let check_upload_parts ~filename ~contents req =
  match multipart_parts req with
  | [ (image_headers, image); (type_headers, type_) ] ->
      Alcotest.(check string)
        "image headers"
        ("Content-Disposition: form-data; name=\"image\"; filename=\""
       ^ filename ^ "\"\r\nContent-Type: application/octet-stream")
        image_headers;
      Alcotest.(check string) "image" contents image;
      Alcotest.(check string)
        "type headers" "Content-Disposition: form-data; name=\"type\""
        type_headers;
      Alcotest.(check string) "type" "file" type_
  | parts -> Alcotest.failf "expected 2 parts, got %d" (List.length parts)

let test_upload () =
  let data = "GIF89a\r\n--\x00\xff" in
  let r = Image.upload data in
  Alcotest.(check string)
    "link" "http://i.imgur.com/lwyNSJO.gif" (get_ok (parse r)).link;
  let req = to_http r in
  check_meth "POST" req;
  check_uri (api ^ "image") req;
  check_upload_parts ~filename:"image" ~contents:data req

let test_upload_path () =
  let path = Filename.temp_file "imgur" ".gif" in
  let contents = String.init 256 Char.chr in
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc contents);
  let r = Image.upload_path path in
  Sys.remove path;
  ignore (get_ok (parse r));
  check_upload_parts ~filename:(Filename.basename path) ~contents (to_http r)

let test_upload_url () =
  let req = to_http (Image.upload_url "https://example.com/cat.gif") in
  check_meth "POST" req;
  check_uri (api ^ "image") req;
  Alcotest.(check (option string))
    "content-type" (Some "application/json")
    (header "Content-Type" req);
  Alcotest.check json_t "body"
    (`Assoc
       [
         ("image", `String "https://example.com/cat.gif");
         ("type", `String "url");
       ])
    (Yojson.Safe.from_string req.body)

(* Regression (bug 1): DELETE used to be sent as POST, which updates the image. *)
let test_delete () =
  let r = Image.delete "abc123" in
  Alcotest.check unit_result "result" (Ok ()) (parse ~body:(envelope "true") r);
  let req = to_http r in
  check_meth "DELETE" req;
  check_uri (api ^ "image/abc123") req

let test_delete_error () =
  Alcotest.check unit_result "result"
    (Error (`Api (404, "Unable to find an image with the id, abc123")))
    (parse ~status:404
       ~body:
         {|{"data":{"error":"Unable to find an image with the id, abc123"},"success":false,"status":404}|}
       (Image.delete "abc123"))

let check_json_error name = function
  | Error (`Json _) -> ()
  | _ -> Alcotest.failf "%s: expected a `Json error" name

let test_image_completion () =
  let r = Image.get "abc/def?#" in
  check_meth "GET" (to_http r);
  check_uri (api ^ "image/abc%2Fdef%3F%23") (to_http r);
  let image = get_ok (parse r) in
  Alcotest.(check (option int)) "bandwidth" (Some 0) image.bandwidth;
  Alcotest.(check (option bool)) "looping" (Some true) image.looping;
  Alcotest.(check (option bool)) "in gallery" (Some false) image.in_gallery;
  Alcotest.(check (option int)) "missing mp4 size" None image.mp4_size;
  let r = Image.update ~title:"" ~description:"a & b" "abc" in
  check_meth "POST" (to_http r);
  check_uri (api ^ "image/abc") (to_http r);
  Alcotest.check json_t "metadata"
    (`Assoc [ ("title", `String ""); ("description", `String "a & b") ])
    (Yojson.Safe.from_string (to_http r).body);
  Alcotest.check unit_result "updated" (Ok ()) (parse ~body:(envelope "true") r);
  check_json_error "update false" (parse ~body:(envelope "false") r)

let test_upload_metadata () =
  let req = to_http (Image.upload ~title:"title" ~description:"" "bytes") in
  let parts = multipart_parts req in
  Alcotest.(check int) "four parts" 4 (List.length parts);
  Alcotest.(check (pair string string))
    "title part"
    ("Content-Disposition: form-data; name=\"title\"", "title")
    (List.nth parts 2);
  Alcotest.(check (pair string string))
    "description part"
    ("Content-Disposition: form-data; name=\"description\"", "")
    (List.nth parts 3);
  let req =
    to_http (Image.upload_url ~title:"url title" "https://example.com/a")
  in
  Alcotest.check json_t "URL metadata" (`String "url title")
    Yojson.Safe.Util.(member "title" (Yojson.Safe.from_string req.body))

let test_delete_unconfirmed () =
  let r = Image.delete "abc123" in
  check_json_error "no data" (parse ~body:"{}" r);
  check_json_error "data false" (parse ~body:(envelope "false") r)

let test_favorite () =
  let r = Image.favorite "abc123" in
  Alcotest.(check bool)
    "favorited" true
    (get_ok (parse ~body:(envelope {|"favorited"|}) r) = `Favorited);
  let req = to_http ~auth:(`Bearer "token") r in
  check_meth "POST" req;
  check_uri (api ^ "image/abc123/favorite") req

(* Album *)

let album_json =
  Printf.sprintf
    {|{"id":"album1","title":"Cats","description":null,"datetime":1503860087,
       "cover":"lwyNSJO","account_url":null,"account_id":null,
       "views":10,"link":"https://imgur.com/a/album1","images_count":1,
       "images":[%s],"extra":"ignored"}|}
    image_json

let check_form expected (req : Http.request) =
  Alcotest.(check (option string))
    "form content type" (Some "application/x-www-form-urlencoded")
    (header "Content-Type" req);
  Alcotest.(check (list (pair string (list string))))
    "form"
    (List.map (fun (k, v) -> (k, [ v ])) expected)
    (Uri.query_of_encoded req.body)

let test_album_reads () =
  let r = Album.get "album1" in
  check_meth "GET" (to_http r);
  check_uri (api ^ "album/album1") (to_http r);
  let album = get_ok (parse ~body:(envelope album_json) r) in
  Alcotest.(check string) "id" "album1" album.id;
  Alcotest.(check (option string)) "null owner" None album.account_url;
  Alcotest.(check int) "images count" 1 album.images_count;
  Alcotest.(check string) "nested image" "lwyNSJO" (List.hd album.images).id;
  let r = Album.images "album1" in
  check_uri (api ^ "album/album1/images") (to_http r);
  Alcotest.(check int)
    "images" 1
    (List.length (get_ok (parse ~body:(envelope ("[" ^ image_json ^ "]")) r)));
  check_json_error "malformed album"
    (parse ~body:(envelope "{}") (Album.get "x"))

let test_album_writes () =
  let r =
    Album.create ~ids:[ "a"; "b" ] ~title:"cats & dogs" ~description:""
      ~privacy:"hidden" ~layout:"grid" ~cover:"a" ()
  in
  check_meth "POST" (to_http r);
  check_uri (api ^ "album") (to_http r);
  check_form
    [
      ("ids", "a,b");
      ("title", "cats & dogs");
      ("description", "");
      ("privacy", "hidden");
      ("layout", "grid");
      ("cover", "a");
    ]
    (to_http r);
  let created =
    get_ok (parse ~body:(envelope {|{"id":"new","deletehash":"hash"}|}) r)
  in
  Alcotest.(check string) "created" "new" created.id;
  Alcotest.(check (option string))
    "delete hash" (Some "hash") created.deletehash;
  let writes =
    [
      (Album.update ~title:"updated" "hash", "", [ ("title", "updated") ]);
      ( Album.add_images ~deletehashes:[ "h1"; "h2" ] "hash",
        "/add",
        [ ("deletehashes", "h1,h2") ] );
      (Album.set_images ~ids:[] "hash", "", [ ("ids", "") ]);
      ( Album.remove_images "hash" [ "a"; "b" ],
        "/remove_images",
        [ ("ids", "a,b") ] );
    ]
  in
  List.iter
    (fun (r, suffix, fields) ->
      check_meth "POST" (to_http r);
      check_uri (api ^ "album/hash" ^ suffix) (to_http r);
      check_form fields (to_http r);
      Alcotest.check unit_result "acknowledged" (Ok ())
        (parse ~body:(envelope "true") r);
      check_json_error "false acknowledgement"
        (parse ~body:(envelope "false") r))
    writes;
  let r = Album.delete "hash" in
  check_meth "DELETE" (to_http r);
  check_uri (api ^ "album/hash") (to_http r);
  Alcotest.check unit_result "deleted" (Ok ()) (parse ~body:(envelope "true") r);
  let r = Album.favorite "album1" in
  check_meth "POST" (to_http r);
  check_uri (api ^ "album/album1/favorite") (to_http r);
  Alcotest.(check bool)
    "unfavorited" true
    (get_ok (parse ~body:(envelope {|"unfavorited"|}) r) = `Unfavorited)

(* Gallery *)

let gallery_image_json =
  let fields =
    Yojson.Safe.Util.to_assoc (Yojson.Safe.from_string image_json)
    |> List.remove_assoc "tags"
  in
  Yojson.Safe.to_string
    (`Assoc
       (("is_album", `Bool false)
       :: ("points", `Float 12.5)
       :: ("score", `Int 10)
       :: ("tags", `List [ `Assoc [ ("name", `String "cats") ] ])
       :: fields))

let gallery_album_json =
  let fields = Yojson.Safe.Util.to_assoc (Yojson.Safe.from_string album_json) in
  Yojson.Safe.to_string
    (`Assoc (("is_album", `Bool true) :: ("points", `Int 20) :: fields))

let gallery_list_json =
  "[" ^ gallery_image_json ^ "," ^ gallery_album_json ^ "]"

let test_gallery_items () =
  let r = Gallery.list () in
  check_meth "GET" (to_http r);
  check_uri (api ^ "gallery/hot/viral/day/0") (to_http r);
  let items = get_ok (parse ~body:(envelope gallery_list_json) r) in
  (match items with
  | [ Gallery.Image (image, metadata); Gallery.Album (album, album_metadata) ]
    ->
      Alcotest.(check string) "image" "lwyNSJO" image.id;
      Alcotest.(check string) "album" "album1" album.id;
      Alcotest.(check (option (float 0.001)))
        "float points" (Some 12.5) metadata.points;
      Alcotest.(check (option (float 0.001)))
        "integer points" (Some 20.) album_metadata.points;
      Alcotest.(check string) "tag" "cats" (List.hd metadata.tags).name
  | _ -> Alcotest.fail "expected mixed gallery items");
  List.iter
    (fun item ->
      Alcotest.(check bool)
        "wire round trip" true
        (Gallery.item_of_yojson (Gallery.yojson_of_item item) = item))
    items;
  List.iter
    (fun data ->
      check_json_error "bad gallery item" (parse ~body:(envelope data) r))
    [
      "[" ^ image_json ^ "]";
      {|[{"is_album":"true"}]|};
      {|[{"is_album":true}]|};
      "{}";
    ];
  let r =
    Gallery.list ~section:`User ~sort:`Rising ~window:`Month ~page:2
      ~show_viral:false ~mature:true ~album_previews:false ()
  in
  let req = to_http r in
  Alcotest.(check string)
    "listing path" "/3/gallery/user/rising/month/2" (Uri.path req.uri);
  Alcotest.(check (list (pair string (list string))))
    "filters"
    [
      ("showViral", [ "false" ]);
      ("mature", [ "true" ]);
      ("album_previews", [ "false" ]);
    ]
    (Uri.query req.uri)

let test_gallery_search_details () =
  let req =
    to_http (Gallery.search ~sort:`Top ~window:`Year ~page:3 "cats & dogs/#?")
  in
  Alcotest.(check string)
    "search path" "/3/gallery/search/top/year/3" (Uri.path req.uri);
  Alcotest.(check (option string))
    "encoded query" (Some "cats & dogs/#?")
    (Uri.get_query_param req.uri "q");
  List.iter
    (fun (r, path, data) ->
      check_meth "GET" (to_http r);
      check_uri (api ^ path) (to_http r);
      ignore (get_ok (parse ~body:(envelope data) r)))
    [
      (Gallery.image "img", "gallery/image/img", gallery_image_json);
      (Gallery.album "alb", "gallery/album/alb", gallery_album_json);
    ]

let test_gallery_tags () =
  let r = Gallery.tags () in
  check_uri (api ^ "tags") (to_http r);
  let tags =
    get_ok
      (parse
         ~body:
           (envelope
              {|{"tags":[{"name":"cats","followers":42,"extra":true}],"featured":"cats"}|})
         r)
  in
  Alcotest.(check string) "tag" "cats" (List.hd tags).name;
  check_json_error "missing tags" (parse ~body:(envelope "{}") r);
  let r = Gallery.tag ~sort:`Time ~window:`All ~page:1 "cats & dogs" in
  check_uri (api ^ "gallery/t/cats%20&%20dogs/time/all/1") (to_http r);
  let data = {|{"name":"cats & dogs","items":|} ^ gallery_list_json ^ "}" in
  let page = get_ok (parse ~body:(envelope data) r) in
  Alcotest.(check int) "tag items" 2 (List.length page.items)

let () =
  let open Alcotest in
  run "imgur"
    [
      ( "gallery",
        [
          test_case "mixed items and listing" `Quick test_gallery_items;
          test_case "search and details" `Quick test_gallery_search_details;
          test_case "tags" `Quick test_gallery_tags;
        ] );
      ( "album",
        [
          test_case "reads and nested images" `Quick test_album_reads;
          test_case "create and management" `Quick test_album_writes;
        ] );
      ( "connection",
        [
          test_case "client ID headers" `Quick test_client_id_headers;
          test_case "bearer header" `Quick test_bearer_header;
          test_case "no Content-Type without body" `Quick
            test_no_content_type_without_body;
          test_case "JSON body" `Quick test_json_body;
          test_case "parses JSON response" `Quick test_parses_response;
        ] );
      ( "errors",
        [
          test_case "data.error string" `Quick test_api_error;
          test_case "data.error object" `Quick test_api_error_object;
          test_case "rate limit errors[]" `Quick test_rate_limit_error;
          test_case "success false" `Quick test_success_false;
          test_case "non-JSON error" `Quick test_http_error;
          test_case "unexpected status" `Quick test_unexpected_status;
          test_case "invalid JSON" `Quick test_invalid_json;
          test_case "decode error" `Quick test_decode_error;
        ] );
      ( "request",
        [
          test_case "map composes" `Quick test_map;
          test_case "map keeps errors" `Quick test_map_keeps_error;
          test_case "data needs a data field" `Quick test_data_missing;
          test_case "data maps decoder exceptions" `Quick test_data_exceptions;
        ] );
      ( "image",
        [
          test_case "decode" `Quick test_decode_image;
          test_case "get and update" `Quick test_image_completion;
          test_case "upload metadata" `Quick test_upload_metadata;
          test_case "upload" `Quick test_upload;
          test_case "upload_path" `Quick test_upload_path;
          test_case "upload_url" `Quick test_upload_url;
          test_case "delete uses DELETE" `Quick test_delete;
          test_case "delete error" `Quick test_delete_error;
          test_case "delete requires data true" `Quick test_delete_unconfirmed;
          test_case "favorite" `Quick test_favorite;
        ] );
    ]

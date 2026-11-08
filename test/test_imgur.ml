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

(* A fake transport that records every request and returns a canned response. *)
let mock ?(auth = `Client_id "client-123") ?(status = 200) ?(body = ok_body) ()
    =
  let requests = ref [] in
  let transport (req : Connection.request) =
    requests := req :: !requests;
    Lwt.return { Connection.status; body }
  in
  (Connection.make ~transport auth, requests)

let only_request requests =
  match !requests with
  | [ req ] -> req
  | reqs -> Alcotest.failf "expected 1 request, got %d" (List.length reqs)

let header name (req : Connection.request) = List.assoc_opt name req.headers

let meth_to_string : Connection.meth -> string = function
  | `GET -> "GET"
  | `POST -> "POST"
  | `PUT -> "PUT"
  | `DELETE -> "DELETE"

let check_meth expected (req : Connection.request) =
  Alcotest.(check string) "method" expected (meth_to_string req.meth)

let check_uri expected (req : Connection.request) =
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
let multipart_parts (req : Connection.request) =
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

let test_client_id_headers _ () =
  let conn, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Connection.make_request "image/abc" conn in
  let req = only_request requests in
  Alcotest.(check (option string))
    "authorization" (Some "Client-ID client-123")
    (header "Authorization" req);
  Alcotest.(check (option string))
    "user-agent" (Some "ocaml-imgur") (header "User-Agent" req);
  check_meth "GET" req;
  check_uri (api ^ "image/abc") req

(* Regression (bug 3): there was no way to send an OAuth token. *)
let test_bearer_header _ () =
  let conn, requests = mock ~auth:(`Bearer "token-456") () in
  let open Lwt.Syntax in
  let+ _ = Connection.make_request "account/me" conn in
  Alcotest.(check (option string))
    "authorization" (Some "Bearer token-456")
    (header "Authorization" (only_request requests))

let test_no_content_type_without_body _ () =
  let conn, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Connection.make_request "image/abc" conn in
  let req = only_request requests in
  Alcotest.(check (option string))
    "content-type" None
    (header "Content-Type" req);
  Alcotest.(check string) "body" "" req.body

let test_json_body _ () =
  let conn, requests = mock () in
  let open Lwt.Syntax in
  let+ _ =
    Connection.make_request ~meth:`PUT
      ~body:(Connection.json_body (`Assoc [ ("a", `Int 1) ]))
      "x" conn
  in
  let req = only_request requests in
  check_meth "PUT" req;
  Alcotest.(check (option string))
    "content-type" (Some "application/json")
    (header "Content-Type" req);
  Alcotest.(check string) "body" {|{"a":1}|} req.body

let test_parses_response _ () =
  let conn, _ = mock () in
  let open Lwt.Syntax in
  let+ result = Connection.make_request "image/abc" conn in
  let json = get_ok result in
  Alcotest.(check (option json_t))
    "id"
    (Some (`String "lwyNSJO"))
    Yojson.Safe.Util.(json |> member "data" |> member "id" |> fun j -> Some j)

let check_error name ?expect ~status ~body expected =
  let conn, _ = mock ~status ~body () in
  let open Lwt.Syntax in
  let+ result = Connection.make_request ?expect "image/abc" conn in
  Alcotest.(check (result_t json_t)) name (Error expected) result

(* Regression (bug 2): errors used to come back looking like successes. *)
let test_api_error _ () =
  check_error "data.error" ~status:403
    ~body:
      {|{"data":{"error":"Permission denied","request":"/3/image/abc","method":"GET"},"success":false,"status":403}|}
    (`Api (403, "Permission denied"))

let test_api_error_object _ () =
  check_error "data.error.message" ~status:400
    ~body:
      {|{"data":{"error":{"code":1003,"message":"File type invalid","type":"ImgurException"}},"success":false,"status":400}|}
    (`Api (400, "File type invalid"))

let test_rate_limit_error _ () =
  check_error "errors[].detail" ~status:429
    ~body:
      {|{"errors":[{"id":"x","code":"429","status":"Too Many Requests","detail":"Too Many Requests"}]}|}
    (`Api (429, "Too Many Requests"))

let test_success_false _ () =
  check_error "success false" ~status:200
    ~body:{|{"data":{"error":"Nope"},"success":false,"status":200}|}
    (`Api (200, "Nope"))

let test_http_error _ () =
  check_error "html error page" ~status:502 ~body:"<html>Bad Gateway</html>"
    (`Http (502, "<html>Bad Gateway</html>"))

let test_unexpected_status _ () =
  check_error "expect" ~expect:201 ~status:200 ~body:{|{"data":{}}|}
    (`Http (200, {|{"data":{}}|}))

let test_invalid_json _ () =
  let conn, _ = mock ~body:"not json" () in
  let open Lwt.Syntax in
  let+ result = Connection.make_request "image/abc" conn in
  match result with
  | Error (`Json _) -> ()
  | _ -> Alcotest.fail "expected a `Json error"

let test_decode_data_exceptions () =
  let json = Yojson.Safe.from_string (envelope {|{"a":1}|}) in
  let assoc key = function
    | `Assoc fields -> List.assoc key fields
    | _ -> raise Not_found
  in
  Alcotest.(check (result_t json_t))
    "present"
    (Ok (`Int 1))
    (Connection.decode_data (assoc "a") json);
  (match Connection.decode_data (assoc "missing") json with
  | Error (`Json _) -> ()
  | _ -> Alcotest.fail "Not_found: expected a `Json error");
  match Connection.decode_data (fun _ -> Option.get None) json with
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

let test_decode_error _ () =
  let conn, _ = mock ~body:(envelope {|{"id":"abc"}|}) () in
  let open Lwt.Syntax in
  let+ result = Image.upload_url "https://example.com/cat.gif" conn in
  match result with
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

let test_upload _ () =
  let conn, requests = mock () in
  let open Lwt.Syntax in
  let data = "GIF89a\r\n--\x00\xff" in
  let+ result = Image.upload data conn in
  Alcotest.(check string)
    "link" "http://i.imgur.com/lwyNSJO.gif" (get_ok result).link;
  let req = only_request requests in
  check_meth "POST" req;
  check_uri (api ^ "upload") req;
  check_upload_parts ~filename:"image" ~contents:data req

let test_upload_path _ () =
  let path = Filename.temp_file "imgur" ".gif" in
  let contents = String.init 256 Char.chr in
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc contents);
  let conn, requests = mock () in
  let open Lwt.Syntax in
  let+ result = Image.upload_path path conn in
  Sys.remove path;
  ignore (get_ok result);
  check_upload_parts ~filename:(Filename.basename path) ~contents
    (only_request requests)

let test_upload_url _ () =
  let conn, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Image.upload_url "https://example.com/cat.gif" conn in
  let req = only_request requests in
  check_meth "POST" req;
  check_uri (api ^ "upload") req;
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
let test_delete _ () =
  let conn, requests = mock ~body:(envelope "true") () in
  let open Lwt.Syntax in
  let+ result = Image.delete "abc123" conn in
  Alcotest.check unit_result "result" (Ok ()) result;
  let req = only_request requests in
  check_meth "DELETE" req;
  check_uri (api ^ "image/abc123") req

let test_delete_error _ () =
  let conn, _ =
    mock ~status:404
      ~body:
        {|{"data":{"error":"Unable to find an image with the id, abc123"},"success":false,"status":404}|}
      ()
  in
  let open Lwt.Syntax in
  let+ result = Image.delete "abc123" conn in
  Alcotest.check unit_result "result"
    (Error (`Api (404, "Unable to find an image with the id, abc123")))
    result

let check_json_error name = function
  | Error (`Json _) -> ()
  | _ -> Alcotest.failf "%s: expected a `Json error" name

let test_delete_unconfirmed _ () =
  let open Lwt.Syntax in
  let delete body =
    let conn, _ = mock ~body () in
    Image.delete "abc123" conn
  in
  let* empty = delete "{}" in
  check_json_error "no data" empty;
  let+ refused = delete (envelope "false") in
  check_json_error "data false" refused

let test_favorite _ () =
  let conn, requests =
    mock ~auth:(`Bearer "token") ~body:(envelope {|"favorited"|}) ()
  in
  let open Lwt.Syntax in
  let+ result = Image.favorite "abc123" conn in
  Alcotest.(check bool) "favorited" true (get_ok result = `Favorited);
  let req = only_request requests in
  check_meth "POST" req;
  check_uri (api ^ "image/abc123/favorite") req

let () =
  Lwt_main.run
  @@ Alcotest_lwt.run "imgur"
       [
         ( "connection",
           [
             Alcotest_lwt.test_case "client ID headers" `Quick
               test_client_id_headers;
             Alcotest_lwt.test_case "bearer header" `Quick test_bearer_header;
             Alcotest_lwt.test_case "no Content-Type without body" `Quick
               test_no_content_type_without_body;
             Alcotest_lwt.test_case "JSON body" `Quick test_json_body;
             Alcotest_lwt.test_case "parses JSON response" `Quick
               test_parses_response;
           ] );
         ( "errors",
           [
             Alcotest_lwt.test_case "data.error string" `Quick test_api_error;
             Alcotest_lwt.test_case "data.error object" `Quick
               test_api_error_object;
             Alcotest_lwt.test_case "rate limit errors[]" `Quick
               test_rate_limit_error;
             Alcotest_lwt.test_case "success false" `Quick test_success_false;
             Alcotest_lwt.test_case "non-JSON error" `Quick test_http_error;
             Alcotest_lwt.test_case "unexpected status" `Quick
               test_unexpected_status;
             Alcotest_lwt.test_case "invalid JSON" `Quick test_invalid_json;
             Alcotest_lwt.test_case "decode error" `Quick test_decode_error;
             Alcotest_lwt.test_case_sync "decode_data exceptions" `Quick
               test_decode_data_exceptions;
           ] );
         ( "image",
           [
             Alcotest_lwt.test_case_sync "decode" `Quick test_decode_image;
             Alcotest_lwt.test_case "upload" `Quick test_upload;
             Alcotest_lwt.test_case "upload_path" `Quick test_upload_path;
             Alcotest_lwt.test_case "upload_url" `Quick test_upload_url;
             Alcotest_lwt.test_case "delete uses DELETE" `Quick test_delete;
             Alcotest_lwt.test_case "delete error" `Quick test_delete_error;
             Alcotest_lwt.test_case "delete requires data true" `Quick
               test_delete_unconfirmed;
             Alcotest_lwt.test_case "favorite" `Quick test_favorite;
           ] );
       ]

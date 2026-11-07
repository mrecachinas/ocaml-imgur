open Imgur

let ok_body = {|{"data":{"id":"abc123"},"success":true,"status":200}|}

(* A fake transport that records every request and returns [body]. *)
let mock ?(status = 200) ?(body = ok_body) () =
  let requests = ref [] in
  let transport (req : Connection.request) =
    requests := req :: !requests;
    Lwt.return { Connection.status; body }
  in
  (Connection.make ~transport (Some "client-123"), requests)

let only_request requests =
  match !requests with
  | [ req ] -> req
  | reqs -> Alcotest.failf "expected 1 request, got %d" (List.length reqs)

let meth_to_string : Connection.meth -> string = function
  | `GET -> "GET"
  | `POST -> "POST"
  | `PUT -> "PUT"
  | `DELETE -> "DELETE"

let check_meth expected (req : Connection.request) =
  Alcotest.(check string) "method" expected (meth_to_string req.meth)

let check_uri expected (req : Connection.request) =
  Alcotest.(check string) "uri" expected (Uri.to_string req.uri)

let check_body_field field expected (req : Connection.request) =
  let json = Yojson.Basic.from_string req.body in
  Alcotest.(check string)
    field expected
    Yojson.Basic.Util.(json |> member field |> to_string)

let api = "https://api.imgur.com/3/"

let test_headers _ () =
  let handle, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Connection.make_request "image/abc" false handle in
  let req = only_request requests in
  let header name = Cohttp.Header.get req.headers name in
  Alcotest.(check (option string))
    "authorization" (Some "Client-ID client-123") (header "authorization");
  Alcotest.(check (option string))
    "user-agent" (Some "ocaml-imgur") (header "user-agent");
  check_meth "GET" req;
  check_uri (api ^ "image/abc") req

let test_parses_response _ () =
  let handle, _ = mock () in
  let open Lwt.Syntax in
  let+ json = Connection.make_request "image/abc" false handle in
  Alcotest.(check string)
    "id" "abc123"
    Yojson.Basic.Util.(json |> member "data" |> member "id" |> to_string)

let test_upload _ () =
  let handle, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Image.upload "GIF89a" handle in
  let req = only_request requests in
  check_meth "POST" req;
  check_uri (api ^ "upload") req;
  check_body_field "type" "base64" req;
  check_body_field "image" (Base64.encode_exn "GIF89a") req

let test_upload_path _ () =
  let path = Filename.temp_file "imgur" ".gif" in
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc "\x00\x01binary\xff");
  let handle, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Image.upload_path path handle in
  Sys.remove path;
  check_body_field "image"
    (Base64.encode_exn "\x00\x01binary\xff")
    (only_request requests)

let test_upload_url _ () =
  let handle, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Image.upload_url "https://example.com/cat.gif" handle in
  let req = only_request requests in
  check_meth "POST" req;
  check_uri (api ^ "upload") req;
  check_body_field "type" "url" req;
  check_body_field "image" "https://example.com/cat.gif" req

(* Regression: DELETE used to be sent as POST, which updates the image. *)
let test_delete _ () =
  let handle, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Image.delete "abc123" handle in
  let req = only_request requests in
  check_meth "DELETE" req;
  check_uri (api ^ "image/abc123") req

let test_favorite _ () =
  let handle, requests = mock () in
  let open Lwt.Syntax in
  let+ _ = Image.favorite "abc123" handle in
  let req = only_request requests in
  check_meth "POST" req;
  check_uri (api ^ "image/abc123/favorite") req

let test_load_file () =
  let path = Filename.temp_file "imgur" ".bin" in
  let contents = String.init 256 Char.chr in
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc contents);
  let loaded = load_file path in
  Sys.remove path;
  Alcotest.(check string) "contents" contents loaded

let () =
  Lwt_main.run
  @@ Alcotest_lwt.run "imgur"
       [
         ( "connection",
           [
             Alcotest_lwt.test_case "sends auth headers" `Quick test_headers;
             Alcotest_lwt.test_case "parses JSON response" `Quick
               test_parses_response;
           ] );
         ( "image",
           [
             Alcotest_lwt.test_case "upload" `Quick test_upload;
             Alcotest_lwt.test_case "upload_path" `Quick test_upload_path;
             Alcotest_lwt.test_case "upload_url" `Quick test_upload_url;
             Alcotest_lwt.test_case "delete uses DELETE" `Quick test_delete;
             Alcotest_lwt.test_case "favorite" `Quick test_favorite;
           ] );
         ( "util",
           [ Alcotest_lwt.test_case_sync "load_file" `Quick test_load_file ] );
       ]

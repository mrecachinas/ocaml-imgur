let transport (req : Imgur.Http.request) =
  let open Lwt.Syntax in
  let headers = Cohttp.Header.of_list req.headers in
  let body = Cohttp_lwt.Body.of_string req.body in
  let* resp, body =
    Cohttp_lwt_unix.Client.call ~headers ~body ~chunked:false
      (req.meth :> Cohttp.Code.meth)
      req.uri
  in
  let+ body = Cohttp_lwt.Body.to_string body in
  {
    Imgur.Http.status =
      Cohttp.Response.status resp |> Cohttp.Code.code_of_status;
    body;
  }

let run conn r =
  Lwt.map (Imgur.Request.parse r) (transport (Imgur.Request.to_http conn r))

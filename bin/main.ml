let usage () =
  prerr_endline
    "usage: imgur <image-path>\n\n\
     Uploads an image and prints Imgur's response as JSON.\n\n\
     Environment:\n\
    \  IMGUR_TOKEN  OAuth access token; uploads to your account\n\
    \  IMGUR_KEY    Client ID; uploads anonymously (used if IMGUR_TOKEN is \
     unset)";
  exit 2

let auth () =
  match (Sys.getenv_opt "IMGUR_TOKEN", Sys.getenv_opt "IMGUR_KEY") with
  | Some token, _ when token <> "" -> `Bearer token
  | _, Some key when key <> "" -> `Client_id key
  | _ ->
      prerr_endline "imgur: set IMGUR_KEY (client ID) or IMGUR_TOKEN";
      exit 2

let () =
  match Sys.argv with
  | [| _; path |] -> (
      let conn =
        Imgur.Connection.make ~transport:Imgur_unix.transport (auth ())
      in
      match Lwt_main.run (Imgur.Image.upload_path path conn) with
      | Ok image ->
          print_endline
            (Yojson.Safe.pretty_to_string (Imgur.Image.yojson_of_t image))
      | Error e ->
          prerr_endline ("imgur: " ^ Imgur.error_to_string e);
          exit 1
      | exception Sys_error msg ->
          prerr_endline ("imgur: " ^ msg);
          exit 1)
  | _ -> usage ()

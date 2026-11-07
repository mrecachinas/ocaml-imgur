let () =
  match Sys.argv with
  | [| _; path |] ->
      Lwt_main.run
        (let open Lwt.Syntax in
         let handle = Imgur.Connection.make None in
         let* json = Imgur.Image.upload_path path handle in
         Lwt_io.printl (Yojson.Basic.pretty_to_string json))
  | _ ->
      prerr_endline "usage: imgur <image-path>";
      exit 2

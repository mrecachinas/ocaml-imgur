open Lwt
  
let program =
  Imgur.Connection.make None |> return >>=
    fun handle ->
       Imgur.Image.upload_path "test/foo.gif" handle >>=
         fun j -> (Yojson.Basic.pretty_to_string j) |> Lwt_io.printl
  
let () = Lwt_main.run program

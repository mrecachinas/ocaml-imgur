OCaml bindings for the Imgur API
================================

OCaml bindings for [Imgur's REST API v3](https://apidocs.imgur.com/), using Lwt.

> **Heads up:** Imgur has stopped accepting new API client registrations
> (`api.imgur.com/oauth2/addclient` redirects to the homepage), and Imgur is
> unavailable in the UK. Existing client IDs and tokens still work.

The library covers:

- **Image:** get, upload (with optional title/description), update, delete and favorite.
- **Album:** get, list images, create, update, delete, favorite, and add/remove/set images.
- **Gallery:** section listings, search, image/album details, tags and tagged listings.
- **Comment:** get, replies, create, delete and vote.
- **Account:** profile, images, albums, favorites and settings.
- **OAuth:** refresh an existing token.

Gallery and Account are read-only; undocumented Conversation, Meme and
Notifications endpoints are not exposed.

```mermaid
flowchart LR
  app[Your code] --> img["Imgur.Image.upload …<br/>(returns 'a Request.t)"]
  img --> run{{"run"}}
  run --> unix["Imgur_unix.run<br/>(cohttp-lwt-unix + TLS)"]
  run -.-> own["your own runner:<br/>Request.to_http → send → Request.parse"]
  unix --> api[(api.imgur.com)]
  own -.-> api
```

The core `imgur` library does no network I/O and doesn't depend on Lwt. Each
API call is a value of type `'a Imgur.Request.t`: it knows how to build its
HTTP request (`Request.to_http`) and how to interpret the response
(`Request.parse`). The `imgur.unix` library sends calls with
`cohttp-lwt-unix`. To use another HTTP client, or Eio/Async/blocking I/O, do
those two steps around your own client:

```ocaml
let run conn r = Imgur.Request.parse r (my_send (Imgur.Request.to_http conn r))
```

Calls can be adapted with `Request.map` (and `Request.data` to decode Imgur's
`"data"` field), which is how new endpoints are defined. For example, fetching
just an image's title:

```ocaml
let get_image_title id =
  Imgur.Image.get id
  |> Imgur.Request.map (fun (image : Imgur.Image.t) -> image.title)
```

## Build

Requires OCaml >= 4.14 on a 64-bit platform, and [opam](https://opam.ocaml.org/).
Decoded timestamps and sizes use OCaml's native `int`, which is too small for
current Unix timestamps on 32-bit targets.

```bash
opam install . --deps-only --with-test --with-doc
dune build
dune test
dune build @doc   # API docs in _build/default/_doc/_html
```

Alternatively, open the repo in the included [dev container](.devcontainer/devcontainer.json), which installs OCaml 5.4, the project's dependencies, `ocaml-lsp-server`, and `ocamlformat`.

Pull requests run build, tests, docs, and formatting in one Linux/OCaml 5 job.
Pushes to `main`, tags, and manual CI runs also build and test on OCaml 4.14
and macOS.

## Library usage

Add `imgur` and `imgur.unix` to your dune `libraries`.

```ocaml
let () =
  let conn = Imgur.Connection.make (`Client_id "YOUR_CLIENT_ID") in
  match Lwt_main.run (Imgur_unix.run conn (Imgur.Image.upload_path "cat.gif")) with
  | Ok image ->
      Printf.printf "%s (delete hash: %s)\n" image.link
        (Option.value image.deletehash ~default:"-")
  | Error e -> prerr_endline (Imgur.error_to_string e)
```

Authentication is explicit:

- `` `Client_id id `` uploads anonymously and reads public data.
- `` `Bearer token `` uses an OAuth 2 access token, for anything tied to a
  user's account (uploading to the account, favoriting, deleting by ID).

`Imgur_unix.run` returns `(_, Imgur.error) result Lwt.t`. HTTP status codes are
checked, and Imgur's error messages (including rate limiting) come back as
`` `Api (status, message) ``.

### Endpoint examples

These are request values; send them with `Imgur_unix.run conn` as above:

```ocaml
let upload = Imgur.Image.upload_path ~title:"My cat" "cat.gif"
let album = Imgur.Album.create ~title:"Cats" ~ids:["image1"; "image2"] ()
let search = Imgur.Gallery.search ~sort:`Top ~window:`Week "cats"
let replies = Imgur.Comment.replies 42
let favorites = Imgur.Account.favorites ~page:1 "example"
let settings = Imgur.Account.settings ()
```

Album creation returns an `Album.created` record with the ID and optional
delete hash. Use the delete hash for anonymous album writes, or the ID with
OAuth for an owned album. Comment writes and Account settings require OAuth.
Omitted update fields are left unchanged; an empty string clears metadata.

Gallery listings, search and account favorites return `Gallery.item` values:
`Gallery.Image (image, metadata)` or `Gallery.Album (album, metadata)`.
The shared metadata includes scores and tags. `Account.pro_expiration` preserves
the API's integer-or-boolean value as `Timestamp` or `Flag`.

Refresh tokens using credentials from your environment, not source code:

```ocaml
let refresh =
  Imgur.OAuth.refresh
    ~client_id:(Sys.getenv "IMGUR_KEY")
    ~client_secret:(Sys.getenv "IMGUR_CLIENT_SECRET")
    ~refresh_token:(Sys.getenv "IMGUR_REFRESH_TOKEN") ()
```

This posts to `/oauth2/token`, not `/3/oauth2/token`, and does not send the
connection's Authorization header. Run it like any other request, then use
the returned `OAuth.token.access_token` to create a new OAuth connection.
Token storage and subsequent refresh scheduling are left to the application.

### Verification

Tests use mock HTTP responses and fixtures based on the documented model fields;
they never call Imgur. New endpoints have not been verified live because new API
client IDs are unavailable. Records ignore extra fields, and optional fields
tolerate missing/null values. Gallery scores and Account reputation accept
integer and floating-point JSON numbers.

## Command-line tool

`imgur <image-path>` uploads an image and prints the decoded response.
`IMGUR_TOKEN` (an OAuth token, uploads to your account) takes precedence over
`IMGUR_KEY` (a client ID, uploads anonymously).

```console
$ export IMGUR_KEY=<IMGUR CLIENT ID>
$ dune exec imgur -- path/to/image.gif
{
  "id": "lwyNSJO",
  "title": null,
  "description": null,
  "datetime": 1503860087,
  "type": "image/gif",
  "animated": true,
  "width": 400,
  "height": 250,
  "size": 232145,
  "views": 0,
  "deletehash": "qZGLUn7766XT6xE",
  "name": "",
  "link": "http://i.imgur.com/lwyNSJO.gif",
  "mp4": "http://i.imgur.com/lwyNSJO.mp4",
  "gifv": "http://i.imgur.com/lwyNSJO.gifv",
  "favorite": false,
  "nsfw": null,
  "bandwidth": 0,
  "section": null,
  "mp4_size": null,
  "looping": true,
  "vote": null,
  "in_gallery": false
}
```

Errors go to stderr, and the exit status is 1:

```console
$ IMGUR_KEY=bogus dune exec imgur -- path/to/image.gif
imgur: Imgur API error (HTTP 429): Too Many Requests
```

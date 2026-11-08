OCaml bindings for the Imgur API
================================

OCaml bindings for [Imgur's REST API v3](https://apidocs.imgur.com/), using Lwt.

> **Heads up:** Imgur has stopped accepting new API client registrations
> (`api.imgur.com/oauth2/addclient` redirects to the homepage), and Imgur is
> unavailable in the UK. Existing client IDs and tokens still work.

So far the library covers image upload, delete and favorite.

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
an image's details:

```ocaml
let get_image id =
  Imgur.Request.make ("image/" ^ id) |> Imgur.Request.data Imgur.Image.t_of_yojson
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
  "nsfw": null
}
```

Errors go to stderr, and the exit status is 1:

```console
$ IMGUR_KEY=bogus dune exec imgur -- path/to/image.gif
imgur: Imgur API error (HTTP 429): Too Many Requests
```

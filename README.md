OCaml bindings for Imgur API
============================

## Build

Requires OCaml >= 4.14 and [opam](https://opam.ocaml.org/).

```bash
opam install . --deps-only --with-test
dune build
dune test
```

## Example

```bash
$ export IMGUR_KEY=<IMGUR CLIENT ID>
$ dune exec imgur -- path/to/image.gif
{
  "data": {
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
    "bandwidth": 0,
    "vote": null,
    "favorite": false,
    "nsfw": null,
    "section": null,
    "account_url": null,
    "account_id": 0,
    "is_ad": false,
    "in_most_viral": false,
    "tags": [],
    "ad_type": 0,
    "ad_url": "",
    "in_gallery": false,
    "deletehash": "qZGLUn7766XT6xE",
    "name": "",
    "mp4": "http://i.imgur.com/lwyNSJO.mp4",
    "gifv": "http://i.imgur.com/lwyNSJO.gifv",
    "mp4_size": 0,
    "link": "http://i.imgur.com/lwyNSJO.gif",
    "looping": true
  },
  "success": true,
  "status": 200
}
```

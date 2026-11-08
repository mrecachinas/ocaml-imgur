#!/usr/bin/env bash
set -euo pipefail

opam update -y
opam install -y . --deps-only --with-test
opam install -y ocaml-lsp-server ocamlformat.0.29.0

# Devcontainers bypass the image's `opam exec` entrypoint, so load the switch
# environment in interactive shells.
if ! grep -q 'opam env' ~/.bashrc 2>/dev/null; then
  echo 'eval "$(opam env)"' >> ~/.bashrc
fi

opam exec -- dune build

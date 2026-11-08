#!/usr/bin/env bash
set -euo pipefail

# The image defaults to an older opam; switch to a newer bundled release and
# migrate the root. Sandboxing (bubblewrap) doesn't work inside the container.
sudo ln -f /usr/bin/opam-2.6 /usr/bin/opam
opam init --reinit -ni --disable-sandboxing -y

opam update -y
# Install from the opam file rather than `.` so opam doesn't shell out to git,
# which fails when the workspace is a git worktree whose `.git` points outside
# the container.
opam install -y --deps-only --with-test --with-doc ./imgur.opam
opam install -y ocaml-lsp-server ocamlformat.0.29.0

# Devcontainers bypass the image's `opam exec` entrypoint, so load the switch
# environment in interactive shells.
if ! grep -q 'opam env' ~/.bashrc 2>/dev/null; then
  echo 'eval "$(opam env)"' >> ~/.bashrc
fi

opam exec -- dune build

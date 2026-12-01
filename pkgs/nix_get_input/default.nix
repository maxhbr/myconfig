# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# `nix_get_input` — print the store path of the pinned (flake.lock)
# revision of a flake input. The flake is guessed by walking up from the
# current working directory until a `flake.nix` is found (git worktrees
# under `<repo>__worktrees/` are resolved to their base repo), so the
# command works from any subdirectory — and inside sandboxed agent
# sessions whose `$PWD` is a worktree payload.
{
  lib,
  stdenv,
  writeShellApplication,
  nix,
  coreutils,
}:

writeShellApplication {
  name = "nix_get_input";

  runtimeInputs = [
    nix
    coreutils
  ];

  text = ''
    set -euo pipefail

    if [ "$#" -ne 1 ]; then
      echo "Usage: nix_get_input <input-name>" >&2
      echo "  Prints the nix store path of the pinned (flake.lock) version" >&2
      echo "  of the flake input <input-name>. The flake is guessed from" >&2
      echo "  the current working directory (nearest ancestor with flake.nix)." >&2
      exit 1
    fi

    input_name="$1"

    # Walk up from $PWD until a flake.nix appears. A git worktree payload
    # of the shape <repo>__worktrees/<name> has no flake.nix of its own, so
    # redirect to the base checkout one level up — it pins the same
    # flake.lock as the worktree was branched from.
    flake_dir="$PWD"
    while [ "$flake_dir" != "/" ]; do
      if [ -e "$flake_dir/flake.nix" ]; then
        break
      fi
      case "$flake_dir" in
        *__worktrees/*)
          flake_dir="$(dirname "$flake_dir")/.."
          flake_dir="$(cd "$flake_dir" && pwd)"
          ;;
        *)
          flake_dir="$(dirname "$flake_dir")"
          ;;
      esac
    done

    if [ ! -e "$flake_dir/flake.nix" ]; then
      echo "nix_get_input: no flake.nix found in any parent of $PWD" >&2
      exit 1
    fi

    flake="git+file://$flake_dir"

    nix eval \
        --raw \
        --impure \
        --expr "
    let
      flake = builtins.getFlake (\"$flake\");
      input = flake.inputs.\"''${input_name}\" or
        (throw \"flake input ''${input_name} does not exist\");
    in
      input.outPath
    "
  '';

  meta = {
    description = "Print the store path of the locked revision of a flake input, guessing the flake from the current directory";
    platforms = lib.platforms.unix;
    mainProgram = "nix_get_input";
  };
}

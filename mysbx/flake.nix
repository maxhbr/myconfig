# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# The mysbx project's own flake. Consumed by the myconfig flake as a
# `path:` input (`mysbx.url = "path:./mysbx"`), so the project is
# store-copied at evaluation and nothing under this tree can reach
# back into myconfig by relative path — the flake outputs are the
# only interface:
#
#   lib.sandboxConfigLib  the `mkSandboxConfig` helper (nix/sandbox-config.nix)
#                         that tool modules use to mount their
#                         home-manager-deployed configuration into a
#                         sandbox.
#   lib.mysbxInformFragments  the shared fragments of the
#                         `/mysbx-inform` skill (nix/mysbx-inform/:
#                         template.md, backends.json, networks.json):
#                         the briefing template and the backend/
#                         network capability prose. The agent-harness
#                         integrations (pi's generated extension,
#                         freehand's sandbox shim renderer) substitute
#                         the `{{placeholders}}` from the run's
#                         MYSBX_* environment; harnesses that want a
#                         rendered example use `renderMysbxInform`.
#   nixosModules.mysbx    the NixOS module (default.nix, podman.nix, mcp.nix).
#                         It defines `myconfig.ai.dev.mysbx.*` and reads the
#                         umbrella options around it — a host that imports it
#                         is expected to carry the myconfig module set too.
#   packages.mysbx        the wrapped CLI (nix/mysbx.nix) on its own, for
#                         `nix build ./mysbx#mysbx` standalone iteration.
{
  description = "mysbx — the sandboxing CLI of myconfig";

  inputs.nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-linux"
      ];
      eachSystem = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      lib.sandboxConfigLib = import ./nix/sandbox-config.nix;

      # The `/mysbx-inform` skill fragments — mysbx's own briefing
      # material, kept next to the design docs they summarize. The
      # backends/networks maps mirror mysbx-rs/src/backends.rs
      # REGISTRY and docs/design/config.md D20/D21/D27.
      lib.mysbxInformFragments = {
        template = ./nix/mysbx-inform/template.md;
        backends = ./nix/mysbx-inform/backends.json;
        networks = ./nix/mysbx-inform/networks.json;
      };

      nixosModules.mysbx = import ./default.nix;

      packages = eachSystem (pkgs: rec {
        mysbx = pkgs.callPackage ./nix/mysbx.nix { };
        mysbx-task-skill = pkgs.runCommand "mysbx-task-skill" { } ''
          mkdir -p $out/share/skills/mysbx-task
          install -Dm 0644 ${./skills/mysbx-task/SKILL.md} $out/share/skills/mysbx-task/SKILL.md
        '';
        default = mysbx;
      });

      devShells = eachSystem (pkgs: {
        default = pkgs.mkShell {
          packages = with pkgs; [
            cargo
            rustc
            rustfmt
            clippy
            rust-analyzer
          ];
          RUST_SRC_PATH = pkgs.rustPlatform.rustLibSrc;
        };
      });
    };
}

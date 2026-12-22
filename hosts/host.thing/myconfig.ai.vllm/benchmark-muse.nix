# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# `benchmark-muse` — benchmark runner for the Muse-Glimmer-1.5-30B-NVFP4
# vLLM candidates on the RTX 5090. The Python logic lives in
# ../../../tests/benchmark_muse.py (no Nix interpolations); it drives the
# generated launcher's --dump-profiles-json / --effective-config-json /
# --dry-run modes and writes results outside the tracked tree
# (~/benchmarks/muse-glimmer by default).
{
  pkgs,
  lib,
  config,
  ...
}:
let
  benchmarkMuse = pkgs.writeShellApplication {
    name = "benchmark-muse";
    runtimeInputs = [
      pkgs.python3
      pkgs.podman
      pkgs.curl
    ];
    text = ''
      exec ${pkgs.python3}/bin/python3 "${../../../tests/benchmark_muse.py}" "$@"
    '';
  };
in
{
  config = lib.mkIf (config.myconfig.ai.llmops.enable or false) {
    # Per-user CLI (mhuber) instead of environment.systemPackages:
    # build-pkg-for-host.sh builds a single entry of home.packages, so this
    # placement enables building/testing benchmark-muse without a full
    # system rebuild.
    home-manager.sharedModules = [
      { home.packages = [ benchmarkMuse ]; }
    ];
  };
}

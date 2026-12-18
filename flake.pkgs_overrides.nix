# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT

# ============================================================================
# Local Package Overrides (upstream nixpkgs bug workarounds)
# ============================================================================
#
# This module applies overlays that patch packages in nixpkgs to work around
# upstream bugs that have not yet been fixed or merged. Each override has a
# comment explaining the bug and when it can be removed.
#
# | Package          | Problem                                                    |
# | ---------------- | ---------------------------------------------------------- |
# | voxtype-onnx     | nixpkgs builds without any `osd-*` cargo feature, so       |
# |                  | neither `voxtype-osd-gtk4` nor `voxtype-osd-native` lands  |
# |                  | on PATH and the `voxtype-osd` launcher crashes on every    |
# |                  | daemon start. Override builds the `osd-gtk4` feature +     |
# |                  | GTK4 deps.                                                 |
# | eternal-         | The pinned package runs chown-based integration tests and |
# | terminal         | a parallel C++20 PCH build that the f13 mysbx build        |
# |                  | sandbox cannot host (`/run/mysbx-nix/state/builds`);       |
# |                  | `doCheck = false` and `enableParallelBuilding = false`     |
# |                  | work around both. Not removable via any nixpkgs bump.     |
# | waybar           | 0.16.0 regressed label centering: custom/* modules and     |
# |                  | niri/workspaces text hugs the module's start edge and CSS  |
# |                  | backgrounds cover only the glyph. Patched until fixed      |
# |                  | upstream.                                                  |
# | waybar (tests)   | The SleeperThread stress test arms `alarm(5)`, which is    |
# |                  | too tight under parallel build load and fails the build    |
# |                  | with `-1 == 0`. Upstream raised it to 60s; backport the    |
# |                  | test-only fix.                                             |
# | gcc-arm-         | The prebuilt tarball bundles its own gdb 17.2 plus         |
# | embedded         | `include/gdb/`, `share/gdb/**` and gdb info pages, which |
# |                  | conflict with the multitarget `pkgs.gdb` in the same      |
# |                  | `pkgs.buildEnv` (differing `include/gdb/jit-reader.h`,     |
# |                  | `share/gdb/python/*`, info pages). Override strips the     |
# |                  | bundled gdb files.                                         |
#
# When removing an override, also drop its entry here and rebuild.

{ }:
{
  ...
}:

{
  nixpkgs.overlays = [
    # voxtype-onnx: build the optional `osd-gtk4` cargo feature so the GTK4
    # OSD binary (`voxtype-osd-gtk4`) ships with the package. Upstream nixpkgs
    # builds voxtype with no OSD feature enabled, so the always-built
    # `voxtype-osd` launcher fails with:
    #   voxtype-osd: neither 'voxtype-osd-native' nor 'voxtype-osd-gtk4'
    #   was found on PATH or next to this binary.
    # …on every daemon start, then gives up after 3 retries.
    #
    # `voxtype-onnx` is a separate top-level attribute
    # (callPackage ... { onnxSupport = true; }), so the override must target
    # it directly, not `voxtype`. `overrideAttrs` targets `cargoBuildFeatures`
    # (the derivation attr the cargo-build-hook actually reads — `buildFeatures`
    # is only an input to buildRustPackage's flag computation, which already
    # ran) and appends the GTK4 runtime libs to `buildInputs`. The optional deps
    # are already pinned in Cargo.lock, so `cargoHash` is unchanged.
    #
    # (The same override previously targeted `voxtype-vulkan`; that variant
    # is no longer used since the voxtype config switched from Whisper to
    # Parakeet, so only the onnx variant is patched now.)
    #
    # Upstream issue: https://github.com/NixOS/nixpkgs/issues/533080
    #
    # TODO: remove once nixpkgs enables `osd-gtk4` (or `osd-native`) in
    # pkgs/by-name/vo/voxtype/package.nix.
    (_final: prev: {
      voxtype-onnx = prev.voxtype-onnx.overrideAttrs (old: {
        cargoBuildFeatures = (old.cargoBuildFeatures or [ ]) ++ [ "osd-gtk4" ];
        cargoCheckFeatures = (old.cargoCheckFeatures or old.cargoBuildFeatures or [ ]) ++ [ "osd-gtk4" ];
        buildInputs = (old.buildInputs or [ ]) ++ [
          prev.gtk4
          prev.gtk4-layer-shell
          prev.cairo
          prev.glib
        ];
      });
    })

    # eternal-terminal: the C++17→C++20 bump (needed against the
    # `abseil-cpp_20260817.0` + `protobuf 36.2` toolchain) is now shipped
    # upstream via the package's `cmake-cxx-version.patch` and
    # `thread-pool-c++20-result-of.patch`, so no patching is needed here.
    #
    # `doCheck = false` and `enableParallelBuilding = false` are still needed
    # for the sandbox the f13 build runs in (`/run/mysbx-nix/state/builds`):
    # - the integration tests spawn an et daemon that `chown`s its socket
    #   path, which fails with `Error: (22): Invalid argument` there;
    # - at `-j24` the C++20 PCH makes parallel `cc1plus` processes OOM the
    #   build sandbox (`Killed signal terminated program cc1plus`).
    #
    # TODO: remove once the build sandbox supports the chown-based
    # integration tests and the PCH memory footprint.
    (_self: prev: {
      eternal-terminal = prev.eternal-terminal.overrideAttrs (_old: {
        doCheck = false;
        enableParallelBuilding = false;
      });
    })

    # waybar 0.16.0 (nixpkgs bump landed with the 2026-11-12 system switch)
    # re-based the custom/* module from ALabel to AIconLabel and gave
    # niri/workspaces a per-workspace Workspace widget. Both wrap the
    # previously-bare Gtk::Label in a Gtk::Box packed without expand/fill,
    # so on a vertical bar the text hugs the module's start edge and CSS
    # backgrounds (the blinking error state of custom/mbsync-get-status)
    # cover only the glyph instead of the full module width. GTK3 CSS
    # cannot restore the 0.15.0 layout, so patch the packing to fill the
    # label along the box's main axis.
    #
    # See doc/TODOs/drop-waybar-0.16-label-centering-patch.md.
    #
    # TODO: remove once a waybar release fixes these packing regressions
    # and the nixpkgs input carries it.
    (_final: prev: {
      waybar = prev.waybar.overrideAttrs (old: {
        patches = (old.patches or [ ]) ++ [
          ./modules/myconfig.desktop.wayland/programs.waybar/patches/fix-0.16-label-centering.patch
          # test/utils/sleeper_thread.cpp: raise the subprocess watchdog from
          # 5s to 60s (upstream 7edd207e). The stress test does 400 thread
          # create/join pairs and 20,000 sched_yield() calls and overruns 5s
          # when the build host's cores are busy, failing with `-1 == 0`.
          #
          # See doc/TODOs/drop-waybar-sleeper-thread-test-timeout-patch.md.
          ./modules/myconfig.desktop.wayland/programs.waybar/patches/fix-sleeper-thread-test-timeout.patch
        ];
      });
    })

    # gcc-arm-embedded: the prebuilt ARM toolchain tarball bundles its own
    # arm-none-eabi-gdb (17.2) plus `include/gdb/`, `share/gdb/**` and gdb's
    # info pages. nixpkgs' `gdb` is built `--enable-targets=all`, so it
    # already debugs arm-none-eabi (and riscv64 et al.) and is pulled into
    # the same mysbx buildEnv on p14/thing. Both ship the same subpaths with
    # *differing* content (`include/gdb/jit-reader.h`, `share/gdb/python/*`,
    # `share/info/{gdb,annotate,ctf-spec,sframe-spec,stabs}.info`), which
    # `pkgs.buildEnv` refuses to merge (identical files would be fine, but
    # these differ between gdb 17.2 and the 15.3.rel2 tarball's bundled copy):
    #   pkgs.buildEnv error: two given paths contain a conflicting subpath:
    #     gdb-17.2/include/gdb/jit-reader.h
    #     gcc-arm-embedded-15.3.rel2/include/gdb/jit-reader.h
    # dragging mysbx-tools and the whole toplevel build into a cascade.
    # Strip the bundled gdb files; the multitarget `pkgs.gdb` in the same env
    # fully replaces them.
    (_final: prev: {
      gcc-arm-embedded = prev.gcc-arm-embedded.overrideAttrs (_old: {
        installPhase = (prev.gcc-arm-embedded.installPhase or "") + ''
          rm -rf $out/include/gdb $out/share/gdb
          rm -f $out/bin/arm-none-eabi-gdb $out/bin/arm-none-eabi-gdb-add-index
          rm -f $out/share/info/{gdb,annotate,ctf-spec,sframe-spec,stabs}.info $out/share/info/dir
        '';
      });
    })
  ];
}

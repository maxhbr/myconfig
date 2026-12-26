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
# | python3.14       | podman-py 5.8.0 unit tests assert uppercase `%2F` in      |
# | (podman-py)      | socket-path URLs; Python 3.14's urllib normalizes to       |
# |                  | lowercase `%2f`, failing 5 tests. disabledTests override.  |
# | platformio-core  | nixpkgs pins marshmallow 3.26.1 in an inner python        |
# |                  | scope, whose pyproject requires `flit_core<4` while the    |
# |                  | inherited build-system resolves to flit-core 4.2.0.        |
# |                  | Override injects flit-core_3 into that scope.              |
# | python3.14       | fastmcp 3.4.7's test_storage_data_structure snapshots the |
# | (fastmcp)        | stored OAuth client without the mcp 2.x `issuer` field;   |
# |                  | the SDK's model_dump carries it, failing the build.       |
# |                  | disabledTests override (nixpkgs#607352).                 |
# | python3.14       | opentelemetry-instrumentation-fastapi 0.64b0 tests fail   |
# | (otel-fastapi)   | against fastapi 0.162.0 (middleware stack / span-count      |
# |                  | skew). disabledTests override.                            |
# | ranger           | 1.9.4-unstable-2026-11-26 ships no dist metadata, failing  |
# |                  | pythonMetadataCheckPhase. dontCheckPythonMetadata.        |
# | gnustep-base     | 1.29.0 configure/build breaks under clang 23: the          |
# |                  | -fconstant-string-class check and a BLOCK_SCOPE ivar      |
# |                  | hit new hard errors. Patch + -Wno-error flag.              |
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

    # eternal-terminal 7.1.1 (nixpkgs 98a99667) sets `CMAKE_CXX_STANDARD 20`
    # itself; only `thread-pool-c++20-result-of.patch` remains upstream.
    #
    # `doCheck = false` and `enableParallelBuilding = false` are still needed
    # for the sandbox the f13 build runs in (`/run/mysbx-nix/state/builds`):
    # - the Catch2 tests still construct `UserTerminalRouter`, whose
    #   constructor `FATAL_FAIL(::chown(...))`s its socket path (fails with
    #   `Error: (22): Invalid argument` there) — upstream's 7.1.1
    #   `disabledTests` list does not cover the router/server-lifecycle
    #   tests;
    # - `target_precompile_headers` (CMakeLists.txt) still builds a C++20
    #   PCH, and parallel `cc1plus` processes OOM the build sandbox at
    #   `-j24` (`Killed signal terminated program cc1plus`).
    #
    # See doc/TODOs/drop-eternal-terminal-build-fixes.md.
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
    # python3.14 podman-py 5.8.0: under Python 3.14, urllib normalizes the
    # percent-encoded unix socket path in URLs to lowercase (%2f), but the
    # unit tests assert the literal uppercase form (%2F), failing 5 tests
    # (test_list_sparse_*, test_reload_with_compatible_options) with
    # case-only AssertionError mismatches. The library behavior is
    # unaffected; only the test expectations are stale.
    #
    # See doc/TODOs/drop-python314-podman-py-disabled-tests.md.
    #
    # TODO: remove once nixpkgs' podman-py test suite passes under
    # Python 3.14 (podman-py release with updated test expectations or a
    # nixpkgs-side disabledTests entry).
    (
      _final: prev:
      let
        pyTestsOff = pyFinal: pyPrev: {
          podman = pyPrev.podman.overrideAttrs (old: {
            disabledTests = (old.disabledTests or [ ]) ++ [
              "test_list_sparse_compat_default"
              "test_list_sparse_compat_true"
              "test_list_sparse_libpod_default"
              "test_list_sparse_libpod_false"
              "test_reload_with_compatible_options"
            ];
          });
        };
      in
      {
        # packageOverrides only feeds the passthru package scope, so the
        # python314 derivation itself (and its reverse dependencies) keeps
        # its outPath — no interpreter rebuild cascade.
        python314 = prev.python314.override (old: {
          packageOverrides = prev.lib.composeExtensions (old.packageOverrides or (_: _: { })) pyTestsOff;
        });
      }
    )
    # platformio-core: nixpkgs pins marshmallow 3.26.1 inside a private
    # python scope (`python3.override { packageOverrides = ... }`). That pin
    # inherits `build-system = [ flit-core ]` from the scope's 4.4.0
    # marshmallow, resolving to flit-core 4.2.0 — but marshmallow 3.26.1's
    # pyproject requires `flit_core<4`, so pypaBuildPhase aborts with
    # "ERROR Unmet dependencies". platformio-core 6.2.0 itself accepts
    # marshmallow <5 (the pin is stale — see nixpkgs PR #607168), but the
    # pin lives in the package *expression*, which no outer overrideAttrs
    # can reach. Instead pass a python3 stub whose `.override` re-composes
    # our marshmallow build-system fix (flit-core_3) on top of whatever
    # packageOverrides the expression requests, so the inner pin keeps the
    # working builder.
    #
    # See doc/TODOs/drop-nixpkgs-cdaea04-build-fixes.md.
    #
    # TODO: remove once nixpkgs drops the marshmallow pin (PR #607168) or
    # builds it against flit-core 3.x.
    (
      _final: prev:
      let
        fixMarshmallow = pyFinal: pyPrev: {
          marshmallow = pyPrev.marshmallow.overridePythonAttrs (_old: {
            build-system = [ pyPrev.flit-core_3 ];
          });
        };
        python3ForPlatformio = prev.python3.override (old: {
          packageOverrides = prev.lib.composeExtensions (old.packageOverrides or (_: _: { })) fixMarshmallow;
        });
      in
      {
        platformio-core = prev.platformio-core.override {
          # `.override` on the interpreter *replaces* packageOverrides, so a
          # plain fixed-point python3 would lose the fix inside the pin's
          # scope. The stub re-composes it after the expression's own
          # overrides, keeping the flit-core_3 builder in place.
          python3 = python3ForPlatformio // {
            override =
              args:
              (python3ForPlatformio.override (
                args
                // {
                  packageOverrides = prev.lib.composeExtensions (args.packageOverrides or (_: _: { })) fixMarshmallow;
                }
              ));
          };
        };
      }
    )
    # python3.14 opentelemetry-instrumentation-fastapi 0.64b0: the test
    # suite fails against fastapi 0.162.0 (span-count mismatches like
    # `7 != 3` in sub-app tests; `TestFastAPIFallback.test_no_instrumentation`
    # sees spans after instrumentation skipped on the changed middleware
    # stack). Library behavior is unaffected — test-expectation skew only.
    #
    # See doc/TODOs/drop-nixpkgs-cdaea04-build-fixes.md.
    #
    # TODO: remove once an otel-fastapi release compatible with fastapi
    # 0.162.0 lands in nixpkgs.
    (
      _final: prev:
      let
        pyTestsOff = pyFinal: pyPrev: {
          opentelemetry-instrumentation-fastapi =
            pyPrev.opentelemetry-instrumentation-fastapi.overridePythonAttrs
              (old: {
                disabledTests = (old.disabledTests or [ ]) ++ [
                  "test_sub_app_fastapi_call"
                  "test_uninstrument_app"
                  "test_uninstrument_app_after_instrument"
                  "TestFastAPIFallback"
                ];
              });
        };
      in
      {
        python314 = prev.python314.override (old: {
          packageOverrides = prev.lib.composeExtensions (old.packageOverrides or (_: _: { })) pyTestsOff;
        });
      }
    )
    # ranger 1.9.4-unstable-2026-11-26: the snapshot ships no dist-info
    # metadata, so pythonMetadataCheckPhase aborts with "No package
    # metadata was found for ranger". The binary itself works.
    #
    # See doc/TODOs/drop-nixpkgs-cdaea04-build-fixes.md.
    #
    # TODO: remove once a ranger snapshot/release that installs proper
    # metadata lands in nixpkgs.
    (_final: prev: {
      ranger = prev.ranger.overridePythonAttrs (_old: {
        dontCheckPythonMetadata = true;
      });
    })
    # python3.14 fastmcp 3.4.7: test_storage_data_structure compares the
    # stored OAuth client record against a hardcoded dict that lacks the
    # mcp SDK 2.x `issuer` field (SEP-2352), so the assert fails with
    # "Left contains 1 more item: {'issuer': None}". Library behavior
    # is unaffected — the test snapshot is stale against the SDK.
    # Reported upstream as nixpkgs#607352 (filed against cdaea04, the
    # pinned rev); upstream fastmcp fixed the test on main (the snapshot
    # gained "issuer": None) but no 3.4.x release carries it (3.4.17
    # checked) and the 4.x bump (nixpkgs PR#563493) is stalled.
    # fastmcp is not marked broken, so mcp-nixos (and through it the
    # f13 toplevel) cannot build.
    #
    # See doc/TODOs/drop-python314-fastmcp-disabled-tests.md.
    #
    # TODO: remove once the pinned nixpkgs builds fastmcp with the
    # issuer-aware test (fastmcp 4.x or a 3.4.x release carrying the
    # upstream test fix) or disables the test itself.
    (
      _final: prev:
      let
        pyTestsOff = pyFinal: pyPrev: {
          fastmcp = pyPrev.fastmcp.overridePythonAttrs (old: {
            disabledTests = (old.disabledTests or [ ]) ++ [
              "test_storage_data_structure"
            ];
          });
        };
      in
      {
        python314 = prev.python314.override (old: {
          packageOverrides = prev.lib.composeExtensions (old.packageOverrides or (_: _: { })) pyTestsOff;
        });
      }
    )
    # gnustep-base 1.29.0 under clang 23 (two new hard errors):
    # 1. configure's -fconstant-string-class check compiles a test whose
    #    constant-string assignment now trips the (error-by-default since
    #    clang 23) -Wincompatible-pointer-types diagnostic, so configure
    #    reports the flag as unsupported and aborts.
    # 2. Headers/Foundation/NSBackgroundActivityScheduler.h declares an
    #    instance variable with BLOCK_SCOPE (= __block), which clang 23
    #    rejects outright. Fixed upstream in gnustep libs-base master.
    #
    # See doc/TODOs/drop-nixpkgs-cdaea04-build-fixes.md.
    #
    # TODO: remove once a gnustep-base release compatible with clang 23
    # (or an nixpkgs build fix) lands in the pinned nixpkgs.
    (_final: prev: {
      gnustep-base = prev.gnustep-base.overrideAttrs (old: {
        env = (old.env or { }) // {
          NIX_CFLAGS_COMPILE =
            ((old.env or { }).NIX_CFLAGS_COMPILE or "") + " -Wno-error=incompatible-pointer-types";
        };
        patches = (old.patches or [ ]) ++ [
          ./misc/patches/gnustep-base-1.29.0-clang23-nsbackgroundactivity-no-blockscope.patch
        ];
      });
    })
  ];
}

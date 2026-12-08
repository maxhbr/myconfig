# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# A module-EVALUATION test of the user configuration layer
# ../default.nix generates (review-4 item 4).
#
# The Rust suite in ../../mysbx-rs/tests/ covers what the CLI does with a
# `config.toml`, but it hand-writes that file: a regression in the
# GENERATOR — a dropped `[env]` entry, a mount whose `dest` stops
# pointing below `/mysbx-home`, a baseline value a host can no longer
# override — is invisible to it. This check evaluates the module itself,
# in a handful of scenarios, and asserts on the bytes of the generated
# `mysbx/config.toml`.
#
# Scenarios (see `scenarios` below): Home Manager ripgrep on with
# arguments, on without arguments, off, a host overriding the baseline
# `RIPGREP_CONFIG_PATH`, a host adding an unrelated `[env]` key, the
# workmux integration on / off, the `multiplexer` selection with its
# availability gate (../docs/design/config.md D16/D17), the nono
# backend selection, and the shared
# `myconfig.ai.dev.sandboxTools` hook (phase 2d): its env must reach
# the generated `[env]` table (its packages flow through
# `extraTools`, which the module merges — they are not visible in this
# TOML).
{
  inputs,
  system,
  # The myconfig fixture modules this minimal evaluation needs but
  # cannot reach by relative path: the mysbx tree is consumed through
  # its flake (store-copied), so the PARENT wires the fixture paths in
  # (modules/myconfig.ai.dev/…). Each entry is a module file path.
  fixtures,
}:
let
  pkgs = inputs.nixpkgs.legacyPackages.${system};
  lib = inputs.nixpkgs.lib;

  # The smallest NixOS + Home Manager evaluation that carries the mysbx
  # module. Almost nothing here is ever built: the check reads
  # `xdg.configFile."mysbx/config.toml".source`, which is a
  # `pkgs.formats.toml` derivation of the generated attrset. The
  # exceptions are the eval-time gates that `pathExists`/`readFile` a
  # derivation (the shell-config tree, the profilesGate's wrappers) —
  # cheap symlinkJoin/buildEnv builds of an already-built crate, forced
  # because the property under test IS a build output (a mounted tree,
  # a renamed bin).
  #
  # `myconfig.ai.dev.sandboxTools`
  # (the sandboxToolsModule fixture) is imported next to
  # mysbx because mysbx consumes the hook (plan.md phase 2d): on real
  # hosts the `myconfig.ai.dev` umbrella imports both, so the minimal
  # evaluation here must do it by hand.
  # The evaluated configuration of the smallest NixOS + Home Manager
  # system that carries the mysbx module. `generated` reads the TOML
  # file out of it; `assertionsOf` reads the module's own assertions,
  # which the generated file cannot show (the availability gate of
  # ../docs/design/config.md D17 is an eval-time refusal, not a config
  # value).
  evaluated =
    extraModules:
    (lib.nixosSystem {
      inherit system;
      # What the flake passes every host (../podman.nix reads `myconfig.user`).
      specialArgs.myconfig.user = "mhuber";
      modules = [
        inputs.home.nixosModules.home-manager
        # The shared sandbox-tool hook, the LiteLLM forwarder (whose
        # endpoint and advertised address the podman-gvisor pins of
        # the mysbx module read) and the orca module — the pieces of
        # `myconfig.ai.dev` this minimal evaluation needs but does not
        # own. Injected by the caller as `fixtures` because the mysbx
        # tree cannot reach the myconfig module tree by relative path
        # (it is consumed through its flake, store-copied).
        fixtures.sandboxToolsModule
        fixtures.litellmForwarderModule
        # ... and the orca module, which `myconfig.ai.dev`'s own
        # import list carries on real hosts but a minimal eval does
        # not — the `muxOrca` scenario below needs
        # `myconfig.ai.dev.orca.package` to exist, which lives there
        # (bd myconfig-1os). The module's mkIf gates read
        # `myconfig.ai.dev.enable` and `myconfig.desktop.enable`,
        # which this minimal system defines neither of — stub both
        # OFF and let the orca service half be what the scenario
        # exercises.
        fixtures.orcaModule
        {
          options.myconfig.ai.dev.enable = lib.mkOption {
            type = lib.types.bool;
            default = false;
          };
          options.myconfig.desktop.enable = lib.mkOption {
            type = lib.types.bool;
            default = false;
          };
        }
        ../default.nix
        {
          nixpkgs.hostPlatform = system;
          system.stateVersion = "24.05";
          boot.loader.grub.enable = false;
          fileSystems."/" = {
            device = "none";
            fsType = "tmpfs";
          };
          users.users.mhuber = {
            isNormalUser = true;
            home = "/home/mhuber";
          };
          home-manager.users.mhuber.home.stateVersion = "24.05";
          myconfig.ai.dev.mysbx.enable = true;
        }
      ]
      ++ extraModules;
    }).config;

  generated =
    extraModules:
    (evaluated extraModules).home-manager.users.mhuber.xdg.configFile."mysbx/config.toml".source;

  # The messages of the assertions that FAIL in this configuration.
  failedAssertions =
    extraModules:
    map (a: a.message) (builtins.filter (a: !a.assertion) (evaluated extraModules).assertions);

  ripgrepOn = {
    home-manager.users.mhuber.programs.ripgrep = {
      enable = true;
      arguments = [ "--smart-case" ];
    };
  };

  difftasticExternal = {
    home-manager.users.mhuber.programs.difftastic = {
      enable = true;
      git = {
        enable = true;
        mode = "external";
      };
    };
  };

  difftasticDifftoolOnly = {
    home-manager.users.mhuber.programs.difftastic = {
      enable = true;
      git = {
        enable = true;
        mode = "difftool";
      };
    };
  };

  # The interactive payload shell (bd myconfig-l44, config.md D25) — a
  # `let` binding, not a `scenarios` member, because these are attribute
  # sets and derivations the scenarios themselves cannot reference.
  fishShell = evaluated [
    {
      programs.fish.enable = true;
      home-manager.users.mhuber.programs.fish = {
        enable = true;
        shellAbbrs.g = "git";
        shellAliases.ll = "eza -l";
      };
    }
  ];
  # The rendered shell configuration tree, mounted path by path.
  shellMounts = fishShell.myconfig.ai.dev.mysbx.config.mounts;
  shellConfig =
    (import ./shell-config.nix {
      inherit lib pkgs;
      runCommand = pkgs.runCommand;
    })
      {
        homeFile = fishShell.home-manager.users.mhuber.home.file;
        homeDirectory = "/home/mhuber";
        fish = fishShell.home-manager.users.mhuber.programs.fish;
      };
  shellConfigTree = shellConfig.tree;
  # The binaries the rendered tree names: they must reach the sandbox
  # `PATH` through `extraTools`, or the rendered config is unreadable in
  # the way that matters (a `grc`-less prompt, `eza`-less `ls`).
  shellRuntimeTools = shellConfig.runtimePackages;
  shellExtraToolNames = map (p: p.pname or p.name) ((fishShell.myconfig.ai.dev.mysbx.extraTools));
  # Without a pinned shell (`shell.path = null`) the baseline must not
  # mount anything below `.config/fish` — the pre-l44 layout.
  noShellMounts = map (m: m.dest or m.path) (
    (evaluated [ { myconfig.ai.dev.mysbx.shell.path = null; } ]).myconfig.ai.dev.mysbx.config.mounts
  );

  scenarios = {
    # Ripgrep active: the file Home Manager writes exists, so both the
    # read-only mount and the variable pointing at its in-sandbox copy
    # must be generated.
    rgOn = generated [ ripgrepOn ];
    # The gate is `enable && arguments != []`: without arguments Home
    # Manager writes no `ripgreprc`, and a variable pointing at a
    # missing file is a hard `rg` failure.
    rgNoArgs = generated [
      { home-manager.users.mhuber.programs.ripgrep.enable = true; }
    ];
    rgOff = generated [ { } ];
    # A host (or a per-agent module) setting the SAME key must win,
    # without an evaluation conflict: the baseline is defined per key
    # with `mkDefault`.
    rgOverridden = generated [
      ripgrepOn
      { myconfig.ai.dev.mysbx.config.env.RIPGREP_CONFIG_PATH = "/mysbx-home/custom/ripgreprc"; }
    ];
    # An unrelated key merges with the baseline instead of replacing it
    # (which a whole-attrset `mkDefault` would do).
    rgPlusExtra = generated [
      ripgrepOn
      { myconfig.ai.dev.mysbx.config.env.MYSBX_EVAL_TEST = "extra-value"; }
    ];
    # `GIT_EXTERNAL_DIFF` (bd myconfig-kvo): set exactly when Home
    # Manager activates difftastic's `diff.external` — the override
    # that restores the default unified diff inside the sandbox.
    dftExternal = generated [ difftasticExternal ];
    # `git.mode = "difftool"` leaves `git diff` untouched (only
    # `git difftool` goes through difftastic), so no override is
    # needed and none may be generated.
    dftDifftool = generated [ difftasticDifftoolOnly ];
    # Without difftastic the mounted `~/.config/git` carries no
    # `diff.external`, and the baseline must not rewrite the host's
    # (already default) diff behavior either.
    dftOff = generated [ { } ];
    # A host (or per-agent module) setting the SAME key wins, per the
    # per-key `mkDefault` of the baseline.
    dftOverridden = generated [
      difftasticExternal
      { myconfig.ai.dev.mysbx.config.env.GIT_EXTERNAL_DIFF = "/nix/store/0000custom-diff"; }
    ];
    # The workmux integration (D16): the switch and the in-sandbox
    # workmux config mount must appear in the generated layer. The
    # `package` is a stand-in here — this scenario only reads the
    # generated `config.toml`, never the sandbox PATH or the entry
    # script, and pulling the real workmux flake input into a check
    # that asserts on TOML bytes would buy nothing.
    workmuxOn = generated [
      {
        myconfig.ai.dev.mysbx.config.multiplexer = "workmux";
        myconfig.ai.dev.mysbx.workmux = {
          enable = true;
          package = pkgs.hello;
          settings.agents.pi = {
            type = "pi";
            command = "pi";
          };
        };
      }
    ];
    # And without it, the selection is the herdr default.
    workmuxOff = generated [ { } ];
    # ... which falls back to the plain shell on a host without herdr.
    muxDefaultNoHerdr = generated [ { myconfig.ai.dev.mysbx.herdr.package = null; } ];
    # The default-agent seed (bd myconfig-fv4h, config.md D32): a
    # registered kind named by `defaultAgent` reaches the generated
    # user layer as the flat `default-agent` string — and nothing
    # else (no command in the TOML, D4).
    agentOn = generated [
      {
        myconfig.ai.dev.mysbx = {
          agents.pi.command = "pi";
          defaultAgent = "pi";
        };
      }
    ];
    # Without a default the layer carries no key: a host that
    # registers agents without a default keeps the pre-D32 TOML
    # byte-identical.
    agentOff = generated [
      { myconfig.ai.dev.mysbx.agents.opencode.command = "opencode"; }
    ];
    # The shared sandbox-tools hook (phase 2d): an `extraEnv` entry of
    # the hook must appear in the generated `[env]` table like any
    # baseline value, and a tier baseline key (RIPGREP_CONFIG_PATH) set
    # by the hook too must resolve to the TIER's value (the `//` in
    # ../default.nix) while the hook's other keys still arrive.
    sandboxToolsEnv = generated [
      ripgrepOn
      {
        myconfig.ai.dev.sandboxTools.extraEnv = {
          MYSBX_HOOK_TEST = "hook-value";
          RIPGREP_CONFIG_PATH = "/hook/clash-must-lose";
        };
      }
    ];
    # ... and without the hook, its key must not appear at all.
    sandboxToolsEnvOff = generated [ ripgrepOn ];
    # The other selectable multiplexers (D17). `herdr` is available by
    # default (`herdr.package` defaults to `pkgs.herdr`), `aoe` is not
    # (it is gated on the agent-of-empires module being enabled) and
    # `orca` is not (gated on the orcaModule fixture being enabled),
    # so the two exercise both halves of the availability gate.
    muxHerdr = generated [
      { myconfig.ai.dev.mysbx.config.multiplexer = "herdr"; }
    ];
    muxTmux = generated [
      { myconfig.ai.dev.mysbx.config.multiplexer = "tmux"; }
    ];
    # ... and `orca` too (bd myconfig-1os): available when the orca
    # module is enabled (the package gate picks up
    # `myconfig.ai.dev.orca.package`), a refused EVAL otherwise.
    muxOrca = generated [
      { myconfig.ai.dev.orca.enable = true; }
      { myconfig.ai.dev.mysbx.config.multiplexer = "orca"; }
    ];
    # The nono backend (mysbx-rs/src/nono.rs): the selection reaches
    # the generated layer as the `backend` key, like any other backend.
    nonoBackend = generated [
      { myconfig.ai.dev.mysbx.config.backend = "nono"; }
    ];
    # The podman-krun backend (docs/design/backends.md D2, bd
    # myconfig-6di.5.2): the selection reaches the generated layer
    # like every other backend, and the package wrapper carries the
    # crun+libkrun runtime pin. It rides `podman.enable` (the shared
    # image is what makes the backend runnable — bd myconfig-jlam).
    krunBackend = generated [
      {
        myconfig.ai.dev.mysbx.podman.enable = true;
        myconfig.ai.dev.mysbx.config.backend = "podman-krun";
      }
    ];
    # The nested-podman provisioning of the krun backend (bd
    # myconfig-6di.5.8): enabling it folds `krun.nestedPodman.packages`
    # into `podman.imagePackages` — the shared-image seam. Evaluated
    # gates (not TOML bytes — these are package lists): on = the podman
    # closure and the guest conf tree are IN; off = neither is.
    krunNestedOn = generated [
      {
        myconfig.ai.dev.mysbx.krun.nestedPodman.enable = true;
        # A stand-in image package: the scenario asserts on the
        # OPTION default, never builds the multi-hundred-MB image.
      }
    ];
    # The D21 allowlist keys (bd myconfig-xob): the module options seed
    # the generated user layer, exactly the spelling the crate parses.
    allowlist = generated [
      {
        myconfig.ai.dev.mysbx.config.allowDomains = [
          "api.openai.com"
          "github.com"
        ];
        myconfig.ai.dev.mysbx.config.connectPorts = [
          443
          22
        ];
        myconfig.ai.dev.mysbx.config.listenPorts = [ 8080 ];
      }
    ];
    # The D34 host-service rows (bd myconfig-db56): the attrs option
    # seeds the generated user layer as `[[host-services]]` rows, in
    # name order — the exact spelling the crate parses.
    hostServices = generated [
      {
        myconfig.ai.dev.mysbx.config.hostServices = {
          my-mcp = 8765;
          "second-svc" = 9999;
        };
      }
    ];
    # The D23 resource-limit keys (bd myconfig-91j) — including the
    # scratch-size default that flows from krun.nix.scratchSize.
    limits = generated [
      {
        myconfig.ai.dev.mysbx.config = {
          memory = "8g";
          cpus = 4;
          pidsLimit = 1024;
          scratchSize = "100g";
        };
      }
    ];
    # krun.nix.scratchSize feeds config.scratchSize when the host
    # opts into guest nix (the host default, no explicit config
    # value needed).
    scratchDefault = generated [
      {
        myconfig.ai.dev.mysbx.krun.nix.enable = true;
        myconfig.ai.dev.mysbx.krun.nix.scratchSize = "100g";
      }
    ];
    # bd myconfig-9svh: the scratch default must hold on a
    # DIRECT-krun host too — the explicit twin of `scratchDefault`
    # with `krun.enable` on and `podman.enable` forced OFF, so a
    # reintroduced podman gate in the default fails here even if a
    # default flip makes it pass `scratchDefault`'s modules.
    scratchDirectOnly = generated [
      {
        myconfig.ai.dev.mysbx.krun.enable = true;
        myconfig.ai.dev.mysbx.krun.nix.enable = true;
        myconfig.ai.dev.mysbx.podman.enable = lib.mkForce false;
        myconfig.ai.dev.mysbx.krun.nix.scratchSize = "100g";
      }
    ];
    # The D37 hygiene keys travel with a provenance marker (PR-119
    # round-2 D, bd myconfig-mb1p): the generator ALWAYS renders its
    # `masked`/`protected` values and adds `hygiene-default = true`
    # when (and only when) they are the curated defaults. The crate
    # then skips the seed (with a note) on a run that resolves to a
    # VM backend, while an explicit value — no marker — still meets
    # the honest refusal. Round 1 suppressed the defaults at
    # generation time when the HOST backend was a VM one, which a
    # per-RUN backend choice (`--krun`, a sidecar) could not see.
    vmBackendSeedMarker = generated [
      {
        myconfig.ai.dev.mysbx.krun.enable = true;
        myconfig.ai.dev.mysbx.config.backend = "krun";
      }
    ];
    vmBackendExplicitHygiene = generated [
      {
        myconfig.ai.dev.mysbx.krun.enable = true;
        myconfig.ai.dev.mysbx.config.backend = "krun";
        # The explicit spelling a user who WANTS masking on a VM
        # host writes — rendered WITHOUT the marker, so the run-side
        # refusal (not a silent skip) answers it.
        myconfig.ai.dev.mysbx.config.masked = [ ".config/syncthing" ];
      }
    ];
    # The nested-virt key (docs/design/config.md D27): `null` (the
    # default) leaves the decision to the sidecar, so the generated
    # layer carries no key; an explicit host-wide value reaches the
    # TOML as `nested-virt`.
    nestedVirtOn = generated [
      { myconfig.ai.dev.mysbx.config.nestedVirt = true; }
    ];
    nestedVirtOff = generated [ { myconfig.ai.dev.mysbx.config.nestedVirt = false; } ];
    # The D35 must-use-session key: `null` (the default) leaves the
    # decision to the sidecar, so the generated layer carries no key;
    # an explicit host-wide demand reaches the TOML as
    # `must-use-session`.
    mustUseSessionOn = generated [
      { myconfig.ai.dev.mysbx.config.mustUseSession = true; }
    ];
    mustUseSessionOff = generated [
      { myconfig.ai.dev.mysbx.config.mustUseSession = false; }
    ];
    # The network policy (docs/design/config.md D20): the option takes
    # the three canonical values AND stays a bool, so a host that keeps
    # the `true` default renders `network = true` unchanged (the bool
    # aliases are permanent). A `proxy-only` selection reaches the TOML
    # as the string.
    networkProxyOnly = generated [
      { myconfig.ai.dev.mysbx.config.network = "proxy-only"; }
    ];
    networkDefault = generated [ { } ];
    # The sandbox's own ssh keypair is unconditional (../docs/design/
    # config.md D22): the option is gone, and the generated layer
    # never carries an `ssh-key` key — the crate refuses one as
    # obsolete.
    # A host-wide selection this host cannot start must fail at EVAL
    # time, naming the option to set — not on the first `mysbx` of
    # every sandbox.
    muxUnavailable = failedAssertions [
      { myconfig.ai.dev.mysbx.config.multiplexer = "aoe"; }
    ];
    muxOrcaUnavailable = failedAssertions [
      { myconfig.ai.dev.mysbx.config.multiplexer = "orca"; }
    ];
    # ... and a selection that IS available must not produce that
    # assertion (the gate must not fire on the happy path).
    muxAvailableAsserts = failedAssertions [
      { myconfig.ai.dev.mysbx.config.multiplexer = "herdr"; }
    ];
    # The backend opt-in gate (bd myconfig-jlam): a host-wide backend
    # selection naming a backend the host did not opt into fails the
    # availability assertion naming the module option — and an opted-in
    # selection passes clean (the gate must not fire on the happy
    # path). The heavy backends default off, so the `krunBackend`
    # scenario above needs its flag too.
    backendKrunDisabled = failedAssertions [
      { myconfig.ai.dev.mysbx.config.backend = "krun"; }
    ];
    backendQemuDisabled = failedAssertions [
      { myconfig.ai.dev.mysbx.config.backend = "microvm-qemu"; }
    ];
    backendPodmanEnabledAsserts = failedAssertions [
      {
        myconfig.ai.dev.mysbx.podman.enable = true;
        myconfig.ai.dev.mysbx.config.backend = "podman-gvisor";
      }
    ];
    # The default-agent registry gate (bd myconfig-fv4h): naming a
    # kind the registry lacks fails the eval-time assertion, and so
    # does a kind colliding with a reserved CLI word (it is also the
    # `--<kind>` shorthand, so `krun` would shadow the backend flag).
    agentUnknown = failedAssertions [
      {
        myconfig.ai.dev.mysbx = {
          agents.pi.command = "pi";
          defaultAgent = "opencode";
        };
      }
    ];
    agentReserved = failedAssertions [
      { myconfig.ai.dev.mysbx.agents.krun.command = "anything"; }
    ];
    # The happy path must stay clean (the gate must not fire on a
    # registered kind). The base eval's own unrelated assertion
    # failures (the default multiplexer's none-package gate) are
    # filtered out by the gate's `defaultAgent` match — the point is
    # that the REGISTRY assertions stay silent.
    agentRegisteredAsserts = failedAssertions [
      {
        myconfig.ai.dev.mysbx = {
          agents.pi.command = "pi";
          defaultAgent = "pi";
        };
      }
    ];
  };

  # The eval-time results are checked HERE, while the check derivation
  # is built: `runCommand` can only see strings and paths, and an
  # assertion list is neither. A failure aborts the build of the check
  # with the message below — the same visibility a shell `fail` has.
  assertionGate =
    let
      unavailable = scenarios.muxUnavailable;
      orcaUnavailable = scenarios.muxOrcaUnavailable;
      available = scenarios.muxAvailableAsserts;
      backendDisabled = scenarios.backendKrunDisabled;
      qemuDisabled = scenarios.backendQemuDisabled;
      backendAvailable = scenarios.backendPodmanEnabledAsserts;
      agentUnknown = scenarios.agentUnknown;
      agentReserved = scenarios.agentReserved;
      agentRegisteredAsserts = scenarios.agentRegisteredAsserts;
      names = builtins.concatStringsSep "\n" unavailable;
      orcaNames = builtins.concatStringsSep "\n" orcaUnavailable;
    in
    if !(builtins.any (m: lib.hasInfix "multiplexer" m) unavailable) then
      throw "mysbx generated-config test: selecting the unavailable `aoe` multiplexer did not fail an assertion (failed: ${names})"
    else if !(builtins.any (m: lib.hasInfix "multiplexer" m) orcaUnavailable) then
      throw "mysbx generated-config test: selecting the unavailable `orca` multiplexer did not fail an assertion (failed: ${orcaNames})"
    else if builtins.any (m: lib.hasInfix "multiplexer" m) available then
      throw "mysbx generated-config test: the availability gate fired for an AVAILABLE multiplexer (failed: ${builtins.concatStringsSep "\n" available})"
    else if !(builtins.any (m: lib.hasInfix "backend is not enabled" m) backendDisabled) then
      throw "mysbx generated-config test: selecting the opt-out `krun` backend did not fail an assertion (failed: ${builtins.concatStringsSep "\n" backendDisabled})"
    else if !(builtins.any (m: lib.hasInfix "backend is not enabled" m) qemuDisabled) then
      throw "mysbx generated-config test: selecting the opt-out `microvm-qemu` backend did not fail an assertion (failed: ${builtins.concatStringsSep "\n" qemuDisabled})"
    else if builtins.any (m: lib.hasInfix "backend" m) backendAvailable then
      throw "mysbx generated-config test: the backend gate fired for an OPTED-IN backend (failed: ${builtins.concatStringsSep "\n" backendAvailable})"
    else if !(builtins.any (m: lib.hasInfix "defaultAgent" m) agentUnknown) then
      throw "mysbx generated-config test: naming an unregistered agent kind did not fail an assertion (failed: ${builtins.concatStringsSep "\n" agentUnknown})"
    else if !(builtins.any (m: lib.hasInfix "reserved CLI word" m) agentReserved) then
      throw "mysbx generated-config test: a reserved-word agent kind did not fail an assertion (failed: ${builtins.concatStringsSep "\n" agentReserved})"
    else if builtins.any (m: lib.hasInfix "defaultAgent" m) agentRegisteredAsserts then
      throw "mysbx generated-config test: the registry gate fired for a REGISTERED kind (failed: ${builtins.concatStringsSep "\n" agentRegisteredAsserts})"
    else
      "ok";
  # The podman-gvisor pins that carry the host's LiteLLM endpoint into a
  # container (the litellmForwarderModule fixture): the pasta
  # translation of the advertised address, and the endpoint itself as
  # backend environment. Both are options, not file content, so they are
  # checked here like the assertions above.
  gvisorPinGate =
    let
      podmanOf = extraModules: (evaluated extraModules).myconfig.ai.dev.mysbx.podman;
      # Opted in (bd myconfig-jlam): the env seeding is gated on
      # `podman.enable` — a host that never runs the podman backends
      # pins nothing, even with the forwarder on.
      on = podmanOf [
        {
          myconfig.ai.dev.mysbx.podman.enable = true;
          myconfig.ai.dev.litellm-forwarder = {
            enable = true;
            port = 4000;
            forwardPort = 14000;
            address = "10.99.0.1";
          };
        }
      ];
      # Forwarder on but the podman backend NOT opted in: the flag
      # gate must hold the env back — the third case below asserts
      # exactly that. (The pasta SPEC is a plain option default that
      # only reads the forwarder, so it stays; the ENV is what rides
      # the image the wrapper pins.)
      forwarderOnly = podmanOf [
        {
          myconfig.ai.dev.litellm-forwarder = {
            enable = true;
            port = 4000;
            forwardPort = 14000;
            address = "10.99.0.1";
          };
        }
      ];
      off = podmanOf [ { } ];
    in
    if on.pastaSpec != "pasta:--map-guest-addr,10.99.0.1" then
      throw "mysbx generated-config test: the pasta spec does not map the forwarder address (got ${toString on.pastaSpec})"
    else if (on.env.OPENAI_BASE_URL or null) != "http://10.99.0.1:14000/v1" then
      throw "mysbx generated-config test: the backend env does not carry the forwarded endpoint (got ${builtins.toJSON on.env})"
    else if forwarderOnly.env != { } then
      throw "mysbx generated-config test: a host without podman.enable pinned backend env (${builtins.toJSON forwarderOnly.env})"
    else if off.pastaSpec != null then
      throw "mysbx generated-config test: a host without the forwarder pinned a pasta spec (${toString off.pastaSpec})"
    else if off.env != { } then
      throw "mysbx generated-config test: a host without the forwarder pinned backend env (${builtins.toJSON off.env})"
    else
      "ok";
  # The `network = "proxy-only"` channel pins (docs/design/config.md
  # D20, bd myconfig-mo3.2.4, myconfig-ps3i): the wrapper pins the
  # egress socket NAME and the relay port EXACTLY when the host runs
  # LiteLLM — the per-run egress broker binds `<name>` inside
  # `$XDG_RUNTIME_DIR/mysbx-egress/<pid>/` — and pins NOTHING on a host
  # without LiteLLM. Modelled on `gvisorPinGate`.
  egressPinGate =
    let
      pinsOf = extraModules: (evaluated extraModules).myconfig.ai.dev.mysbx.package.passthru;
      # The litellm+podman scenario of the channel twin (bd
      # myconfig-eov2): shared between the pin check and the image
      # bake check below, so the two read ONE configuration.
      litellmPodman = [
        {
          services.litellm = {
            enable = true;
            port = 4000;
          };
          myconfig.ai.dev.mysbx.podman.enable = true;
        }
      ];
      on = pinsOf [
        {
          services.litellm = {
            enable = true;
            port = 4000;
          };
        }
      ];
      off = pinsOf [ { } ];
      podmanOn = pinsOf litellmPodman;
      # Whether the image bake carries the crate (the relay): read from
      # the option value — `extraImagePackages` folds `imagePackages`
      # in, and a package list is eval-visible while the baked image
      # contents are a build artifact.
      bakedRelay = builtins.any (p: p.pname or p.name or "" == "mysbx") (
        (evaluated litellmPodman).myconfig.ai.dev.mysbx.podman.extraImagePackages
      );
    in
    if on.egressSocketName != "litellm.sock" then
      throw "mysbx generated-config test: a litellm host did not pin the egress socket name (got ${toString on.egressSocketName})"
    else if on.egressPort != 4000 then
      throw "mysbx generated-config test: the egress port did not follow the litellm port (got ${toString on.egressPort})"
    else if off.egressSocketName != null then
      throw "mysbx generated-config test: a host without litellm pinned the egress socket name (${toString off.egressSocketName})"
    else if off.egressPort != null then
      throw "mysbx generated-config test: a host without litellm pinned the egress port (${toString off.egressPort})"
    else if on.podmanEgressRelay != null then
      throw "mysbx generated-config test: a litellm host without podman pinned the in-image relay (${toString on.podmanEgressRelay})"
    else if
      podmanOn.podmanEgressRelay == null
      || !lib.hasSuffix "/bin/mysbx-egress-relay" podmanOn.podmanEgressRelay
    then
      throw "mysbx generated-config test: a litellm+podman host did not pin the in-image relay (got ${toString podmanOn.podmanEgressRelay})"
    else if !bakedRelay then
      throw "mysbx generated-config test: a litellm+podman host did not bake the crate into the image"
    else
      "ok";

  # The host forwarder carries ONE confinement block
  # (the litellmForwarderModule fixture, bd myconfig-n8kv.1.5):
  # no privileges and a DESTINATION fence, so a compromised forwarder
  # cannot reach the LAN, the VPN or a cloud-metadata endpoint. Checked at
  # eval time because a dropped or widened setting would otherwise only
  # fail on a host, at run time.
  forwarderHardeningGate =
    let
      unitsOf = extraModules: (evaluated extraModules).systemd;
      withForwarder = unitsOf [
        {
          services.litellm = {
            enable = true;
            port = 4000;
          };
          myconfig.ai.dev.litellm-forwarder.enable = true;
        }
      ];
      withoutTcp = unitsOf [
        {
          services.litellm = {
            enable = true;
            port = 4000;
          };
          myconfig.ai.dev.litellm-forwarder.enable = false;
        }
      ];
      tcp = withForwarder.services.agent-litellm-forward.serviceConfig;
      expected = {
        IPAddressAllow = "localhost";
        IPAddressDeny = "any";
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_INET"
        ];
        DynamicUser = true;
        NoNewPrivileges = true;
        ProtectHome = true;
      };
      wrongOf =
        config:
        builtins.filter (key: (config.${key} or null) != expected.${key}) (builtins.attrNames expected);
      tcpWrong = wrongOf tcp;
    in
    if tcpWrong != [ ] then
      throw "mysbx generated-config test: the TCP forwarder lost its hardening (${builtins.concatStringsSep ", " tcpWrong})"
    else if tcp.Accept or null != null then
      throw "mysbx generated-config test: the TCP forwarder must keep Accept at its default (systemd-socket-proxyd inherits the listening socket)"
    else if withForwarder.sockets.agent-litellm-forward.socketConfig.Accept or false != false then
      throw "mysbx generated-config test: the TCP forwarder's socket must keep Accept=no"
    else if tcp.PrivateNetwork != false then
      throw "mysbx generated-config test: the TCP forwarder must keep the host netns to reach 127.0.0.1 (got ${builtins.toJSON tcp.PrivateNetwork})"
    else if withoutTcp.services ? agent-litellm-forward then
      throw "mysbx generated-config test: the TCP forwarder unit exists although the forwarder is off"
    else if
      withForwarder.services ? agent-litellm-forward-unix
      || withForwarder.sockets ? agent-litellm-forward-unix
    then
      throw "mysbx generated-config test: the static unix forwarder unit still exists (bd myconfig-ps3i)"
    else
      "ok";

  # The microvm-qemu backend's env pins (bd myconfig-mzys): the
  # SLiRP guest's loopback is its own, so the module must pin the
  # model endpoint at the SLiRP gateway `10.0.2.2` — which maps to
  # the HOST loopback, where the loopback-only LiteLLM proxy listens
  # — whenever the host runs litellm, and pin NOTHING on a host that
  # does not. Checked here like `gvisorPinGate` above: both are
  # options, not file content.
  qemuEnvGate =
    let
      qemuOf = extraModules: (evaluated extraModules).myconfig.ai.dev.mysbx.microvm-qemu;
      # Opted in (bd myconfig-jlam): the env seeding is gated on the
      # backend's flag — a host that never runs microvm-qemu pins
      # nothing, even with litellm on.
      on = qemuOf [
        {
          myconfig.ai.dev.mysbx.microvm-qemu.enable = true;
          services.litellm = {
            enable = true;
            port = 4000;
          };
        }
      ];
      # Not opted in but litellm on: the flag gate must hold the env
      # back — the third case below asserts exactly that.
      litellmOnly = qemuOf [
        {
          services.litellm = {
            enable = true;
            port = 4000;
          };
        }
      ];
      off = qemuOf [ { } ];
      expected = "http://10.0.2.2:4000/v1";
    in
    if (on.env.OPENAI_BASE_URL or null) != expected then
      throw "mysbx generated-config test: the qemu backend env does not carry the SLiRP-gateway endpoint (got ${builtins.toJSON on.env})"
    else if litellmOnly.env != { } then
      throw "mysbx generated-config test: a host without microvm-qemu.enable pinned qemu backend env (${builtins.toJSON litellmOnly.env})"
    else if off.env != { } then
      throw "mysbx generated-config test: a host without litellm pinned qemu backend env (${builtins.toJSON off.env})"
    else
      "ok";
  # The microvm-ch twin of `qemuEnvGate`: the launcher runs passt on
  # SLiRP's address plan, so the same gateway endpoint is pinned —
  # gated on the backend's own flag.
  chEnvGate =
    let
      chOf = extraModules: (evaluated extraModules).myconfig.ai.dev.mysbx.microvm-ch;
      on = chOf [
        {
          myconfig.ai.dev.mysbx.microvm-ch.enable = true;
          services.litellm = {
            enable = true;
            port = 4000;
          };
        }
      ];
      litellmOnly = chOf [
        {
          services.litellm = {
            enable = true;
            port = 4000;
          };
        }
      ];
      off = chOf [ { } ];
      expected = "http://10.0.2.2:4000/v1";
    in
    if (on.env.OPENAI_BASE_URL or null) != expected then
      throw "mysbx generated-config test: the CH backend env does not carry the gateway endpoint (got ${builtins.toJSON on.env})"
    else if litellmOnly.env != { } then
      throw "mysbx generated-config test: a host without microvm-ch.enable pinned CH backend env (${builtins.toJSON litellmOnly.env})"
    else if off.env != { } then
      throw "mysbx generated-config test: a host without litellm pinned CH backend env (${builtins.toJSON off.env})"
    else
      "ok";
  # The podman-krun runtime pin (docs/design/backends.md D2, bd
  # myconfig-6di.5.2): the wrapper must carry the crun+libkrun store
  # path (MYSBX_KRUN_RUNTIME), so `backend = "podman-krun"` runs the
  # pinned runtime and never a PATH `crun` that may lack the krun
  # handler. Evaluated against the same module the package default
  # uses — the option default and the wrapper argument cannot drift
  # apart.
  krunPinGate =
    let
      wrapper = (evaluated [ ]).myconfig.ai.dev.mysbx.package;
      runtime = (evaluated [ ]).myconfig.ai.dev.mysbx.krun.runtime;
      crunBin = "${runtime}/bin/crun";
    in
    if !(builtins.match ".*-crun-.*/bin/crun" crunBin != null) then
      throw "mysbx generated-config test: krun.runtime is not a crun store path (got ${crunBin})"
    else if !wrapper ? outPath then
      throw "mysbx generated-config test: the package has no outPath"
    else
      "ok";

  # The nested-podman provisioning gate (bd myconfig-6di.5.8): the
  # option default must fold the guest tree (the podman wrapper,
  # carrying podman's closure, + the conf) into
  # `podman.imagePackages` when enabled, and fold NOTHING
  # in when disabled — a gvisor-only host must not pull a podman
  # closure. Evaluated on the same module eval as the scenarios, so
  # the assertions fire at check-build time without ever building the
  # multi-hundred-MB image.
  krunNestedPodmanGate =
    let
      on =
        (evaluated [
          { myconfig.ai.dev.mysbx.krun.nestedPodman.enable = true; }
        ]).myconfig.ai.dev.mysbx.podman.imagePackages;
      off = (evaluated [ ]).myconfig.ai.dev.mysbx.podman.imagePackages;
      # pkgs.podman must NOT be listed next to the guest tree: its
      # bin/podman could silently shadow the storage wrapper.
      hasPodman = pkgs.lib.any (p: p.pname or "" == "podman");
      hasGuestConf = pkgs.lib.any (p: p.name or "" == "mysbx-krun-guest-conf");
    in
    if !(hasGuestConf on) then
      throw "mysbx generated-config test: krun.nestedPodman.enable did not fold the guest tree (podman wrapper + conf) into podman.imagePackages"
    else if hasPodman on then
      throw "mysbx generated-config test: pkgs.podman is listed next to the guest tree — its bin/podman would shadow the storage wrapper"
    else if (hasPodman off || hasGuestConf off) then
      throw "mysbx generated-config test: a disabled krun.nestedPodman leaked podman or the guest tree into podman.imagePackages"
    else
      "ok";
  # The guest nix provisioning (bd myconfig-pz6): `krun.nix.enable`
  # folds the wrapper tree into `podman.imagePackages`, with the host's
  # caches in its settings; disabled, nothing is folded in.
  krunNixGate =
    let
      onCfg = (evaluated [ { myconfig.ai.dev.mysbx.krun.nix.enable = true; } ]).myconfig.ai.dev.mysbx;
      off = (evaluated [ ]).myconfig.ai.dev.mysbx.podman.imagePackages;
      hasGuestNix = pkgs.lib.any (p: p.name or "" == "mysbx-krun-guest-nix");
    in
    if !(hasGuestNix onCfg.podman.imagePackages) then
      throw "mysbx generated-config test: krun.nix.enable did not fold the guest nix wrappers into podman.imagePackages"
    else if hasGuestNix off then
      throw "mysbx generated-config test: a disabled krun.nix leaked the guest nix wrappers into podman.imagePackages"
    else if !(pkgs.lib.hasInfix "substituters = " onCfg.krun.nix.settings) then
      throw "mysbx generated-config test: krun.nix.settings does not mirror the host substituters"
    else
      "ok";
  # The interactive payload shell (bd myconfig-l44, config.md D25):
  # asserted at check-build time because the values are packages and
  # attribute sets, not TOML bytes. Three properties:
  #   * the host shell is pinned when fish is the user's shell;
  #   * the configuration is mounted as `config.fish`, `conf.d` and
  #     `functions` — and NEVER the `~/.config/fish` directory itself
  #     (config.md D25: a read-only directory mount breaks fish's
  #     `fish_variables` write and would carry `hm-session-vars`);
  #   * the rendered tree exists and carries the user's abbreviation.
  shellGate =
    let
      dests = map (m: m.dest or m.path) shellMounts;
      wanted = [
        "/mysbx-home/.config/fish/config.fish"
        "/mysbx-home/.config/fish/conf.d"
        "/mysbx-home/.config/fish/functions"
      ];
      missing = builtins.filter (d: !(builtins.elem d dests)) wanted;
      directoryMount = builtins.filter (m: (m.dest or m.path) == "/mysbx-home/.config/fish") shellMounts;
      off = noShellMounts;
      tree = shellConfigTree;
    in
    if missing != [ ] then
      throw "mysbx generated-config test: the rendered shell config is not mounted path by path (missing: ${builtins.concatStringsSep ", " missing})"
    else if directoryMount != [ ] then
      throw "mysbx generated-config test: `~/.config/fish` is mounted as a directory again — fish cannot write fish_variables there and hm-session-vars leaks"
    else if builtins.any (d: lib.hasPrefix "/mysbx-home/.config/fish" d) off then
      throw "mysbx generated-config test: a null shell.path still mounted a fish config"
    else if !(builtins.pathExists "${tree}/config.fish") then
      throw "mysbx generated-config test: the rendered shell config tree has no config.fish"
    else if !(lib.hasInfix "abbr --add -- g git" (builtins.readFile "${tree}/config.fish")) then
      throw "mysbx generated-config test: the rendered config.fish does not carry the user's abbreviation"
    else if !(lib.hasInfix "MYSBX_BACKEND" (builtins.readFile "${tree}/config.fish")) then
      throw "mysbx generated-config test: the rendered config.fish does not render the sandbox identity"
    else if
      lib.any (l: lib.hasInfix "hm-session-vars" l && lib.hasInfix "source" l) (
        lib.splitString "\n" (builtins.readFile "${tree}/config.fish")
      )
    then
      throw "mysbx generated-config test: the rendered config.fish still sources hm-session-vars"
    else
      "ok";

  # The rendered fish configuration is only usable with the binaries it
  # names on the sandbox PATH: `fish` (hydro re-execs it on every prompt
  # tick), `grc` (the plugin prints "You need to install grc!" without
  # it), and `eza`/`bat` (the `ls`/`ll`/`cat` aliases call them by bare
  # name). Rendering the config without them was the live regression:
  # a sandbox session with the right config and none of the tools.
  shellRuntimeGate =
    let
      required = map (p: p.pname or p.name) shellRuntimeTools;
      missing = builtins.filter (n: !(builtins.elem n shellExtraToolNames)) required;
    in
    if shellRuntimeTools == [ ] then
      throw "mysbx generated-config test: the rendered shell config named no runtime packages"
    else if missing != [ ] then
      throw "mysbx generated-config test: the rendered shell config's binaries are not on the sandbox PATH (missing from extraTools: ${builtins.concatStringsSep ", " missing})"
    else
      "ok";

  # The profile flavors of `profiles.<name>` (bd myconfig-xl93): a
  # profile is a SECOND wrapper with the same backend pins and the
  # profile's `extraTools` on the sandbox `PATH`, refused on the
  # podman backends. Checked at eval time — the properties are
  # packages and wrapper pins, not TOML bytes:
  #   * a profile adds a `mysbx-<profile>` wrapper next to the base
  #     in `home.packages`, and the base stays alone without profiles;
  #   * the flavor's `MYSBX_TOOLS_PATH` closure CARRIES the profile
  #     tool and the base's does not;
  #   * the flavor's binary is `mysbx-<profile>` and its once entry
  #     `mysbx-<profile>-once` (the base's `mysbx-once` stays unique);
  #   * the podman backends are OUT of the flavor's
  #     MYSBX_ENABLED_BACKENDS pin even on a host that enables them
  #     (the base keeps them);
  #   * the profile key's pin is per flavor (config.md D30, bd
  #     myconfig-011r): passthru.profile is "assistant" on the
  #     flavor and null on the base — the MYSBX_PROFILE the wrapper
  #     sets, the identity the start-time gate compares against.
  profilesGate =
    let
      host = [
        {
          myconfig.ai.dev.mysbx.podman.enable = true;
          # A VM backend plus the baked store, so the flavor's disk is
          # exercised too: `vm.store.enable` needs one VM backend
          # (the module asserts on it).
          myconfig.ai.dev.mysbx.krun.enable = true;
          myconfig.ai.dev.mysbx.vm.store.enable = true;
          myconfig.ai.dev.mysbx.profiles.assistant.extraTools = [ pkgs.hello ];
        }
      ];
      cfgOf = (evaluated host).myconfig.ai.dev.mysbx;
      wrappers = builtins.filter (p: p.pname or "" == "mysbx") (
        (evaluated host).home-manager.users.mhuber.home.packages
      );
      base = cfgOf.package;
      # Matched by the wrapper's own binName, not by list order: the
      # base is `mysbx`, the flavor `mysbx-assistant`, whichever way
      # `home.packages` merges them.
      assistantWrappers = builtins.filter (p: p.passthru.binName == "mysbx-assistant") wrappers;
      flavor =
        if builtins.length assistantWrappers == 1 then
          builtins.head assistantWrappers
        else
          throw "mysbx generated-config test: no unique mysbx-assistant flavor wrapper in home.packages";
      plainWrappers = builtins.filter (p: p.pname or "" == "mysbx") (
        (evaluated [ ]).home-manager.users.mhuber.home.packages
      );
      # The MYSBX_ENABLED_BACKENDS pin, read from passthru (the
      # wrapper binary is an ELF — makeBinaryWrapper embeds the
      # assignments — so no check can readFile it).
      flavorBackends = flavor.passthru.enabledBackends;
      baseBackends = base.passthru.enabledBackends;
      leaked = builtins.filter (b: builtins.elem b flavorBackends) [
        "podman-gvisor"
        "podman-krun"
      ];
      # The baked-store half: flavors never build a guest-own store
      # disk — `vmStoreBaked` is `false` for a flavor even on a host
      # with `vm.store.enable` (the ~7 GiB erofs image per profile
      # would be the one order-of-magnitude multiplier of a flavor's
      # closure), so a VM run under a flavor resolves `store` to
      # `"host"` and an explicit `store = "baked"` is refused at
      # launch. The BASE wrapper on the same host keeps its disk.
      flavorBaked = flavor.passthru.vmStoreBaked;
      baseBaked = base.passthru.vmStoreBaked;
    in
    if builtins.length wrappers != 2 then
      throw "mysbx generated-config test: profiles.assistant did not add a second wrapper next to the base (${toString (builtins.length wrappers)} mysbx packages)"
    else if builtins.length plainWrappers != 1 then
      throw "mysbx generated-config test: a host without profiles changed the wrapper count (${toString (builtins.length plainWrappers)})"
    else if !(builtins.pathExists "${flavor.passthru.toolsEnv}/bin/hello") then
      throw "mysbx generated-config test: the profile tool is not on the flavor's sandbox PATH"
    else if builtins.pathExists "${base.passthru.toolsEnv}/bin/hello" then
      throw "mysbx generated-config test: the profile tool leaked into the BASE sandbox PATH"
    else if !(builtins.pathExists "${flavor}/bin/mysbx-assistant") then
      throw "mysbx generated-config test: the flavor binary is not bin/mysbx-assistant"
    else if !(builtins.pathExists "${flavor}/bin/mysbx-assistant-once") then
      throw "mysbx generated-config test: the flavor once entry is not bin/mysbx-assistant-once"
    else if leaked != [ ] then
      throw "mysbx generated-config test: the flavor wrapper enables a podman backend (${builtins.concatStringsSep ", " leaked})"
    else if flavorBaked then
      throw "mysbx generated-config test: the flavor builds a guest-own store disk — flavors never bake one (vmStoreBaked must be false)"
    else if flavor.passthru.vmStoreDisk != null then
      throw "mysbx generated-config test: the flavor pins a store disk image"
    else if !baseBaked then
      throw "mysbx generated-config test: the profile host scenario lost the BASE baked store disk"
    else if !(builtins.elem "bubblewrap" flavorBackends && builtins.elem "nono" flavorBackends) then
      throw "mysbx generated-config test: the flavor wrapper lost the always-on backends"
    else if
      !(builtins.all (b: builtins.elem b baseBackends) [
        "bubblewrap"
        "nono"
        "podman-gvisor"
        "podman-krun"
      ])
    then
      throw "mysbx generated-config test: the BASE wrapper lost the podman backends the host enables"
    else if flavor.passthru.profile != "assistant" then
      throw "mysbx generated-config test: the flavor wrapper does not pin its own profile name (passthru.profile)"
    else if base.passthru.profile != null then
      throw "mysbx generated-config test: the BASE wrapper pins a profile — the base launcher has none"
    else
      "ok";

in
pkgs.runCommand "mysbx-generated-config-test"
  {
    inherit (scenarios)
      rgOn
      rgNoArgs
      rgOff
      rgOverridden
      rgPlusExtra
      dftExternal
      dftDifftool
      dftOff
      dftOverridden
      workmuxOn
      workmuxOff
      muxDefaultNoHerdr
      agentOn
      agentOff
      muxHerdr
      muxTmux
      muxOrca
      nonoBackend
      krunBackend
      krunNestedOn
      allowlist
      hostServices
      limits
      scratchDefault
      scratchDirectOnly
      vmBackendSeedMarker
      vmBackendExplicitHygiene
      nestedVirtOn
      nestedVirtOff
      mustUseSessionOn
      mustUseSessionOff
      networkProxyOnly
      networkDefault
      sandboxToolsEnv
      sandboxToolsEnvOff
      ;
    inherit
      assertionGate
      gvisorPinGate
      egressPinGate
      forwarderHardeningGate
      qemuEnvGate
      chEnvGate
      krunPinGate
      krunNestedPodmanGate
      krunNixGate
      shellGate
      shellRuntimeGate
      shellConfigTree
      profilesGate
      ;
    nativeBuildInputs = with pkgs; [
      fish
      gnugrep
    ];
  }
  ''
    fail() {
      echo "mysbx generated-config test: $1" >&2
      echo "--- generated file ---" >&2
      cat "$2" >&2
      exit 1
    }

    # 1. ripgrep enabled with arguments: the ro mount below
    #    /mysbx-home AND the variable naming the file inside it. The
    #    source is the dereferenced-copy tree (bd myconfig-dqq0), not
    #    the raw `~/…` host tree — home-manager deploys these files as
    #    symlinks into its generation tree, which a baked-store run
    #    cannot resolve.
    grep -q 'path = "/nix/store/.*-mysbx-baseline-config/.config/ripgrep"' "$rgOn" \
      || fail "the ripgrep mount source is missing or not the baseline-config tree" "$rgOn"
    grep -q 'dest = "/mysbx-home/.config/ripgrep"' "$rgOn" \
      || fail "the ripgrep mount dest is not below /mysbx-home" "$rgOn"
    grep -q 'mode = "ro"' "$rgOn" \
      || fail "the ripgrep mount is not read-only" "$rgOn"
    grep -q 'RIPGREP_CONFIG_PATH = "/mysbx-home/.config/ripgrep/ripgreprc"' "$rgOn" \
      || fail "RIPGREP_CONFIG_PATH is missing from [env]" "$rgOn"

    # 2. the gate is false: no variable. The unconditional baseline
    #    mount may stay — a mounted directory harms nothing, a variable
    #    pointing at a file Home Manager never wrote does.
    if grep -q RIPGREP_CONFIG_PATH "$rgNoArgs"; then
      fail "RIPGREP_CONFIG_PATH must not be set without arguments" "$rgNoArgs"
    fi
    if grep -q RIPGREP_CONFIG_PATH "$rgOff"; then
      fail "RIPGREP_CONFIG_PATH must not be set with ripgrep disabled" "$rgOff"
    fi

    # 3. a host value for the same key wins, and does not conflict
    #    (an eval conflict would have failed this derivation's inputs
    #    before the script ever ran).
    grep -q 'RIPGREP_CONFIG_PATH = "/mysbx-home/custom/ripgreprc"' "$rgOverridden" \
      || fail "the host override did not win" "$rgOverridden"
    if grep -q 'RIPGREP_CONFIG_PATH = "/mysbx-home/.config/ripgrep/ripgreprc"' "$rgOverridden"; then
      fail "the baseline value survived the override" "$rgOverridden"
    fi

    # 4. an unrelated key MERGES with the baseline.
    grep -q 'MYSBX_EVAL_TEST = "extra-value"' "$rgPlusExtra" \
      || fail "the extra [env] key is missing" "$rgPlusExtra"
    grep -q 'RIPGREP_CONFIG_PATH = "/mysbx-home/.config/ripgrep/ripgreprc"' "$rgPlusExtra" \
      || fail "the baseline was replaced instead of merged" "$rgPlusExtra"

    # 4a. GIT_EXTERNAL_DIFF (bd myconfig-kvo): present exactly when Home
    #     Manager activates difftastic's diff.external, pointing at the
    #     mysbx-git-default-diff wrapper of the package closure.
    grep -q '^GIT_EXTERNAL_DIFF = "/nix/store/.*-mysbx-git-default-diff/bin/mysbx-git-default-diff"$' "$dftExternal" \
      || fail "GIT_EXTERNAL_DIFF is missing or not the wrapper" "$dftExternal"
    if grep -q GIT_EXTERNAL_DIFF "$dftDifftool"; then
      fail "GIT_EXTERNAL_DIFF must not be set when only the difftool mode is active" "$dftDifftool"
    fi
    if grep -q GIT_EXTERNAL_DIFF "$dftOff"; then
      fail "GIT_EXTERNAL_DIFF must not be set without difftastic" "$dftOff"
    fi
    grep -q '^GIT_EXTERNAL_DIFF = "/nix/store/0000custom-diff"$' "$dftOverridden" \
      || fail "the host override of GIT_EXTERNAL_DIFF did not win" "$dftOverridden"
    if grep -q 'mysbx-git-default-diff' "$dftOverridden"; then
      fail "the baseline GIT_EXTERNAL_DIFF survived the override" "$dftOverridden"
    fi

    # 5. the workmux integration (D16/D17): the selection, plus the
    #    read-only mount of the in-sandbox workmux config below
    #    /mysbx-home — and the plain shell when it is off.
    grep -q '^multiplexer = "workmux"$' "$workmuxOn" \
      || fail "the workmux selection is missing" "$workmuxOn"
    grep -q 'dest = "/mysbx-home/.config/workmux/config.yaml"' "$workmuxOn" \
      || fail "the in-sandbox workmux config is not mounted" "$workmuxOn"
    grep -q '^multiplexer = "herdr"$' "$workmuxOff" \
      || fail "the default must be herdr" "$workmuxOff"
    grep -q '^multiplexer = "none"$' "$muxDefaultNoHerdr" \
      || fail "the default must be the plain shell without herdr" "$muxDefaultNoHerdr"
    if grep -q workmux "$workmuxOff"; then
      fail "workmux must not appear without the integration" "$workmuxOff"
    fi

    # 5a. the default-agent seed (bd myconfig-fv4h, config.md D32):
    #     the flat string and NOTHING else — a `command` in the TOML
    #     would be configuration that can execute (D4).
    grep -q '^default-agent = "pi"$' "$agentOn" \
      || fail "the seeded default-agent is missing" "$agentOn"
    if grep -q 'command = "pi"' "$agentOn"; then
      fail "the agent command leaked into the generated TOML (D4)" "$agentOn"
    fi
    if grep -q 'default-agent' "$agentOff"; then
      fail "a host without a default must not seed the key" "$agentOff"
    fi

    # 6. the other selections (D17) reach the generated layer verbatim,
    #    and the eval-time availability gate was checked while this
    #    derivation was instantiated ($assertionGate).
    grep -q '^multiplexer = "herdr"$' "$muxHerdr" \
      || fail "the herdr selection is missing" "$muxHerdr"
    grep -q '^multiplexer = "tmux"$' "$muxTmux" \
      || fail "the tmux selection is missing" "$muxTmux"
    # ... `orca` with the orca module enabled (bd myconfig-1os): the
    # selection reaches the layer, and the package gate found the
    # AppImage via `myconfig.ai.dev.orca.package`.
    grep -q '^multiplexer = "orca"$' "$muxOrca" \
      || fail "the orca selection is missing" "$muxOrca"
    # ... and the nono backend selection reaches the generated layer
    # as the `backend` key.
    grep -q '^backend = "nono"$' "$nonoBackend" \
      || fail "the nono backend selection is missing" "$nonoBackend"
    # ... and the podman-krun selection reaches it the same way (bd
    # myconfig-6di.5.2: a backend the generator cannot spell is a
    # backend a sidecar cannot run).
    grep -q '^backend = "podman-krun"$' "$krunBackend" \
      || fail "the podman-krun backend selection is missing" "$krunBackend"

    # ... the D21 allowlist keys reach the layer with their exact key
    # names and shapes (bd myconfig-xob); an empty module default
    # leaves the keys out (the layers' lists concatenate with what a
    # sidecar declares).
    grep -q '^allow-domains = \["api.openai.com", "github.com"\]$' "$allowlist" \
      || fail "the allowDomains seed is missing/mistyped" "$allowlist"
    grep -q '^connect-ports = \[443, 22\]$' "$allowlist" \
      || fail "the connectPorts seed is missing/mistyped" "$allowlist"
    grep -q '^listen-ports = \[8080\]$' "$allowlist" \
      || fail "the listenPorts seed is missing/mistyped" "$allowlist"
    if grep -q '^allow-domains' "$nonoBackend"; then
      fail "an empty allowDomains leaked a key" "$nonoBackend"
    fi

    # ... the D34 host-service rows reach the layer as TOML table
    # rows in name order (bd myconfig-db56); an empty module default
    # leaves the key out.
    grep -q '^\[\[host-services\]\]$' "$hostServices" \
      || fail "the hostServices seed is missing the table header" "$hostServices"
    grep -q '^name = "my-mcp"$' "$hostServices" \
      || fail "the first row's name is missing/mistyped" "$hostServices"
    grep -q '^port = 8765$' "$hostServices" \
      || fail "the first row's port is missing/mistyped" "$hostServices"
    grep -q '^name = "second-svc"$' "$hostServices" \
      || fail "the second row's name is missing/mistyped" "$hostServices"
    if grep -q '^\[\[host-services\]\]' "$nonoBackend"; then
      fail "an empty hostServices leaked a key" "$nonoBackend"
    fi

    # ... the D23 limit keys reach the layer; unset options leave
    # them out.
    grep -q '^memory = "8g"$' "$limits" || fail "the memory seed is missing" "$limits"
    grep -q '^cpus = 4$' "$limits" || fail "the cpus seed is missing" "$limits"
    grep -q '^pids-limit = 1024$' "$limits" || fail "the pidsLimit seed is missing" "$limits"
    grep -q '^scratch-size = "100g"$' "$limits" \
      || fail "the scratchSize seed is missing" "$limits"
    grep -q '^scratch-size = "100g"$' "$scratchDefault" \
      || fail "krun.nix.scratchSize did not default config.scratchSize" "$scratchDefault"
    grep -q '^scratch-size = "100g"$' "$scratchDirectOnly" \
      || fail "the direct-only krun host (podman off) lost its scratch-size default" "$scratchDirectOnly"

    # ... the D37 hygiene keys carry the provenance marker (PR-119
    # round-2 D): the seed renders on EVERY backend (a VM-backend
    # host's layer too) together with `hygiene-default = true` —
    # the crate skips it there with a note instead of refusing —
    # while an EXPLICIT option renders WITHOUT the marker and still
    # meets the run-side refusal. The non-VM default host keeps
    # its curated template (checked against `$nonoBackend`).
    grep -q '^hygiene-default = true$' "$vmBackendSeedMarker" \
      || fail "the VM-backend host's seed lacks the hygiene-default marker" "$vmBackendSeedMarker"
    grep -q '^masked = \[".config/syncthing"\]$' "$vmBackendExplicitHygiene" \
      || fail "the explicit masked entry did not render" "$vmBackendExplicitHygiene"
    if grep -q '^hygiene-default = true$' "$vmBackendExplicitHygiene"; then
      fail "an explicit masked value was marked as the seed" "$vmBackendExplicitHygiene"
    fi
    grep -q '^masked' "$nonoBackend" \
      || fail "the non-VM backend lost its curated masked template" "$nonoBackend"
    grep -q '^protected' "$nonoBackend" \
      || fail "the non-VM backend lost its curated protected template" "$nonoBackend"
    if grep -qE '^(memory|cpus|pids-limit|scratch-size) ' "$nonoBackend"; then
      fail "an unset limit option leaked a key" "$nonoBackend"
    fi

    # ... the D27 nested-virt key: an explicit option reaches the
    # layer, and the null default leaves it out (the sidecar decides).
    grep -q '^nested-virt = true$' "$nestedVirtOn" \
      || fail "the nestedVirt = true seed is missing" "$nestedVirtOn"
    grep -q '^nested-virt = false$' "$nestedVirtOff" \
      || fail "the nestedVirt = false seed is missing" "$nestedVirtOff"
    if grep -q '^nested-virt' "$nonoBackend"; then
      fail "the null nestedVirt default leaked a key" "$nonoBackend"
    fi

    # ... the D35 must-use-session key: an explicit option reaches the
    # layer, and the null default leaves it out (the sidecar decides).
    grep -q '^must-use-session = true$' "$mustUseSessionOn" \
      || fail "the mustUseSession = true seed is missing" "$mustUseSessionOn"
    grep -q '^must-use-session = false$' "$mustUseSessionOff" \
      || fail "the mustUseSession = false seed is missing" "$mustUseSessionOff"
    if grep -q '^must-use-session' "$nonoBackend"; then
      fail "the null mustUseSession default leaked a key" "$nonoBackend"
    fi

    # ... the D20 network policy: a proxy-only selection reaches the
    # layer as the string, and the untouched bool default stays the
    # bool `network = true` (byte-identical to the pre-D20 output).
    grep -q '^network = "proxy-only"$' "$networkProxyOnly" \
      || fail "the network = proxy-only seed is missing" "$networkProxyOnly"
    grep -q '^network = true$' "$networkDefault" \
      || fail "the default bool network seed changed" "$networkDefault"

    # 6a. the sandbox ssh keypair (D22) is unconditional: the option
    #     is gone, and the generated layer of a default config must
    #     never carry an `ssh-key` key — the crate refuses one as
    #     obsolete.
    if grep -q '^ssh-key' "$dftOff"; then
      fail "ssh-key must not appear in the generated layer" "$dftOff"
    fi

    # 7. the shared sandbox-tools hook (phase 2d): its env entries reach
    #    the generated [env] table, a hook/baseline clash resolves to
    #    the tier's value, and without the hook nothing leaks in.
    grep -q 'MYSBX_HOOK_TEST = "hook-value"' "$sandboxToolsEnv" \
      || fail "the sandboxTools.extraEnv key is missing from [env]" "$sandboxToolsEnv"
    grep -q 'RIPGREP_CONFIG_PATH = "/mysbx-home/.config/ripgrep/ripgreprc"' "$sandboxToolsEnv" \
      || fail "the tier baseline lost the clash against sandboxTools.extraEnv" "$sandboxToolsEnv"
    if grep -q 'MYSBX_HOOK_TEST' "$sandboxToolsEnvOff"; then
      fail "a sandboxTools.extraEnv key appeared without the hook" "$sandboxToolsEnvOff"
    fi

    [ "$assertionGate" = ok ] \
      || { echo "mysbx generated-config test: assertion gate: $assertionGate" >&2; exit 1; }

    [ "$shellGate" = ok ] \
      || { echo "mysbx generated-config test: shell gate: $shellGate" >&2; exit 1; }

    [ "$shellRuntimeGate" = ok ] \
      || { echo "mysbx generated-config test: shell runtime gate: $shellRuntimeGate" >&2; exit 1; }

    [ "$profilesGate" = ok ] \
      || { echo "mysbx generated-config test: profiles gate: $profilesGate" >&2; exit 1; }

    # 8. the sandbox identity segment of the right prompt. Run fish for
    #    real: the block is gated on a RUNTIME variable, so reading the
    #    rendered file cannot prove that it appends to the host's own
    #    right prompt instead of replacing it (any-nix-shell installs
    #    one, and so does an autoloaded function file), nor that it stays
    #    silent outside a sandbox.
    prompt_home="$(mktemp -d)"
    mkdir -p "$prompt_home/.config/fish/functions"
    cp "$shellConfigTree/config.fish" "$prompt_home/.config/fish/config.fish"
    # A prior right prompt, the way any-nix-shell installs one: the host's
    # own segment must survive.
    printf 'function fish_right_prompt\n    printf PRIOR\nend\n' \
      > "$prompt_home/.config/fish/functions/fish_right_prompt.fish"

    right_prompt() {
      env -u MYSBX_BACKEND -u MYSBX_MULTIPLEXER -u MYSBX_HOST -u MYSBX_SESSION_NAME \
        -u XDG_CONFIG_HOME HOME="$prompt_home" "$@" fish --private --interactive --command 'fish_right_prompt'
    }
    strip_sgr() {
      sed -e 's/\x1b\[[0-9;]*m//g'
    }

    # 8a. inside a sandbox the backend and multiplexer are rendered, after
    #     the host's own segment. The `none` multiplexer adds no `via`.
    got="$(right_prompt MYSBX_BACKEND=bubblewrap MYSBX_MULTIPLEXER=herdr | strip_sgr)"
    [ "$got" = "PRIOR mysbx: bubblewrap via herdr" ] \
      || fail "the sandbox identity does not append to the right prompt (got '$got')" /dev/null
    got="$(right_prompt MYSBX_BACKEND=bubblewrap MYSBX_MULTIPLEXER=none | strip_sgr)"
    [ "$got" = "PRIOR mysbx: bubblewrap" ] \
      || fail "multiplexer=none must not render a 'via' segment (got '$got')" /dev/null

    # 8b. MYSBX_HOST and MYSBX_SESSION_NAME are picked up opportunistically
    #     (a backend does not export them yet); a missing one is not an
    #     error and does not leave a dangling separator.
    got="$(right_prompt MYSBX_BACKEND=podman-krun MYSBX_MULTIPLEXER=workmux \
      MYSBX_HOST=f13 MYSBX_SESSION_NAME=fix-bug | strip_sgr)"
    [ "$got" = "PRIOR mysbx: podman-krun via workmux on f13 as fix-bug" ] \
      || fail "the optional identity variables are not rendered (got '$got')" /dev/null

    # 8c. outside a sandbox (`MYSBX_BACKEND` unset) the right prompt is
    #     untouched — the rendered tree is also what a plain shell reads.
    #     Same for an EMPTY value: the pi extension treats an empty
    #     backend as "not a sandbox", and the two must agree.
    got="$(right_prompt | strip_sgr)"
    [ "$got" = "PRIOR" ] \
      || fail "the identity must stay out of a non-sandbox shell (got '$got')" /dev/null
    got="$(right_prompt MYSBX_BACKEND= | strip_sgr)"
    [ "$got" = "PRIOR" ] \
      || fail "an empty MYSBX_BACKEND must not render a segment (got '$got')" /dev/null

    mkdir "$out"
  ''

# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# FreeHand (https://github.com/microsoft/FreeHand) — Microsoft's agent
# harness that "leaves the decisions to the model": a ~200-word prompt,
# one bash tool, a context the model edits itself, plus a meter for
# context, cost and time. Packaged in ../../../pkgs/freehand
# (pure Python, published as `freehand-ai` on PyPI; nixpkgs has no
# package yet — only the unrelated `libfreehand` Adobe import library).
#
# FreeHand has NO sandbox of its own (upstream's own security model says
# so and points at containers/VMs — docs/security.md), which makes the
# mysbx tier the natural boundary for untrusted work: everything the
# model's bash tool touches stays inside the sandbox.
#
# FreeHand has NO env override of its config.json either (the whole
# settings schema is read from `$FREEHAND_HOME/config.json`, and no
# FREEHAND_* variable repoints the gateway — verified against 0.1.2:
# the only env vars the CLI/runtime read are FREEHAND_HOME,
# FREEHAND_AUTH_BASE, FREEHAND_CONNECTION_<ID>_API_KEY (per saved
# connection), FREEHAND_SESSION, FREEHAND_COPILOT_PYTHON and the
# FREEHAND_WEB_* knobs). So the sandbox gets a SHIM instead of the raw
# binary (`freehandSandbox` below): when FREEHAND_GATEWAY_API_BASE is
# set — exactly the runs of the backends whose loopback is not the
# host's — it renders a per-run config.json from the mounted read-only
# one with the gateway URL repointed, points FREEHAND_HOME at it and
# symlinks the state subtrees back into the real home. Same repointing the
# other agent modules get from their tools' own env overrides
# (opencode's OPENCODE_CONFIG_CONTENT, pi's generated extensions).
#
# This module wires the same three pieces every agent program module
# wires (see ../../programs/programs.codex for the canonical shape):
#
#   1. the `freehand` binary on the sandbox PATH ->
#      `myconfig.ai.dev.mysbx.extraTools`, plus a registry entry so
#      `mysbx --freehand` selects it as a session's agent.
#   2. FreeHand's *configuration* visible inside the sandbox ->
#      read-only mounts from the shared `mkSandboxConfig` helper
#      (../../../mysbx flake lib nix/sandbox-config.nix). FreeHand
#      keeps everything under `$FREEHAND_HOME` (default `~/.freehand`):
#      `config.json` (settings), `AGENTS.md` (the user's own
#      instructions, given to the model at the start of every session)
#      and `skills/`. `auth.json` (the ChatGPT sign-in / API keys,
#      mode 0600) is deliberately NOT mounted: a sandboxed session
#      starts unauthenticated and talks to the local, credential-free
#      LiteLLM proxy (see `settings` below).
#   3. FreeHand's *state* persists across runs -> `state-dirs` entries
#      (`…mysbx.config.stateDirs`, ../../../../mysbx/docs/design/
#      config.md D15) backed by `<repo>.mysbx/state/` in the sidecar:
#      `sessions/` (the per-session runtime directories) and
#      `workspaces/` (persistent working directories of no-project
#      sessions) — both directories upstream. `history` (the input
#      history the up arrow reads) is a FILE upstream (prompt_toolkit's
#      FileHistory, `open(…, "ab")` in ProjectHistory.store_string)
#      and a state-dir is a DIRECTORY by construction (D15: a
#      sidecar-backed dir bound rw), so it can never persist as one —
#      binding the dir over `~/.freehand/history` made FreeHand die at
#      startup with `[Errno 21] Is a directory` on the first history
#      write; it stays ephemeral in the tmpfs home instead (bd
#      myconfig-68v8 follow-up). `models.json` (the cached model list)
#      is cache, not state worth persisting; `auth.json` must NEVER
#      persist (credentials must not reach the sidecar).
#
# The workmux tier: a `freehand-worktree` launcher like the other
# agents (../../fns/workmux-worktree.nix), so
# `workmux add --agent freehand` runs it in a fresh worktree pane.
# workmux has no built-in `freehand` agent type, so `type = "command"`
# — workmux then injects no agent-specific flags and just runs the
# command (same spelling as the generic `type = "command"` agents of
# ../../myconfig.ai.workmux/default.nix).
{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  osconfig = config;

  callLib = file: import file { inherit lib pkgs; };
  mkWorkmuxWorktree = callLib ../../fns/workmux-worktree.nix;

  # The shared mysbx sandbox-config helper (the dereferenced-store-tree
  # machinery, bd myconfig-ooh); consumed like the entry scripts
  # consume ../../../../mysbx/nix/mux-entry-lib.nix.
  sandboxConfigLib = inputs.mysbx.lib.sandboxConfigLib {
    inherit lib;
    runCommand = pkgs.runCommand;
  };

  freehand = pkgs.freehand;

  # The sandbox-only shim (`extraTools` carries THIS, not the raw
  # package; the host's `home.packages` entry below keeps the raw
  # binary, whose config.json is right on the host). A plain
  # writeShellApplication wrapper that execs the real binary with
  # FREEHAND_HOME repointed at a per-run WRITABLE directory on every
  # run: `config.json` is mounted read-only below `$FREEHAND_HOME`, but
  # the slash commands (`/model`, `/effort`, `/theme`, `/thinking`)
  # WRITE it, so a direct exec would EROFS on every backend. When
  # FREEHAND_GATEWAY_API_BASE names a URL the mounted config.json does
  # not carry, the per-run copy additionally carries the gateway URL
  # repointed at the backend-reachable endpoint; unset, the copy keeps
  # the config verbatim. The state subtrees (sessions, history,
  # workspaces) are symlinked from the real home so they keep flowing
  # into the SAME `state-dirs`-backed paths. Same repointing the other
  # agent modules get from their tools' own env overrides (opencode's
  # OPENCODE_CONFIG_CONTENT, pi's generated extensions) — expressed as
  # a shim because FreeHand has no env override of its config.json.
  # The `/mysbx-inform` skill for freehand (bd myconfig-xum2): the same
  # generated briefing pi gets from its mysbx-inform extension
  # (../../programs.pi-coding-agent/mysbx-inform-extension.ts), built
  # from the SAME shared fragments — mysbx's own briefing material,
  # exposed by the mysbx flake as `lib.mysbxInformFragments` (bd
  # myconfig-b0nt): one source of truth for both harnesses. freehand
  # has no extension hook to render per-run state into a skill, so the
  # sandbox shim does it: inside a mysbx sandbox (MYSBX_BACKEND set)
  # the shim runs mysbx-inform-render.jq, which substitutes the
  # template's `{{placeholders}}` from the MYSBX_* environment
  # (config.md D14's identity class) and writes the skill below the
  # per-run FREEHAND_HOME, where freehand discovers skills. Outside a
  # sandbox the shim contributes nothing.
  mysbxInformSkillInputs = {
    inherit (inputs.mysbx.lib.mysbxInformFragments) backends networks template;
    jq = ./mysbx-inform-render.jq;
  };

  freehandSandbox = pkgs.writeShellApplication {
    name = "freehand";
    runtimeInputs = [
      freehand
      pkgs.coreutils
      pkgs.jq
    ];
    text = ''
      freehand_bin="${lib.getExe freehand}"

      real_home="''${FREEHAND_HOME:-$HOME/.freehand}"
      run_home="$(mktemp -d "''${TMPDIR:-/tmp}/freehand-shim.XXXXXX")"

      # The mysbx-inform briefing (see `mysbxInformSkillInputs`):
      # rendered from this run's MYSBX_* environment when the shim runs
      # inside a mysbx sandbox; outside one (MYSBX_BACKEND unset)
      # nothing is contributed. The skill is MERGED into the per-run
      # skills view: the deployed (read-only mounted) skills are linked
      # entry-by-entry below, and the rendered skill joins them —
      # linking the whole `skills` dir would be read-only, and a nested
      # symlink would hide it.
      if [ -n "''${MYSBX_BACKEND:-}" ]; then
        mkdir -p "$run_home/skills"
        if jq -n -r \
            --arg backend "$MYSBX_BACKEND" \
            --arg network "''${MYSBX_NETWORK:-shared}" \
            --slurpfile backends ${mysbxInformSkillInputs.backends} \
            --slurpfile networks ${mysbxInformSkillInputs.networks} \
            --rawfile text ${mysbxInformSkillInputs.template} \
            -f ${mysbxInformSkillInputs.jq} \
            > "$run_home/skills/.mysbx-inform.SKILL.md"; then
          mkdir "$run_home/skills/mysbx-inform"
          mv "$run_home/skills/.mysbx-inform.SKILL.md" \
            "$run_home/skills/mysbx-inform/SKILL.md"
        else
          rm -f "$run_home/skills/.mysbx-inform.SKILL.md"
          echo "freehand shim: mysbx-inform rendering failed" >&2
        fi
      fi
      # The settings the mounted (read-only) config.json carries, with
      # the gateway URL repointed at the backend-reachable endpoint when
      # FREEHAND_GATEWAY_API_BASE is set; every other key is kept, and
      # an unset variable keeps the config verbatim. jq failing (no
      # config.json at all) falls back to the raw binary and FreeHand's
      # own defaults.
      if ! jq --arg base "''${FREEHAND_GATEWAY_API_BASE:-}" \
          --arg do_repoint "''${FREEHAND_GATEWAY_API_BASE:+1}" \
          '(if $do_repoint == "1" then .gateway.api_base = $base else . end)' \
          "$real_home/config.json" > "$run_home/config.json" 2>/dev/null; then
        exec "$freehand_bin" "$@"
      fi
      for entry in sessions history workspaces auth.json models.json config.lock; do
        if [ -e "$real_home/$entry" ] || [ -L "$real_home/$entry" ]; then
          ln -s "$real_home/$entry" "$run_home/$entry"
        fi
      done
      # `skills` entry-by-entry, not as a whole: the per-run view also
      # carries the rendered mysbx-inform skill, which must not end up
      # inside the read-only deployed tree (nor the deployed skills
      # under a stray `skills/skills` — `ln -s` over a directory nests).
      if [ -d "$real_home/skills" ]; then
        mkdir -p "$run_home/skills"
        for entry in "$real_home/skills"/*; do
          [ -e "$entry" ] || continue
          ln -s "$entry" "$run_home/skills/''${entry##*/}"
        done
      fi
      export FREEHAND_HOME="$run_home"
      exec "$freehand_bin" "$@"
    '';
  };

  freehandWorktree = mkWorkmuxWorktree {
    name = "freehand-worktree";
    agentName = "freehand";
    # workmux knows no freehand-specific prompt/resume flags; the bare
    # command runs, and `-c` (continue the most recent session in this
    # directory) covers the resume-in-place flow of the wrapper.
    agentType = "command";
    innerPkg = freehand;
    workmuxPkg = osconfig.myconfig.ai.dev.workmux.package;
    mainRepoEnv = "WORKTREE_MAIN_REPO";
    gitDirEnv = "WORKTREE_GIT_DIR";
    resumeArgs = [ "-c" ];
  };

  # Read from the user whose config layer mysbx generates, like
  # `hmHomeFile` in ../../programs/programs.opencode (laziness and
  # non-circularity arguments verbatim: the value feeds
  # `…mysbx.config.mounts`, rendered into `home.file` keyed below
  # `.config/mysbx`, a prefix no subtree below matches).
  hmHomeFile = config.home-manager.users.mhuber.home.file;
  hmHomeDirectory = config.home-manager.users.mhuber.home.homeDirectory;

  # The mounted subtrees: the deployed children of `.freehand`, not
  # `.freehand` itself — the tmpfs dir root stays writable for
  # `config.json`'s sibling state (the up-arrow `history` file, the
  # `models.json` cache, the `config.lock` the settings writer flocks)
  # and the state-dirs below it, while everything this repo deploys
  # (`config.json`, `AGENTS.md`, `skills/`) is bound read-only.
  # `auth.json` is deployed by NOBODY, so it cannot appear here; and
  # the skills managed by the agent-skills framework ride `extraFiles`
  # when that framework is enabled (same pattern as
  # `mysbxOpencodeSkillsBundle`).
  mysbxFreehandSkillsBundle =
    let
      hmSkills = config.home-manager.users.mhuber.programs.agent-skills or null;
    in
    if hmSkills == null || !hmSkills.enable then
      { }
    else if !(hmSkills.targetBundlePaths ? freehand) then
      { }
    else
      { ".freehand/skills" = hmSkills.targetBundlePaths.freehand; };

  mysbxFreehandMounts =
    (sandboxConfigLib.mkSandboxConfig {
      homeFile = hmHomeFile;
      subtrees = sandboxConfigLib.childSubtrees {
        homeFile = hmHomeFile;
        homeDirectory = hmHomeDirectory;
        extraFiles = mysbxFreehandSkillsBundle;
        dir = ".freehand";
      };
      # Per-kind excluded files (config.md D37, bd myconfig-f852).
      # `auth.json` needs the exclude: nobody deploys it, but a stray
      # `home.file` entry would otherwise be copied into the sandbox
      # tree — the filter is the guard. `config.json` is NOT excluded:
      # `exclude` only filters the COPY list while mounts are generated
      # from the full subtree list, so excluding it made the helper
      # bind an EMPTY DIRECTORY over the settings file's dest
      # (bd myconfig-68v8); it is mounted read-only like the rest, and
      # the write-EROFS of the slash commands (`/model`, `/effort`,
      # `/theme`, `/thinking`) is solved by the shim's unconditional
      # per-run writable copy instead.
      exclude = [ ".freehand/auth.json" ];
      name = "freehand-sandbox-config";
      homeDirectory = hmHomeDirectory;
      extraFiles = mysbxFreehandSkillsBundle;
    }).mounts;
in
{
  options.myconfig = with lib; {
    ai.dev.freehand = {
      enable = mkEnableOption "myconfig.ai.dev.freehand";

      settings = mkOption {
        type = types.attrs;
        default = { };
        description = ''
          FreeHand user settings, rendered as the `config.json` this
          module deploys to `~/.freehand/config.json` and mounts
          read-only into mysbx sandboxes. Every key is optional
          (upstream's schema); the module seeds the local LiteLLM
          `gateway` and the new-session default `model` (from
          `myconfig.ai.dev.defaultHugeModel`) here, and these values are
          merged OVER the seeded blocks (so `settings.gateway` can
          override the gateway, e.g. `api_key_env`, and
          `settings.model` the seeded default model).
        '';
      };
    };
  };

  config = lib.mkIf config.myconfig.ai.dev.freehand.enable {
    # Register the worktree launcher as a workmux "named agent" so
    # `workmux add --agent freehand` (and the `freehand-worktree`
    # wrapper) work.
    myconfig.ai.dev.workmux.agents.freehand = freehandWorktree.agent;

    # The generated `~/.freehand/config.json`: everything the host
    # deploys, nothing the runtime must own. The `gateway` block points
    # FreeHand at the local LiteLLM proxy — the one service that serves
    # GPT models through the Responses API and Claude models through
    # the Messages API with no key (this deployment's proxies are
    # deliberately credential-free,
    # `dangerously_permit_weak_or_unset_master_key` in
    # ../../myconfig.ai.llmops/services.litellm.nix). FreeHand's
    # gateway route sends requests with no `Authorization` header when
    # no key is found, which is exactly the credential-free contract.
    # The model name picks the API per route ("claude-" → Messages,
    # anything else → Responses), so one gateway serves every model the
    # proxy lists.
    home-manager.sharedModules = [
      {
        home.file.".freehand/config.json".text = builtins.toJSON (
          (lib.optionalAttrs osconfig.services.litellm.enable {
            gateway = {
              api_base = "http://127.0.0.1:${toString osconfig.services.litellm.port}/v1";
            };
          })
          # The new-session default model (the config.json key the
          # `/model` slash command writes): the umbrella's
          # `defaultHugeModel` through the gateway, overridable per host
          # or user via `settings.model`.
          // (lib.optionalAttrs (osconfig.myconfig.ai.dev.defaultHugeModel != null) {
            model = osconfig.myconfig.ai.dev.defaultHugeModel;
          })
          // config.myconfig.ai.dev.freehand.settings
        );
        # FreeHand reads `$FREEHAND_HOME/AGENTS.md` as the user's own
        # instructions at the start of every session — the same global
        # context the agentsMd framework (../../agentsMd) deploys to
        # every enabled harness, gated on that module's `enable` (the
        # harnessEnabled map of agentsMd/default.nix has no freehand
        # entry, so this module carries its own gate; the `mkIf` gates
        # the whole entry, the `agentsMd` pattern). Plain `home.file`,
        # like pi's entry.
        home.file.".freehand/AGENTS.md" = lib.mkIf (config.myconfig.ai.dev.agentsMd.enable or false) {
          text = config.myconfig.ai.dev.agentsMd.context;
        };
        myconfig.persistence.directories = [ ".freehand" ];
        home.packages = [
          freehand
          freehandWorktree.wrapper
        ];
      }
    ];

    # mysbx tier integration (see `mysbxFreehandMounts` above). Gated on
    # mysbx being enabled too: the two features are independent, and
    # the mounts would otherwise be generated for a host that has no
    # mysbx config file to carry them.
    myconfig.ai.dev.mysbx = lib.mkIf config.myconfig.ai.dev.mysbx.enable {
      # The SHIM, not the raw package: it execs the real binary and only
      # rewrites the gateway URL on the backends whose loopback is not
      # the host's (see `freehandSandbox` above).
      extraTools = [ freehandSandbox ];
      # D32 agent registry entry (bd myconfig-fv4h): `freehand` is a
      # SELECTABLE kind — `mysbx --freehand` or `default-agent =
      # "freehand"` in a layer. The default stays whatever
      # `defaultAgent` names; this only makes the choice available.
      agents.freehand.command = "freehand";
      agents.freehand.promptArgs = [ "-p" ];
      config.mounts = mysbxFreehandMounts;
      config.stateDirs = [
        ".freehand/sessions"
        ".freehand/workspaces"
      ];
      # Per-backend gateway endpoints. The mounted config.json names the
      # host loopback, which is wrong on every backend whose loopback is
      # its own: inside a podman-gvisor container the host loopback is
      # the container's, inside the SLiRP/past VM guests the guest's.
      # FreeHand has NO env override of its config.json, so the
      # `freehand` sandbox shim (see `freehandSandbox` above — it rides
      # `extraTools`, not a deployed file) rewrites the mounted
      # read-only config into a per-run writable copy when
      # `FREEHAND_GATEWAY_API_BASE` is set — the same repointing the
      # other agent modules express through their tools' own env
      # overrides (opencode's OPENCODE_CONFIG_CONTENT, pi's
      # generated-extension env).
      #
      # The bubblewrap backend needs nothing: it shares the host network
      # namespace, where the baked URL is right. The VM backends' SLiRP/
      # past gateway `10.0.2.2` maps to the HOST loopback, where the
      # keyless proxy listens (no host-side forwarder needed, unlike
      # pasta).
      podman.env = lib.mkIf osconfig.myconfig.ai.dev.litellm-forwarder.enable {
        FREEHAND_GATEWAY_API_BASE = osconfig.myconfig.ai.dev.litellm-forwarder.endpoint;
      };
      microvm-qemu.env = lib.mkIf osconfig.services.litellm.enable {
        FREEHAND_GATEWAY_API_BASE = "http://10.0.2.2:${toString osconfig.services.litellm.port}/v1";
      };
      # The microvm-ch backend's passt guest uses the same address plan.
      microvm-ch.env = lib.mkIf osconfig.services.litellm.enable {
        FREEHAND_GATEWAY_API_BASE = "http://10.0.2.2:${toString osconfig.services.litellm.port}/v1";
      };
    };
  };
}

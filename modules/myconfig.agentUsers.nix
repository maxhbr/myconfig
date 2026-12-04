# Copyright 2025 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
# Defines a configurable list of isolated "agent" users.  Each agent
# inherits the full home-manager sharedModules config of the primary user
# (tmux, coding agents, shell, dev tools) but gets an *ephemeral* home
# (state lost on reboot, no impermanence), and a single persistent
# `workdir/` under the work impermanence tree.
#
# Permission model: the primary user is added to every agent's primary
# group (see nixos.user.nix) and agent homes are 0750, so the primary
# user can read agent data while agents cannot read the primary user or
# each other.
{
  config,
  pkgs,
  lib,
  myconfig,
  ...
}:
let
  agents = config.myconfig.agentUsers.names;

  # Launch the agent's persistent tmux session in the current terminal.
  # `sudo -u <name> -i` starts a login shell as the agent (full PATH,
  # home-manager fish config) and `tmux new-session -A` attaches to an
  # existing session or creates a fresh one.
  mkAgentTmux =
    name:
    pkgs.writeShellScriptBin "${name}-tmux" ''
      set -euo pipefail
      exec sudo -u ${name} -i -- tmux new-session -A -s ${name}
    '';

  # Shell prelude that makes the GUI launcher detach from the calling shell.
  detachedGuiLauncher = import ../lib/detached-gui-launcher.nix { inherit lib pkgs; };

  # Central gui-terminal choice, shared by every gui-* wrapper (see
  # lib/gui-terminal.nix).
  guiTerminal = import ../lib/gui-terminal.nix { inherit lib pkgs; };
  selectedTerminal = config.myconfig.desktop.guiTerminal;

  # Open a new terminal window (chosen centrally via
  # myconfig.desktop.guiTerminal) running the agent's tmux session.
  # The terminal runs as the primary user (so it can reach the display),
  # the shell inside switches to the agent via <name>-tmux.
  # When started from an interactive shell the window is detached (see
  # lib/detached-gui-launcher.nix).
  mkAgentGuiTmux =
    name:
    let
      scriptName = "gui-${name}-tmux";
      windowName = "${name}-tmux";
      tmuxScript = lib.getExe (mkAgentTmux name);
      terminalArgs = lib.escapeShellArgs (guiTerminal {
        terminal = selectedTerminal;
        name = windowName;
        command = tmuxScript;
      });
    in
    pkgs.writeShellScriptBin scriptName ''
      set -euo pipefail
      ${detachedGuiLauncher { name = scriptName; }}
      gui_launcher_exec ${terminalArgs}
    '';

  agentTmuxScripts = lib.concatMap (name: [
    (mkAgentTmux name)
    (mkAgentGuiTmux name)
  ]) agents;

  agentLauncherCommands = map (name: "gui-${name}-tmux") agents;

  agentUserInherit = config.myconfig.agentUsers.inheritFromMainUser;

  # Dedicated, static uid/gid block for agent users.
  #
  # It MUST live outside every range that NixOS' update-users-groups.pl
  # allocates from automatically, otherwise an agent's static id can
  # collide with a dynamically-assigned user/group:
  #   * system users/groups : 400 .. 999      (isSystemUser, descending)
  #   * normal users/groups : 1000 .. 29999   (isNormalUser, ascending)
  #   * nix build users     : 30000 .. 30999  (nixbld1..N)
  #   * `nobody`            : 65534
  # A previous base of 1001 collided with the dynamically-allocated
  # `nixBuild` remote-build user (which had landed on uid 1001): two
  # passwd entries sharing a uid make getpwuid() -- used by `whoami`
  # and, crucially, by the nix daemon's authPeer() trust check --
  # resolve to the wrong name, so the builder saw connections as the
  # untrusted `agent` user and rejected unsigned store-path uploads
  # with "cannot add path '...' because it lacks a signature by a
  # trusted key".  31000+ is above nixbld and below `nobody`, so it is
  # never handed out automatically and cannot overlap with anything.
  agentIdBase = 31000;
in
{
  options.myconfig.agentUsers = lib.mkOption {
    type = lib.types.submodule {
      options = {
        names = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ "agent" ];
          description = ''
            Usernames for isolated agent users with ephemeral homes.
            Each user gets the same home-manager sharedModules config as the
            primary user (tmux, coding agents, shell, dev tools) but with an
            ephemeral home (state lost on reboot), no secrets, and a
            persistent `workdir` under the work impermanence tree.
          '';
        };
        extraGroups = lib.mkOption {
          type = lib.types.attrsOf (lib.types.listOf lib.types.str);
          default = { };
          description = ''
            Per-agent extra Unix groups (attrset keyed by agent name).
            This is the deliberate, narrowly-scoped exception to the
            "agents get no extraGroups" default: use it only for
            *device access* groups (e.g. `dialout` for serial ports,
            `plugdev` for USB debug probes matched by udev rules),
            never for privilege groups (`wheel`, `keys`, `docker`, …).
            Entries for names not listed in `names` are ignored.
          '';
        };
        persistentDirectories = lib.mkOption {
          type = lib.types.attrsOf (lib.types.listOf lib.types.str);
          default = { };
          description = ''
            Per-agent directories (attrset keyed by agent name) that are
            persisted into the agent's cache tree (like the default
            `workdir`), surviving reboots but NOT backed up. This is the
            deliberate narrow exception to the "agent state is ephemeral"
            design: use it for state that makes an agent useful across
            reboots (e.g. `.thinkrail` for a ThinkRail session user),
            never for secrets. Entries for names not listed in `names` are
            ignored; paths must be relative to the agent's home.
          '';
        };
        inheritFromMainUser = {
          sessionVariables = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
            description = ''
              Session variable names to copy from the main user's
              `home.sessionVariables` to each agent user.
              Example: `[ "SKAINET_TOKEN" "TAIA_BEARER_TOKEN" ]`
            '';
          };
          homeFiles = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
            description = ''
              `home.file` attribute names to copy from the main user's
              config to each agent user. Supports prefix matching — if no
              exact match exists, all keys starting with the prefix are
              included (useful for recursive file trees like
              `.pi/agent/extensions/trustedtokens-provider`).
              Example: `[ ".pi/agent/extensions/skainet-provider.ts" ".pi/agent/extensions/trustedtokens-provider" ]`
            '';
          };
          homeConfig = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
            description = ''
              Dot-separated paths into the main user's home-manager
              config to copy wholesale to each agent user. Each entry
              names a complete subtree that is inherited verbatim.
              Example: `[ "programs.opencode.settings" ]` copies the
              main user's `programs.opencode.settings` block to every
              agent.

              Missing paths are *not* eagerly checked: because the value
              is read lazily (after the `home-manager.users` merge), a
              path that doesn't resolve yields `null` at use time rather
              than being skipped silently. Prefer correct paths.
            '';
          };
        };
      };
    };
  };

  config = lib.mkIf (agents != [ ]) {
    users = {
      # one primary group per agent (so the primary user can be added to it).
      # Static gids so the impermanence initrd can chown agent homes and file
      # ownership stays stable across reboots on persistent volumes.  See
      # `agentIdBase` above for the collision-avoidance rationale.
      extraGroups = lib.listToAttrs (
        lib.imap0 (i: name: lib.nameValuePair name { gid = agentIdBase + i; }) agents
      );

      extraUsers = lib.listToAttrs (
        lib.imap0 (
          i: name:
          lib.nameValuePair name {
            isNormalUser = true;
            group = name;
            # static uid: stable ownership on persistent volumes + initrd
            # chown; dedicated high range (see `agentIdBase`) so it can never
            # collide with the dynamically-allocated `nixBuild` builder user.
            uid = agentIdBase + i;
            home = "/home/${name}";
            homeMode = "0750"; # group-readable: primary user is in the group
            createHome = true;
            shell = "/run/current-system/sw/bin/fish";
            hashedPassword = "!"; # locked: no password login
            linger = true; # let coding-agent user services run without login
            # intentionally NO extraGroups by default: no wheel, no keys, no
            # docker, ... — the opt-in escape hatch is
            # `myconfig.agentUsers.extraGroups` (see above), which hosts use
            # only for device access groups (e.g. `dialout`, `plugdev`).
            extraGroups = config.myconfig.agentUsers.extraGroups.${name} or [ ];
          }
        ) agents
      );
    };

    # empty attrset per agent is enough to activate home-manager, which
    # then applies all of home-manager.sharedModules to the agent.
    # The primary user additionally gets the agent tmux launch scripts
    #   <name>-tmux      — run in the current terminal
    #   gui-<name>-tmux — open a new terminal window (chosen centrally via
    #                     myconfig.desktop.guiTerminal, detached from the
    #                     calling shell, see lib/detached-gui-launcher.nix)
    # (mkMerge: two definitions of home-manager.users in one module).
    home-manager.users = lib.mkMerge [
      (lib.genAttrs agents (_: { }))

      # Copy selected sessionVariables from the main user to each agent.
      # Only copies variables that actually exist (skips silently if absent).
      (lib.genAttrs agents (
        name:
        let
          mainVars = config.home-manager.users."${myconfig.user}".home.sessionVariables or { };
          available = builtins.filter (v: builtins.hasAttr v mainVars) agentUserInherit.sessionVariables;
        in
        {
          home.sessionVariables = lib.genAttrs available (var: mainVars.${var});
        }
      ))

      # Copy selected home.file entries from the main user to each agent.
      # Supports both exact matches and prefix matching (for recursive dirs).
      (lib.genAttrs agents (
        name:
        let
          mainFile = config.home-manager.users."${myconfig.user}".home.file;
          allKeys = lib.attrNames mainFile;
          resolve =
            prefix:
            if lib.hasAttr prefix mainFile then [ prefix ] else lib.filter (k: lib.hasPrefix prefix k) allKeys;
          matchedKeys = lib.unique (lib.concatMap resolve agentUserInherit.homeFiles);
        in
        {
          home.file = lib.attrsets.getAttrs matchedKeys mainFile;
        }
      ))

      # Copy complete config subtrees (e.g. "programs.opencode.settings")
      # from the main user to each agent user. Paths are dot-separated;
      # e.g. "programs.opencode.settings" -> { programs.opencode.settings = ...; }.
      #
      # Laziness is critical: `home-manager.users` is one `attrsOf submodule`
      # option whose merge forces every user's definition to WHNF (its
      # keys), so the agent definition must NOT touch
      # `config.home-manager.users.<mainUser>` while being built — that
      # would re-enter the option mid-merge and infinite-recurse. We
      # therefore build a deeply-nested attrset whose *leaves* are thunks
      # that read the main user only when actually accessed (well after
      # the merge completes). `buildNested` wraps the leaf without forcing
      # it (unlike `foldl'`, which seq's its accumulator); `walk` is only
      # called from those leaf thunks. There is deliberately no eager
      # `walk path != null` filter — it would force the main user during
      # the merge — so a misspelled path resolves to `null` at use time.
      (lib.genAttrs agents (
        name:
        let
          mainUser = config.home-manager.users."${myconfig.user}";
          # Walk a dot-separated path into an attrset, returning the value or null.
          walk =
            path:
            let
              parts = lib.splitString "." path;
            in
            lib.foldl' (
              acc: part: if acc != null && builtins.hasAttr part acc then acc.${part} else null
            ) mainUser parts;
          # Build a nested attrset from a path list and a value WITHOUT
          # forcing the value (each level wraps the rest in a 1-key
          # attrset, so WHNF stops at the outer key).
          buildNested =
            parts: value:
            if parts == [ ] then
              value
            else
              { "${builtins.head parts}" = buildNested (builtins.tail parts) value; };
          mkNested = path: value: buildNested (lib.splitString "." path) value;
          merged = lib.foldl' (
            acc: path: lib.recursiveUpdate acc (mkNested path (walk path))
          ) { } agentUserInherit.homeConfig;
        in
        merged
      ))

      { "${myconfig.user}".home.packages = agentTmuxScripts; }
    ];
    myconfig.desktop.wayland.launcherCommands = agentLauncherCommands;

    # Let agents connect to the nix daemon: home-manager activation needs
    # store access, but agents are in no group nix allows by default
    # (@wheel/@builders) and have minimal extraGroups.  Add them to
    # `allowed-users` only — deliberately NOT `trusted-users`, so a
    # compromised agent cannot redirect builds to a malicious substituter
    # or import unsigned store paths.
    nix.settings.allowed-users = config.myconfig.agentUsers.names;

    systemd.tmpfiles.rules = lib.concatMap (name: [
      "d /home/${name} 0750 ${name} ${name} - -"
      "d /persistent/cache/home/${name} 0750 ${name} ${name} - -"
    ]) agents;

    # An agent named "offline" is network-isolated: all egress except
    # loopback is rejected, so it can only reach local services (the nix
    # daemon over its unix socket, local LLMs on 127.0.0.1, …).  This is
    # applied automatically wherever an "offline" agent is declared —
    # there is no per-host opt-in, by design (fail-closed).
    #
    # NOTE: the match is on the owning socket's uid, so only the offline
    # user's *own* processes are blocked.  The nix daemon runs as root
    # over a unix socket (unfiltered) and can still fetch store paths —
    # a known limitation if true air-gapping is required.
    networking.firewall = lib.mkIf (builtins.elem "offline" agents) (
      let
        offlineUid = toString config.users.users."offline".uid;
      in
      {
        extraCommands = ''
          # Block all network egress from the "offline" agent except
          # loopback.  iptables does not filter unix sockets, so the
          # nix daemon and the local X/Wayland socket keep working.
          iptables -A OUTPUT -m owner --uid-owner ${offlineUid} -o lo -j RETURN
          iptables -A OUTPUT -m owner --uid-owner ${offlineUid} -j REJECT
        ''
        + lib.optionalString config.networking.enableIPv6 ''
          ip6tables -A OUTPUT -m owner --uid-owner ${offlineUid} -o lo -j RETURN
          ip6tables -A OUTPUT -m owner --uid-owner ${offlineUid} -j REJECT
        '';
      }
    );
  };
}

# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# A local "commit-all" skill: an orchestrator on top of the local `commit`
# skill that inventories the entire dirty working tree, groups the changes
# into small but complete semantic parts (current-conversation changes
# first, remaining changes on top), and commits each part individually.
#
# The skill is registered in the central `myconfig.ai.dev.skills.handcrafted`
# registry; `skills/default.nix` deploys it to every enabled agent harness
# (opencode, claude-code, codex, and pi-coding-agent). Like `commit`, it is
# also exposed as a pi prompt template (`/commit-all`).
{
  config,
  lib,
  ...
}:
let
  cfg = config.myconfig.ai.dev.skills.commit-all;
  skillDir = ./commit-all;
in
{
  options.myconfig.ai.dev.skills.commit-all = with lib; {
    enable = mkEnableOption "myconfig.ai.dev.skills.commit-all";
  };

  config = lib.mkMerge [
    # Enabled by default wherever the skills framework is in use; a host can
    # opt out with `myconfig.ai.dev.skills.commit-all.enable = false;`.
    { myconfig.ai.dev.skills.commit-all.enable = lib.mkDefault true; }
    (lib.mkIf cfg.enable {
      # Register the skill source; `skills/default.nix` applies it to every
      # enabled agent harness via the `handcrafted` registry.
      myconfig.ai.dev.skills.handcrafted.commit-all = skillDir;
      # Also expose the workflow as a pi prompt template (`/commit-all`),
      # deployed to `~/.pi/agent/prompts/commit-all.md` by `skills/default.nix`.
      myconfig.ai.dev.skills.handcraftedPrompts.commit-all = ./commit-all/prompt.md;
    })
  ];
}

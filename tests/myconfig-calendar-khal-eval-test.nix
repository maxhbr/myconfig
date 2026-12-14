# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Eval-time regression test of `myconfig.calendar`'s khal gate: khal
# refuses a read-only `default_calendar` at startup —
# `critical: default_calendar may not be read_only!` — even for
# `khal list`, which never writes. home-manager derives that default from
# the primary calendar account whenever one exists, so a read-only
# primary breaks every khal invocation. The module asserts
# `primary && khal.readOnly` on the final merged account
# (modules/myconfig.calendar.nix, readOnlyDefaultCalendarAssertions);
# this check pins that gate from both sides, against the reference host
# `test-f13` (the same `extendModules` pattern as mysbx/nix/checks.nix):
#
#   * the negative arm — a read-only primary on a fresh calendar — must
#     FAIL an assertion naming the calendar (a gate that silently
#     stopped firing is a broken gate);
#   * the control arm — a writable primary — must stay assertion-clean
#     AND keep its `default_calendar` in the generated khal config (the
#     gate must not fire on the happy path, and must not suppress the
#     default home-manager derives);
#   * the override arm — a read-only primary with
#     `homeManagerOverwrites.khal.readOnly = false` — must stay clean
#     (an explicit writable override is respected, not steamrolled);
#   * the disabled arm — khal not among `myconfig.calendar.clients` —
#     must stay clean (nothing to gate).
#
# Everything is evaluated, nothing built: the arms read assertion lists
# and the generated `khal/config` text, and the derivation only forces
# the gate strings through its environment.
{ self, lib }:
let
  mkHost =
    extraModules:
    (self.nixosConfigurations."test-f13".extendModules {
      modules = extraModules;
    }).config;

  hmOf = host: host.home-manager.users.mhuber;

  failedOf = host: map (a: a.message) (builtins.filter (a: !a.assertion) (hmOf host).assertions);

  khalTextOf = host: (hmOf host).xdg.configFile."khal/config".text;

  # The negative arm: a read-only primary must fail the gate.
  roPrimaryHost = mkHost [
    {
      myconfig.calendar.calendars.tng = {
        primary = true;
        readOnly = true;
        remote.url = "https://example.invalid/dav";
      };
    }
  ];
  roPrimaryFails = failedOf roPrimaryHost;

  # The control arm: a writable primary keeps its derived default.
  writableHost = mkHost [
    {
      myconfig.calendar.calendars.tng = {
        primary = true;
        remote.url = "https://example.invalid/dav";
      };
    }
  ];
  writableFails = failedOf writableHost;
  writableKhal = khalTextOf writableHost;

  # The override arm: an explicit writable override is respected.
  overrideHost = mkHost [
    {
      myconfig.calendar.calendars.tng = {
        primary = true;
        readOnly = true;
        remote.url = "https://example.invalid/dav";
        homeManagerOverwrites.khal.readOnly = false;
      };
    }
  ];
  overrideFails = failedOf overrideHost;

  # The disabled arm: no khal, no gate.
  disabledHost = mkHost [
    {
      myconfig.calendar.clients = [ ];
      myconfig.calendar.calendars.tng = {
        primary = true;
        readOnly = true;
        remote.url = "https://example.invalid/dav";
      };
    }
  ];
  disabledFails = failedOf disabledHost;

  gateNames = builtins.concatStringsSep "\n" roPrimaryFails;

  gate =
    if !(builtins.any (m: lib.hasInfix "read_only" m || lib.hasInfix "read-only" m) roPrimaryFails) then
      throw "myconfig.calendar khal gate: a read-only primary did not fail an assertion (failed: ${gateNames})"
    else if writableFails != [ ] then
      throw "myconfig.calendar khal gate: the control arm (writable primary) failed assertions: ${builtins.concatStringsSep "\n" writableFails}"
    else if !lib.hasInfix "default_calendar" writableKhal then
      throw "myconfig.calendar khal gate: the control arm lost the derived default_calendar in khal/config"
    else if overrideFails != [ ] then
      throw "myconfig.calendar khal gate: an explicit writable override failed assertions: ${builtins.concatStringsSep "\n" overrideFails}"
    else if disabledFails != [ ] then
      throw "myconfig.calendar khal gate: the disabled arm (khal off) failed assertions: ${builtins.concatStringsSep "\n" disabledFails}"
    else
      "ok";
in
gate

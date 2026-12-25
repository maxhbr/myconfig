# Drop the `implicit = "create"` injection in modules/services.vdirsyncer.nix

`modules/services.vdirsyncer.nix` starts the sync timer through a wrapper
script (`syncAll`). Before it runs `discover`, it copies
`services.vdirsyncer.configFile` (or `$XDG_CONFIG_HOME/vdirsyncer/config`)
into a temporary file and uses `awk` to add

```
implicit = "create"
```

to every `[pair …]` section that does not already carry it.

Reason: `discover` asks

```
warning: No collection "Calendar" found for storage calendar_tng_local.
Should vdirsyncer attempt to create it? [y/N]:
```

for every collection that exists on only one side. The user timer has no tty,
so the answer defaults to "no" and the pair fails ("Unable to find or create
collection …"), taking `metasync` and `sync` with it — i.e. the first sync on
any machine with an empty local directory always fails. `implicit = "create"`
is vdirsyncer's own non-interactive answer to that one prompt.

home-manager's `programs.vdirsyncer` does not expose the pair-level `implicit`
option (verified in the pinned `home` input, rev `46141248e1f027240150fe3c140c25ec66523efa`,
which as of 2026-12-25 equals upstream master: `implicit` is absent from
`modules/programs/vdirsyncer/accounts.nix` and from the `getAttrs` list of
`pair` in `modules/programs/vdirsyncer/default.nix`; the `vdirsyncer` account
submodule has no freeform type, so it cannot be smuggled through
`homeManagerOverwrites` either; no upstream PR proposes it — the closest is
open issue nix-community/home-manager#4197 about `discover` handling), which is
why the value is injected into the generated text rather than set through an
option.

## What to do

When home-manager exposes `implicit` on `accounts.calendar.accounts.<n>.vdirsyncer`
(and `accounts.contact.accounts.<n>.vdirsyncer`):

1. Drop the `awk` block plus the `source`/`workdir`/`config` copy from
   `syncAll` and pass `--config` the config file directly again (as
   `baseConfig` computes it).
2. Expose the option in `modules/myconfig.accounts/calendar-account.nix` and
   in the contact account module in `modules/myconfig.accounts/default.nix`,
   default it to `"create"` for the pairs these modules generate, and pass it
   through the `toHomeManagerAccount` functions of
   `modules/myconfig.calendar.nix` and `modules/myconfig.contacts.nix`.
3. Update the fourth bullet of the header comment in
   `modules/services.vdirsyncer.nix` and delete this note.

## How to verify

Offline (no timer needed), with the local side missing one collection:

```bash
# a pair whose `collections` names a collection that exists only on side a
vdirsyncer --config /tmp/x.conf discover   # fails with the prompt/Unable-to-create error
systemctl --user start vdirsyncer.service  # succeeds, collects = [...] is saved
```

On a host, the acceptance test is a fresh local directory with the timer
running:

```bash
systemctl --user stop vdirsyncer.timer
rm -rf ~/calendars/tng
systemctl --user start vdirsyncer.timer
journalctl --user -u vdirsyncer -n 50 --no-pager |
  grep -E "Should vdirsyncer|failing pairs|Saved for"
```

Pass: no `Should vdirsyncer attempt to create it?` line, no `failing pairs:`,
and a `Saved for calendar_tng: collections = [...]` line.

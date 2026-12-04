# mysbx writable-grant hygiene live validation

> **Scope / current status:** the probes below are live evidence for the
> materialization-at-launch contract on the two layered bind backends
> (bubblewrap alone and the nono tier on top), for the dev binary named
> below — not acceptance of every current backend or of a wrapped
> release build. The decision record is [config.md D37](design/config.md);
> see the [current backend guide](./backend-comparison.md).

Evidence for the `[masked]`/`[protected]`/`deny-paths`/deny-scan keys
(bd myconfig-f852, config.md D37): the materialization-at-launch
contract on BOTH layered bind backends — bubblewrap alone and the nono
tier on top of it. Recorded from live sandboxed sessions on the dev
binary (`mysbx-rs/target/debug/mysbx` with the then-pinned bwrap
and nono,
the mysbx nono profile of `nix/mysbx.nix`)

## The fixture

A repo with secrets on the host side, both present and absent at
launch:

```
repo/
  .env                    # SECRET=hostside        (masked)
  .aws/credentials        # awskey                 (masked, dir spelling)
  .kube/config            # kubeconfig-data        (masked, no trailing /)
  .not-present-yet        # ABSENT at launch       (masked)
  .mcp.json               # {"mcp":"config"}       (protected)
  .git/hooks/pre-commit   # an executable hook     (protected)
  tracked.txt             # ordinary rw content    (control)
```

User layer (`$XDG_CONFIG_HOME/mysbx/config.toml`):

```toml
backend = "bubblewrap"
masked = [".env", ".aws/", ".kube", ".not-present-yet"]
protected = [".git/hooks", ".mcp.json"]
```

The `--verbose --dry-run` report names both sets, and the argv shows
the binds AFTER the workspace bind (argv order is the enforcement):

```
## masked:         .env, .aws/, .kube, .not-present-yet (bound to /dev/null or an empty ro dir, materialized at launch — D37)
## protected:      .git/hooks, .mcp.json (bound ro when present, empty-materialized when absent — D37)
…
--bind   /path/repo /path/repo          # the rw workspace grant
--ro-bind /dev/null …/repo/.env         # mask, file spelling
--tmpfs  …/repo/.aws                    # mask, directory spelling
--tmpfs  …/repo/.kube                    # mask, dir detected from the host
--ro-bind /dev/null …/repo/.not-present-yet   # materialized ABSENT path
--ro-bind …/repo/.git/hooks …/.git/hooks      # protected, present
--ro-bind …/repo/.mcp.json …/.mcp.json        # protected, present
```

## The transcript (bubblewrap, live run)

`mysbx run -- bash -c '…'` inside the sandbox:

```
=== 1 MASKED .env (present on host, holds SECRET=hostside):
cat: .env: Permission denied          # host content does NOT cross
=== 2 MASKED .aws/ (dir spelling, host holds awskey):
ls -A .aws/  →  (empty listing, exit 0)   # the empty tmpfs, not the host dir
=== 3 MASKED .kube (no slash, host holds kubeconfig-data):
ls -A .kube/  →  (empty listing, exit 0)   # dir shape detected from the host
=== 4 MASKED .not-present-yet (ABSENT at launch):
cat: .not-present-yet: Permission denied
=== 5 create .not-present-yet mid-session:
> .not-present-yet  →  Permission denied (exit 1)   # THE TOCTOU FIX:
                                          # the materialized bind holds the
                                          # path; no file can appear there
=== 6 PROTECTED .mcp.json (present on host):
{"mcp":"config"}                      # readable — ro, not masked
=== 7 overwrite .mcp.json:
.mcp.json: Read-only file system (exit 1)
=== 8 PROTECTED .git/hooks (present): listing succeeds (ro)
=== 9 run the protected hook: executes (ro binds keep +x)
=== 10 overwrite a hook:
.git/hooks/pre-commit: Read-only file system (exit 1)
=== 11 control tracked.txt (rw workspace): read + append succeed
```

### What the masked file actually is

`stat .env` INSIDE the sandbox shows the materialization — the
payload does not meet the host file at all:

```
  File: .env
  Size: 0  … character special file   Device type: 1,3
```

Device 1,3 is `/dev/null`. (Opening it still yields `EPERM` under
`--unshare-all` because the device node sits outside the sandbox's
own `/dev` — the content-denial holds either way: the secret is
neither readable nor creatable through the path.)

## The nono half (same fixture, `backend = "nono"`)

The same repo, same user layer with the backend switched. The
Layered backend (backends.md D1) wraps the SAME bwrap argv with
`nono run` inside, so the grant binds are identical and nono's
Landlock layer seals the view further. The transcript is
byte-equivalent where the two layers share the judgment:

```
=== 1 MASKED .env:              cat: .env: Permission denied   (exit 1)
=== 2 MASKED .aws/ (dir):       empty listing                  (exit 0)
=== 3 MASKED .kube:             empty listing                  (exit 0)
=== 4 MASKED .not-present-yet:  cat: Permission denied         (exit 1)
=== 5 create it mid-session:    Permission denied              (exit 1)
=== 6 PROTECTED .mcp.json:      {"mcp":"config"}               (read ok)
=== 7 overwrite .mcp.json:      Read-only file system          (exit 1)
=== 8 PROTECTED .git/hooks:     listing succeeds               (ro)
=== 9 overwrite a hook:         Read-only file system          (exit 1)
=== 10 control tracked.txt:      read + append succeed           (rw)
```

(The trailing IPC denials are nono's pathname AF_UNIX mediation —
the profile working as pinned, unrelated to the grant keys.)

## Deny-paths (per-row veto)

The merge canonicalizes every entry against its row's source and
refuses an entry that resolves outside it
(`DenyPathOutsideMount`, exit 70). A row

```toml
[[mounts]]
path = "/home/user/.config/git"
mode = "ro"
deny-paths = ["/home/user/.config/git/credentials"]
```

emits the mount first, then the `/dev/null` ro-bind at the same
in-sandbox position (below the row's `dest` when it redirects) —
pinned by the `grant-hygiene` goldens in `tests/argv.rs` and the
merge refusal tests in `src/merge.rs`.

## The VM backends refuse

`krun`, `microvm-qemu`, `microvm-ch` share trees over virtiofs, where
no per-subpath bind can be expressed, so the pipeline refuses (exit
70) before the session clone, and `--dry-run` audits the refusal —
pinned by `hygiene_keys_on_a_vm_backend_are_refused_before_anything_runs`
(tests/cli.rs). A configuration that declares NOTHING proceeds
(the default-template exemption).

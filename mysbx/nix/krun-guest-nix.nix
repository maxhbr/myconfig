# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# The Nix userspace of the podman-krun guest (bd myconfig-pz6,
# docs/design/backends.md D2): one tree of `bin/nix*` wrappers around
# `nix`, baked into the (shared) agent image via
# `myconfig.ai.dev.mysbx.krun.nix.packages`.
#
# As guest root, the first wrapper invocation of a VM (under a lock on
# the guest's /dev/shm) mounts the nix scratch and copies the image's
# nix state (`/nix/var/nix`, from dockerTools `includeNixDB`) into
# it, then mounts an overlayfs over `/nix/store` whose lower layer is
# the image's OWN store and whose upper layer lives on the scratch.
# Nix then runs single-user against that store, with state, logs,
# cache and TMPDIR on the scratch.
#
# The scratch itself is disk-backed when the run provides one (bd
# myconfig-0pi): the host truncates a per-run sparse file, binds it
# over virtio-fs and names it in `MYSBX_KRUN_SCRATCH_IMG`; the setup
# loop-mounts it (losetup + mkfs.ext4 — the guest kernel's OWN
# filesystem: chown, overlay xattrs and whiteouts work natively,
# nothing is proxied over the virtiofs xattr surface) and tries to
# remove the path right after the attach, so the space frees itself
# when the VM dies. The removal is best-effort (the path is a bind
# target and may be busy): the host removes the file after a waited
# run, and the next run sweeps files whose mysbx pid is gone. Without the variable
# the setup mounts a guest tmpfs instead — ANNOUNCED, never a silent
# switch (the refuse-or-announce rule of bd myconfig-0pi).
#
# Constraints, all live-validated on f13 (bd myconfig-pz6 probes; the
# disk scratch's own probes are bd myconfig-0pi's runbook):
#
# - Nothing is mounted before boot, and the lower layer is the store
#   the image's own /bin resolves through, so every image path keeps
#   resolving before, during and after the mount.
# - Copy-up of a lower entry fails: virtiofs has no fileattr support
#   (`overlayfs: failed to retrieve lower fileattr ... err=-95`). Image
#   paths are therefore never modified. They are registered valid, so
#   nix never replaces them. The database is copied, not overlaid, and
#   `nix store optimise` cannot work.
# - Nix state on virtio-fs fails: the virtiofs server forwards chown
#   unchanged (EPERM), and libgit2 refuses the host-uid-owned home
#   cache. Hence state, logs, cache and TMPDIR live on the scratch
#   (tmpfs when no disk was provided).
# - The image's `db/big-lock` and `db/reserved` are 0600 and owned by an
#   image uid that guest root cannot read through virtio-fs. They carry
#   no data (a lock file and reserved disk space) and nix recreates
#   both, so the copy skips them.
# - The tmpfs is RAM: it may take up to half the VM memory (tmpfs
#   default). The wrapper warns when the VM is smaller than `minRamMib`;
#   with a disk scratch that warning is informational only (the
#   scratch does not compete for VM RAM).
#
# As any other uid (podman-gvisor), the wrappers exec nix
# untouched.
{
  lib,
  runCommand,
  writeShellApplication,
  coreutils,
  e2fsprogs,
  util-linux,
  gawk,
  # The db-reconcile step's sqlite: the copied image db asserts
  # validity of paths the STORE SHARE may no longer carry (a host
  # rebuild re-stages the share while a VM lives) or carries as a
  # symlink (the flake-source poisoning, doc/TODOs/
  # krun-guest-flake-source-symlink.md). Reconcile deletes those
  # rows so the guest nix re-fetches instead of trusting a
  # stale/poisoned registration. nix store delete cannot do this:
  # its liveness semantics refuse live-referenced rows and its
  # unlink of an overlay lower-layer entry crashes (fchmodat2,
  # bd myconfig-mxu) — a direct db delete never touches the store
  # tree at all.
  sqlite,
  # The db-reconcile step's bulk directory scanner: one getdents
  # pass over /nix/store (d_type from the readdir stream) replaces
  # the per-path stat loop — every [ -e ]/[ -L ] of the old loop was
  # one virtiofs FUSE round trip and a host-sized db made the first
  # nix call minute-slow (bd myconfig-kid). Static like the direct
  # backend's baked copy (nix/krun-store-scan.nix).
  storeScan,
  # The poisoning instrumentation's inotify watcher (doc/TODOs/
  # krun-guest-flake-source-symlink.md, bd myconfig-yiw): the
  # *-source poisoning's creation is not deterministic from the
  # observed inputs — instrument instead of hoping. The wrapper
  # starts it alongside the first nix call (best-effort, fail-open:
  # a watcher failure is a stderr line at most, never a nix one)
  # and logs each nix argv to the same log, so a captured creation
  # names its call. Static like storeScan (nix/krun-store-watch.nix).
  storeWatch,
  nix,
  scratch ? "/run/mysbx-nix",
  nixConfig ? "",
  minRamMib ? 4096,
}:
let
  # Every entry point of `nix/bin` except the daemon: nix dispatches on
  # the basename of argv[0], so each name needs its own wrapper.
  names = [
    "nix"
    "nix-build"
    "nix-channel"
    "nix-collect-garbage"
    "nix-copy-closure"
    "nix-env"
    "nix-hash"
    "nix-instantiate"
    "nix-prefetch-url"
    "nix-shell"
    "nix-store"
  ];

  defaultNixConfig = lib.concatStringsSep "\n" (
    [
      # No build users in the image (fakeNss), and no daemon.
      "build-users-group ="
      "sandbox = false"
      "experimental-features = nix-command flakes"
    ]
    ++ lib.optional (nixConfig != "") nixConfig
  );

  # Copies nix state dir SRC to DST, without `db/big-lock` and
  # `db/reserved`.
  copyState = writeShellApplication {
    name = "mysbx-krun-nix-copy-state";
    runtimeInputs = [ coreutils ];
    text = ''
      src=$1
      dst=$2
      mkdir -p "$dst/db"
      for f in "$src"/*; do
        [ -e "$f" ] || continue
        [ "''${f##*/}" != db ] || continue
        cp -R "$f" "$dst/"
      done
      for f in "$src"/db/*; do
        [ -e "$f" ] || continue
        case "''${f##*/}" in
          big-lock | reserved) continue ;;
        esac
        cp -R "$f" "$dst/db/"
      done
    '';
  };

  # The reconcile's SELECT, shell-quoted by Nix: the text is a
  # Nix indented string whose '' rules make inlined SQL quoting
  # error-prone (the rootfs's own comment) — generate it instead.
  reconcileSelect = lib.strings.escapeShellArg "SELECT path FROM ValidPaths WHERE path LIKE '/nix/store/%'";

  setup = writeShellApplication {
    name = "mysbx-krun-nix-setup";
    runtimeInputs = [
      coreutils
      util-linux
      gawk
      e2fsprogs
      sqlite
      storeScan
    ];
    text = ''
      scratch=${lib.escapeShellArg scratch}
      fail() {
        echo "nix (mysbx krun wrapper): $*" >&2
        echo "  the guest nix store is an overlay of the image store on the nix scratch (docs/design/backends.md D2)" >&2
        exit 125
      }
      { exec 9</dev/shm; } 2>/dev/null || fail "cannot open /dev/shm for the store lock"
      flock -w 60 9 || fail "cannot take the store lock on /dev/shm"
      if ! findmnt -rn -t overlay --mountpoint /nix/store >/dev/null; then
        [ -f /nix/var/nix/db/db.sqlite ] \
          || fail "the image carries no registered nix database at /nix/var/nix/db (includeNixDB)"
        # The scratch surface: the disk-backed per-run file when the
        # run provides one (MYSBX_KRUN_SCRATCH_IMG, bd
        # myconfig-0pi), a guest tmpfs otherwise. The tmpfs path
        # ANNOUNCES itself — a run that silently switched surfaces
        # would be a lie about where the state lives.
        img="''${MYSBX_KRUN_SCRATCH_IMG:-}"
        if [ -n "$img" ]; then
          [ -f "$img" ] || fail "the scratch image $img does not exist in the guest"
          # losetup --find: the guest kernel picks a free loop device
          # (no /dev/loop-control juggling). Raw block device, no
          # offset/partition — the host truncated the file to the
          # run's size cap and nothing else ever wrote it.
          loop=$(losetup --find --show "$img") \
            || fail "cannot attach $img to a loop device (the guest kernel needs the loop module)"
          # Best-effort removal right after the attach: the open loop
          # device keeps the inode alive and the space frees when the
          # VM dies. A busy bind target keeps its name; the host then
          # cleans up (after a waited run, or the next run's pid-based
          # sweep), so a failure here is not an error.
          rm -f "$img" 2>/dev/null || true
          mkfs.ext4 -q -F "$loop" \
            || fail "cannot create an ext4 filesystem on $loop (the scratch disk is per-run; a leftover is impossible)"
          mkdir -p "$scratch" || fail "cannot create the scratch mountpoint $scratch"
          mount -t ext4 "$loop" "$scratch" \
            || fail "cannot mount the ext4 scratch $loop at $scratch"
          echo "nix (mysbx krun wrapper): the nix scratch is the disk-backed ext4 on $loop (bd myconfig-0pi)" >&2
        else
          echo "nix (mysbx krun wrapper): warning: no scratch disk provided (MYSBX_KRUN_SCRATCH_IMG unset) — the nix scratch is a GUEST TMPFS, new store paths cost VM RAM" >&2
          if ! findmnt -rn -t tmpfs --mountpoint "$scratch" >/dev/null; then
            { mkdir -p "$scratch" && mount -t tmpfs -o mode=0755 mysbx-nix "$scratch"; } \
              || fail "cannot mount a guest tmpfs at $scratch"
          fi
        fi
        rm -rf "$scratch/state" "$scratch/upper" "$scratch/work"
        mkdir -p "$scratch"/{upper,work,tmp,cache,log} || fail "cannot create the store dirs in $scratch"
        ${copyState}/bin/mysbx-krun-nix-copy-state /nix/var/nix "$scratch/state" \
          || fail "cannot copy the image nix database to $scratch/state"
        # The db reconcile (bd myconfig-mxu): the copied db is a
        # SNAPSHOT of host state, the store's lower layer is the
        # LIVE share — a host rebuild or an in-session fetch can
        # diverge the two. A row whose store path is missing (the
        # host GC'd/re-staged it away) or is a symlink (the
        # poisoning, doc/TODOs/krun-guest-flake-source-symlink.md)
        # is a promise the store cannot keep: every later eval that
        # trusts the row dies ("is a symlink" / "Stale file
        # handle"), and nix's own re-add of the lower-layer entry
        # crashes (fchmodat2). Delete those rows BEFORE the overlay
        # is mounted and any payload nix runs; the guest nix then
        # re-registers or re-fetches on demand. The path test is a
        # BULK SCAN + JOIN, not a per-path stat (bd myconfig-kid):
        # every [ -e ]/[ -L ] of the old loop was one virtiofs FUSE
        # round trip and a host-sized db made the first nix call
        # minute-slow — store-scan reads the share once via
        # getdents (the d_type arrives in the readdir stream) and
        # awk joins all rows in bulk. Only rows the scan cannot
        # classify (DT_UNKNOWN, a path deeper than the scanned root)
        # fall back to the old per-path stat, whose exact semantics
        # stay: [ -e ] is false for a DANGLING poisoned symlink as
        # well as a missing path, [ -L ] true for every symlink.
        # A single-component row whose root entry carries a KNOWN
        # d_type other than symlink is decidable in bulk — [ -e ]
        # true and [ -L ] false whatever the type — so DT_DIR rows
        # (the ~100% case: a registered store path IS a directory)
        # stay in the join and never stat. `nix store delete`
        # cannot do this job: liveness semantics refuse rows held
        # by live processes and its store-tree unlink is exactly
        # the lower-layer crash.
        registered="$scratch/tmp/registered-paths.txt"
        scan="$scratch/tmp/store-scan.txt"
        recheck="$scratch/tmp/recheck-paths.txt"
        doomed="$scratch/tmp/doomed-paths.txt"
        sqlite3 "$scratch/state/db/db.sqlite" ${reconcileSelect} > "$registered" \
          || fail "cannot enumerate registered store paths in the copied nix database"
        store-scan /nix/store > "$scan" \
          || fail "cannot scan the image store share"
        : > "$doomed"
        awk -v store_prefix="/nix/store/" -v doomed_file="$doomed" -v recheck_file="$recheck" '
          NR == FNR { entry[$2] = $1; next }
          {
              if (index($0, store_prefix) != 1) next
              p = substr($0, length(store_prefix) + 1)
              deep = index(p, "/")
              name = deep > 0 ? substr(p, 1, deep - 1) : p
              if (name == "") next
              t = entry[name]
              if (t == "" || (t == 10 && deep == 0))
                  print $0 >> doomed_file
              else if (deep > 0 || t == 0)
                  print $0 >> recheck_file
          }
        ' "$scan" "$registered" \
          || fail "cannot join the registered paths against the store scan"
        rm -f "$scan" "$registered"
        if [ -s "$recheck" ]; then
          while IFS= read -r p; do
            if [ ! -e "$p" ] || [ -L "$p" ]; then
              printf '%s\n' "$p"
            fi
          done < "$recheck" >> "$doomed"
        fi
        rm -f "$recheck"
        if [ -s "$doomed" ]; then
          # Remove incoming Refs as well as each doomed ValidPaths row.
          # Foreign-key cascades remove outgoing Refs and
          # DerivationOutputs. A store path's name carries no SQL
          # quote (the store alphabet is a-z0-9._+-).
          n=$(wc -l < "$doomed")
          echo "nix (mysbx krun wrapper): reconciling the db — $n registered store path(s) missing or symlinked, dropping their rows" >&2
          { printf 'PRAGMA foreign_keys=ON;\nBEGIN;\n'; \
            while IFS= read -r p; do
              printf "DELETE FROM Refs WHERE reference = (SELECT id FROM ValidPaths WHERE path = '%s');\n" "$p"
              printf "DELETE FROM ValidPaths WHERE path = '%s';\n" "$p"
            done < "$doomed"; \
            printf 'COMMIT;\n'; } \
            | sqlite3 -bail "$scratch/state/db/db.sqlite" \
            || fail "cannot reconcile dependent rows in the copied nix database"
        fi
        rm -f "$doomed"
        fk_violations=$(sqlite3 "$scratch/state/db/db.sqlite" 'PRAGMA foreign_key_check;') \
          || fail "cannot check foreign keys in the copied nix database"
        [ -z "$fk_violations" ] \
          || fail "foreign-key violations remain in the copied nix database"
        mount -t overlay mysbx-nix-store \
          -o "lowerdir=/nix/store,upperdir=$scratch/upper,workdir=$scratch/work" /nix/store \
          || fail "cannot mount the overlay over /nix/store"
        mem=$(awk '/^MemTotal:/ { print int($2 / 1024) }' /proc/meminfo)
        if [ -n "$img" ]; then
          # The disk-backed scratch does not compete for VM RAM; the
          # size warning is informational only (the VM still needs
          # RAM for builds themselves).
          if [ "''${mem:-0}" -lt ${toString minRamMib} ]; then
            echo "nix (mysbx krun wrapper): warning: the VM has ''${mem} MiB; the scratch is disk-backed, but builds themselves still need RAM." >&2
            echo "  set MYSBX_PODMAN_MEMORY (e.g. 8g) for substitutions and dev shells" >&2
          fi
        elif [ "''${mem:-0}" -lt ${toString minRamMib} ]; then
          echo "nix (mysbx krun wrapper): warning: the VM has ''${mem} MiB; new store paths live on tmpfs (at most half of it)." >&2
          echo "  set MYSBX_PODMAN_MEMORY (e.g. 8g) for substitutions and dev shells" >&2
        fi
      fi
      exec 9<&-
    '';
  };

  wrapper =
    name:
    writeShellApplication {
      inherit name;
      runtimeInputs = [ coreutils ];
      text = ''
        if [ "$(id -u)" -eq 0 ]; then
          ${setup}/bin/mysbx-krun-nix-setup
          scratch=${lib.escapeShellArg scratch}
          export NIX_REMOTE=local
          export NIX_STATE_DIR="$scratch/state"
          export NIX_LOG_DIR="$scratch/log"
          export NIX_CACHE_HOME="$scratch/cache"
          export TMPDIR="$scratch/tmp"
          # Host and user settings come after the defaults, so they win.
          defaults=${lib.escapeShellArg defaultNixConfig}
          nl=$'\n'
          export NIX_CONFIG="$defaults''${NIX_CONFIG:+$nl$NIX_CONFIG}"
          # The poisoning instrumentation (bd myconfig-yiw, doc/TODOs/
          # krun-guest-flake-source-symlink.md): the creation of the
          # poisoned *-source symlink is not deterministic from the
          # observed inputs — instrument instead of hoping. Every
          # guest-root nix argv goes to the same log the watcher
          # writes, so a captured creation names its call. ONE
          # watcher per VM (it self-gates on a flock held for its
          # lifetime and dies with the VM, like the init's own
          # watchdog loops). All best-effort and fail-open: no log
          # write and no watcher failure may ever block or break
          # nix.
          watch_log=/tmp/mysbx-store-watch.log
          printf '%s argv %s' "$(date -u +%FT%TZ 2>/dev/null || :)" "${name}" >> "$watch_log" 2>/dev/null || :
          printf ' %q' "$@" >> "$watch_log" 2>/dev/null || :
          printf '\n' >> "$watch_log" 2>/dev/null || :
          ${storeWatch}/bin/store-watch /nix/store "$watch_log" /dev/shm/mysbx-store-watch.lock >/dev/null 2>&1 &
          # nix must not create a *-source entry before the watch
          # exists. Later calls find the line of the first one; a
          # watcher that died ends the wait at once.
          watch_pid=$!
          watch_armed=
          for _ in {1..50}; do
            if [[ "$(cat "$watch_log" 2>/dev/null || :)" == *" armed: "* ]]; then
              watch_armed=1
              break
            fi
            kill -0 "$watch_pid" 2>/dev/null || break
            sleep 0.1 || :
          done
          [ -n "$watch_armed" ] \
            || printf 'warning: the store watcher did not arm\n' >> "$watch_log" 2>/dev/null || :
        fi
        exec ${nix}/bin/${name} "$@"
      '';
    };
in
runCommand "mysbx-krun-guest-nix"
  {
    passthru = {
      inherit
        nix
        setup
        copyState
        names
        defaultNixConfig
        ;
    };
    # The image's buildEnv ignores collisions: the wrappers must win
    # against a plain `nix` in the same image.
    meta.priority = -10;
  }
  ''
    mkdir -p $out/bin
    ${lib.concatMapStringsSep "\n" (n: "ln -s ${wrapper n}/bin/${n} $out/bin/${n}") names}
  ''

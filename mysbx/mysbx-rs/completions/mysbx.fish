# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# fish tab completion for `mysbx`.
#
# Hand-written on purpose, like the CLI itself: the crate is
# zero-dependency with a hand-rolled argument parser, so there is no
# clap/complete machinery to generate this from. The grammar mirrors
# ../src/usage.txt and the dispatcher in ../src/lib.rs and must be kept
# in sync with them by hand — the `mysbx-completions` check
# (../../nix/checks.nix) enforces the sync: it parses this file with
# `fish -n` and fails when a subcommand or an option documented in
# usage.txt is not completed.
#
# Session names come from the registry — the `clones/` directories of
# the sidecar the current directory resolves to — via a PURE DIRECTORY
# LISTING, not `mysbx session list`: that verb runs git probes per
# session (rev-parse, for-each-ref, rev-list), which is far too slow
# for a completion, while the directory IS the registry by design
# (docs/design/workspace.md D2: "clones/ is the registry"). The sidecar
# resolution mirrors repo::resolve (../src/repo.rs): the nearest
# ancestor with an existing sidecar wins, else the nearest `.git`
# ancestor, else the current directory.
#
# Installed by ../../nix/mysbx.nix into
# $out/share/fish/vendor_completions.d/mysbx.fish.

# The grammar words before the cursor: the words of the mysbx command
# line minus `mysbx` itself, minus the values of the value-taking
# flags, minus every flag word — so the positionals remain (the verb,
# the session NAME, git remotes). Stops at `--` (cli.md D4: everything
# after it is payload, never parsed), and RESTARTS after `gui`
# (cli.md D15: the whole tail of `gui` is the payload of the INNER
# mysbx, so the grammar begins anew).
function __mysbx_tokens
    set -l words (commandline -opc)
    set -e words[1]
    set -l out
    set -l skip 0
    for word in $words
        if test $skip -eq 1
            set skip 0
            continue
        end
        if test "$word" = '--'
            break
        end
        switch "$word"
            case gui
                set out
                continue
            case --multiplexer --backend --session --sidecar --config --timeout --ro --rw --image --agent --dir --prompt --prompt-file --toml
                set skip 1
                continue
            case '-*'
                continue
        end
        set -a out $word
    end
    for token in $out
        echo $token
    end
end

# Whether a `--` separator has been typed: everything after it is the
# payload (run, cli.md D4) or git's own arguments (session merge,
# D6) — none of mysbx's grammar to complete.
function __mysbx_past_dd
    contains -- -- (commandline -opc)
end

# The bare/global position (no verb word typed yet): the bare form is
# valid (the interactive shell, cli.md D2), and the global flags are
# accepted only here and before `run` (D10).
function __mysbx_no_verb
    __mysbx_past_dd
    and return 1
    set -l t (__mysbx_tokens)
    not set -q t[1]
end

function __mysbx_in_task
    set -l t (__mysbx_tokens)
    test (count $t) -eq 1; and test "$t[1]" = task
end

# --toml is an exclusive task form: no other task flags or positionals follow it.
function __mysbx_in_task_options
    __mysbx_in_task
    and not contains -- --toml (commandline -opc)
end

function __mysbx_in_task_toml
    __mysbx_in_task
    and contains -- --toml (commandline -opc)
end

function __mysbx_in_run
    __mysbx_past_dd
    and return 1
    contains -- run (__mysbx_tokens)
end

function __mysbx_in_session
    __mysbx_past_dd
    and return 1
    contains -- session (__mysbx_tokens)
end

function __mysbx_in_worktree
    __mysbx_past_dd
    and return 1
    contains -- worktree (__mysbx_tokens)
end

function __mysbx_in_destroy
    __mysbx_past_dd
    and return 1
    contains -- destroy (__mysbx_tokens)
end

function __mysbx_in_init
    __mysbx_past_dd
    and return 1
    contains -- init (__mysbx_tokens)
end

function __mysbx_in_doctor
    __mysbx_past_dd
    and return 1
    contains -- doctor (__mysbx_tokens)
end

function __mysbx_in_diagnose
    __mysbx_past_dd
    and return 1
    contains -- diagnose (__mysbx_tokens)
end

function __mysbx_in_watch
    __mysbx_past_dd
    and return 1
    contains -- watch (__mysbx_tokens)
end

function __mysbx_in_podman_load_image
    __mysbx_past_dd
    and return 1
    contains -- podman-load-image (__mysbx_tokens)
end

# The merge position: the group spelling only — the flat
# `mysbx merge` is an unknown command now, so only `session merge`
# triggers the strategy flags.
function __mysbx_in_merge
    __mysbx_past_dd
    and return 1
    set -l t (__mysbx_tokens)
    test "$t[1]" = session
    and test "$t[2]" = merge
end

# After `session merge NAME` (usage.txt): the strategy flags need
# the NAME, they are the argument tail of the verb, not head
# position.
function __mysbx_merge_named
    __mysbx_past_dd
    and return 1
    set -l t (__mysbx_tokens)
    test "$t[1]" = session
    and test "$t[2]" = merge
    and set -q t[3]
end

# The sub-verb position of the session group (workspace.md D7) and
# of the worktree group (docs/design/worktree.md W1).
function __mysbx_expects_session_verb
    __mysbx_past_dd
    and return 1
    set -l t (__mysbx_tokens)
    set -q t[1]
    and test "$t[1]" = session
    and not set -q t[2]
end

function __mysbx_expects_worktree_verb
    __mysbx_past_dd
    and return 1
    set -l t (__mysbx_tokens)
    set -q t[1]
    and test "$t[1]" = worktree
    and not set -q t[2]
end

# The NAME position: the first positional of the session group's
# name-taking sub-verbs — the four handoff verbs (workspace.md D6,
# now `session fetch|merge|push|diff`) and `session destroy` /
# `session hunk` (D7) — session names; `worktree diff` /
# `worktree hunk` (worktree.md W1) — worktree handles, via
# [`__mysbx_expects_worktree_name`].
function __mysbx_expects_name
    __mysbx_past_dd
    and return 1
    set -l t (__mysbx_tokens)
    set -q t[1]
    or return 1
    switch "$t[1]"
        case session
            test "$t[2]" = destroy -o "$t[2]" = hunk \
                -o "$t[2]" = fetch -o "$t[2]" = merge \
                -o "$t[2]" = push -o "$t[2]" = diff
            and not set -q t[3]
            and return 0
            return 1
        case worktree
            return 1
    end
    return 1
end

# The NAME position of `worktree diff NAME` / `worktree hunk NAME`
# (docs/design/worktree.md W1).
function __mysbx_expects_worktree_name
    __mysbx_past_dd
    and return 1
    set -l t (__mysbx_tokens)
    set -q t[1]
    or return 1
    test "$t[1]" = worktree
    and test "$t[2]" = diff -o "$t[2]" = hunk
    and not set -q t[3]
end

# The REMOTE position of `session push NAME [REMOTE]` (D6).
function __mysbx_expects_remote
    __mysbx_past_dd
    and return 1
    set -l t (__mysbx_tokens)
    test "$t[1]" = session
    and test "$t[2]" = push
    and set -q t[3]
    and not set -q t[4]
end

# The existing session names of the repo the current directory
# resolves to (see the header: the registry, not `session list`).
# Like the Rust `entries` (../src/sessionverbs.rs) only DIRECTORIES
# are registry entries — the per-session `NAME.json` result files in
# the same directory are not sessions — and debris (a directory
# without `.git`) still IS one: `session list` shows it and
# `session destroy` is the verb for it.
function __mysbx_sessions
    set -l dir (pwd -P)
    set -l repo
    set -l walk $dir
    while true
        if test -d "$walk.mysbx"
            set repo $walk
            break
        end
        if test "$walk" = /
            break
        end
        set walk (dirname $walk)
    end
    if not set -q repo[1]
        set -l gitwalk $dir
        while true
            if test -e "$gitwalk/.git"
                set repo $gitwalk
                break
            end
            if test "$gitwalk" = /
                break
            end
            set gitwalk (dirname $gitwalk)
        end
    end
    if not set -q repo[1]
        set repo $dir
    end
    set -l clones "$repo.mysbx/clones"
    test -d "$clones"
    or return 1
    for entry in $clones/*
        test -d "$entry"
        or continue
        path basename -- $entry
    end
end

# The worktree handles of the repo the current directory resolves
# to (docs/design/worktree.md W2: the `<repo>__worktrees` sibling IS
# the registry — a pure directory listing, the same discipline as
# `__mysbx_sessions`). An entry without a `.git` FILE is debris, not
# a worktree, and is not offered — but the `list`/`diff`/`hunk`
# verbs still NAME it (a completion offers, it never forbids).
function __mysbx_worktrees
    set -l dir (pwd -P)
    set -l repo
    set -l walk $dir
    while true
        if test -d "$walk.mysbx"
            set repo $walk
            break
        end
        if test "$walk" = /
            break
        end
        set walk (dirname $walk)
    end
    if not set -q repo[1]
        set -l gitwalk $dir
        while true
            if test -e "$gitwalk/.git"
                set repo $gitwalk
                break
            end
            if test "$gitwalk" = /
                break
            end
            set gitwalk (dirname $gitwalk)
        end
    end
    if not set -q repo[1]
        set repo $dir
    end
    set -l name (path basename -- $repo)
    set -l worktrees (path dirname -- $repo)/$name\__worktrees
    test -d "$worktrees"
    or return 1
    for entry in $worktrees/*
        test -d "$entry"
        or continue
        path basename -- $entry
    end
end

# The remotes of the host repo, for `session push NAME [REMOTE]`
# (D6: the host repo's own remotes; `git remote` walks up to the
# same repo).
function __mysbx_remotes
    command git remote 2>/dev/null
end

# Subcommands (usage.txt "Commands") — offered in the bare/global
# position only: the dispatcher takes the verb as its first positional.
# `run -- CMD` and the bare form are the two faces of one pipeline;
# `gui` re-invokes mysbx in a terminal window; the session group
# (with the handoff verbs, D6) is host-side (no sandbox is started).
complete -c mysbx -f -n '__mysbx_no_verb' -a task -d 'Run a headless agent in the background'
complete -c mysbx -f -n '__mysbx_in_task_options' -a status -d 'Read the state of a task directory'
complete -c mysbx -n '__mysbx_in_task_options' -l dir -r -d 'Writable working and output directory'
complete -c mysbx -n '__mysbx_in_task_options' -l ro -r -d 'Read-only input (repeatable)'
complete -c mysbx -n '__mysbx_in_task_options' -l prompt -x -d 'Task instructions'
complete -c mysbx -n '__mysbx_in_task_options' -l prompt-file -r -d 'Read instructions from file'
complete -c mysbx -n '__mysbx_in_task_options' -l agent -x -a 'pi hermes freehand opencode' -d 'Headless agent'
complete -c mysbx -n '__mysbx_in_task_options' -l wait -d 'Wait and return the interpreted exit code'
complete -c mysbx -n '__mysbx_in_task_options' -l timeout -x -d 'Time budget in seconds'
complete -c mysbx -n '__mysbx_in_task_options' -l dry-run -d 'Print the sandbox invocation'
complete -c mysbx -n '__mysbx_in_task_options' -l verbose -d 'Print the run configuration'
complete -c mysbx -n '__mysbx_in_task_options' -l backend -x -a bubblewrap
complete -c mysbx -n '__mysbx_in_task' -l toml -r -F -d 'Portable TOML task description (exclusive)'
complete -c mysbx -f -n '__mysbx_no_verb' -a run -d 'Run one command in the sandbox: mysbx run [flags] -- CMD...'
complete -c mysbx -f -n '__mysbx_no_verb' -a gui -d 'Run mysbx ARG... in a new terminal window (needs a graphical session)'
complete -c mysbx -f -n '__mysbx_no_verb' -a init -d 'Create the sidecar directory next to the current repo (idempotent)'
complete -c mysbx -f -n '__mysbx_no_verb' -a edit -d 'Open the sidecar config.toml in $EDITOR (creates it first)'
complete -c mysbx -f -n '__mysbx_no_verb' -a version -d 'Print the version'
complete -c mysbx -f -n '__mysbx_no_verb' -a help -d 'Print this help'
complete -c mysbx -f -n '__mysbx_no_verb' -a session -d 'The session group: list | destroy | hunk | fetch | merge | push | diff'
complete -c mysbx -f -n '__mysbx_no_verb' -a worktree -d 'The worktree group: list | diff | hunk'
complete -c mysbx -f -n '__mysbx_no_verb' -a status -d 'The one-command overview: init state, effective config, sessions, worktrees'
complete -c mysbx -f -n '__mysbx_no_verb' -a check -d 'Print the merged effective config and the statically decidable boundary invariants (pure, no run)'
complete -c mysbx -f -n '__mysbx_no_verb' -a attach -d 'Connect this terminal to the detached run of the live repo (or of --session NAME)'
complete -c mysbx -f -n '__mysbx_no_verb' -a doctor -d 'Host health check of the configured backend (or the named ones)'
complete -c mysbx -f -n '__mysbx_no_verb' -a diagnose -d 'The diagnose group: read the egress broker\'s decision log (egress)'
complete -c mysbx -f -n '__mysbx_no_verb' -a watch -d 'The watch group: tail the egress broker\'s decisions live (egress)'
complete -c mysbx -f -n '__mysbx_no_verb' -a tui -d 'The session picker: one row per one-run decision (backend, multiplexer, default-agent); Enter dispatches, Esc or q exits 0'
complete -c mysbx -f -n '__mysbx_no_verb' -a ssh-pubkey -d 'Print the sandbox ssh keypair\'s public key (GitHub deploy key / gitolite keydir value)'
complete -c mysbx -f -n '__mysbx_no_verb' -a podman-load-image -d 'Load the agent container image into Podman (--force, --test, --image <ref>)'

# The session sub-verbs (workspace.md D7 — a closed group of seven,
# not an open tree): the three originals plus the four handoff verbs
# that moved in from the flat spellings (D6).
complete -c mysbx -f -n '__mysbx_expects_session_verb' -a list -d 'The sessions of the current repo (the clones/ registry)'
complete -c mysbx -f -n '__mysbx_expects_session_verb' -a destroy -d 'Remove the named session clone (guarded removal)'
complete -c mysbx -f -n '__mysbx_expects_session_verb' -a hunk -d 'The session diff in the interactive hunk viewer'
complete -c mysbx -f -n '__mysbx_expects_session_verb' -a fetch -d 'Fast-forward the session branch agent/mysbx/NAME into the host repo'
complete -c mysbx -f -n '__mysbx_expects_session_verb' -a merge -d 'Merge the fetched session branch into the current branch (--no-ff default)'
complete -c mysbx -f -n '__mysbx_expects_session_verb' -a push -d 'Push the session branch through the host repo remote (fetches it first)'
complete -c mysbx -f -n '__mysbx_expects_session_verb' -a diff -d 'Three-dot diff of the host HEAD against the session branch'

# The worktree sub-verbs (docs/design/worktree.md W1 — a closed
# group, like the session one).
complete -c mysbx -f -n '__mysbx_expects_worktree_verb' -a list -d 'The host workmux worktrees (the __worktrees registry)'
complete -c mysbx -f -n '__mysbx_expects_worktree_verb' -a diff -d 'Three-dot diff of the worktree branch against its base'
complete -c mysbx -f -n '__mysbx_expects_worktree_verb' -a hunk -d 'The same range in the interactive hunk viewer'

# The global flags (cli.md D9/D10: they precede the verb; the
# run-scoped ones also follow `run`). `--result`/`--timeout` are
# `run`-only but are offered pre-verb too: the dispatcher rejects the
# misuses with a message teaching the verb — a completion cannot know
# the verb that is not typed yet, and omitting them would teach less.
complete -c mysbx -n '__mysbx_no_verb' -l dry-run -d 'Print the exact bwrap invocation and exit; creates nothing'
complete -c mysbx -n '__mysbx_no_verb' -l verbose -d 'Print the run configuration before running'
complete -c mysbx -n '__mysbx_no_verb' -l detach -d 'Start the bare form under a dtach master; returns once the run is up (mysbx attach reconnects)'
complete -c mysbx -n '__mysbx_no_verb' -l detachable -d 'The same as --detach, then attach the current terminal immediately (needs a terminal on stdin)'
complete -c mysbx -n '__mysbx_no_verb' -l multiplexer -x -a 'tmux workmux herdr aoe orca none' -d 'The multiplexer of THIS interactive run (bare form only)'
# The `--<mux>` shorthands (bd myconfig-6tt): pure aliases of
# `--multiplexer <value>`, bare form only like the long form. Written
# out one by one (no fish loop): the mysbx-completions check greps
# this file for each literal `-l <name>` usage.txt documents.
complete -c mysbx -n '__mysbx_no_verb' -l tmux -d 'Alias of --multiplexer tmux (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l workmux -d 'Alias of --multiplexer workmux (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l herdr -d 'Alias of --multiplexer herdr (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l aoe -d 'Alias of --multiplexer aoe (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l orca -d 'Alias of --multiplexer orca (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l none -d 'Alias of --multiplexer none: the plain shell (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l backend -x -a 'bubblewrap podman-gvisor nono podman-krun krun' -d 'The backend of THIS run (overrides the config layers for one run)'
# The `--<backend>` shorthands (bd myconfig-6tt): pure aliases of
# `--backend <value>`.
complete -c mysbx -n '__mysbx_no_verb' -l bubblewrap -d 'Alias of --backend bubblewrap (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l podman-gvisor -d 'Alias of --backend podman-gvisor (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l nono -d 'Alias of --backend nono (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l podman-krun -d 'Alias of --backend podman-krun (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_no_verb' -l krun -d 'Alias of --backend krun (bd myconfig-6tt)'
# The agent selection (bd myconfig-fv4h, config.md D32): interactive
# runs only, so `__mysbx_no_verb` like `--multiplexer`. The kind
# list is what THIS build pinned (MYSBX_AGENT_NAMES); the shorthands
# for kinds are not spelled out here — they are per-host, and the
# long form plus the fish history teaches them the same way the
# unknown-command refusal does.
complete -c mysbx -n '__mysbx_no_verb' -l agent -x -a 'pi opencode' -d 'The agent the interactive session of THIS run starts (config.md D32)'
complete -c mysbx -n '__mysbx_no_verb' -l no-agent -d 'Start the session without an agent, overriding a resolved default-agent'
complete -c mysbx -n '__mysbx_no_verb' -l pi -d 'Alias of --agent pi (bd myconfig-fv4h)'
complete -c mysbx -n '__mysbx_no_verb' -l opencode -d 'Alias of --agent opencode (bd myconfig-fv4h)'
complete -c mysbx -n '__mysbx_no_verb' -l session -x -a '(__mysbx_sessions)' -d 'Run in the named session clone; the FIRST run creates it'
complete -c mysbx -n '__mysbx_no_verb' -l sidecar -r -d 'The sidecar directory of THIS run (cli.md D30); overrides the derived <repo>.mysbx for one invocation'
complete -c mysbx -n '__mysbx_no_verb' -l config -r -d 'The config file whose layer replaces the sidecar layer of THIS run (cli.md D31); the sidecar itself stays as derived or named'
complete -c mysbx -n '__mysbx_no_verb' -l accept-repo-config -d 'Accept the in-repo config as it stands; records its sha256 in the sidecar'
complete -c mysbx -n '__mysbx_no_verb' -l ro -r -d 'Bind one more host path read-only for THIS run; repeatable'
complete -c mysbx -n '__mysbx_no_verb' -l rw -r -d 'The same, read-write; every --ro before every --rw'
complete -c mysbx -n '__mysbx_no_verb' -l result -d 'With run: record the outcome in result.json instead of exec'
complete -c mysbx -n '__mysbx_no_verb' -l timeout -x -d 'With run --result: the budget in seconds (timed-out exits 124)'
complete -c mysbx -n '__mysbx_no_verb' -s h -l help -d 'Print this help'
complete -c mysbx -n '__mysbx_no_verb' -s V -l version -d 'Print the version'

# The flags after `run` (the same words the verb also accepts before
# it, minus `--multiplexer`: a one-shot never starts a session,
# cli.md D11).
complete -c mysbx -n '__mysbx_in_run' -l dry-run -d 'Print the exact bwrap invocation and exit; creates nothing'
complete -c mysbx -n '__mysbx_in_run' -l verbose -d 'Print the run configuration before running'
complete -c mysbx -n '__mysbx_in_run' -l backend -x -a 'bubblewrap podman-gvisor nono podman-krun krun' -d 'The backend of THIS run (overrides the config layers for one run)'
# The `--<backend>` shorthands after `run` (bd myconfig-6tt): the
# same position rule the long form follows (D18).
complete -c mysbx -n '__mysbx_in_run' -l bubblewrap -d 'Alias of --backend bubblewrap (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_in_run' -l podman-gvisor -d 'Alias of --backend podman-gvisor (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_in_run' -l nono -d 'Alias of --backend nono (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_in_run' -l podman-krun -d 'Alias of --backend podman-krun (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_in_run' -l krun -d 'Alias of --backend krun (bd myconfig-6tt)'
complete -c mysbx -n '__mysbx_in_run' -l session -x -a '(__mysbx_sessions)' -d 'Run in the named session clone; the FIRST run creates it'
complete -c mysbx -n '__mysbx_in_run' -l sidecar -r -d 'The sidecar directory of THIS run (cli.md D30); overrides the derived <repo>.mysbx for one invocation'
complete -c mysbx -n '__mysbx_in_run' -l config -r -d 'The config file whose layer replaces the sidecar layer of THIS run (cli.md D31); the sidecar itself stays as derived or named'
complete -c mysbx -n '__mysbx_in_run' -l accept-repo-config -d 'Accept the in-repo config as it stands; records its sha256 in the sidecar'
complete -c mysbx -n '__mysbx_in_run' -l ro -r -d 'Bind one more host path read-only for THIS run; repeatable'
complete -c mysbx -n '__mysbx_in_run' -l rw -r -d 'The same, read-write; every --ro before every --rw'
complete -c mysbx -n '__mysbx_in_run' -l result -d 'Record the outcome in result.json instead of exec'
complete -c mysbx -n '__mysbx_in_run' -l timeout -x -d 'The --result budget in seconds (timed-out exits 124)'
complete -c mysbx -f -n '__mysbx_in_run' -a '--' -d 'Everything after is the payload, verbatim'

# `init --approve-git-dirs` (the recovery for a config created without
# approvals).
complete -c mysbx -n '__mysbx_in_init' -l approve-git-dirs -d 'Additionally approve the git metadata dirs in an EXISTING config'

# The merge strategy flags (D6: `--no-ff` is the default).
complete -c mysbx -n '__mysbx_in_merge' -l no-ff -d 'Create a merge commit even if a fast-forward is possible (the default)'
complete -c mysbx -n '__mysbx_in_merge' -l ff -d 'Allow a fast-forward, creating no merge commit'
complete -c mysbx -n '__mysbx_in_merge' -l squash -d 'Produce a single squashed commit on the target branch'
complete -c mysbx -f -n '__mysbx_merge_named' -a '--' -d 'Everything after is git-merge arguments, verbatim'

# `session destroy NAME [--force]` (D7: --force overrides only the
# unmerged-work refusal).
complete -c mysbx -n '__mysbx_in_destroy' -l force -d 'Destroy even when the session branch holds unmerged work'

# `podman-load-image [--force|--test|--image <ref>]` (usage.txt): the
# flags of the Podman image verb, scoped to it like `session destroy`'s
# --force is scoped to its verb.
complete -c mysbx -n '__mysbx_in_podman_load_image' -l force -d 'Reload the image unconditionally'
complete -c mysbx -n '__mysbx_in_podman_load_image' -l test -d 'Report the state without loading (exit 0 only when the loaded image is current)'
complete -c mysbx -n '__mysbx_in_podman_load_image' -l image -x -d 'Image reference to load (overrides $MYSBX_PODMAN_IMAGE; the pinned tarball is still loaded)'

# `doctor [BACKEND...]`: the backends to check instead of the
# configured one, plus the --fix repair-hint flag (bd
# myconfig-nj1s).
complete -c mysbx -f -n '__mysbx_in_doctor' -a 'bubblewrap podman-gvisor nono podman-krun' -d 'Backend to check'
complete -c mysbx -f -n '__mysbx_in_doctor' -l fix -d 'Print the known repair as explicit fix lines (never writes anything)'

# `diagnose`: one sub-verb today, `egress`, with its two flags.
complete -c mysbx -f -n '__mysbx_in_diagnose' -a egress -d 'Read the proxy-only broker\'s decision log back'
complete -c mysbx -f -n '__mysbx_in_diagnose; and contains -- egress (__mysbx_tokens)' -l run -r -d 'Narrow to one run pid'
complete -c mysbx -f -n '__mysbx_in_diagnose; and contains -- egress (__mysbx_tokens)' -l json -d 'Print one JSON object per run'

# `watch`: one sub-verb today, `egress`, with its flag — the live
# tail of what `diagnose egress` summarizes.
complete -c mysbx -f -n '__mysbx_in_watch' -a egress -d 'Tail the proxy-only broker\'s decisions live'
complete -c mysbx -f -n '__mysbx_in_watch; and contains -- egress (__mysbx_tokens)' -l run -r -d 'Narrow to one run pid'

# The NAME position of the session handoff verbs (D6) and of
# `session destroy` / `session hunk` (D7): the existing sessions of
# the registry (a new NAME is still typable — a completion offers,
# it never forbids).
complete -c mysbx -f -n '__mysbx_expects_name' -a '(__mysbx_sessions)' -d 'Existing session (the first --session run creates one)'

# The NAME position of `worktree diff` / `worktree hunk`: the host
# worktree handles of the `__worktrees` registry (W2).
complete -c mysbx -f -n '__mysbx_expects_worktree_name' -a '(__mysbx_worktrees)' -d 'Existing host worktree handle (workmux add creates one)'

# The REMOTE of `session push NAME [REMOTE]` (default: origin).
complete -c mysbx -f -n '__mysbx_expects_remote' -a '(__mysbx_remotes)' -d 'git remote of the host repo (default: origin)'

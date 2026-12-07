# Copyright 2017-2020 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
let
  gitsettings = {
    alias = {
      s = "status --short --branch";
      b = "branch -vv";
      a = "add";
      c = "commit";
      cf = "commit --fixup";
      cm = "commit -s -m";
      chunk = "commit --patch";
      chunkammend = "commit --patch --amend";
      cma = "commit -s -am";
      cfa = "commit -a --fixup";
      cfa0 = "commit -a --fixup HEAD";
      cfa1 = "commit -a --fixup HEAD~";
      cfa2 = "commit -a --fixup HEAD~2";
      cfa3 = "commit -a --fixup HEAD~3";
      cfa4 = "commit -a --fixup HEAD~4";
      cfa5 = "commit -a --fixup";
      ca = "commit -s --amend";
      caa = "commit -s --amend -a";
      cac = "commit -s --patch --amend";
      reuse = "commit -c @ --reset-author";
      co = "checkout";
      cot = "checkout --track";
      cob = "checkout -b";
      f = "!f() { git fetch \${1:-\"--all\"}; }; f";
      fb = "!f() { git fetch --prune \${1:-\"--all\"}; }; f";
      fum = "!f() { if [[ \"$(git remote)\" != *'upstream'* ]]; then git fetch origin main:main; else git fetch upstream main:main; fi; }; f";
      pum = "!f() { if [[ \"$(git remote)\" != *'upstream'* ]]; then git pull --rebase=interactive origin main; else git pull --rebase=interactive upstream main; fi; }; f";
      up = "!git remote update -p; git merge --ff-only @{u}";
      cp = "cherry-pick";

      pushb = "!f() { set -ex; local branchname=\"$(git symbolic-ref HEAD 2>/dev/null)\"; if [[ \"$branchname\" ]]; then  git push \"\${1:-origin}\" \"$branchname\"; fi; }; f";
      psuhb = "pushb";
      pushfb = "!f() { set -ex; local branchname=\"$(git symbolic-ref HEAD 2>/dev/null)\"; if [[ \"$branchname\" ]]; then  git push --force-with-lease \"\${1:-origin}\" \"$branchname\"; fi; }; f";
      pullb = "!f() { set -ex; local branchname=\"$(git symbolic-ref HEAD 2>/dev/null)\"; if [[ \"$branchname\" ]]; then  git pull \"\${1:-origin}\" \"$branchname\"; fi; }; f";

      d = "diff";
      dm = "diff main";
      d0 = "diff HEAD";
      d1 = "diff HEAD~";
      d2 = "diff HEAD~2";
      d3 = "diff HEAD~3";
      d4 = "diff HEAD~4";
      d1d = "diff main@{1day}...main";
      d2d = "diff main@{2day}...main";
      d3d = "diff main@{3day}...main";
      d4d = "diff main@{4day}...main";
      d1w = "diff main@{1week}...main";
      dstaged = "diff --staged";
      ds = "diff --stat -r";
      ds0 = "diff --stat -r HEAD";
      ds1 = "diff --stat -r HEAD~";
      ds2 = "diff --stat -r HEAD~2";
      ds3 = "diff --stat -r HEAD~3";
      ds4 = "diff --stat -r HEAD~4";
      dd = "diff --word-diff=color";
      dw = "diff --color-words=\"[^[:space:],;:_-]+\"";
      dt = "difftool --dir-diff";
      dAncestor = "!f() { git diff $(git merge-base main HEAD); }; f";
      dsAncestor = "!f() { git diff --stat $(git merge-base main HEAD); }; f";
      # See `git-branch-summary` (installed via home.packages below) and
      # modules/shell.git/docs/branch-diff.md for why this isn't just
      # another `dAncestor`-style alias: it auto-detects the base branch
      # instead of hardcoding main.
      bs = "!git-branch-summary";
      changes = "diff --name-status -r";
      diffstat = "diff --stat -r";
      sortdiff = "!sh -c 'git diff \"$@\" | grep \"^[+-]\" | sort --key=1.2 | uniq -u -s1'";

      ri = "rebase --autosquash --interactive";
      rc = "rebase --continue";
      ra = "rebase --abort";
      rMain = "rebase --autosquash --interactive main";
      rAncestor = "!f() { git rebase --autosquash --interactive $(git merge-base \${1:-main} HEAD); }; f";
      rsAncestor = "!f() { git reset --soft $(git merge-base main HEAD); }; f";

      mkBundle = "!f() { git bundle create \"../$(basename $(pwd)).bundle\" --all; }; f";
      mkBundleDated = "!f() { git bundle create \"../$(date '+%Y-%m-%d')_$(basename $(pwd)).bundle\" --all; }; f";

      am = "am -3";

      mt = "mergetool --no-prompt";
      l = "log";
      lg = "log --oneline";
      sinit = "submodule init";
      sup = "submodule update";
      sdiff = "!git diff && git submodule foreach 'git diff'";
      spush = "push --recurse-submodules=on-demand";
      supdate = "submodule update --remote --merge";
      unstage = "reset HEAD --";
      untrack = "rm --cached";
      unadd = "rm --cached";
      unrm = "!f() { git reset -- $@ ; git checkout -- $@; }; f";

      whatis = "show -s --pretty='tformat:%h (%s, %ad)' --date=short";
      pwhatis = "show -s --pretty='tformat:%h, %s, %ad' --date=short";

      new = "!sh -c 'git log $1@{1}..$1@{0} \"$@\"'";

      remadd = "!f() { \
                   			git remote add $1 git@github.com:\${1}/\${2}.git; \
                   }; f";
      ghc = "!f() { \
                        if [ \"$#\" -ne 2 ]; then echo \"needs two arguments\"; exit 1; fi;\
                        git clone --recurse-submodules git@github.com:\${1}/\${2}.git \${1}-\${2}; \
                    }; f";
      glc = "!f() { \
                        if [ \"$#\" -ne 2 ]; then echo \"needs two arguments\"; exit 1; fi;\
                        git clone --recurse-submodules git@gitlab.com:\${1}/\${2}.git \${1}-\${2}; \
                    }; f";
      gbc = "!f() { \
                        if [ \"$#\" -ne 2 ]; then echo \"needs two arguments\"; exit 1; fi;\
                        git clone --recurse-submodules https://bitbucket.org/\${1}/\${2} \${1}-\${2}; \
                    }; f";
      remotes = "remote -v";

      listMergedBranches = "!f() { git branch --merged main | grep -v \"* main\"; }; f";
      listMergedBranchesAndDelete = "!f() { git branch --merged main | grep -v \"* main\" | xargs -n 1 git branch -d; }; f";
      # Pretty graphs
      lol = "log --graph --decorate --pretty=oneline --abbrev-commit";
      lola = "log --graph --decorate --pretty=oneline --abbrev-commit --all";
      g = "log --graph --pretty=format:'%C(reverse) %C(reset) %C(red)%C(bold)%h%C(reset)%C(yellow)%d%C(reset) %n%C(reverse)%C(bold)  %s %C(reset)%n%C(reverse) %C(reset) Author: %C(bold)%an%C(reset) <%ae> %C(bold)%ar%C(reset) (%ai)%n'";
      gl = "log --graph --pretty=format:'%C(reverse) %C(reset) %C(red)%C(bold)%h%C(reset) (%H)%C(yellow)%d%C(reset)%n%C(reverse)  %C(bold)%s %C(reset)%n%b%n%nAuthor: %C(bold)%an%C(reset) <%ae> %C(bold)%ar%C(reset) (%ai)%nCommitter: %cn <%ce> %C(bold)%cr%C(reset) (%ci)%n'";
      gg = "log --graph --all --pretty=format:'%C(reverse) %C(reset) %C(red)%C(bold)%h%C(reset)%C(yellow)%d%C(reset) %n%C(reverse)%C(bold)  %s %C(reset)%n%C(reverse) %C(reset) Author: %C(bold)%an%C(reset) <%ae> %C(bold)%ar%C(reset) (%ai)%n'";
      ggl = "log --graph --all --pretty=format:'%C(reverse) %C(reset) %C(red)%C(bold)%h%C(reset) (%H)%C(yellow)%d%C(reset)%n%C(reverse)  %C(bold)%s %C(reset)%n%b%n%nAuthor: %C(bold)%an%C(reset) <%ae> %C(bold)%ar%C(reset) (%ai)%nCommitter: %cn <%ce> %C(bold)%cr%C(reset) (%ci)%n'";
      ggls = "log --graph --all --pretty=format:'%C(reverse) %C(reset) %C(red)%C(bold)%h%C(reset) (%H)%C(yellow)%d%C(reset)%n%C(reverse)  %C(bold)%s %C(reset)%n'";

      ls-assume-unchanged = "!git ls-files -v | grep ^h | awk '{print $2}'";
      assume-unchanged = "update-index --assume-unchanged";
      assume-changed = "update-index --no-assume-unchanged";
      testPR = "!f() { [[ $(git diff --shortstat 2> /dev/null | tail -n1) != \"\" ]] && { \
                              echo \"git is unclean\"; \
                              return 1; \
                            }; \
                            remote=\"\${2:-origin}\"; \
                            branch=\"testpr/\${remote}/\${1}\"; \
                            git fetch \"\${remote}\" \"+refs/pull/\${1}/merge:\" \
                            && ( git checkout -b \"$branch\" -qf FETCH_HEAD \
                              || ( git checkout \"$branch\" \
                                && git reset --hard FETCH_HEAD ) ) \
                            || ( echo && echo \"possible refs:\" && git ls-remote $remote | grep \"/merge\"; ); \
                        }; f";
      testMR = "!f() { [[ $(git diff --shortstat 2> /dev/null | tail -n1) != \"\" ]] && { \
                              echo \"git is unclean\"; \
                              return 1; \
                            }; \
                            remote=\"\${2:-origin}\"; \
                            branch=\"testpr/\${remote}/\${1}\"; \
                            git fetch \"\${remote}\" \"+refs/merge-requests/\${1}/head:\" \
                            && ( git checkout -b \"$branch\" -qf FETCH_HEAD \
                              || ( git checkout \"$branch\" \
                                && git reset --hard FETCH_HEAD ) ) \
                            || ( echo && echo \"possible refs:\" && git ls-remote $remote | grep \"/merge\"; ); \
                        }; f";
      # stolen from: https://stackoverflow.com/questions/16307091/make-git-status-show-unmodified-unchanged-tracked-files
      ls-fstatus = "! cd $PWD/$GIT_PREFIX; git ls-files -cdmoskt --abbrev=8 | while read -r line; do \
                      fn=$(echo \"$line\" | sed \"s/.*\\s\\([[:print:]]\\+\\)/\\1/\"); \
                      st=$(git status -s \"$fn\" | printf \"%-02s \" $(sed \"s/\\([[:print:]]\\+\\)\\s.*/\\1/\")); \
                      echo \"$st- $line\"; \
                  done";

      changeAuthor = "commit --amend --no-edit --author";

      snapshot = "!git stash save \"snapshot: $(date)\" && git stash apply \"stash@{0}\"";
      # see: https://stackoverflow.com/questions/11269256/how-to-name-and-retrieve-a-stash-by-name-in-git
      sshow = "!f() { git stash show stash^{/$*} -p; }; f";
      sapply = "!f() { git stash apply stash^{/$*}; }; f";
      # git subtree:
      sba = "!f() { git subtree add --prefix $2 $1 \${3:-main} --squash; }; f";
      sbu = "!f() { git subtree pull --prefix $2 $1 \${3:-main} --squash; }; f";
      # testing:
      recap = "!f() { local default=$(git config user.email); git log --all --pretty=format:'%Cred%h%Creset - %s%Cgreen (%cr) %Cblue<%aN>' --no-merges --author=\${1:-$default} \${@:2}; }; f";
      incoming = "!git remote update -p; git log ..@{u}";
      outgoing = "log @{u}..";
      unmerged = "!git branch -r --no-merged | grep -v HEAD | xargs -L1 git --no-pager log --pretty=tformat:'%Cgreen%d%Creset - %h by %an (%Cblue%ar%Creset)' -1";
      merged = "!git branch -r --merged | grep -v HEAD | xargs -L1 git --no-pager log --pretty=tformat:'%Cgreen%d%Creset - %h by %an (%Cblue%ar%Creset)' -1";
      # https://stackoverflow.com/questions/18500016/undo-a-git-rerere-resolution-that-was-done-in-a-rebase
      unrerere = "rerere forget";
      unrerereall = "!f() { rm -rf .git/rr-cache; }; f";
      # typos
      psuh = "push";
    };
    user.useConfigOnly = true;
    core.logAllRefUpdates = "always";
    color.branch = "auto";
    color.diff = "auto";
    color.interactive = "auto";
    color.status = "auto";
    core.autocrlf = "input";
    core.safecrlf = false;
    pull.rebase = "merges";
    rebase.autoStash = true;
    push.default = "matching";
    filter.lfs.clean = "git-lfs clean -- %f";
    filter.lfs.smudge = "git-lfs smudge -- %f";
    filter.lfs.required = true;
    filter.lfs.process = "git-lfs filter-process";
    # stolen from https://stackoverflow.com/questions/1817370/using-ediff-as-git-mergetool
    mergetool.ediff.cmd = "emacs --eval \"\
(progn\
  (defun ediff-write-merge-buffer ()\
    (let ((file ediff-merge-store-file))\
      (set-buffer ediff-buffer-C)\
      (write-region (point-min) (point-max) file)\
      (message \\\"Merge buffer saved in: %s\\\" file)\
      (set-buffer-modified-p nil)\
      (sit-for 1)))\
  (setq ediff-quit-hook 'kill-emacs\
        ediff-quit-merge-hook 'ediff-write-merge-buffer)\
  (ediff-merge-files-with-ancestor \\\"$LOCAL\\\" \\\"$REMOTE\\\"\
                                    \\\"$BASE\\\" nil \\\"$MERGED\\\"))\"";
    merge.tool = "meld";
    merge.conflictstyle = "diff3";
    merge.ff = false;
    diff.tool = "meld";
    rerere.enabled = true;
    help.autoCorrect = "prompt";
    url."git@github.com:".pushInsteadOf = [
      "https://github.com/"
      "git://github.com/"
    ];
    init.defaultBranch = "main";

  };

in
{
  config,
  pkgs,
  lib,
  ...
}:
let
  nixosConfig = config;

  # `git branch-summary` (short alias: `git bs`): show what the *current*
  # branch adds on top of its base -- the commits (base..HEAD) and, by
  # default, a combined diffstat (base...HEAD). Unlike the `dAncestor` /
  # `dsAncestor` aliases above, it auto-detects the base branch (origin's
  # default branch, then "main") instead of hardcoding it. See
  # modules/shell.git/docs/branch-diff.md for the rationale.
  gitBranchSummary = pkgs.writeShellApplication {
    name = "git-branch-summary";
    runtimeInputs = [ pkgs.git ];
    text = ''
      usage() {
          cat <<'EOF'
      Usage: git branch-summary [<base>] [--log|--stat|--diff|--patch|--name-only|--range]

      Show what the current branch adds on top of <base>: the commits
      (base..HEAD) and, by default, a combined diffstat (base...HEAD).

        <base>        explicit base branch/ref; auto-detected if omitted
                      (origin's default branch, then "main")
        --log         show only the commit log
        --stat        show only the diffstat
        --diff/--patch
                      show the full diff instead of the stat
        --name-only   show only the names of changed files
        --range       show git range-diff instead of a plain diff
        -h, --help    show this help
      EOF
      }

      resolve_ref() {
          local name="$1" ref
          for ref in "origin/$name" "$name"; do
              if git rev-parse --verify --quiet "$ref" >/dev/null 2>&1; then
                  printf '%s\n' "$ref"
                  return 0
              fi
          done
          return 1
      }

      detect_base() {
          local sym candidate
          sym="$(git symbolic-ref --short --quiet refs/remotes/origin/HEAD 2>/dev/null || true)"
          for candidate in "''${sym#origin/}" main; do
              [ -n "$candidate" ] || continue
              if resolve_ref "$candidate"; then
                  return 0
              fi
          done
          return 1
      }

      mode="default"
      base=""

      while [ $# -gt 0 ]; do
          case "$1" in
              --log) mode="log" ;;
              --stat) mode="stat" ;;
              --diff | --patch) mode="diff" ;;
              --name-only) mode="name-only" ;;
              --range) mode="range" ;;
              -h | --help)
                  usage
                  exit 0
                  ;;
              -*)
                  echo "git-branch-summary: unknown option: $1" >&2
                  usage >&2
                  exit 1
                  ;;
              *) base="$1" ;;
          esac
          shift
      done

      if [ -n "$base" ]; then
          requested_base="$base"
          if ! base="$(resolve_ref "$base")"; then
              echo "git-branch-summary: base branch not found: $requested_base" >&2
              exit 1
          fi
      else
          if ! base="$(detect_base)"; then
              echo "git-branch-summary: could not determine base branch (tried origin's default, main)" >&2
              exit 1
          fi
      fi

      case "$mode" in
          log) exec git log --oneline "$base..HEAD" ;;
          stat) exec git diff --stat "$base...HEAD" ;;
          diff) exec git diff "$base...HEAD" ;;
          name-only) exec git diff --name-only "$base...HEAD" ;;
          range) exec git range-diff "$base...HEAD" ;;
          default)
              echo "## commits ($base..HEAD)"
              git log --oneline "$base..HEAD"
              echo
              echo "## diffstat ($base...HEAD)"
              git diff --stat "$base...HEAD"
              ;;
          *)
              echo "git-branch-summary: internal error: unknown mode: $mode" >&2
              exit 1
              ;;
      esac
    '';
  };
  # `git setup-deploy-keys`: create a repository-local SSH deploy key for
  # origin and configure the repo to use it exclusively (converting HTTPS
  # remotes to SSH), so per-repo deploy keys do not touch the agent config.
  gitSetupDeployKeys = pkgs.writeShellApplication {
    name = "git-setup-deploy-keys";
    runtimeInputs = with pkgs; [
      git
      openssh
    ];
    text = builtins.readFile ./bin/git-setup-deploy-keys.sh;
  };
  # `git branch-to-worktree`: move a branch out of the main checkout into a
  # workmux-style sibling worktree (`../<repo>__worktrees/<slugified-branch>`).
  gitBranchToWorktree = pkgs.writeShellApplication {
    name = "git-branch-to-worktree";
    runtimeInputs = with pkgs; [
      git
      gawk
    ];
    text = builtins.readFile ./bin/git-branch-to-worktree.sh;
  };
in
{
  config = {
    environment = {
      shellAliases = {
        g = "git";
        gs = "git s";
        t = "tig";
        tu = "tig HEAD @{upstream}";
      };
    };
    home-manager.sharedModules = [
      (
        { config, ... }:
        {
          programs.fish = {
            shellAbbrs = {
              g = "git";
            };
            functions = {
              gitignore = "curl -sL https://www.gitignore.io/api/$argv";
            };
          };
          home.packages = with pkgs; [
            github-cli
            config.programs.git.package
            tig
            pkgs.git-lfs
            git-gone
            git-absorb
            git-crypt
            git-secrets
            gitBranchSummary
            gitBranchToWorktree
            gitSetupDeployKeys
          ];

          programs.git = lib.mkMerge [
            {
              enable = true;
              package = pkgs.gitFull;
              settings = lib.mkMerge [
                {
                  user = {
                    name = "Maximilian Huber";
                    email = "gh@maxhbr.de";
                  };
                  github.user = "maxhbr";
                }
                gitsettings
              ];

              signing = {
                key = "32CA3654";
                signByDefault = false; # TODO?
                format = if nixosConfig.programs.gnupg.agent.enable then "openpgp" else "ssh";
              };
            }
            {
              attributes = [
                "flake.lock merge=nix-flake-lock"
              ];
              settings = {
                merge."nix-flake-lock" =
                  let
                    gitMergeFlakeLock = pkgs.writeShellScript "git-merge-flake-lock" ''
                      set -euo pipefail

                      current_file="$2"
                      other_file="$3"

                      repo_root="$(${lib.getExe pkgs.git} rev-parse --show-toplevel)"
                      cd "$repo_root"

                      current_ref="HEAD"
                      other_ref="$(cat .git/MERGE_HEAD)"

                      current_ts="$(${lib.getExe config.programs.git.package} log -1 --format=%ct "$current_ref" -- flake.lock 2>/dev/null || echo 0)"
                      other_ts="$(${lib.getExe config.programs.git.package} log -1 --format=%ct "$other_ref" -- flake.lock 2>/dev/null || echo 0)"

                      if [ "$other_ts" -gt "$current_ts" ]; then
                        cp "$other_file" "$current_file"
                      fi
                    '';
                  in
                  {
                    name = "Take flake.lock from newer side";
                    driver = "${gitMergeFlakeLock} %O %A %B";
                  };
              };
            }
          ];
        }
      )
    ];
  };
}

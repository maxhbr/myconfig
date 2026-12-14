#!/usr/bin/env bash
set -euo pipefail

# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# Publish the ./mysbx subtree to the separate repository at
# https://github.com/maxhbr/mysbx (branch main), with the full per-commit
# history produced by `git subtree split` — the same mechanics
# scripts/priv.template.compute-branch.sh uses for the priv.template
# branch, except the target is a whole repository instead of a branch in
# this one. CI runs this after every push to main.
#
# The split is deterministic, so mysbx commits normally only append and
# the push fast-forwards. Only a rewrite of myconfig's history changes
# existing mysbx SHAs, hence the anchored --force-with-lease instead of a
# blind force push. Nothing is pushed when the tip is unchanged.
#
# The target repository is distinct from this one, so the push needs a
# PAT with write access to it (fine-grained token, Contents: read+write
# on maxhbr/mysbx) provided via MYSBX_GITHUB_TOKEN.

myconfig="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$myconfig"

repo_url="${1:-https://github.com/maxhbr/mysbx}"
branch="main"
branch_ref="refs/heads/$branch"
prefix="mysbx"
split_branch="_mysbx-split"

if ! git rev-parse --git-dir >/dev/null 2>&1; then
    echo "Error: Not in a git repository" >&2
    exit 1
fi

if [[ -n "$(git status --porcelain -- "$prefix")" ]]; then
    echo "Error: '$prefix' has uncommitted changes, commit them first" >&2
    git status --short -- "$prefix" >&2
    exit 1
fi

if [[ -z ${MYSBX_GITHUB_TOKEN:-} ]]; then
    echo "Error: MYSBX_GITHUB_TOKEN is not set" >&2
    exit 1
fi

# Authenticate via an extraheader instead of embedding the token in the
# push URL: actions/checkout uses the same mechanism for its
# GITHUB_TOKEN, and an extraheader overrides URL-embedded credentials.
# It only works because the CI job checks out with
# persist-credentials: false — git sends every matching extraheader,
# so a leftover github.com-wide bot header next to this repo-scoped one
# makes GitHub reject the request with "Duplicate header".
auth_header="AUTHORIZATION: basic $(printf 'x-access-token:%s' "${MYSBX_GITHUB_TOKEN}" | base64 -w0)"
git_auth=(-c "http.${repo_url}.extraheader=${auth_header}")

echo "Building mysbx history from $prefix/ ..."
git branch -D "$split_branch" >/dev/null 2>&1 || true
git subtree split --prefix "$prefix" -b "$split_branch" >/dev/null
trap 'git branch -D "$split_branch" >/dev/null 2>&1 || true' EXIT
new_sha="$(git rev-parse "$split_branch")"

old_sha="$(git "${git_auth[@]}" ls-remote "$repo_url" "$branch_ref" | cut -f1)"

if [[ $old_sha == "$new_sha" ]]; then
    echo "No mysbx changes ($repo_url#$branch already at $new_sha)"
    exit 0
fi

echo "Updating $repo_url#$branch: ${old_sha:-<new>} -> $new_sha"
if [[ -z $old_sha ]]; then
    git "${git_auth[@]}" push "$repo_url" "$split_branch:$branch_ref"
else
    git "${git_auth[@]}" push --force-with-lease="$branch_ref:$old_sha" "$repo_url" "$split_branch:$branch_ref"
fi

#!/usr/bin/env bash
# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# git-setup-deploy-keys: create a repository-local SSH deploy key and
# configure the repo to use it for origin (converting HTTPS remotes to SSH).
set -euo pipefail

umask 077

# Resolve repository paths.
git_dir="$(git rev-parse --absolute-git-dir)"
key_dir="${git_dir}/ssh"
key_file="${key_dir}/deploy_key"

# Ensure the origin remote exists.
origin="$(git remote get-url origin)"

# Convert HTTPS origin to SSH.
case "$origin" in
    https://*)
        remote="${origin#https://}"
        host="${remote%%/*}"
        repo="${remote#*/}"
        origin="git@${host}:${repo}"
        ;;
    ssh://* | *@*:*) ;;
    *)
        echo "Unsupported origin URL: $origin" >&2
        exit 1
        ;;
esac

# Create repository-local SSH directory.
mkdir -p "$key_dir"
chmod 700 "$key_dir"

# Generate deploy key if it does not exist.
if [[ ! -f $key_file ]]; then
    ssh-keygen \
        -t ed25519 \
        -C "deploy-key: ${origin}" \
        -f "$key_file" \
        -N ""
else
    echo "Reusing existing deploy key."
fi

chmod 600 "$key_file"

# Restore public key if missing.
if [[ ! -f "${key_file}.pub" ]]; then
    ssh-keygen -y -f "$key_file" >"${key_file}.pub"
fi

chmod 644 "${key_file}.pub"

# Configure repository-local SSH authentication.
# SC2016: the single quotes are intentional: git evaluates the
# `$(git rev-parse ...)` at ssh-invocation time, not at config-write time.
# shellcheck disable=SC2016
git config --local core.sshCommand \
    'ssh -F /dev/null -i "$(git rev-parse --absolute-git-dir)/ssh/deploy_key" -o IdentitiesOnly=yes'

# Configure origin.
git remote set-url origin "$origin"

# Display setup information.
printf '\nDeploy key setup complete.\n\n'
printf 'Remote:      %s\n' "$origin"
printf 'Private key: %s\n' "$key_file"
printf 'Public key:  %s.pub\n' "$key_file"

printf '\nRegister the following public deploy key:\n\n'
cat "${key_file}.pub"

printf '\nAfter registering the key, test with:\n'
printf '  git ls-remote origin\n'

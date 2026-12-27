#!/usr/bin/env bash
# Copyright 2026 Maximilian Huber <oss@maximilian-huber.de>
# SPDX-License-Identifier: MIT
#
# One-shot cleanup of stale /btr_pool/old_homes subvolumes.
# See bd myconfig-947t.
set -euo pipefail

pool=/btr_pool
dry_run=false

usage() {
    echo "usage: sudo $0 [--dry-run] [pool]"
}

while [[ $# -gt 0 ]]; do
    case "$1" in
        -n | --dry-run)
            dry_run=true
            shift
            ;;
        -h | --help)
            usage
            exit 0
            ;;
        *)
            pool=$1
            shift
            ;;
    esac
done

old_homes="$pool/old_homes"

if [[ $EUID -ne 0 && $dry_run == false ]]; then
    echo "must run as root (or use --dry-run)" >&2
    exit 1
fi

if [[ ! -d $old_homes ]]; then
    echo "no $old_homes, nothing to do"
    exit 0
fi

delete_subvolume_recursively() {
    local subvol=$1
    # Only descend into real btrfs subvolumes (inode 256), not plain dirs/files.
    if [[ $(stat -c %i "$subvol") -ne 256 ]]; then
        echo "skipping non-subvolume: $subvol" >&2
        return
    fi
    local child
    while IFS= read -r child; do
        [[ -n $child ]] || continue
        delete_subvolume_recursively "$pool/$child"
    done < <(btrfs subvolume list -o "$subvol" | sed -n 's/^.* path //p')
    if [[ $dry_run == true ]]; then
        echo "would delete: $subvol"
    else
        echo "deleting: $subvol"
        btrfs subvolume delete "$subvol"
    fi
}

shopt -s nullglob
for subvol in "$old_homes"/*; do
    delete_subvolume_recursively "$subvol"
done

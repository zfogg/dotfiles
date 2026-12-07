#!/usr/bin/env bash
set -euo pipefail

if (( $# )); then
    printf 'Usage: %s\nRemove the per-user Cargo build cache job and keep its logs.\n' "$0"
    [[ $# == 1 && $1 == --help ]] && exit 0
    exit 2
fi

dotfiles_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
exec "${DOTFILES_PYTHON:-python3}" "$dotfiles_dir/scripts/install-cargo-build-cache.py" --uninstall

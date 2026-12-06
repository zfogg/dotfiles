#!/bin/bash
set -uo pipefail
umask 077
script_dir="$(cd "$(dirname "$0")" && pwd)" || exit 1

export PATH="$HOME/.local/share/pnpm/bin:$HOME/.local/bin:$HOME/.cargo/bin:/opt/homebrew/bin:/usr/local/bin:$HOME/.vite-plus/bin:/usr/bin:/bin:/usr/sbin:/sbin"
export XDG_CACHE_HOME="${XDG_CACHE_HOME:-$HOME/.cache}"
export GOTOOLCHAIN=local
export CI=true
cd "$HOME" || exit 1

state="$HOME/Library/Application Support/Cache Sweep"
stamp="$state/last-success"
now=$(/bin/date +%s) || exit 1
if [[ -f "$stamp" ]]; then
    last=$(/usr/bin/stat -f %m "$stamp") || exit 1
    # Compare local dates so each daily check can hit the 14th day exactly.
    today=$(/bin/date -r "$now" +%F) || exit 1
    due=$(/bin/date -r "$last" -v+14d +%F) || exit 1
    if (( now >= last )) && [[ "$today" < "$due" ]]; then
        exit 0
    fi
fi

log() {
    printf '[%s] %s\n' "$(/bin/date '+%Y-%m-%d %H:%M:%S %z')" "$*"
}

size_bytes() {
    local physical
    if [[ ! -d "$1" ]]; then
        printf '0\n'
        return
    fi
    physical=$(cd -P -- "$1" && pwd -P) || return 1
    dust --config "$script_dir/dust.toml" -P -T 2 -x -c -b -d 0 -n 1 -o b -- "$physical" |
        /usr/bin/awk 'NR == 1 && $1 ~ /^[0-9]+B$/ { sub(/B$/, "", $1); print $1; found=1 }
                      END { if (!found) exit 1 }'
}

cargo_size() {
    local registry git
    registry=$(size_bytes "$1/registry") && git=$(size_bytes "$1/git") || return 1
    printf '%s\n' "$((registry + git))"
}

gib=$((1024 * 1024 * 1024))
mib=$((1024 * 1024))
if ! command -v dust >/dev/null; then
    log "ERROR: dust is required for cache size checks"
    exit 1
fi

failed=0
measure() {
    local name=$1 path=$2 limit=$3 physical before after status=0 scan=size_bytes
    shift 3
    if [[ -d "$path" ]]; then
        physical=$(cd -P -- "$path" && pwd -P) || physical=
    else
        physical=$path
    fi
    case "$physical" in
        ""|/|/Users|/System|/System/Volumes/Data|/Volumes|"$HOME"|"$HOME/Library"|"$HOME/Library/Caches")
            log "ERROR $name: unexpected cache path: $path"
            failed=1
            return
            ;;
    esac
    if [[ "$physical" != /* ]]; then
        log "ERROR $name: expected an absolute cache path: $path"
        failed=1
        return
    fi
    if [[ ! -d "$path" ]]; then
        log "SKIP $name: no cache at $path"
        return
    fi

    [[ "$name" != Cargo ]] || scan=cargo_size
    if ! before=$("$scan" "$path"); then
        log "ERROR $name: dust could not measure $path"
        failed=1
        return
    fi
    if (( before < limit )); then
        log "SKIP $name: $path ($before bytes, limit $limit bytes)"
        return
    fi

    log "START $name: $path ($before bytes, limit $limit bytes)"
    "$@" || status=$?
    after=$("$scan" "$path") || after=unknown
    if (( status == 0 )); then
        log "OK $name: $before -> $after bytes"
    else
        log "ERROR $name: exit $status, $before -> $after bytes"
        failed=1
    fi
}

tool_available() {
    if ! command -v "$1" >/dev/null; then
        log "SKIP $1: command unavailable"
        return 1
    fi
}

# Only sweep known regenerable entries in the shared XDG cache directory.
# That directory can also contain installed runtimes and other live data.
sweep_old_files() {
    local physical pattern=${2:-.}
    physical=$(cd -P -- "$1" && pwd -P) || return 1
    fd -HI -t f -j 2 --one-file-system --changed-before 14days -0 "$pattern" "$physical" |
        python3 -c '
import os
import stat
import sys
import time

cutoff = time.time() - 14 * 86400
removed = 0
protected = {os.path.realpath(os.fsencode(path)) for path in sys.argv[1:]}
for path in sys.stdin.buffer.read().split(b"\x00"):
    if not path or os.path.realpath(path) in protected:
        continue
    try:
        attrs = os.lstat(path)
        if (stat.S_ISREG(attrs.st_mode) and attrs.st_uid == os.getuid()
                and attrs.st_atime < cutoff and attrs.st_mtime < cutoff):
            os.unlink(path)
            removed += 1
    except FileNotFoundError:
        pass
print(f"Removed {removed} stale files")
' "${@:3}"
}

sweep_xdg() {
    local entry status=0
    for entry in pip/http pip/http-v2 pip/wheels nvim/luac nvim/nightfox vim/fzf_preview; do
        if [[ -d "$XDG_CACHE_HOME/$entry" && ! -L "$XDG_CACHE_HOME/$entry"
            && ! -L "$XDG_CACHE_HOME/${entry%%/*}" ]]; then
            sweep_old_files "$XDG_CACHE_HOME/$entry" || status=1
        fi
    done
    return "$status"
}

sccache_path() {
    python3 - "$1" <<'PYCODE'
from pathlib import Path
import json
import os
import sys
import tomllib

home = Path.home()
config_path = Path(os.environ.get(
    "SCCACHE_CONF", home / "Library/Application Support/Mozilla.sccache/config"
))
try:
    with config_path.open("rb") as config_file:
        if config_path.suffix == ".json":
            config = json.load(config_file)
        else:
            config = tomllib.load(config_file)
except FileNotFoundError:
    config = {}
except (OSError, ValueError) as error:
    sys.exit(f"Cannot read sccache configuration at {config_path}: {type(error).__name__}")

cache_root = home / "Library/Caches/Mozilla.sccache"
if sys.argv[1] == "disk":
    path = os.environ.get("SCCACHE_DIR", config.get("cache", {}).get("disk", {}).get("dir", cache_root))
else:
    path = os.environ.get("SCCACHE_DIST_CLIENT_CACHE_DIR", config.get("dist", {}).get("cache_dir", ""))
if path:
    print(Path(path).absolute())
PYCODE
}

cache_path() {
    "$@" || {
        log "ERROR: cache lookup failed for $*" >&2
        return 1
    }
}

prune_legacy_pnpm() {
    local expected=$1 version=$2 actual
    local -a cli=(npm exec --yes --package="pnpm@$version" -- pnpm)
    actual=$("${cli[@]}" store path --store-dir "$(dirname "$expected")") || return
    if [[ "$actual" != "$expected" ]]; then
        log "ERROR pnpm $version reported $actual, expected $expected"
        return 1
    fi
    "${cli[@]}" store prune --store-dir "$(dirname "$expected")"
}

clean_npm() {
    local cache=$1
    npm cache clean --force || return
    if [[ -d "$cache/_npx" ]]; then
        npm cache npx rm --force
    fi
}

clean_cargo() (
    # A dependency-free fetch triggers stable Cargo's global GC under its own lock.
    # With no dependencies, there is nothing to fetch from the network.
    project=$(/usr/bin/mktemp -d "${TMPDIR:-/tmp}/cache-sweep-cargo.XXXXXXXX") || exit 1
    trap 'for file in Cargo.toml Cargo.lock lib.rs; do
        if [[ -f "$project/$file" ]]; then /bin/unlink "$project/$file"; fi
    done; /bin/rmdir "$project"' EXIT
    printf '[package]\nname = "cache-sweep"\nversion = "0.0.0"\nedition = "2021"\n[lib]\npath = "lib.rs"\n' > "$project/Cargo.toml" || exit 1
    : > "$project/lib.rs" || exit 1
    cd "$project" || exit 1
    CARGO_NET_OFFLINE=false CARGO_CACHE_AUTO_CLEAN_FREQUENCY=always \
        CARGO_LOG=cargo::core::gc=debug cargo fetch --verbose
)

log "Cache Sweep started"
df -k /System/Volumes/Data

if tool_available pnpm; then
    if pnpm_store=$(cache_path pnpm store path); then
        measure pnpm "$pnpm_store" "$((2 * gib))" pnpm store prune
        if tool_available npm; then
            for legacy in v10 v3; do
                legacy_store="$(dirname "$pnpm_store")/$legacy"
                [[ "$legacy_store" != "$pnpm_store" ]] || continue
                case "$legacy" in
                    v10) version=10.34.9 ;;
                    v3) version=8.15.9 ;;
                esac
                measure "pnpm $legacy" "$legacy_store" "$((2 * gib))" prune_legacy_pnpm "$legacy_store" "$version"
            done
        fi
    else
        failed=1
    fi
fi

if tool_available uv; then
    if path=$(cache_path uv cache dir); then
        measure uv "$path" "$gib" uv cache prune
    else
        failed=1
    fi
fi

if tool_available npm; then
    if path=$(cache_path npm config get cache); then
        measure npm "$path" "$gib" clean_npm "$path"
    else
        failed=1
    fi
fi

if tool_available cargo; then
    cargo_home="${CARGO_HOME:-$HOME/.cargo}"
    measure Cargo "$cargo_home" "$gib" clean_cargo
fi

if tool_available go; then
    if path=$(cache_path go env GOCACHE); then
        measure "Go build cache" "$path" "$gib" go clean -cache -testcache -fuzzcache
    else
        failed=1
    fi
    if path=$(cache_path go env GOMODCACHE); then
        measure "Go module cache" "$path" "$((1536 * mib))" go clean -modcache
    else
        failed=1
    fi
fi

if tool_available ccache; then
    # The tool parses cache_dir and honors CCACHE_DIR and CCACHE_CONFIGPATH.
    if path=$(cache_path ccache --get-config cache_dir); then
        measure ccache "$path" "$((2 * gib))" ccache --dir "$path" --clear
    else
        failed=1
    fi
fi

if /usr/bin/pgrep -u "$UID" -x sccache >/dev/null; then
    log "SKIP sccache: compiler cache server is active"
else
    for kind in disk dist; do
        if path=$(sccache_path "$kind"); then
            if [[ -n "$path" ]]; then
                # sccache stores entries under hexadecimal content keys.
                measure "sccache ($kind)" "$path" "$((2 * gib))" sweep_old_files "$path" '^[0-9a-f]{16,}$' \
                    "${SCCACHE_CONF:-$HOME/Library/Application Support/Mozilla.sccache/config}" \
                    "${SCCACHE_CACHED_CONF:-$HOME/Library/Application Support/Mozilla.sccache/cached-config}"
            fi
        else
            failed=1
        fi
    done
fi
measure "XDG cache (old pip, Neovim and Vim entries)" "$XDG_CACHE_HOME" "$((4 * gib))" sweep_xdg

df -k /System/Volumes/Data
if (( failed == 0 )) && /bin/mkdir -p "$state" && /usr/bin/touch "$stamp"; then
    log "Cache Sweep finished successfully"
else
    log "Cache Sweep finished with errors"
    exit 1
fi

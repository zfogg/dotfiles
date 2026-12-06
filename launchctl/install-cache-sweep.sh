#!/bin/bash
set -euo pipefail
umask 077

label=gg.zfo.cache-sweep
domain="gui/$(/usr/bin/id -u)"
source_dir="$(cd "$(dirname "$0")" && pwd)"
agent_dir="$HOME/Library/LaunchAgents"
agent="$agent_dir/$label.plist"
temp_dir=$(/usr/bin/getconf DARWIN_USER_TEMP_DIR)
log="${temp_dir%/}/cache-sweep.log"

/bin/mkdir -p "$agent_dir"
pending=$(/usr/bin/mktemp "$agent_dir/.cache-sweep.XXXXXXXX")
trap 'if [[ -f "$pending" ]]; then /bin/unlink "$pending"; fi' EXIT
/bin/cat "$source_dir/$label.plist" > "$pending"
/usr/bin/plutil -replace ProgramArguments.1 -string "$source_dir/cache-sweep.sh" "$pending"
/usr/bin/plutil -replace StandardOutPath -string "$log" "$pending"
/usr/bin/plutil -replace StandardErrorPath -string "$log" "$pending"

# launchd starts without the interactive shell's development environment.
for setting in XDG_CONFIG_HOME XDG_CACHE_HOME XDG_DATA_HOME PNPM_HOME UV_CACHE_DIR \
    NPM_CONFIG_CACHE npm_config_cache CARGO_HOME RUSTUP_HOME GOENV GOPATH GOCACHE \
    GOMODCACHE CCACHE_CONFIGPATH CCACHE_DIR CCACHE_CEILING_DIRS SCCACHE_CONF SCCACHE_CACHED_CONF \
    SCCACHE_DIR SCCACHE_DIST_CLIENT_CACHE_DIR; do
    if [[ -n "${!setting:-}" ]]; then
        /usr/bin/plutil -insert "EnvironmentVariables.$setting" -string "${!setting}" "$pending"
    fi
done
/usr/bin/plutil -lint "$pending"

if /bin/launchctl print "$domain/$label" >/dev/null 2>&1; then
    /bin/launchctl bootout "$domain/$label"
fi
/bin/mv -f "$pending" "$agent"
/bin/launchctl bootstrap "$domain" "$agent"
printf 'Installed %s\nLog: %s\n' "$domain/$label" "$log"

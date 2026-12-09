zfogg's dotfiles
================

My dotfiles. Feel free to browse, fork, or even push.

## Installation

```bash
# Clone the repo
git clone https://github.com/zfogg/dotfiles.git ~/src/github.com/zfogg/dotfiles

# Run the installer
cd ~/src/github.com/zfogg/dotfiles
./install.sh
```

The installer will:
- Create `~/.dotfiles` symlink pointing to the repo
- Symlink all root-level dotfiles (`.zshrc`, `.tmux.conf`, etc.) to your home directory
- Symlink `.config/*` subdirectories to `~/.config/`
- Link the Unix direnv config to `~/.config/direnv/direnv.toml`
- Back up any existing files with a timestamp

### Windows

Run the PowerShell installer from PowerShell:

```powershell
cd $HOME\src\dotfiles
.\install.ps1
```

`install.ps1` installs Scoop when it is unavailable, adds the required Scoop
buckets, and installs any missing packages from the current Scoop package set,
including Neovim. It also:

- Merges an existing `~/bin` into the repository before creating a `mklink`
  from `~/bin` to `~/src/dotfiles/bin`
- Adds `~/bin` and Scoop's shims directory to the user PATH
- Preserves an existing OS PowerShell profile rather than overwriting it
- Creates the Windows PowerShell profile link only when that profile is absent
- Links the Windows direnv config to `~/.config/direnv/direnv.toml` and sets `DIRENV_BASH` to the current user's Scoop Git Bash
- Installs `cargo-autoprune` when needed and starts the **Dotfiles Cargo Build Cache** scheduled task

The Windows installer is safe to rerun; installed packages and existing PATH
entries are skipped.

The Cargo cleanup task runs at sign-in and every 15 minutes while signed in.
It scans up to five directory levels under `~/src` and `~/.codex/worktrees` for
Cargo caches, including custom target and build directories. It previews stale
artifacts when a cache reaches 8 GiB and prunes when at least 128 MiB is
reclaimable. A cache in use is deferred to the next pass.

`%TEMP%\cargo-build-cache\last-run.txt` shows the caches found and their measured
sizes before and after pruning, plus the pruner's estimate of bytes reclaimed.
`history.log` keeps recent runs and rotates at 1 MiB. To install or update only
this task, run `./scripts/install-cargo-build-cache.ps1` with Cargo and Rust on PATH.

### Linux and macOS

`./install.sh` installs the same cleanup policy when Cargo is available. Linux
uses the `dotfiles-cargo-build-cache.timer` systemd user timer. macOS uses the
`gg.zfo.cargo-build-cache` LaunchAgent. Both run every 15 minutes and write
`last-run.txt` and rotating `history.log` under the user temp directory in
`cargo-build-cache-<uid>`. The installer prints the full log path.

To manage only this job, run `python3 ~/.dotfiles/scripts/install-cargo-build-cache.py`.

To remove the Cargo cleanup job and its managed files, run `./uninstall.sh`
on Linux or macOS or `./uninstall.ps1` on Windows. Both keep run logs and your
other dotfiles. Windows also keeps `cargo-autoprune` in Cargo Home for manual use.

## Structure

- **Root dotfiles**: Shell configs, tool configs, etc. are symlinked from repo root
- **`.config/`**: Application configs are symlinked directory-by-directory
- **`bin/`**: Personal scripts and utilities
- Platform-specific files (`.inputrc.macos`, etc.) are only installed on matching platforms

## After Installation

- Restart your shell: `exec $SHELL`
- Install vim plugins: `nvim +PlugInstall +qall`
- Review any `.backup.*` files in your home directory

## Compiler caches

The installer selects the Windows, macOS or Linux templates under
[.config/ccache](.config/ccache) and [.config/sccache](.config/sccache).
It writes the rendered template directly to the ignored native ccache.conf
file. For sccache, it expands the worktree paths into an ignored local file
and links to it from the native config filename. The installer backs up
existing configs and keeps the templates portable between machines.

The installer sets ccache to the absolute path of the user's src directory.
The sccache config includes source repositories and their registered Git worktrees.
A scheduled user job refreshes this list every five minutes on Windows and every
15 minutes on Linux and macOS. It does not interrupt active builds or restart the
sccache server: a running server picks up changes when it next starts. To refresh
the file immediately, run `python ~/.dotfiles/scripts/refresh-sccache-roots.py`.
An explicit `SCCACHE_BASEDIRS` environment variable overrides the managed list.
A parent directory on its own leaves the changing checkout name in the cache key.
Path normalization does not guarantee Rust cache hits across worktrees; compiler
version, flags, dependencies and embedded paths also matter.

### CMake projects in Git worktrees

With CMake 3.24 or newer and sccache 0.21 or newer, add this to a configure
command or store it as a cache variable in your user preset. The same command
works in PowerShell, Bash and Zsh.

```sh
cmake -S . -B build -G Ninja "-DCMAKE_PROJECT_TOP_LEVEL_INCLUDES=$HOME/.dotfiles/.config/sccache/worktrees.cmake"
cmake --build build
```

The module finds the active Git worktree and records its root and the build
directory in the compiler launcher. New worktrees use the same cache without
editing your config or restarting the daemon. The module respects existing
compiler launchers and disables sccache direct mode for its own commands so
headers are preprocessed in the current worktree. Builds that embed absolute
paths may need the project's compiler prefix-map flags to share cache entries
and keep debug paths portable. ascii-chat configures its own launcher.

For other build tools that already invoke sccache, you can set the checkout
root and disable direct mode for the build shell.

```powershell
$env:SCCACHE_BASEDIRS = git rev-parse --show-toplevel
$env:SCCACHE_DIRECT = 'false'
```

```sh
export SCCACHE_BASEDIRS="$(git rev-parse --show-toplevel)"
export SCCACHE_DIRECT=false
```

Set this in each checkout before building. Multiple roots use semicolons on
Windows and colons on macOS and Linux. Cache hits also depend on the compiler,
inputs and flags. Windows sets sccache's Zstandard level through
`SCCACHE_CACHE_ZSTD_LEVEL` because sccache reads that setting from the
environment.

## Installer tests

Install the Python version pinned in `.python-version` with `uv python install`.
Run `make test`, or `uv run --frozen pytest` without Make. pytest invokes
`install.ps1` on Windows and `install.sh` on Linux and macOS. These runs use
disposable home directories and skip package installs, editor bootstrap and
Windows registry changes. The tests check links, conflict backups and reruns.

The machine fixture is stored locally at
`tests/fixtures/homedirs/this-machine`. The generator samples an allowlist of
configuration paths up to three levels deep. It checks text and UTF-8, caps
files at 1 MB and excludes executable or credential-bearing content. The
directory is ignored by Git. A `.completed` marker is written last. An
unfinished fixture is rebuilt automatically and a failed retry stops the tests.

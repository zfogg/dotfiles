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

The Windows installer is safe to rerun; installed packages and existing PATH
entries are skipped.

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
sccache includes the source and temp directories,
Codex and Claude worktree parents, and Git worktrees present at installation.
Claude Code creates its CLI worktrees inside each repository's
`.claude/worktrees` directory. New or custom worktrees can use their actual
checkout root for a build without waiting for a reinstall.

For a PowerShell build shell

```powershell
$checkout = git rev-parse --show-toplevel
$env:SCCACHE_BASEDIRS = $checkout
$env:CCACHE_BASEDIR = $checkout
```

For a Bash or Zsh build shell

```sh
checkout="$(git rev-parse --show-toplevel)"
export SCCACHE_BASEDIRS="$checkout" CCACHE_BASEDIR="$checkout"
```

Set this in each checkout before configuring or building. Unmatched paths stay
absolute and are still eligible for normal caching. Cache hits also depend on
the compiler, inputs and flags. A user-set environment value overrides the
installed config. Windows sets sccache's Zstandard level through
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

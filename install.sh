#!/usr/bin/env bash
#
# Dotfiles installer - sets up symlinks from home directory to dotfiles repo
#
# Usage:
#   git clone https://github.com/zfogg/dotfiles.git ~/src/github.com/zfogg/dotfiles
#   cd ~/src/github.com/zfogg/dotfiles
#   ./install.sh

set -euo pipefail

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

# Directories
DOTFILES_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
HOME_DIR="$HOME"
SKIP_BOOTSTRAP=false
case "${1:-}" in
    --skip-bootstrap) SKIP_BOOTSTRAP=true; shift ;;
esac
if (( $# != 0 )); then
    printf 'Usage: %s [--skip-bootstrap]\n' "$0" >&2
    exit 2
fi

# Files/directories to skip when symlinking from root
SKIP_FILES=(
    ".git"
    ".gitignore"
    ".gitmodules"
    ".gitattributes"
    "README.md"
    "Brewfile"
    "scoop-packages.txt"
    "install.sh"
    "install.ps1"
    "uninstall.sh"
    "uninstall.ps1"
    ".python-version"
    "Makefile"
    "pyproject.toml"
    "uv.lock"
    ".launchd.conf"
    ".inputrc.macos"
    "vim_aware.itermkeymap"
    "Documents"
    ".atom"
    "asdf"
    ".config"
    ".local"
    "bin"
)

# Platform detection
PLATFORM="unknown"
case "$(uname -s)" in
    Linux*)     PLATFORM="linux";;
    Darwin*)    PLATFORM="macos";;
    *)          PLATFORM="unknown";;
esac

log_info() {
    echo -e "${BLUE}==>${NC} $1"
}

log_success() {
    echo -e "${GREEN}✓${NC} $1"
}

log_warning() {
    echo -e "${YELLOW}⚠${NC} $1"
}

log_error() {
    echo -e "${RED}✗${NC} $1"
}

install_neovim_plugins() {
    if ! command -v nvim >/dev/null 2>&1; then
        log_warning "Neovim not found; skipping plugin installation"
        return 0
    fi

    local lazy_path="${XDG_DATA_HOME:-$HOME/.local/share}/nvim/lazy/lazy.nvim"
    if [[ -d "$lazy_path" ]]; then
        log_success "Neovim dependencies already cloned"
        return 0
    fi

    log_info "Installing Neovim dependencies with lazy.nvim"
    nvim --headless "+Lazy! sync" +qa
    log_success "Neovim dependencies installed"
}

should_skip() {
    local file="$1"
    for skip in "${SKIP_FILES[@]}"; do
        if [[ "$file" == "$skip" ]]; then
            return 0
        fi
    done
    return 1
}

# Create symlink with backup
create_symlink() {
    local source="$1"
    local target="$2"
    local target_dir="$(dirname "$target")"

    # Create parent directory if needed
    if [[ ! -d "$target_dir" ]]; then
        mkdir -p "$target_dir"
    fi

    # If target exists and is already the correct symlink, skip
    if [[ -L "$target" ]] && [[ "$(readlink "$target")" == "$source" ]]; then
        log_success "$target (already linked)"
        return 0
    fi

    # If target exists (file or wrong symlink), back it up
    if [[ -e "$target" ]] || [[ -L "$target" ]]; then
        local backup="${target}.backup.$(date +%Y%m%d_%H%M%S)"
        local suffix=0 prefix="$backup"
        while [[ -e "$backup" || -L "$backup" ]]; do
            suffix=$((suffix + 1))
            backup="$prefix.$suffix"
        done
        log_warning "Backing up existing $target to $backup"
        mv "$target" "$backup"
    fi

    # Create the symlink
    ln -s "$source" "$target"
    log_success "$target -> $source"
}

main() {
    log_info "Installing dotfiles from $DOTFILES_DIR"
    log_info "Platform: $PLATFORM"
    echo

    # Step 1: Create ~/.dotfiles symlink
    log_info "Step 1: Creating ~/.dotfiles symlink"
    if [[ "$DOTFILES_DIR" == "$HOME_DIR/.dotfiles" ]] || [[ -d "$HOME_DIR/.dotfiles" && ! -L "$HOME_DIR/.dotfiles" && "$HOME_DIR/.dotfiles" -ef "$DOTFILES_DIR" ]]; then
        log_success "$HOME_DIR/.dotfiles (repo directory)"
    else
        create_symlink "$DOTFILES_DIR" "$HOME_DIR/.dotfiles"
    fi
    echo

    # Step 2: Symlink root-level dotfiles
    log_info "Step 2: Symlinking root-level dotfiles"
    for item in "$DOTFILES_DIR"/.* "$DOTFILES_DIR"/*; do
        # Skip . and ..
        [[ "$item" == "$DOTFILES_DIR/." ]] && continue
        [[ "$item" == "$DOTFILES_DIR/.." ]] && continue
        [[ ! -e "$item" ]] && continue  # Skip broken symlinks

        local basename="$(basename "$item")"

        # Skip files in SKIP_FILES
        if should_skip "$basename"; then
            continue
        fi

        # Skip platform-specific files for other platforms
        if [[ "$PLATFORM" == "linux" ]] && [[ "$basename" == *".macos"* ]]; then
            continue
        fi

        # Only symlink files, not directories (except for bin)
        if [[ -f "$item" ]] || [[ -L "$item" ]]; then
            create_symlink "$HOME_DIR/.dotfiles/$basename" "$HOME_DIR/$basename"
        elif [[ -d "$item" ]] && [[ "$basename" == "bin" ]]; then
            create_symlink "$HOME_DIR/.dotfiles/$basename" "$HOME_DIR/$basename"
        fi
    done
    echo

    # Step 3: Symlink .config subdirectories
    log_info "Step 3: Symlinking .config subdirectories"
    if [[ -d "$DOTFILES_DIR/.config" ]]; then
        for config_item in "$DOTFILES_DIR/.config"/*; do
            [[ ! -e "$config_item" ]] && continue  # Skip if doesn't exist

            local basename="$(basename "$config_item")"

            # Skip .gitignore in .config
            [[ "$basename" == ".gitignore" ]] && continue

            # Skip base16 dirs (these are submodules, not config)
            [[ "$basename" == base16-* ]] && continue
            [[ "$basename" == ccache || "$basename" == gocachez || "$basename" == sccache || "$basename" == direnv ]] && continue

            # Symlink the directory or file
            create_symlink "$HOME_DIR/.dotfiles/.config/$basename" "$HOME_DIR/.config/$basename"
        done
    fi
    if [[ -L "$HOME_DIR/.config/direnv" ]] && [[ "$(cd "$HOME_DIR/.config/direnv" && pwd -P)" == "$(cd "$DOTFILES_DIR/.config/direnv" && pwd -P)" ]]; then
        rm "$HOME_DIR/.config/direnv"
    fi
    for direnv_item in "$DOTFILES_DIR/.config/direnv"/*; do
        [[ -e "$direnv_item" ]] || continue
        [[ "$(basename "$direnv_item")" == direnv.toml ]] && continue
        create_symlink "$HOME_DIR/.dotfiles/.config/direnv/$(basename "$direnv_item")" "$HOME_DIR/.config/direnv/$(basename "$direnv_item")"
    done
    create_symlink "$HOME_DIR/.dotfiles/direnv/direnv.toml" "$HOME_DIR/.config/direnv/direnv.toml"
    echo

    # Step 4: Symlink Documents subdirectories
    log_info "Step 4: Symlinking Documents subdirectories"
    if [[ -d "$DOTFILES_DIR/Documents" ]]; then
        for doc_item in "$DOTFILES_DIR/Documents"/*; do
            [[ ! -e "$doc_item" ]] && continue
            local basename="$(basename "$doc_item")"
            [[ "$basename" == ".gitignore" ]] && continue
            create_symlink "$HOME_DIR/.dotfiles/Documents/$basename" "$HOME_DIR/Documents/$basename"
        done
    fi
    echo

    # Step 5: Symlink .local/share subdirectories (applications, icons, etc.)
    log_info "Step 5: Symlinking .local/share subdirectories"
    if [[ -d "$DOTFILES_DIR/.local/share" ]]; then
        for local_item in "$DOTFILES_DIR/.local/share"/*; do
            [[ ! -e "$local_item" ]] && continue
            local basename="$(basename "$local_item")"
            create_symlink "$HOME_DIR/.dotfiles/.local/share/$basename" "$HOME_DIR/.local/share/$basename"
        done
    fi
    echo

    log_info "Installing compiler cache configuration"
    "${DOTFILES_PYTHON:-python3}" "$DOTFILES_DIR/scripts/install-cache-configs.py" "$PLATFORM" "$HOME_DIR"

    if [[ "$SKIP_BOOTSTRAP" == false && "$PLATFORM" != "unknown" ]]; then
        log_info "Installing the Cargo build cache scheduler"
        "${DOTFILES_PYTHON:-python3}" "$DOTFILES_DIR/scripts/install-cargo-build-cache.py"
        "${DOTFILES_PYTHON:-python3}" "$DOTFILES_DIR/scripts/install-sccache-roots.py"
    fi

    # Step 6: Bootstrap Neovim's lazy.nvim dependencies only when absent.
    log_info "Step 6: Checking Neovim dependencies"
    if [[ "$SKIP_BOOTSTRAP" == false ]]; then
        install_neovim_plugins
    fi
    echo

    log_success "Dotfiles installation complete!"
    echo
    log_info "Next steps:"
    echo "  • Restart your shell or run: exec \$SHELL"
    echo "  • Update Neovim plugins: nvim --headless '+Lazy! sync' +qa"
    echo "  • Review any .backup.* files created in $HOME"
}

main "$@"

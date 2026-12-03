#!/usr/bin/env bash
set -euo pipefail

# This script is step [2/2] for bootstrapping a new machine
# This script will:
#   1. Install mise and all the tools
#   2. Set the default shell
#   3. Link dotfiles
#   4. Install Comic Code
#   5. Post install steps (set OS level options, etc)

# exported: postinstall/arch.sh reads it under set -u
export DOTFILES_DIR="$HOME/code/dotfiles"
SETUP_DIR="$DOTFILES_DIR/setup"

BLUE=$'\033[1;34m'
GREEN=$'\033[1;32m'
YELLOW=$'\033[1;33m'
RED=$'\033[1;31m'
RESET=$'\033[0m'

log() { printf "\n%s==> %s%s\n" "$BLUE" "$*" "$RESET"; }
ok() { printf "%s  ✔ %s%s\n" "$GREEN" "$*" "$RESET"; }
warn() { printf "%s  ! %s%s\n" "$YELLOW" "$*" "$RESET"; }
die() {
    printf "%sERROR: %s%s\n" "$RED" "$*" "$RESET" >&2
    exit 1
}
confirm() {
    printf "\n%s [y/N] " "$1"
    read -r reply
    [[ "$reply" =~ ^[Yy]$ ]]
}

detect_platform() {

    if [ -n "${BOOTSTRAP_PLATFORM:-}" ]; then
        PLATFORM="$BOOTSTRAP_PLATFORM"
        ok "Found platform $PLATFORM from 'init.sh' script"
        return
    fi

    log "Detecting OS"
    local os
    os="$(uname -s)"
    case "$os" in
    Darwin) PLATFORM="macos" ;;
    Linux)
        [ -f /etc/os-release ] || die "Cannot detect Linux distro"
        . /etc/os-release
        case "${ID:-}" in
        ubuntu | debian | *ubuntu* | *debian*) PLATFORM="debian" ;;
        arch | manjaro | cachyos | *arch*) PLATFORM="arch" ;;
        fedora | rhel | centos | *fedora*) PLATFORM="fedora" ;;
        *) die "Unsupported Linux distro: ${ID:-unknown}" ;;
        esac
        ;;
    *) die "Unsupported OS: $os" ;;
    esac
    ok "Platform: $PLATFORM"
}

preflight() {
    [ "$(id -u)" -eq 0 ] && die "Do not run this script as root."
    # Only confirm if running standalone, not when called from init.sh
    if [ -z "${BOOTSTRAP_INIT:-}" ]; then
        confirm "This script will set up your machine from scratch. Continue?" || exit 0
    fi
}

run_platform_setup() {
    log "Running platform setup: $PLATFORM"
    bash "$SETUP_DIR/$PLATFORM.sh"

    # setup/*.sh runs in a child process, so its PATH changes don't reach us
    for brew in /opt/homebrew/bin/brew /usr/local/bin/brew; do
        [ -x "$brew" ] && eval "$("$brew" shellenv)" && break
    done
    [ -f "$HOME/.profile" ] && source "$HOME/.profile" 2>/dev/null || true
    export PATH="$HOME/.local/bin:$HOME/.local/share/mise/shims:$PATH"
}

install_mise() {
    [ "$PLATFORM" = "macos" ] && return

    log "Installing mise"
    if command -v mise &>/dev/null; then
        ok "mise already installed"
    else
        curl -fsSL https://mise.run | sh
        export PATH="$HOME/.local/bin:$PATH"
        ok "mise installed"
    fi
}

install_mise_tools() {
    log "Installing mise tools"
    if command -v mise &>/dev/null; then
        mise install --cd "$DOTFILES_DIR"
        ok "mise tools installed"
    else
        warn "mise not found — skipping tool installation"
    fi
}

set_default_shell() {
    log "Setting default shell to zsh"
    local zsh_path
    zsh_path="$(command -v zsh)" || die "zsh not found"

    if [ "$SHELL" = "$zsh_path" ]; then
        ok "zsh is already the default shell"
    else
        if ! grep -qF "$zsh_path" /etc/shells; then
            printf "%s\n" "$zsh_path" | sudo tee -a /etc/shells >/dev/null
        fi
        chsh -s "$zsh_path"
        ok "Default shell changed to zsh — takes effect on next login"
    fi
}

link_dotfiles() {
    log "Linking dotfiles"
    "$DOTFILES_DIR/install.sh"
    ok "Dotfiles linked"
}

install_fonts() {
    log "Installing fonts"

    if [ "$PLATFORM" = "macos" ]; then
        local font_dir="$HOME/Library/Fonts"
    else
        local font_dir="$HOME/.local/share/fonts"
    fi

    if [ -f "$font_dir/Comic Code.otf" ]; then
        ok "Fonts already installed — skipping"
        return
    fi

    local font_url="https://drive.google.com/uc?export=download&id=1pt6a93d_XRULz9DBIrRu03ESfSNScbjN"
    local font_tmp
    local font_zip
    font_tmp="$(mktemp -d)"
    # clear the trap too, or it fires on every later function return with font_tmp unset
    trap 'rm -rf "$font_tmp"; trap - RETURN' RETURN
    font_zip="$font_tmp/ComicCode.zip"

    curl -fsSL "$font_url" -o "$font_zip" || die "Failed to download fonts"
    unzip -oq "$font_zip" -d "$font_tmp" || die "Font download is not a valid zip"

    mkdir -p "$font_dir"
    find "$font_tmp" -type f \( -name '*.ttf' -o -name '*.otf' \) -exec cp {} "$font_dir/" \;
    [ -f "$font_dir/Comic Code.otf" ] || die "Comic Code.otf not found in the download"
    [ "$PLATFORM" = "macos" ] || fc-cache -f "$font_dir"

    ok "Fonts installed"
}

run_postinstall() {
    local postinstall_script="$DOTFILES_DIR/postinstall/$PLATFORM.sh"

    if [ -f "$postinstall_script" ]; then
        log "Running post-install for $PLATFORM"
        bash "$postinstall_script"
        ok "Post-install complete"
    else
        warn "No post-install script found for $PLATFORM — skipping"
    fi
}

install_tpm() {
    log "Installing tmux plugins (tpm)"
    if ! command -v tmux &>/dev/null; then
        warn "tmux not found, skipping tpm"
        return
    fi

    local tpm_dir="$HOME/.tmux/plugins/tpm"
    if [ -d "$tpm_dir" ]; then
        ok "tpm already installed"
    else
        git clone --depth 1 https://github.com/tmux-plugins/tpm "$tpm_dir"
    fi

    # Headless install of the @plugin entries in ~/.tmux.conf (needs link_dotfiles first)
    "$tpm_dir/bin/install_plugins"
    ok "tmux plugins installed"
}

summary() {
    log "done"
    ok "Bootstrap complete!"
}

main() {
    detect_platform
    preflight
    run_platform_setup
    install_mise
    install_mise_tools
    set_default_shell
    link_dotfiles
    install_tpm
    install_fonts
    run_postinstall
    summary
}

main

#!/usr/bin/env bash
set -euo pipefail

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

# Base tools
log "Installing base tools"
sudo pacman -Syu --noconfirm --needed git curl stow zsh
ok "Base tools ready"

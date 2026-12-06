#!/usr/bin/env bash
# Link the dotfiles into the home folder with GNU Stow. Works on any Linux.
#
# The manifest stow-packages.txt at the repo root tags each top-level folder
# (cli, desktop, system, none) and gives its flags (no-folding, crypt).
# This script installs no package. If a tool is missing, it prints its name.
#
# Usage:
#   bootstrap.sh check
#       Compare the manifest with the folders that git tracks (exit 1 if they
#       differ). Print the missing tools and the lock state of each crypt package.
#   bootstrap.sh [--desktop] [--dry-run] [--no-chsh]
#       Make the folders, stow each cli package (and each desktop package with
#       --desktop), then set zsh as the login shell (not with --no-chsh).
#       With --dry-run, print each command and change nothing.
#
# The target is $HOME, so a test can run: HOME=$(mktemp -d) bootstrap.sh
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
manifest="$repo/stow-packages.txt"

# Commands that the cli packages use. "a|b" means: a or b is sufficient
# (Debian installs bat as batcat and fd as fdfind).
tools=(zsh git stow fzf 'bat|batcat' 'fd|fdfind' eza zoxide atuin starship
    trash-put dust btm duf procs uv direnv nvim lazygit yazi)

# Every encrypted file that git-crypt writes starts with these 10 bytes.
crypt_header='\0GITCRYPT\0'

dry_run=0
packages=()
declare -A pkg_tag=() pkg_flags=()

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac

warn() { echo "warning: $*" >&2; }
die() { echo "error: $*" >&2; exit 1; }

# Print the command. Run it only if this is not a dry run.
run() {
    printf '+'
    printf ' %q' "$@"
    printf '\n'
    if (( ! dry_run )); then
        "$@"
    fi
}

# Read the manifest into packages, pkg_tag and pkg_flags.
load_manifest() {
    local name tag flags extra
    [[ -f $manifest ]] || die "no manifest: $manifest"
    while read -r name tag flags extra; do
        [[ -z $name || $name == \#* ]] && continue
        [[ -z $extra ]] || die "$manifest: too many fields for $name"
        case $tag in
            cli | desktop | system | none) ;;
            *) die "$manifest: unknown tag '$tag' for $name" ;;
        esac
        packages+=("$name")
        pkg_tag[$name]=$tag
        pkg_flags[$name]=$flags
    done <"$manifest"
}

has_flag() {
    [[ ",${pkg_flags[$1]}," == *",$2,"* ]]
}

# Return 1 if a folder that git tracks has no manifest line, or if a manifest
# line names a folder that does not exist.
check_manifest() {
    local dir name status=0
    while read -r dir; do
        if [[ -z ${pkg_tag[$dir]+set} ]]; then
            echo "not in manifest: $dir" >&2
            status=1
        fi
    done < <(git -C "$repo" ls-tree -d --name-only HEAD)
    for name in "${packages[@]}"; do
        if [[ ! -d $repo/$name ]]; then
            echo "manifest names a missing folder: $name" >&2
            status=1
        fi
    done
    return "$status"
}

# Print each tool of the list that is not on PATH.
missing_tools() {
    local entry alt found
    for entry in "${tools[@]}"; do
        found=0
        for alt in ${entry//|/ }; do
            if command -v "$alt" >/dev/null 2>&1; then
                found=1
                break
            fi
        done
        (( found )) || echo "${entry//|/ or }"
    done
}

# Return 0 if the data on stdin starts with the git-crypt header.
crypt_locked() {
    cmp -s <(head -c 10) <(printf '%b' "$crypt_header")
}

# Return 0 if the first file of the package is still encrypted.
package_locked() {
    local files
    mapfile -t files < <(git -C "$repo" ls-files -- "$1")
    (( ${#files[@]} )) || return 1
    crypt_locked <"$repo/${files[0]}"
}

report_tools() {
    local missing
    missing=$(missing_tools)
    if [[ -n $missing ]]; then
        warn "these tools are missing (the dotfiles work without them, with less function):"
        sed 's/^/  /' <<<"$missing" >&2
    fi
}

do_check() {
    local name status=0
    check_manifest || status=1
    if (( status == 0 )); then
        echo "manifest: ok (${#packages[@]} folders)"
    fi
    report_tools
    for name in "${packages[@]}"; do
        has_flag "$name" crypt || continue
        if package_locked "$name"; then
            echo "$name: locked"
        else
            echo "$name: unlocked"
        fi
    done
    return "$status"
}

make_folders() {
    local dir
    # The folders that the zsh config writes to, and the parent of the
    # stow trees. If ~/.config does not exist, stow folds it into a link
    # into the first package.
    local dirs=(
        "$HOME/.config"
        "$HOME/.local/state/zsh"
        "$HOME/.cache/zsh"
        "$HOME/.local/share/zsh/plugins"
        "$HOME/.local/share/zsh/completions"
        "$HOME/.zsh/completions"
        "$HOME/.zfunc"
    )
    for dir in "${dirs[@]}"; do
        [[ -d $dir ]] || run mkdir -p "$dir"
    done
    # gpg and ssh write private keys here. A real folder (not a stow link)
    # keeps the keys out of the repo.
    for dir in "$HOME/.gnupg" "$HOME/.ssh"; do
        if [[ -L $dir ]]; then
            warn "$dir is a link ($(readlink "$dir")). Keys go into the link target."
        elif [[ ! -e $dir ]]; then
            run mkdir -m 700 "$dir"
        fi
    done
}

# Move a plain zsh start-up file away, because stow does not replace it.
backup_zsh_files() {
    local file
    for file in .zshenv .zshrc .zprofile; do
        if [[ -f $HOME/$file && ! -L $HOME/$file ]]; then
            warn "$HOME/$file is a plain file. Moving it to $file.pre-stow-backup."
            run mv "$HOME/$file" "$HOME/$file.pre-stow-backup"
        fi
    done
}

stow_packages() {
    local desktop=$1 name args locked=()
    for name in "${packages[@]}"; do
        case ${pkg_tag[$name]} in
            cli) ;;
            desktop) (( desktop )) || continue ;;
            *) continue ;;
        esac
        if has_flag "$name" crypt && package_locked "$name"; then
            locked+=("$name")
            continue
        fi
        args=(--dir="$repo" --target="$HOME" --restow)
        has_flag "$name" no-folding && args+=(--no-folding)
        run stow "${args[@]}" "$name"
    done
    if (( ${#locked[@]} )); then
        warn "git-crypt encrypts these packages, and the repo is locked: ${locked[*]}"
        cat >&2 <<EOF
  To stow them:
  1. Import the GPG key that git-crypt uses (gpg --import <key file>).
  2. Run: git -C $repo crypt unlock
  3. Run this script again.
EOF
    fi
}

set_login_shell() {
    local zsh_path user current
    if ! zsh_path=$(command -v zsh); then
        warn "zsh is not installed. The login shell does not change."
        return 0
    fi
    user=$(id -un)
    current=$(getent passwd "$user" | cut -d: -f7)
    if [[ $current == "$zsh_path" ]]; then
        echo "zsh is the login shell ($zsh_path)"
    elif grep -qxF "$zsh_path" /etc/shells; then
        run chsh -s "$zsh_path"
    else
        warn "$zsh_path is not in /etc/shells. The login shell does not change."
        warn "As root, add the line '$zsh_path' to /etc/shells, then run: chsh -s $zsh_path"
    fi
}

do_bootstrap() {
    local desktop=0 chsh=1 arg
    for arg in "$@"; do
        case $arg in
            --desktop) desktop=1 ;;
            --dry-run) dry_run=1 ;;
            --no-chsh) chsh=0 ;;
            *) usage ;;
        esac
    done
    command -v git >/dev/null 2>&1 || die "git is missing"
    command -v stow >/dev/null 2>&1 || die "stow is missing"
    check_manifest || die "the manifest does not agree with the repo; run: ${0##*/} check"
    report_tools
    make_folders
    backup_zsh_files
    stow_packages "$desktop"
    if (( chsh )); then
        set_login_shell
    fi
}

main() {
    load_manifest
    if [[ ${1-} == check ]]; then
        (( $# == 1 )) || usage
        do_check
    else
        do_bootstrap "$@"
    fi
}

# Run main only when the script is executed, not when a test sources it.
if [[ ${BASH_SOURCE[0]} == "$0" ]]; then
    main "$@"
fi

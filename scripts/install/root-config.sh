#!/usr/bin/env bash
# Install root config packages as root-owned copies, or show how they differ.
#
# A root package holds files below <pkg>/etc/ and mirrors the target tree:
#   sddm/etc/sddm.conf.d/hdpi.conf -> /etc/sddm.conf.d/hdpi.conf
# Root reads these files, so they are copies and not links into the home folder.
#
# Usage:
#   root-config.sh check [PKG...]     print same|DIFF|MISSING|LINK for each file
#   root-config.sh install PKG...     copy the files to /etc (needs root)
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac

# Every package with an etc/ folder at its top level.
default_packages() {
    local dir
    for dir in "$repo"/*/etc; do
        [[ -d $dir ]] || continue
        basename "$(dirname "$dir")"
    done
}

# Print the repo files of one package, one path for each line.
package_files() {
    find "$repo/$1/etc" \( -type f -o -type l \) | LC_ALL=C sort
}

# Map a repo file to its target path: <repo>/<pkg>/etc/x -> /etc/x
target_of() {
    local file=$1 pkg=$2
    printf '/%s\n' "${file#"$repo/$pkg/"}"
}

# Return 0 if the package folder exists. Print an error and return 1 if not.
require_package() {
    if [[ ! -d $repo/$1/etc ]]; then
        echo "MISSING-PACKAGE $1 (no folder $repo/$1/etc)" >&2
        return 1
    fi
}

cmd_check() {
    local -a pkgs=("$@")
    local status=0 pkg file target state
    if ((${#pkgs[@]} == 0)); then
        mapfile -t pkgs < <(default_packages)
    fi
    for pkg in "${pkgs[@]}"; do
        if ! require_package "$pkg"; then
            status=1
            continue
        fi
        while IFS= read -r file; do
            target=$(target_of "$file" "$pkg")
            if [[ -L $target ]]; then
                state=LINK
            elif [[ ! -e $target ]]; then
                state=MISSING
            elif cmp -s "$file" "$target"; then
                state=same
            else
                state=DIFF
            fi
            printf '%-8s%s\n' "$state" "$target"
            [[ $state == same ]] || status=1
        done < <(package_files "$pkg")
    done
    return "$status"
}

cmd_install() {
    local pkg file target answer
    if ((EUID != 0)); then
        echo "error: install needs root. Run: sudo ${0}" "install $*" >&2
        exit 1
    fi
    # Check every package before the first change.
    for pkg in "$@"; do
        require_package "$pkg" || exit 1
    done
    for pkg in "$@"; do
        echo "== $pkg"
        while IFS= read -r file; do
            target=$(target_of "$file" "$pkg")
            echo "--- $target"
            if [[ -L $target ]]; then
                echo "(target is a link to $(readlink "$target"); install removes it first)"
            fi
            if [[ -e $target ]]; then
                diff -u "$target" "$file" || true
            else
                echo "(target does not exist; install creates it)"
            fi
        done < <(package_files "$pkg")
        read -r -p "Install package $pkg? [y/N] " answer
        if [[ $answer != [yY] ]]; then
            echo "skipped $pkg"
            continue
        fi
        while IFS= read -r file; do
            target=$(target_of "$file" "$pkg")
            if [[ -L $target ]]; then
                rm -- "$target"
            fi
            install -D -o root -g root -m 0644 "$file" "$target"
            echo "installed $target"
        done < <(package_files "$pkg")
    done
}

mode=${1:-}
[[ -n $mode ]] || usage
shift
case $mode in
    check) cmd_check "$@" ;;
    install)
        (($# > 0)) || usage
        cmd_install "$@"
        ;;
    *) usage ;;
esac

#!/usr/bin/env bash
# Check or apply the Arch system setup of this laptop, in a fixed order.
# Arch Linux only. Run as your user; apply calls sudo for each root step.
#
# The order of apply. Packages go in before the root files, because pacman stops
# when a file of a package is already on disk and no package owns it:
#   1. check-base.sh, the base install checks of BASE-INSTALL.md (stop on FAIL)
#   2. packages.sh drift; stop if a package of base.txt or system.txt is missing
#   3. before the root package snapper: stop if HOOKS has no encrypt hook
#   4. sudo root-config.sh install, for each root package (folder with etc/)
#   5. network.sh (it installs the root package networkmanager)
#   6. enable the units of services.txt (system) and user-services.txt (user)
# The snapper config and the first snapshot are not here: run
# scripts/snapper/setup.sh apply after this script (scripts/snapper/RUNBOOK.md).
#
# Usage:
#   system.sh check              check-base.sh, root-config.sh check, unit states,
#                                snapper/setup.sh check
#                                (no root; exit 1 on FAIL or on a unit that is not enabled)
#   system.sh apply [--dry-run]  set up the system; --dry-run prints the commands only
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
root_config=$here/root-config.sh
check_base=$here/check-base.sh
# Packages that own files of the root package snapper. Its files go in after them.
snapper_owners=(snapper snap-pac grub-btrfs)
snapper_setup=$repo/scripts/snapper/setup.sh

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac

# Print the names in list files: drop comments, blanks and empty lines.
names_in() {
    sed -e 's/#.*//' -e 's/[[:space:]]//g' -e '/^$/d' "$@"
}

# Print the state of each unit of a list. $1 is "system" or "user".
# Return 1 if a unit is not enabled.
check_units() {
    local scope=$1 file=$2 unit state status=0
    local -a ctl=(systemctl)
    [[ $scope == user ]] && ctl+=(--user)
    while IFS= read -r unit; do
        state=$("${ctl[@]}" is-enabled "$unit" 2>/dev/null || true)
        state=${state:-not-found}
        printf '%-12s%s\n' "$state" "$unit"
        [[ $state == enabled ]] || status=1
    done < <(names_in "$file")
    return "$status"
}

cmd_check() {
    (($# == 0)) || usage
    local status=0
    echo "== base install (BASE-INSTALL.md)"
    "$check_base" || status=1
    echo "INFO  swap: $(swapon --show=NAME --noheadings | paste -sd ' ' || true)"
    echo "== root-config.sh check"
    "$root_config" check || true
    echo "== system units (services.txt)"
    check_units system "$here/services.txt" || status=1
    echo "== user units (user-services.txt)"
    check_units user "$here/user-services.txt" || status=1
    echo "== snapper (scripts/snapper/setup.sh check)"
    "$snapper_setup" check || status=1
    return "$status"
}

# Print a command. Run it unless dry_run is 1.
run() {
    printf '+ %s\n' "$*"
    ((dry_run)) || "$@"
}

# Print the packages of base.txt and system.txt that are not installed.
missing_base_packages() {
    local -a names
    mapfile -t names < <(names_in "$here/packages/base.txt" "$here/packages/system.txt")
    pacman -T "${names[@]}" || true
}

# Return 0 if the files of the root package snapper can go in: the packages
# that own them are installed, and snapper create-config made the root config.
snapper_ready() {
    [[ -z $(pacman -T "${snapper_owners[@]}" || true) && -f /etc/snapper/configs/root ]]
}

cmd_apply() {
    case $# in
        0) ;;
        1) [[ $1 == --dry-run ]] || usage; dry_run=1 ;;
        *) usage ;;
    esac
    local -a pkgs=() skipped=()
    local dir pkg unit missing

    echo "== 1. base install checks"
    if ((dry_run)); then
        printf '+ %s   # stop on FAIL\n' "$check_base"
    else
        "$check_base" || { echo "stop: a base install check failed. Read $here/BASE-INSTALL.md" >&2; exit 1; }
    fi

    echo "== 2. packages"
    printf '+ %s drift\n' "$here/packages.sh"
    ((dry_run)) || "$here/packages.sh" drift || true
    if ((dry_run)); then
        echo "+ pacman -T <names of base.txt system.txt>   # stop if it prints a name"
    else
        missing=$(missing_base_packages)
        if [[ -n $missing ]]; then
            echo "stop: not installed from base.txt or system.txt:" $missing >&2
            echo "run: $here/packages.sh install base system" >&2
            exit 1
        fi
    fi

    echo "== 3. mkinitcpio HOOKS, before the root package snapper"
    local with_snapper=1
    if ((dry_run)); then
        echo "+ pacman -T ${snapper_owners[*]} && test -f /etc/snapper/configs/root   # if this fails, skip snapper"
        echo "+ grep -E '^HOOKS=' /etc/mkinitcpio.conf   # stop if HOOKS has no encrypt"
    elif ! snapper_ready; then
        echo "skip snapper: no snapper config yet; scripts/snapper/setup.sh apply installs it"
        with_snapper=0
    elif ! "$check_base" B1 >/dev/null; then
        # The drop-in in snapper/ sets the full HOOKS line with encrypt. On a systemd
        # initramfs it would replace sd-encrypt, and the machine may not boot.
        echo "stop: check B1 failed: HOOKS of /etc/mkinitcpio.conf has no encrypt hook." \
            "The snapper drop-in would replace it. Read $here/BASE-INSTALL.md (B1)" >&2
        exit 1
    fi

    echo "== 4. root packages"
    for dir in "$repo"/*/etc; do
        [[ -d $dir ]] || continue
        pkg=$(basename "$(dirname "$dir")")
        # network.sh installs networkmanager in step 5.
        [[ $pkg == networkmanager ]] && continue
        [[ $pkg == snapper ]] && ((with_snapper == 0)) && continue
        pkgs+=("$pkg")
    done
    run sudo "$root_config" install "${pkgs[@]}"

    echo "== 5. network"
    run "$here/network.sh"

    echo "== 6. units"
    while IFS= read -r unit; do
        if ((dry_run)) || systemctl cat "$unit" >/dev/null 2>&1; then
            run sudo systemctl enable "$unit"
        else
            skipped+=("$unit")
        fi
    done < <(names_in "$here/services.txt")
    while IFS= read -r unit; do
        if ((dry_run)) || systemctl --user cat "$unit" >/dev/null 2>&1; then
            run systemctl --user enable "$unit"
        else
            skipped+=("$unit (user)")
        fi
    done < <(names_in "$here/user-services.txt")

    echo
    if ((${#skipped[@]})); then
        echo "not enabled, no unit file (install the package or the file first):"
        printf '  %s\n' "${skipped[@]}"
    fi
    echo "Next: snapper config, first snapshot, timers: just snapper-setup (scripts/snapper/RUNBOOK.md)"
    echo "Then: scripts/install/system.sh check"
}

command -v pacman >/dev/null || { echo "${0##*/}: pacman not found; this script is for Arch Linux only" >&2; exit 1; }

dry_run=0
(($#)) || usage
mode=$1
shift
case $mode in
    check) cmd_check "$@" ;;
    apply) cmd_apply "$@" ;;
    *) usage ;;
esac

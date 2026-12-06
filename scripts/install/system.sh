#!/usr/bin/env bash
# Check or apply the Arch system setup of this laptop, in a fixed order.
# Arch Linux only. Run as your user; apply calls sudo for each root step.
#
# The order of apply. Packages go in before the root files, because pacman stops
# when a file of a package is already on disk and no package owns it:
#   1. the base install checks of BASE-INSTALL.md (stop on FAIL)
#   2. packages.sh drift; stop if a package of base.txt or system.txt is missing
#   3. before the root package snapper: stop if HOOKS has no encrypt hook
#   4. sudo root-config.sh install, for each root package (folder with etc/)
#   5. network.sh (it installs the root package networkmanager)
#   6. enable the units of services.txt (system) and user-services.txt (user)
# The snapper config and the first snapshot are not here: see
# scripts/snapper/RUNBOOK.md.
#
# Usage:
#   system.sh check              base install checks, root-config.sh check, unit states
#                                (no root; exit 1 on FAIL or on a unit that is not enabled)
#   system.sh check-base         only the base install checks
#   system.sh apply [--dry-run]  set up the system; --dry-run prints the commands only
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
root_config=$here/root-config.sh
snapper_users_file=$repo/snapper/etc/snapper/configs/root
# Packages that own files of the root package snapper. Its files go in after them.
snapper_owners=(snapper snap-pac grub-btrfs)

usage() {
    echo "usage: ${0##*/} check | check-base | apply [--dry-run]" >&2
    exit 2
}

# Print the names in list files: drop comments, blanks and empty lines.
names_in() {
    sed -e 's/#.*//' -e 's/[[:space:]]//g' -e '/^$/d' "$@"
}

# Print the hooks of the HOOKS line of /etc/mkinitcpio.conf, one for each line.
base_hooks() {
    local line
    line=$(sed -n 's/^HOOKS=(\(.*\)).*/\1/p' /etc/mkinitcpio.conf | tail -n 1)
    printf '%s\n' $line
}

# The base install checks of BASE-INSTALL.md, one function for each item.
# Keep them together: check_base runs them in the order of base_checks.

# B1: busybox initramfs with the encrypt hook, and cryptdevice= on the kernel line.
check_encrypt_hook() {
    local hooks
    hooks=$(base_hooks)
    grep -qx encrypt <<<"$hooks" || { echo "HOOKS has no encrypt"; return 1; }
    if grep -qxE 'systemd|sd-encrypt' <<<"$hooks"; then
        echo "HOOKS has systemd or sd-encrypt"
        return 1
    fi
    grep -q 'cryptdevice=' /proc/cmdline || { echo "no cryptdevice= in /proc/cmdline"; return 1; }
}

# B2: the ESP is vfat on /boot and GRUB has its config there.
check_grub_esp() {
    local fstype
    fstype=$(findmnt -no FSTYPE /boot || true)
    [[ $fstype == vfat ]] || { echo "/boot is '${fstype:-not a mount point}', not vfat"; return 1; }
    [[ -f /boot/grub/grub.cfg ]] || { echo "no /boot/grub/grub.cfg"; return 1; }
}

# B3: btrfs subvolumes @ @home @log @pkg on their mount points.
check_btrfs_subvolumes() {
    local pair path want got status=0
    for pair in /:/@ /home:/@home /var/log:/@log /var/cache/pacman/pkg:/@pkg; do
        path=${pair%%:*}
        want="btrfs ${pair#*:}"
        got=$(findmnt -no FSTYPE,FSROOT "$path" | tr -s ' ' || true)
        if [[ $got != "$want" ]]; then
            echo "$path is '${got:-not a mount point}', not '$want'"
            status=1
        fi
    done
    return "$status"
}

# B4: the user is in ALLOW_USERS of the snapper config of this repository.
check_snapper_user() {
    local user allow
    user=$(id -un)
    allow=$(sed -n 's/^ALLOW_USERS="\(.*\)"/\1/p' "$snapper_users_file")
    grep -qxF "$user" < <(printf '%s\n' $allow) ||
        { echo "user $user is not in ALLOW_USERS=\"$allow\""; return 1; }
}

# B5: zram-generator is installed.
check_zram_generator() {
    [[ -x /usr/lib/systemd/system-generators/zram-generator ]] ||
        { echo "no /usr/lib/systemd/system-generators/zram-generator"; return 1; }
}

# The items of BASE-INSTALL.md in order: "<ID> <function suffix> <text>".
base_checks=(
    "B1 encrypt_hook busybox initramfs with the encrypt hook"
    "B2 grub_esp GRUB, ESP on /boot"
    "B3 btrfs_subvolumes btrfs subvolumes @ @home @log @pkg"
    "B4 snapper_user user name in ALLOW_USERS of the snapper config"
    "B5 zram_generator zram-generator installed"
)

# Print PASS or FAIL for each item of BASE-INSTALL.md. Return 1 on a FAIL.
check_base() {
    local item id name text label why status=0
    for item in "${base_checks[@]}"; do
        read -r id name text <<<"$item"
        label="$id ${name//_/ }"
        if why=$("check_$name"); then
            printf 'PASS  %-20s  %s\n' "$label" "$text"
        else
            printf 'FAIL  %-20s  %s: %s\n' "$label" "$text" "${why//$'\n'/; }"
            status=1
        fi
    done
    return "$status"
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
    check_base || status=1
    echo "INFO  swap: $(swapon --show=NAME --noheadings | paste -sd ' ' || true)"
    if ! command -v snapper >/dev/null; then
        echo "INFO  snapper is not installed: scripts/snapper/RUNBOOK.md did not run"
    fi
    echo "== root-config.sh check"
    "$root_config" check || true
    echo "== system units (services.txt)"
    check_units system "$here/services.txt" || status=1
    echo "== user units (user-services.txt)"
    check_units user "$here/user-services.txt" || status=1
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
        printf '+ %s check-base   # stop on FAIL\n' "$0"
    else
        check_base || { echo "stop: a base install check failed. Read $here/BASE-INSTALL.md" >&2; exit 1; }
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
        echo "skip snapper: install ${snapper_owners[*]} and run snapper create-config first" \
            "(scripts/snapper/RUNBOOK.md stages 2 and 3)"
        with_snapper=0
    elif ! grep -qx encrypt <<<"$(base_hooks)"; then
        # The drop-in in snapper/ sets the full HOOKS line with encrypt. On a systemd
        # initramfs it would replace sd-encrypt, and the machine may not boot.
        echo "stop: HOOKS of /etc/mkinitcpio.conf has no encrypt hook." \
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
    echo "Next: snapper config, first snapshot, timers: scripts/snapper/RUNBOOK.md"
    echo "Then: scripts/install/system.sh check"
}

command -v pacman >/dev/null || { echo "${0##*/}: pacman not found; this script is for Arch Linux only" >&2; exit 1; }

dry_run=0
(($#)) || usage
mode=$1
shift
case $mode in
    check) cmd_check "$@" ;;
    check-base)
        (($# == 0)) || usage
        check_base
        ;;
    apply) cmd_apply "$@" ;;
    *) usage ;;
esac

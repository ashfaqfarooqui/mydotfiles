#!/usr/bin/env bash
# Check the base Arch install against the list in BASE-INSTALL.md. No root.
# Print PASS or FAIL for each item. Exit 1 if an item fails.
#
# Usage:
#   check-base.sh            run all items
#   check-base.sh B1 [B2..]  run only the named items
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
snapper_users_file=$repo/snapper/etc/snapper/configs/root

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac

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

# B3: btrfs subvolumes @ @home @log @pkg @snapshots @docker on their mount points.
check_btrfs_subvolumes() {
    local pair path want got status=0
    for pair in /:/@ /home:/@home /var/log:/@log /var/cache/pacman/pkg:/@pkg \
        /.snapshots:/@snapshots /var/lib/docker:/@docker; do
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

# Print PASS or FAIL for each item that is in "$@", or for all items if "$@" is empty.
# Return 1 on a FAIL.
check_base() {
    local item id name text label why status=0
    for item in "${base_checks[@]}"; do
        read -r id name text <<<"$item"
        if (($#)) && [[ " $* " != *" $id "* ]]; then continue; fi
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

# The items of BASE-INSTALL.md in order: "<ID> <function suffix> <text>".
base_checks=(
    "B1 encrypt_hook busybox initramfs with the encrypt hook"
    "B2 grub_esp GRUB, ESP on /boot"
    "B3 btrfs_subvolumes btrfs subvolumes @ @home @log @pkg @snapshots @docker"
    "B4 snapper_user user name in ALLOW_USERS of the snapper config"
    "B5 zram_generator zram-generator installed"
)

for id in "$@"; do
    [[ $id =~ ^B[1-5]$ ]] || usage
done
check_base "$@"

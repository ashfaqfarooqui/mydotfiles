#!/usr/bin/env bash
# Print the state of the snapper migration (scripts/snapper/RUNBOOK.md).
#
# Read-only. Runs as the normal user, without sudo. A missing package, unit or
# folder is a state to report, not an error: the script always runs to the end.
#
# Usage: scripts/snapper/check.sh
set -uo pipefail

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac
(($# == 0)) || usage

section() {
    printf '\n== %s\n' "$1"
}

# Print "<name> <version>" or "<name> not installed".
package_state() {
    local version
    if version=$(pacman -Q "$1" 2>/dev/null); then
        printf '%-14s %s\n' "$1" "${version#* }"
    else
        printf '%-14s not installed\n' "$1"
    fi
}

# Print the subvolume that is mounted on a path, or "not mounted".
mount_state() {
    local source
    if source=$(findmnt -n -o SOURCE --mountpoint "$1"); then
        printf '%-16s %s\n' "$1" "$source"
    else
        printf '%-16s not mounted\n' "$1"
    fi
}

section "btrfs mounts (findmnt -t btrfs)"
findmnt -t btrfs -o TARGET,SOURCE
echo
mount_state /.snapshots
mount_state /var/lib/docker

section "free space on /"
space_limit=90 # percent used; WARN at or above this. QGROUP is empty, so snapper does not limit space
if usage=$(btrfs filesystem usage -b / 2>/dev/null); then
    used=$(sed -n 's/^[[:space:]]*Used:[[:space:]]*\([0-9]*\).*/\1/p' <<<"$usage")
    free_est=$(sed -n 's/^[[:space:]]*Free (estimated):[[:space:]]*\([0-9]*\).*/\1/p' <<<"$usage")
    free_df=$(sed -n 's/^[[:space:]]*Free (statfs, df):[[:space:]]*\([0-9]*\).*/\1/p' <<<"$usage")
    if [[ -n $used && -n $free_est && -n $free_df ]]; then
        printf 'Free (estimated): %s GiB\n' "$(awk -v b="$free_est" 'BEGIN { printf "%.2f", b / 2^30 }')"
        pct=$(awk -v u="$used" -v f="$free_df" 'BEGIN { printf "%.1f", 100 * u / (u + f) }')
        printf 'used: %s %% (limit %s %%)\n' "$pct" "$space_limit"
        if awk -v p="$pct" -v l="$space_limit" 'BEGIN { exit !(p >= l) }'; then
            printf 'WARN: / is %s %% used\n' "$pct"
        fi
    else
        echo "btrfs filesystem usage / has no Used or Free line"
    fi
else
    echo "btrfs filesystem usage / failed"
fi

section "packages"
for pkg in snapper snap-pac grub-btrfs inotify-tools rsync timeshift cronie; do
    package_state "$pkg"
done
# pacman -Rs timeshift removes rsync if rsync is only a dependency (stage 6).
if reason=$(LC_ALL=C pacman -Qi rsync 2>/dev/null | sed -n 's/^Install Reason *: //p'); then
    printf 'rsync install reason: %s\n' "${reason:-unknown}"
fi

section "snapper -c root list (last 5 lines)"
if ! command -v snapper >/dev/null; then
    echo "snapper not installed"
elif output=$(snapper -c root list 2>&1); then
    tail -n 5 <<<"$output"
else
    printf 'snapper -c root list failed: %s\n' "$output"
fi

section "units"
for unit in snapper-timeline.timer snapper-cleanup.timer grub-btrfsd.service \
    cronie.service docker.service docker.socket; do
    enabled=$(systemctl is-enabled "$unit" 2>/dev/null) || true
    active=$(systemctl is-active "$unit" 2>/dev/null) || true
    printf '%-24s enabled=%-10s active=%s\n' "$unit" "${enabled:-unknown}" "${active:-unknown}"
done

section "/.bootbackup"
if [[ -d /.bootbackup ]]; then
    count=$(find /.bootbackup -mindepth 1 -maxdepth 1 -type d | wc -l)
    newest=$(find /.bootbackup -mindepth 1 -maxdepth 1 -type d -printf '%f\n' | LC_ALL=C sort | tail -n 1)
    printf 'folders: %s, newest: %s\n' "$count" "${newest:-none}"
else
    echo "no /.bootbackup folder"
fi

section "mkinitcpio HOOKS"
dropin=/etc/mkinitcpio.conf.d/grub-btrfs-overlayfs.conf
main_hooks=$(sed -n 's/^HOOKS=(\(.*\))$/\1/p' /etc/mkinitcpio.conf)
if [[ -f $dropin ]]; then
    dropin_hooks=$(sed -n 's/^HOOKS=(\(.*\))$/\1/p' "$dropin")
    if [[ $dropin_hooks == "$main_hooks grub-btrfs-overlayfs" ]]; then
        echo "drop-in HOOKS = /etc/mkinitcpio.conf HOOKS + grub-btrfs-overlayfs: MATCH"
    else
        echo "drop-in HOOKS and /etc/mkinitcpio.conf HOOKS: MISMATCH"
        printf '  main:    %s\n  drop-in: %s\n' "$main_hooks" "$dropin_hooks"
    fi
else
    echo "no drop-in $dropin"
fi
if lsinitcpio /boot/initramfs-linux.img 2>/dev/null | grep -qx 'hooks/grub-btrfs-overlayfs'; then
    echo "initramfs-linux.img has the grub-btrfs-overlayfs hook: yes"
else
    echo "initramfs-linux.img has the grub-btrfs-overlayfs hook: no"
fi

section "grub-btrfs menu entries (/boot/grub/grub-btrfs.cfg)"
cfg=/boot/grub/grub-btrfs.cfg
if [[ -r $cfg ]]; then
    linux_lines=$(grep -cE '^[[:space:]]*linux[[:space:]]' "$cfg") || true
    crypt_lines=$(grep -E '^[[:space:]]*linux[[:space:]]' "$cfg" | grep -c 'cryptdevice=') || true
    snap_lines=$(grep -E '^[[:space:]]*linux[[:space:]]' "$cfg" | grep -c 'subvol="@snapshots/') || true
    printf 'linux lines: %s, with cryptdevice=: %s, with subvol="@snapshots/: %s\n' \
        "$linux_lines" "$crypt_lines" "$snap_lines"
else
    echo "no $cfg"
fi

section "leftovers"
for path in /etc/timeshift /etc/cron.d/timeshift-hourly /var/lib/docker.old; do
    if [[ -e $path ]]; then
        printf '%-28s exists\n' "$path"
    else
        printf '%-28s absent\n' "$path"
    fi
done

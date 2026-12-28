#!/usr/bin/env bash
# Check or set up snapper for / on a fresh install. Arch Linux only.
# Run as your user; apply calls sudo for each root step. RUNBOOK.md tells
# where this script fits and what you do by hand after it.
#
# The steps, in order. apply skips a step that check shows as PASS:
#   S1 base      check-base.sh B1 B2 B3 B4 (B3 includes @snapshots and @docker)
#   S2 packages  snapper snap-pac grub-btrfs inotify-tools rsync are installed
#   S3 hooks     the HOOKS of the repo drop-in = /etc/mkinitcpio.conf HOOKS + grub-btrfs-overlayfs
#   S4 config    snapper create-config /, with @snapshots on /.snapshots again after it
#   S5 mode      /.snapshots is 750 root:root
#   S6 files     root-config.sh install snapper (the repo files over the packaged files)
#   S7 user      snapper set-config ALLOW_USERS=<you> SYNC_ACL=yes; snapper list works without sudo
#   S8 initramfs mkinitcpio -P, so that the image has the grub-btrfs-overlayfs hook
#   S9 grub      grub-mkconfig, so that /boot/grub/grub-btrfs.cfg exists
#   S10 units    snapper-timeline.timer snapper-cleanup.timer grub-btrfsd.service enabled and active
#   S11 baseline the config has one snapshot or more (apply makes 'baseline')
# S1 to S3 do not change the system. If one fails, apply stops before the first change.
#
# Usage:
#   setup.sh check              PASS or FAIL for each step (no root; exit 1 on FAIL)
#   setup.sh apply [--dry-run]  do the steps that fail; --dry-run prints their commands only
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
check_base=$repo/scripts/install/check-base.sh
root_config=$repo/scripts/install/root-config.sh
dropin_repo=$repo/snapper/etc/mkinitcpio.conf.d/grub-btrfs-overlayfs.conf
packages=(snapper snap-pac grub-btrfs inotify-tools rsync)
units=(snapper-timeline.timer snapper-cleanup.timer grub-btrfsd.service)

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac

# Print the HOOKS of a mkinitcpio file as one line.
hooks_of() {
    sed -n 's/^HOOKS=(\(.*\)).*/\1/p' "$1" | tail -n 1
}

# The checks, one function for each step. Each prints the reason when it fails.
check_base() {
    "$check_base" B1 B2 B3 B4 >/dev/null || { echo "run $check_base B1 B2 B3 B4"; return 1; }
}

check_packages() {
    local missing
    missing=$(pacman -T "${packages[@]}" || true)
    [[ -z $missing ]] || { echo "not installed: $(paste -sd ' ' <<<"$missing")"; return 1; }
}

check_hooks() {
    local main repo_hooks
    main=$(hooks_of /etc/mkinitcpio.conf)
    repo_hooks=$(hooks_of "$dropin_repo")
    [[ $repo_hooks == "$main grub-btrfs-overlayfs" ]] ||
        { echo "change HOOKS in ${dropin_repo#"$repo"/} to '$main grub-btrfs-overlayfs'"; return 1; }
}

check_config() {
    local root
    [[ -f /etc/snapper/configs/root ]] || { echo "no /etc/snapper/configs/root"; return 1; }
    root=$(findmnt -no FSROOT --mountpoint /.snapshots || true)
    [[ $root == /@snapshots ]] || { echo "/.snapshots is '${root:-not mounted}', not /@snapshots"; return 1; }
}

check_mode() {
    local mode
    mode=$(stat -c '%a %U:%G' /.snapshots 2>/dev/null || true)
    [[ $mode == '750 root:root' ]] || { echo "/.snapshots is '${mode:-absent}'"; return 1; }
}

check_files() {
    local out
    out=$("$root_config" check snapper 2>&1) && return 0
    command grep -v '^same' <<<"$out" | paste -sd ';' -
    return 1
}

check_user() {
    snapper -c root list >/dev/null 2>&1 || { echo "snapper -c root list fails without sudo"; return 1; }
}

check_initramfs() {
    command grep -qx 'hooks/grub-btrfs-overlayfs' <<<"$(lsinitcpio /boot/initramfs-linux.img 2>/dev/null)" ||
        { echo "initramfs-linux.img has no grub-btrfs-overlayfs hook"; return 1; }
}

check_grub() {
    [[ -f /boot/grub/grub-btrfs.cfg ]] || { echo "no /boot/grub/grub-btrfs.cfg"; return 1; }
}

check_units() {
    local unit bad=()
    for unit in "${units[@]}"; do
        systemctl is-enabled --quiet "$unit" 2>/dev/null && systemctl is-active --quiet "$unit" ||
            bad+=("$unit")
    done
    ((${#bad[@]} == 0)) || { echo "not enabled and active: ${bad[*]}"; return 1; }
}

check_baseline() {
    local n
    n=$(snapper --csvout --no-headers -c root list --columns number 2>/dev/null | wc -l)
    ((n > 1)) || { echo "no snapshot except 0"; return 1; }
}

# "<ID> <name> <text>"; the function is check_<name>.
steps=(
    "S1 base base install checks B1-B4"
    "S2 packages snapshot packages installed"
    "S3 hooks drop-in HOOKS match /etc/mkinitcpio.conf"
    "S4 config config root, @snapshots on /.snapshots"
    "S5 mode /.snapshots is 750 root:root"
    "S6 files repo files of snapper/ in /etc"
    "S7 user snapper works without sudo"
    "S8 initramfs initramfs has the overlayfs hook"
    "S9 grub GRUB has the snapshot menu"
    "S10 units timers and grub-btrfsd run"
    "S11 baseline one snapshot or more"
)

# Print PASS or FAIL for one step. Return 1 on FAIL.
step() {
    local id name text why
    read -r id name text <<<"$1"
    if why=$("check_$name"); then
        printf 'PASS  %-4s %s\n' "$id" "$text"
    else
        printf 'FAIL  %-4s %s: %s\n' "$id" "$text" "${why//$'\n'/; }"
        return 1
    fi
}

cmd_check() {
    (($# == 0)) || usage
    local s status=0
    for s in "${steps[@]}"; do
        step "$s" || status=1
    done
    return "$status"
}

# Print a command. Run it unless dry_run is 1.
run() {
    printf '+ %s\n' "$*"
    ((dry_run)) || "$@"
}

# The changes of each step. Each runs only when the check of its step fails.
fix_config() {
    # snapper create-config makes the subvolume .snapshots and stops if the path
    # exists (EEXIST in Btrfs::createConfig, snapper 0.13.2). Thus unmount and
    # remove the mount point, make the config, delete the nested subvolume that
    # it made, and mount @snapshots again from fstab.
    # Source: Arch Wiki Snapper, "Configuration of snapper and mount point".
    if [[ ! -f /etc/snapper/configs/root ]]; then
        if findmnt --mountpoint /.snapshots >/dev/null; then
            run sudo umount /.snapshots
        fi
        if [[ -d /.snapshots ]]; then
            run sudo rmdir /.snapshots   # stops if the folder is not empty
        fi
        run sudo snapper -c root create-config /
        run sudo btrfs subvolume delete /.snapshots
        run sudo mkdir /.snapshots
    fi
    run sudo mount /.snapshots   # the fstab line of BASE-INSTALL.md B3
}

fix_mode() { run sudo chmod 750 /.snapshots; }
fix_files() { run sudo "$root_config" install snapper; }
fix_user() { run sudo snapper -c root set-config "ALLOW_USERS=$(id -un)" SYNC_ACL=yes; }
fix_initramfs() { run sudo mkinitcpio -P; }
fix_grub() { run sudo grub-mkconfig -o /boot/grub/grub.cfg; }
fix_units() { run sudo systemctl enable --now "${units[@]}"; }
fix_baseline() { run sudo snapper -c root create -d baseline; }

cmd_apply() {
    case $# in
        0) ;;
        1) [[ $1 == --dry-run ]] || usage; dry_run=1 ;;
        *) usage ;;
    esac
    local s id name text

    # S1 to S3 change nothing. Stop before the first change if one fails.
    for s in "${steps[@]:0:3}"; do
        step "$s" && continue
        read -r id name text <<<"$s"
        case $name in
            packages) echo "run: scripts/install/packages.sh install system" >&2 ;;
            hooks) echo "The drop-in sets the full HOOKS line. Read scripts/snapper/RUNBOOK.md (HOOKS)" >&2 ;;
            base) echo "Read scripts/install/BASE-INSTALL.md" >&2 ;;
        esac
        ((dry_run)) || { echo "stop: $id failed" >&2; exit 1; }
    done
    if ((!dry_run)) && sudo btrfs qgroup show / >/dev/null 2>&1; then
        echo "stop: btrfs quotas are on. snapper does not need them. Run: sudo btrfs quota disable /" >&2
        exit 1
    fi

    for s in "${steps[@]:3}"; do
        read -r id name text <<<"$s"
        if step "$s"; then continue; fi
        echo "== $id $text"
        "fix_$name"
        ((dry_run)) || step "$s" || { echo "stop: $id still fails" >&2; exit 1; }
    done
    echo
    echo "Next: boot one snapshot once (scripts/snapper/RUNBOOK.md, boot test)."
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

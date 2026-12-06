#!/usr/bin/env bash
# Set up the fingerprint sensor for sudo, polkit and the DMS lock screen.
#
# The SDDM login asks for the password only. gnome-keyring holds the mail
# password and unlocks only from the login password. After a fingerprint
# login, the keyring stays locked.
#
# The DMS lock screen uses its own PAM file (assets/pam/fprint in the DMS
# source), so it needs no change in /etc/pam.d. The key "enableFprint" in
# dms/.config/dms/settings.json turns it on. This script does not write that
# file.
#
# Usage:
#   fingerprint.sh check               print PASS|FAIL|WARN for each item (no root)
#   fingerprint.sh enable [--dry-run]  add fingerprint to sudo and polkit, remove it from SDDM
#   fingerprint.sh disable [--dry-run] remove fingerprint from sudo and polkit
#   fingerprint.sh enroll [FINGER]     enroll FINGER (default right-index-finger), then verify
#
# enable and disable run each root step with sudo and print it first.
# --dry-run prints the steps and changes nothing.
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
root_config="$repo/scripts/install/root-config.sh"
dms_settings="$repo/dms/.config/dms/settings.json"

sudo_pam=/etc/pam.d/sudo
polkit_pam=/etc/pam.d/polkit-1
sddm_pam=/etc/pam.d/sddm

fprint_line='auth      sufficient  pam_fprintd.so'
# An earlier hand edit of the SDDM file put this line above pam_fprintd. After
# a good password, it jumps over the next line (pam_fprintd). Without
# pam_fprintd, it jumps over the first line of system-login instead.
sddm_jump_re='^auth[[:space:]]+\[success=1 new_authtok_reqd=1 default=ignore\][[:space:]]+pam_unix\.so'

dry_run=0

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac

# Print a command, then run it. With --dry-run, only print it.
run() {
    local arg q="'"
    printf '+'
    for arg in "$@"; do
        if [[ $arg =~ ^[A-Za-z0-9_./=:-]+$ ]]; then
            printf ' %s' "$arg"
        else
            printf " '%s'" "${arg//$q/$q\\$q$q}"
        fi
    done
    printf '\n'
    ((dry_run)) || "$@"
}

result() {
    printf '%-5s %s\n' "$1" "$2"
}

# Return 0 if line 1 of the sudo file is #%PAM-1.0 and its first auth line
# is pam_fprintd.
sudo_has_fprint_first() {
    [[ $(head -n 1 "$sudo_pam") == '#%PAM-1.0' ]] || return 1
    grep -E -m 1 '^[[:space:]]*-?auth[[:space:]]' "$sudo_pam" |
        grep -q -E '^auth[[:space:]]+sufficient[[:space:]]+pam_fprintd\.so([[:space:]]|$)'
}

sddm_has_fprint() {
    grep -q -E "pam_fprintd|$sddm_jump_re" "$sddm_pam"
}

cmd_check() {
    local status=0 list fingers files
    list=$(fprintd-list "$USER" 2>&1) || true
    fingers=$(sed -n -E 's/^ - #[0-9]+: //p' <<<"$list" | paste -sd ' ')

    if grep -q -E '^found [1-9][0-9]* devices' <<<"$list"; then
        result PASS "a fingerprint sensor is present"
    else
        result FAIL "fprintd finds no fingerprint sensor"
        status=1
    fi

    if [[ -n $fingers ]]; then
        result PASS "enrolled: $fingers"
    else
        result FAIL "no finger is enrolled (run: ${0##*/} enroll)"
        status=1
    fi

    if sudo_has_fprint_first; then
        result PASS "$sudo_pam: pam_fprintd is the first auth line, after #%PAM-1.0"
    else
        result FAIL "$sudo_pam: pam_fprintd is not the first auth line after #%PAM-1.0"
        status=1
    fi

    if "$root_config" check fingerprint >/dev/null 2>&1; then
        result PASS "$polkit_pam is the same as the repo copy"
    else
        result FAIL "$polkit_pam is not the same as fingerprint/etc/pam.d/polkit-1"
        status=1
    fi

    if sddm_has_fprint; then
        result FAIL "$sddm_pam has a pam_fprintd line (the login must ask for the password only)"
        status=1
    else
        result PASS "$sddm_pam has no pam_fprintd line"
    fi

    if grep -q -E '"enableFprint":[[:space:]]*true' "$dms_settings"; then
        result PASS "DMS lock screen: enableFprint is true"
    else
        result FAIL "DMS lock screen: enableFprint is not true in dms/.config/dms/settings.json"
        status=1
    fi

    files=$(compgen -G '/etc/pam.d/quickshell-lock*' || true)
    if [[ -n $files ]]; then
        result WARN "old lock screen PAM files that no package owns. Remove them:"
        echo "      sudo rm $(paste -sd ' ' <<<"$files")"
    else
        result PASS "no /etc/pam.d/quickshell-lock* file"
    fi

    if [[ -e $sudo_pam.pacnew ]]; then
        result WARN "$sudo_pam.pacnew exists. Merge it into $sudo_pam first (sudo pacdiff), then run enable"
    else
        result PASS "no $sudo_pam.pacnew"
    fi

    return "$status"
}

# Show how the output of "sed ARGS FILE" differs from FILE.
preview_sed() {
    local file=$1
    shift
    sed "$@" "$file" | diff -u --label "$file" --label "$file (new)" "$file" - || true
}

step_sudo() {
    echo "== sudo"
    if sudo_has_fprint_first; then
        echo "already set"
        return
    fi
    # Remove each old pam_fprintd line (also a line above the header). Then
    # add the line after the header.
    local -a args=(-e '/pam_fprintd\.so/d' -e "/^#%PAM-1.0\$/a $fprint_line")
    preview_sed "$sudo_pam" "${args[@]}"
    run sudo sed -i "${args[@]}" "$sudo_pam"
}

step_polkit() {
    echo "== polkit"
    if "$root_config" check fingerprint >/dev/null 2>&1; then
        echo "already set"
        return
    fi
    if [[ -e $polkit_pam ]]; then
        diff -u "$polkit_pam" "$repo/fingerprint/etc/pam.d/polkit-1" || true
    fi
    run sudo "$root_config" install fingerprint
}

step_sddm() {
    echo "== SDDM (password only)"
    if ! sddm_has_fprint; then
        echo "already set"
        return
    fi
    local -a args=(-E -e '/pam_fprintd/d' -e "/$sddm_jump_re/d")
    preview_sed "$sddm_pam" "${args[@]}"
    run sudo sed -i "${args[@]}" "$sddm_pam"
    if ((dry_run)); then
        echo "then: pacman -Qkk sddm (it shows if $sddm_pam differs from the sddm package)"
    elif pacman -Qkk sddm 2>&1 | grep -q "$sddm_pam"; then
        echo "$sddm_pam still differs from the sddm package:"
        pacman -Qkk sddm 2>&1 | grep "$sddm_pam" || true
    else
        echo "$sddm_pam is the same as the sddm package file"
    fi
}

cmd_enable() {
    if [[ -e $sudo_pam.pacnew ]]; then
        echo "stop: $sudo_pam.pacnew exists. Merge it into $sudo_pam first (sudo pacdiff)."
        echo "      The merge replaces $sudo_pam and removes the pam_fprintd line."
        if ((!dry_run)); then
            exit 1
        fi
        echo "      (dry run: the steps follow)"
    fi
    step_sudo
    step_polkit
    step_sddm
    echo "== DMS lock screen"
    echo "no root step: the repo sets enableFprint in dms/.config/dms/settings.json"
    if ((!dry_run)); then
        echo
        cmd_check || true
    fi
}

cmd_disable() {
    echo "== sudo"
    if grep -q 'pam_fprintd\.so' "$sudo_pam"; then
        local -a args=(-e '/pam_fprintd\.so/d')
        preview_sed "$sudo_pam" "${args[@]}"
        run sudo sed -i "${args[@]}" "$sudo_pam"
    else
        echo "no pam_fprintd line"
    fi
    echo "== polkit"
    # No package owns /etc/pam.d/polkit-1. Without it, polkit reads
    # /usr/lib/pam.d/polkit-1 again.
    if [[ -e $polkit_pam ]]; then
        run sudo rm -- "$polkit_pam"
    else
        echo "no $polkit_pam"
    fi
    echo "== SDDM"
    echo "no change: the login asks for the password only"
    echo "== DMS lock screen"
    echo "set \"enableFprint\": false in dms/.config/dms/settings.json, or turn it off in the DMS settings"
    echo "the enrolled prints stay; to remove them, run: fprintd-delete $USER"
}

cmd_enroll() {
    local finger=${1:-right-index-finger}
    echo "finger: $finger"
    echo "touch the sensor again and again until fprintd-enroll stops"
    fprintd-enroll -f "$finger"
    echo "now verify: touch the sensor once"
    fprintd-verify -f "$finger"
}

mode=${1:-}
[[ -n $mode ]] || usage
shift
case $mode in
    check)
        (($# == 0)) || usage
        cmd_check
        ;;
    enable | disable)
        case ${1:-} in
            --dry-run) dry_run=1 ;;
            '') ;;
            *) usage ;;
        esac
        "cmd_$mode"
        ;;
    enroll)
        (($# <= 1)) || usage
        cmd_enroll "$@"
        ;;
    *) usage ;;
esac

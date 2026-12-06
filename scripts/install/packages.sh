#!/usr/bin/env bash
# Install the Arch package lists, show drift from this machine, or remove
# explicit packages that no list names. Arch Linux only.
#
# The lists are in packages/ next to this script. Each line holds one name.
# '#' starts a comment. The groups:
#   base system desktop cli dev apps   repo packages (pacman)
#   aur                                AUR packages (yay)
#   local                              built by hand; install skips them
# PACKAGES_DIR overrides the list folder.
#
# Usage:
#   packages.sh install [--dry-run] [GROUP...]   no GROUP: all groups
#   packages.sh drift                            exit 1 if the lists and the system differ
#   packages.sh prune [--dry-run]                remove explicit packages that no list names
#   packages.sh adopt [--dry-run] [GROUP NAME...]
#       add unlisted explicit packages to a list. No NAME: ask for the group
#       of each one. A repo package goes at the end of GROUP.txt. An AUR
#       package goes in aur.txt, at the end of the '# GROUP' block.
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
packages_dir="${PACKAGES_DIR:-$here/packages}"
repo_groups=(base system desktop cli dev apps)

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac

# Print the package names in the given list files, one for each line.
names_in() {
    sed -e 's/#.*//' -e 's/[[:space:]]//g' -e '/^$/d' "$@"
}

# Print the names of all lists, sorted.
listed_names() {
    local -a files=("$packages_dir"/*.txt)
    [[ -e ${files[0]} ]] || { echo "no lists in $packages_dir" >&2; exit 1; }
    names_in "${files[@]}" | LC_ALL=C sort -u
}

# Print explicit packages that no list names, sorted.
unlisted_names() {
    LC_ALL=C comm -23 <(pacman -Qqe | LC_ALL=C sort) <(listed_names)
}

# Print a command. Run it unless dry_run is 1.
run() {
    printf '+ %s\n' "$*"
    ((dry_run)) || "$@"
}

# Build yay from the AUR in a temporary folder (steps from the yay README).
build_yay() {
    local tmp
    tmp=$(mktemp -d)
    run sudo pacman -S --needed git base-devel
    run git clone https://aur.archlinux.org/yay.git "$tmp/yay"
    if ((dry_run)); then
        printf '+ (cd %s && makepkg -si)\n' "$tmp/yay"
    else
        (cd "$tmp/yay" && makepkg -si)
    fi
    rm -rf "$tmp"
}

cmd_install() {
    local -a groups=() repo_names=() aur_names=()
    local group
    while (($#)); do
        case $1 in
            --dry-run) dry_run=1 ;;
            -*) usage ;;
            *) groups+=("$1") ;;
        esac
        shift
    done
    ((${#groups[@]})) || groups=("${repo_groups[@]}" aur)

    for group in "${groups[@]}"; do
        case " ${repo_groups[*]} aur " in
            *" $group "*) ;;
            *) echo "unknown group: $group" >&2; usage ;;
        esac
        [[ -f $packages_dir/$group.txt ]] || { echo "missing list: $packages_dir/$group.txt" >&2; exit 1; }
        if [[ $group == aur ]]; then
            mapfile -t aur_names < <(names_in "$packages_dir/aur.txt")
        else
            mapfile -t -O "${#repo_names[@]}" repo_names < <(names_in "$packages_dir/$group.txt")
        fi
    done

    # Names go on the command line, not on stdin: yay closes stdin after it
    # reads '-', and then it cannot ask questions.
    if ((${#repo_names[@]})); then
        run sudo pacman -S --needed "${repo_names[@]}"
    fi
    if ((${#aur_names[@]})); then
        command -v yay >/dev/null || build_yay
        run yay -S --needed "${aur_names[@]}"
    fi
    if ((${#aur_names[@]})) && [[ -f $packages_dir/local.txt ]]; then
        local -a local_names
        mapfile -t local_names < <(names_in "$packages_dir/local.txt")
        if ((${#local_names[@]})); then
            echo "not installed, build by hand (local.txt): ${local_names[*]}"
        fi
    fi
}

cmd_drift() {
    (($# == 0)) || usage
    local unlisted missing
    unlisted=$(unlisted_names)
    missing=$(LC_ALL=C comm -23 <(listed_names) <(pacman -Qq | LC_ALL=C sort))
    echo "== installed, not listed"
    [[ -z $unlisted ]] || printf '%s\n' "$unlisted"
    echo "== listed, not installed"
    [[ -z $missing ]] || printf '%s\n' "$missing"
    [[ -z $unlisted && -z $missing ]]
}

cmd_prune() {
    case $# in
        0) ;;
        1) [[ $1 == --dry-run ]] || usage; dry_run=1 ;;
        *) usage ;;
    esac
    local -a unlisted=() picked=() answer=()
    local n
    mapfile -t unlisted < <(unlisted_names)
    if ((${#unlisted[@]} == 0)); then
        echo "every explicit package is in a list"
        return 0
    fi
    echo "explicit packages that no list names:"
    for n in "${!unlisted[@]}"; do
        printf '%4d  %s\n' "$((n + 1))" "${unlisted[n]}"
    done

    if ((dry_run)); then
        run sudo pacman -Rns "${unlisted[@]}"
        return 0
    fi

    read -rp "numbers to remove (for example: 1 3), 'all', or empty for none: " -a answer
    if [[ ${answer[*]} == all ]]; then
        picked=("${unlisted[@]}")
    else
        for n in "${answer[@]}"; do
            if [[ ! $n =~ ^[0-9]+$ ]] || ((n < 1 || n > ${#unlisted[@]})); then
                echo "not a number in the list: $n" >&2
                exit 1
            fi
            picked+=("${unlisted[n - 1]}")
        done
    fi
    if ((${#picked[@]} == 0)); then
        echo "nothing removed"
        return 0
    fi
    run sudo pacman -Rns "${picked[@]}"
}

# Add one name to the list of a group. AUR packages go in the '# GROUP'
# block of aur.txt (made at the end if missing); repo packages go at the end
# of GROUP.txt.
add_to_list() {
    local name=$1 group=$2 file
    if pacman -Qqm "$name" >/dev/null 2>&1; then
        file=$packages_dir/aur.txt
    else
        file=$packages_dir/$group.txt
    fi
    [[ -f $file ]] || { echo "missing list: $file" >&2; exit 1; }
    if [[ $file == */aur.txt ]]; then
        echo "+ add $name to aur.txt (# $group)"
    else
        echo "+ add $name to ${file##*/}"
    fi
    ((dry_run)) && return 0
    # A file that does not end in a newline would join the new name to its last line.
    [[ -z $(tail -c1 "$file") ]] || echo >>"$file"
    if [[ $file == */aur.txt ]]; then
        local tmp
        tmp=$(mktemp)
        awk -v name="$name" -v header="# $group" '
            $0 == header { inblock = 1; found = 1 }
            inblock && /^[[:space:]]*$/ { print name; inblock = 0; done = 1 }
            { print }
            END {
                if (inblock) print name
                else if (!found) { print ""; print header; print name }
            }
        ' "$file" >"$tmp"
        cat "$tmp" >"$file"
        rm -f "$tmp"
    else
        echo "$name" >>"$file"
    fi
}

cmd_adopt() {
    local -a args=() unlisted=()
    local group name
    while (($#)); do
        case $1 in
            --dry-run) dry_run=1 ;;
            -*) usage ;;
            *) args+=("$1") ;;
        esac
        shift
    done
    mapfile -t unlisted < <(unlisted_names)

    if ((${#args[@]})); then
        ((${#args[@]} >= 2)) || usage
        group=${args[0]}
        case " ${repo_groups[*]} " in
            *" $group "*) ;;
            *) echo "unknown group: $group (use one of: ${repo_groups[*]})" >&2; exit 2 ;;
        esac
        for name in "${args[@]:1}"; do
            case " ${unlisted[*]} " in
                *" $name "*) ;;
                *) echo "not an unlisted explicit package: $name" >&2; exit 1 ;;
            esac
        done
        for name in "${args[@]:1}"; do
            add_to_list "$name" "$group"
        done
        return 0
    fi

    if ((${#unlisted[@]} == 0)); then
        echo "every explicit package is in a list"
        return 0
    fi
    echo "groups: ${repo_groups[*]} (empty answer skips the package)"
    for name in "${unlisted[@]}"; do
        while true; do
            read -rp "$name: " group </dev/tty
            [[ -z $group ]] && break
            case " ${repo_groups[*]} " in
                *" $group "*) add_to_list "$name" "$group"; break ;;
                *) echo "unknown group: $group" >&2 ;;
            esac
        done
    done
}

command -v pacman >/dev/null || { echo "${0##*/}: pacman not found; this script is for Arch Linux only" >&2; exit 1; }
[[ -d $packages_dir ]] || { echo "${0##*/}: no list folder $packages_dir" >&2; exit 1; }

dry_run=0
(($#)) || usage
mode=$1
shift
case $mode in
    install) cmd_install "$@" ;;
    drift) cmd_drift "$@" ;;
    prune) cmd_prune "$@" ;;
    adopt) cmd_adopt "$@" ;;
    *) usage ;;
esac

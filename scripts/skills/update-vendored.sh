#!/usr/bin/env bash
# Update the vendored agent skills from their upstream sources.
#
# The manifest scripts/skills/vendored-skills.txt names each skill and its
# source. For each line, the script writes the upstream files into
# agents/.agents/skills/<name>/ and removes the files that upstream removed.
# If the Claude Code link claude/.claude/skills/<name> is missing, it makes it.
# At the end it prints the changes. Review them, then commit by hand.
#
# The script never stages and never commits. A local edit to a vendored skill
# shows in the diff as a removal; the script does not merge it.
#
# A git source is cloned (the first time) or fetched into
# ${XDG_CACHE_HOME:-$HOME/.cache}/skills-update/, outside the repo.
#
# Usage: scripts/skills/update-vendored.sh
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
manifest="$repo/scripts/skills/vendored-skills.txt"
skills="$repo/agents/.agents/skills"
links="$repo/claude/.claude/skills"
cache="${XDG_CACHE_HOME:-$HOME/.cache}/skills-update"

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

die() { echo "error: $*" >&2; exit 1; }
warn() { echo "warning: $*" >&2; }

for tool in git rsync; do
    command -v "$tool" >/dev/null 2>&1 || die "$tool is missing"
done

stage="$(mktemp -d)"
trap 'rm -rf "$stage"' EXIT

# Repo URL -> clone folder in the cache. Each repo is fetched once per run.
declare -A fetched=()

# Clone or fetch the newest commit of the default branch into the folder $1.
# It runs in this shell, not in $(...), so that "fetched" keeps its entries.
fetch_repo() {
    local dir=$1 url=$2
    if [[ -z ${fetched[$url]:-} ]]; then
        if [[ -d $dir/.git ]]; then
            git -C "$dir" fetch -q --depth 1 origin HEAD
            git -C "$dir" checkout -q --force --detach FETCH_HEAD
        else
            mkdir -p "$cache"
            git clone -q --depth 1 "$url" "$dir"
        fi
        fetched[$url]=1
        printf 'fetched %s at %s\n' "$url" "$(git -C "$dir" rev-parse --short HEAD)" >&2
    fi
}

# Set src to the folder that holds the upstream files of one skill.
set_source() {
    local name=$1 kind=$2 arg=$3 url clone
    case $kind in
        git)
            [[ $arg == *#* ]] || die "$name: git source needs <URL>#<folder>, got '$arg'"
            url=${arg%%#*}
            clone="$cache/$(printf '%s' "${url#*://}" | command tr '/:' '__')"
            fetch_repo "$clone" "$url"
            src="$clone/${arg#*#}"
            ;;
        herdr)
            [[ $arg == --skill ]] || die "$name: herdr source arg must be --skill, got '$arg'"
            command -v herdr >/dev/null 2>&1 || die "$name: herdr is missing"
            src="$stage/$name"
            mkdir -p "$src"
            herdr --skill >"$src/SKILL.md" </dev/null
            ;;
        *) die "$name: unknown source kind '$kind'" ;;
    esac
    [[ -s $src/SKILL.md ]] || die "$name: no SKILL.md in $kind source $arg"
}

count=0
while read -r name kind arg extra <&3; do
    [[ -z ${name:-} || $name == \#* ]] && continue
    [[ -n ${arg:-} && -z ${extra:-} ]] || die "manifest line for '$name' needs 3 fields"
    set_source "$name" "$kind" "$arg"

    # opencode loads a skill only if the frontmatter name is the folder name.
    grep -qx "name: $name" "$src/SKILL.md" ||
        warn "$name: SKILL.md does not have 'name: $name'"

    mkdir -p "$skills/$name"
    rsync -a --delete --exclude=.git "$src/" "$skills/$name/"

    link="$links/$name"
    if [[ ! -e $link && ! -L $link ]]; then
        ln -s "../../../agents/.agents/skills/$name" "$link"
        printf 'made link %s\n' "${link#"$repo"/}" >&2
    elif [[ $(readlink "$link") != "../../../agents/.agents/skills/$name" ]]; then
        warn "$name: ${link#"$repo"/} is not a link to the shared copy"
    fi
    count=$((count + 1))
done 3<"$manifest"

printf '\nupdated %d skills. Changes (review, then commit by hand):\n' "$count"
paths=(agents/.agents/skills claude/.claude/skills)
git -C "$repo" status --short -- "${paths[@]}"
# git-crypt marks its files as binary; count the lines of the decrypted text.
git -C "$repo" -c diff.git-crypt.binary=false diff --stat -- "${paths[@]}"

#!/usr/bin/env bash
# Start the dotfiles zsh in a temporary home and report what goes wrong.
#
# The check makes a temporary home folder with the same links as the real one
# (~/.zshenv -> <repo-at>/zsh/.zshenv, repo at ~/<repo-at>). It starts an
# interactive zsh there with an empty environment and runs four probes
# (cd, ls, cat, rm). It changes nothing in the real home folder.
#
# Usage:
#   check-shell.sh [--full] [--repo-at RELATIVE_PATH]
#     --full       use the PATH of the caller, not the short list of base commands
#     --repo-at    place the repo link at ~/RELATIVE_PATH (default: mydotfiles)
#
# Exit 0 only if zsh wrote nothing to stderr and every probe passed. Exit 1 if not.
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

# Base commands for the bare PATH: what a minimal Debian or Arch install always has,
# plus zsh, git and curl, which the dotfiles need.
base_commands=(
    zsh git curl ls cat rm mv mkdir touch tty dirname env id uname sed awk grep head tr sort
    find tput stat wc
)

# Print the header comment of this script (line 2 to the first line that is not a comment).
help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

usage() {
    help >&2
    exit 2
}

case ${1:-} in -h | --help) help; exit 0 ;; esac

full=0
repo_at=mydotfiles
while (($#)); do
    case $1 in
        --full) full=1; shift ;;
        --repo-at) [[ $# -ge 2 ]] || usage; repo_at=$2; shift 2 ;;
        *) usage ;;
    esac
done
[[ $repo_at != /* && $repo_at != *..* ]] || { echo "--repo-at must be a relative path without '..'" >&2; exit 2; }

# Not under /tmp: the rm function sends /tmp paths to plain rm, so the rm probe would never
# reach trash-put. A missing trash-put must show here, as missing zoxide or eza do.
tmp_home="$(mktemp -d -p /var/tmp)"
trap 'rm -rf "$tmp_home"' EXIT

mkdir -p "$tmp_home/$(dirname "$repo_at")"
ln -s "$repo" "$tmp_home/$repo_at"
ln -s "$repo_at/zsh/.zshenv" "$tmp_home/.zshenv"
echo "link: ~/.zshenv -> $(readlink "$tmp_home/.zshenv")"
echo "link: ~/$repo_at -> $repo"

plugins="${XDG_DATA_HOME:-$HOME/.local/share}/zsh/plugins"
if [[ -d $plugins ]]; then
    mkdir -p "$tmp_home/.local/share/zsh"
    cp -r "$plugins" "$tmp_home/.local/share/zsh/plugins"
else
    echo "warning: $plugins not found; the shell run clones the plugins from GitHub" >&2
fi

if ((full)); then
    path_value=$PATH
else
    mkdir "$tmp_home/bin"
    for cmd in "${base_commands[@]}"; do
        src="$(type -P "$cmd" || true)"
        [[ -n $src ]] && ln -s "$src" "$tmp_home/bin/$cmd"
    done
    path_value="$tmp_home/bin"
fi
echo "path: $path_value"

echo content > "$tmp_home/probe-cat"
echo content > "$tmp_home/probe-rm"

stdout_file="$tmp_home/.probe-stdout"
stderr_file="$tmp_home/.probe-stderr"
probes='
cd /tmp
[[ $PWD == /tmp ]] && echo "PASS cd /tmp" || echo "FAIL cd /tmp (PWD=$PWD)"
ls / >/dev/null && echo "PASS ls /" || echo "FAIL ls / (exit $?)"
cat "$HOME/probe-cat" >/dev/null && echo "PASS cat" || echo "FAIL cat (exit $?)"
rm "$HOME/probe-rm" && [[ ! -e $HOME/probe-rm ]] && echo "PASS rm" || echo "FAIL rm"
'
env -i HOME="$tmp_home" PATH="$path_value" TERM=dumb zsh -i -c "$probes" \
    >"$stdout_file" 2>"$stderr_file" </dev/null || true

echo "--- stderr ---"
cat "$stderr_file"
stderr_count="$(wc -l < "$stderr_file")"
echo "--- probes ---"
grep -E '^(PASS|FAIL) ' "$stdout_file" || true
fail_count="$(grep -c '^FAIL ' "$stdout_file" || true)"
pass_count="$(grep -c '^PASS ' "$stdout_file" || true)"

echo "stderr lines: $stderr_count"
if ((stderr_count == 0 && fail_count == 0 && pass_count == 4)); then
    echo "RESULT: PASS"
else
    echo "RESULT: FAIL"
    exit 1
fi

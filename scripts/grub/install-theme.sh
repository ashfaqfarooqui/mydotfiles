#!/usr/bin/env bash
# Install the Tela GRUB theme one time, at 1440x900, and change only GRUB_THEME and GRUB_GFXMODE.
#
# The theme comes from vinceliuice/grub2-themes (GPL-3.0) at a fixed commit. The script does the
# build steps of its install.sh (generate, custom resolution) itself and does not run install.sh.
# Design brief: ~/.local/share/campaigns/grub-theme/DESIGN.md
#
# Usage:
#   sudo install-theme.sh             build, back up, install, run grub-mkconfig
#   install-theme.sh --prefix DIR     do all steps below DIR (a test copy), no grub-mkconfig
#
# With --prefix, DIR must hold etc/default/grub and boot/grub/. Root is not needed.
set -euo pipefail

readonly upstream=https://github.com/vinceliuice/grub2-themes
readonly commit=4c5a77125b93f833edc9bf7b14a899faa8ac79c6 # 2026-09-01
readonly theme=tela
readonly icon=color
readonly mode=1440x900
readonly assets=1080p # what install.sh get_asset_type picks for 1440x900

help() {
    sed -n '2,/^[^#]/{/^#/s/^# \{0,1\}//p}' "${BASH_SOURCE[0]}"
}

prefix=
case ${1:-} in
    -h | --help) help; exit 0 ;;
    --prefix) prefix=${2:?--prefix needs a folder}; prefix=$(realpath "$prefix") ;;
    '') ;;
    *) help >&2; exit 2 ;;
esac

default_grub=$prefix/etc/default/grub
grub_dir=$prefix/boot/grub
theme_dir=$grub_dir/themes/$theme
# GRUB reads the theme from the ESP at boot, so GRUB_THEME is always the real path.
grub_theme=/boot/grub/themes/$theme/theme.txt

die() { printf 'error: %s\n' "$*" >&2; exit 1; }

[[ -z $prefix && $EUID -ne 0 ]] && die "run with sudo, or use --prefix for a test"
[[ -f $default_grub ]] || die "no $default_grub"
[[ -d $grub_dir ]] || die "no $grub_dir"
for tool in git magick; do
    command -v "$tool" >/dev/null || die "$tool is not installed"
done
[[ -n $prefix ]] || command -v grub-mkconfig >/dev/null || die "grub-mkconfig is not installed"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# 1. Get the upstream files at the fixed commit.
printf '==> Fetch %s at %s\n' "$upstream" "${commit:0:7}"
git -C "$work" init -q src
git -C "$work/src" fetch -q --depth 1 "$upstream" "$commit"
git -C "$work/src" checkout -q FETCH_HEAD
src=$work/src

# 2. Build the theme in the temp folder. These are the steps of install.sh generate() with -c.
printf '==> Build %s for %s (%s assets)\n' "$theme" "$mode" "$assets"
out=$work/$theme
mkdir -p "$out"
cp "$src"/common/*.pf2 "$out/"
cp "$src/config/theme-$assets.txt" "$out/theme.txt"
sed -i "s/[0-9]\+x[0-9]\+/$mode/" "$out/theme.txt"
# Fill the screen and crop the rest, so the 16:9 image does not stretch on 16:10.
magick "$src/backgrounds/$assets/background-$theme.jpg" \
    -resize "$mode^" -gravity center -extent "$mode" "$out/background.jpg"
cp -R "$src/assets/assets-$icon/icons-$assets" "$out/icons"
cp "$src/assets/assets-select/select-$assets/"*.png "$out/"
cp "$src/assets/info-$assets.png" "$out/info.png"

# 3. Back up the two files that change.
stamp=$(date +%Y%m%d-%H%M%S)
cp -p "$default_grub" "$default_grub.bak-$stamp"
if [[ -f $grub_dir/grub.cfg ]]; then
    cp -p "$grub_dir/grub.cfg" "$grub_dir/grub.cfg.bak-$stamp"
fi
printf '==> Backups: %s.bak-%s and grub.cfg.bak-%s\n' "$default_grub" "$stamp" "$stamp"

# 4. Install the theme on the ESP. The ESP is vfat, so do not keep the owner or the mode.
rm -rf "$theme_dir"
mkdir -p "$(dirname "$theme_dir")"
cp -R --no-preserve=mode,ownership "$out" "$theme_dir"
printf '==> Installed %s\n' "$theme_dir"

# 5. Set one variable in /etc/default/grub. Replace the first line KEY= or #KEY=, else append.
#    Do not change any other line.
set_var() {
    local key=$1 value=$2 tmp
    tmp=$(mktemp)
    awk -v key="$key" -v line="$key=$value" '
        !done && $0 ~ "^#?[[:space:]]*" key "=" { print line; done = 1; next }
        { print }
        END { if (!done) print line }
    ' "$default_grub" >"$tmp"
    cat "$tmp" >"$default_grub" # keep the owner and the mode of the file
    rm -f "$tmp"
}
set_var GRUB_THEME "\"$grub_theme\""
set_var GRUB_GFXMODE "$mode,auto"

printf '==> Changes in %s:\n' "$default_grub"
diff "$default_grub.bak-$stamp" "$default_grub" || true

if grep -qE '^GRUB_TERMINAL_OUTPUT=.*console' "$default_grub"; then
    printf 'warning: GRUB_TERMINAL_OUTPUT is console, so GRUB does not show the theme.\n' >&2
fi

if [[ -n $prefix ]]; then
    printf '==> Test mode: grub-mkconfig skipped\n'
    exit 0
fi

# 6. Make grub.cfg and check it.
grub-mkconfig -o /boot/grub/grub.cfg
grub-script-check /boot/grub/grub.cfg
grep -q "set theme=.*$theme" /boot/grub/grub.cfg ||
    die "grub.cfg has no 'set theme' line: GRUB cannot read $grub_theme"

# 7. Tell how to back out.
cat <<EOF
==> Done. Reboot to see the theme.

To back out:
  sudo cp -p $default_grub.bak-$stamp $default_grub
  sudo rm -rf $theme_dir
  sudo grub-mkconfig -o /boot/grub/grub.cfg
EOF

#!/bin/bash
# __  ______   ____
# \ \/ /  _ \ / ___|
#  \  /| | | | |  _
#  /  \| |_| | |_| |
# /_/\_\____/ \____|
#
# -----------------------------------------------------
sleep 1

# kill all possible running xdg-desktop-portals
killall xdg-desktop-portal-hyprland
killall xdg-desktop-portal-gnome
killall xdg-desktop-portal-kde
killall xdg-desktop-portal-lxqt
killall xdg-desktop-portal-wlr
# killall xdg-desktop-portal-gtk
killall xdg-desktop-portal
sleep 1

# Print the first existing path of a portal binary. Arch uses /usr/lib,
# Debian and Fedora use /usr/libexec.
portal_path() {
    for dir in /usr/lib /usr/libexec; do
        if [ -x "$dir/$1" ]; then
            echo "$dir/$1"
            return
        fi
    done
}

# start xdg-desktop-portal-hyprland
hyprland_portal=$(portal_path xdg-desktop-portal-hyprland)
[ -n "$hyprland_portal" ] && "$hyprland_portal" &
sleep 2

# start xdg-desktop-portal
portal=$(portal_path xdg-desktop-portal)
[ -n "$portal" ] && "$portal" &
sleep 1

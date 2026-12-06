#!/bin/bash
# Make NetworkManager + iwd the only network stack on this laptop.
#
# Before this, three programs managed wlan0 at the same time:
#   - wpa_supplicant (the NetworkManager default backend)
#   - iwd (started over D-Bus by DMS)
#   - systemd-networkd (/etc/systemd/network/20-*.network from the Arch install)
# The result was a Wi-Fi drop about once a minute.
#
# The NetworkManager drop-ins (iwd backend, Wi-Fi power save off) are installed as
# root-owned copies in /etc, not as links into the home folder. Root reads these
# files, so a user process must not be able to change them.
#
# Root: yes. Run as your user. The script calls sudo for each root step.
#
# Usage:
#   network.sh            set up the network stack (changes the system)
#   network.sh -h|--help  print this text
set -euo pipefail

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

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

# 1. Install the networkmanager package as root-owned copies (shows the diff, asks first).
sudo "$repo/scripts/install/root-config.sh" install networkmanager

# 2. Stop the other managers. mask also blocks D-Bus and socket activation.
sudo systemctl mask --now wpa_supplicant.service
sudo systemctl mask --now systemd-networkd.socket systemd-networkd.service \
    systemd-networkd-wait-online.service

wait_online_was=$(systemctl is-enabled NetworkManager-wait-online.service 2>/dev/null || true)

# 3. Start the stack that stays.
sudo systemctl enable --now iwd.service NetworkManager.service
sudo systemctl restart NetworkManager.service

# Keep NetworkManager-wait-online as it was (scripts/boot/RUNBOOK.md, stage 2).
# NetworkManager.service has Also=NetworkManager-wait-online.service in [Install],
# so the enable in step 3 turns this unit on (systemd.unit(5), Also=). If the user
# disabled it, disable it again. "masked" stays as it is. is-enabled states: systemctl(1),
# table "is-enabled output".
if [ "$wait_online_was" = disabled ]; then
    sudo systemctl disable NetworkManager-wait-online.service
fi

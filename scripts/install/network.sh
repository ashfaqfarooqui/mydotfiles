#!/bin/bash
# Make NetworkManager + iwd the only network stack on this laptop.
#
# Before this, three programs managed wlan0 at the same time:
#   - wpa_supplicant (the NetworkManager default backend)
#   - iwd (started over D-Bus by DMS)
#   - systemd-networkd (/etc/systemd/network/20-*.network from the Arch install)
# The result was a Wi-Fi drop about once a minute.
#
# Run as your user. The script asks for sudo.

set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
conf_d=/etc/NetworkManager/conf.d

# 1. Remove the hand-made copies of the files that the networkmanager package owns,
#    so that stow can link them.
for f in "$repo"/networkmanager/etc/NetworkManager/conf.d/*.conf; do
    target="$conf_d/$(basename "$f")"
    if [[ -f "$target" && ! -L "$target" ]]; then
        echo "Replace $target (was):"
        sed 's/^/    /' "$target"
        sudo rm "$target"
    fi
done

# 2. Link the NetworkManager drop-ins (iwd backend, Wi-Fi power save off).
sudo stow -d "$repo" -t / networkmanager

# 3. Stop the other managers. mask also blocks D-Bus and socket activation.
sudo systemctl mask --now wpa_supplicant.service
sudo systemctl mask --now systemd-networkd.socket systemd-networkd.service \
    systemd-networkd-wait-online.service

# 4. Start the stack that stays.
sudo systemctl enable --now iwd.service NetworkManager.service
sudo systemctl restart NetworkManager.service

echo
echo "Check:"
systemctl is-active iwd NetworkManager wpa_supplicant systemd-networkd || true
iw dev wlan0 get power_save || true

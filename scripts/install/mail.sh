#!/usr/bin/env bash
# Make the mail folders and store the mailbox.org password in the system keyring.
# Root: no. The script asks for the password on the terminal.
#
# Usage:
#   mail.sh            make ~/mail/rise and ~/mail/personal, then ask for the password
#   mail.sh -h|--help  print this text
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

mkdir -p ~/mail/rise
mkdir -p ~/mail/personal

# Store mailbox.org password in the system keyring (libsecret / gnome-keyring).
# aerc's accounts.conf retrieves it via:
#   secret-tool lookup service mailbox.org username ashfaq.farooqui@mailbox.org
echo "Enter mailbox.org password for IMAP/SMTP:"
secret-tool store \
  --label="mailbox.org" \
  service mailbox.org \
  username ashfaq.farooqui@mailbox.org

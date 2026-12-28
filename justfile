# Commands of this repo. Run `just --list` to see them.
# Each recipe calls one script. scripts/README.md describes the scripts.

# Run the five checks, continue after a failure, exit 1 if one failed
check:
    #!/usr/bin/env bash
    status=0
    for f in scripts/*/*.sh; do
        shellcheck -S warning "$f" || status=1
    done
    scripts/install/packages.sh drift || status=1
    scripts/dotfiles/bootstrap.sh check || status=1
    scripts/dotfiles/check-shell.sh || status=1
    scripts/install/system.sh check || status=1
    exit "$status"

# Link the dotfiles with stow (for example: just bootstrap --desktop --dry-run)
bootstrap *args:
    scripts/dotfiles/bootstrap.sh {{args}}

# Show the packages that the lists and this machine do not share
drift:
    scripts/install/packages.sh drift

# Add unlisted packages to the lists (no args: ask for each; for example: just adopt cli procs)
adopt *args:
    scripts/install/packages.sh adopt {{args}}

# Install package groups (no group: all groups; for example: just install cli dev)
install *groups:
    scripts/install/packages.sh install {{groups}}

# Check the system setup, no root
system-check:
    scripts/install/system.sh check

# Print the commands of system-apply and change nothing
system-apply-dry:
    scripts/install/system.sh apply --dry-run

# Set up the system (root steps run with sudo)
system-apply:
    scripts/install/system.sh apply

# Check the fingerprint setup, no root
fingerprint-check:
    scripts/install/fingerprint.sh check

# Add fingerprint to sudo and polkit (root steps run with sudo)
fingerprint-enable:
    scripts/install/fingerprint.sh enable

# Check the snapper setup, PASS or FAIL for each step, no root
snapper-check:
    scripts/snapper/setup.sh check

# Print the commands of snapper-setup and change nothing
snapper-setup-dry:
    scripts/snapper/setup.sh apply --dry-run

# Set up snapper on / after system-apply (root steps run with sudo)
snapper-setup:
    scripts/snapper/setup.sh apply

# Print the snapper state in detail: mounts, free space, snapshots, units, /.bootbackup
snapper-status:
    scripts/snapper/status.sh

# Copy the vendored skills from upstream and print the changes; it does not commit
skills-update:
    scripts/skills/update-vendored.sh

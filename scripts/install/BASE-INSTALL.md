# Base install checklist

The system setup (`scripts/install/system.sh apply`) starts after the base Arch install.
The root packages of this repository (`snapper/`, `systemd/` and the others with an `etc/`
folder) and the runbooks need the base install below. Do the base install so that each item is
true.

`scripts/install/check-base.sh` runs each check of this list and prints `PASS` or `FAIL`.
You do not need root for a check. `system.sh check` and `system.sh apply` run it too, and
`system.sh apply` stops on a `FAIL`.

Why this list exists: the root packages assume one base install. If an item is not true, the
last column tells what breaks.

## Checklist

| ID | Assumption | Check (prints the value to compare) | Pass when | What breaks if not true |
|---|---|---|---|---|
| B1 | The initramfs is busybox based and unlocks the LUKS root with the `encrypt` hook | `grep -E '^HOOKS=' /etc/mkinitcpio.conf` and `grep -o 'cryptdevice=' /proc/cmdline` | `HOOKS` has `encrypt` and has no `systemd` or `sd-encrypt`; the kernel line has `cryptdevice=` | `snapper/etc/mkinitcpio.conf.d/grub-btrfs-overlayfs.conf` sets the full `HOOKS` line. On a `systemd` initramfs it replaces `sd-encrypt` and the machine may not boot |
| B2 | GRUB is the boot loader and the ESP is on `/boot` | `findmnt -no FSTYPE /boot` and `test -f /boot/grub/grub.cfg` | `vfat`, and the file exists | grub-btrfs gives no snapshot menu. `scripts/boot/RUNBOOK.md` and `scripts/snapper/RESTORE.md` fail |
| B3 | The root file system is btrfs with the subvolumes `@`, `@home`, `@log`, `@pkg`, `@snapshots` and `@docker` | `findmnt -no FSTYPE,FSROOT <path>` for `/`, `/home`, `/var/log`, `/var/cache/pacman/pkg`, `/.snapshots`, `/var/lib/docker` | `btrfs /@`, `btrfs /@home`, `btrfs /@log`, `btrfs /@pkg`, `btrfs /@snapshots`, `btrfs /@docker` | `scripts/snapper/setup.sh` stops at S1. A restore of `@` also restores the logs and the package cache, and the snapshots hold the docker images |
| B4 | The user name is the name in `ALLOW_USERS` of `snapper/etc/snapper/configs/root` | `id -un` and `grep '^ALLOW_USERS=' snapper/etc/snapper/configs/root` | The two names are the same | `snapper list` needs `sudo` |
| B5 | zram-generator is installed. It makes the zram swap from `/etc/systemd/zram-generator.conf` | `test -x /usr/lib/systemd/system-generators/zram-generator` | The file exists | No swap after a rebuild. The root package `systemd/` installs the config file, but the generator comes from the package `zram-generator` |

`system.sh check` also prints the active swap devices (`swapon --show`) as `INFO`. After a reboot
with the config file in place, the list has a `/dev/zram` device.

## Notes

- B1: `mkinitcpio -H encrypt` names the kernel parameter `cryptdevice=device:dmname`. The
  `sd-encrypt` hook does not read it. mkinitcpio.conf(5) says that a drop-in in
  `/etc/mkinitcpio.conf.d/` overrides the main file.
- B1: `system.sh apply` runs the `HOOKS` check again just before the root package `snapper/`.
- B2: GRUB on `/boot` is the layout of `scripts/boot/RUNBOOK.md`. A boot loader other than GRUB
  needs a different snapshot menu. This repository does not have one.
- B3: mount each subvolume by name (`subvol=/@snapshots`), not by `subvolid=`.
  `scripts/snapper/RESTORE.md` replaces `@` and needs the names. `scripts/snapper/RUNBOOK.md`
  (section 1) tells how to add `@snapshots` and `@docker` to an existing install.
- B4: if you use a different user name, change `ALLOW_USERS` in
  `snapper/etc/snapper/configs/root` before `system.sh apply`.
- Do not copy `/etc/default/grub` or `/etc/fstab` into this repository. They hold the LUKS UUID
  and the file system UUID.

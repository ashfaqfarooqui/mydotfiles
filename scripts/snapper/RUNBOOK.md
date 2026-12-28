# Snapper runbook: snapshots of `/` on a fresh install

This runbook sets up snapper on a new Arch install. The script `scripts/snapper/setup.sh` does
the setup. You do three things by hand: the subvolumes at install time, one boot test, and the
`/.bootbackup` cleanup.

What you get:

- snapper takes snapshots of `/` (subvolume `@`) only. `/home` gets no snapper config.
- `/var/lib/docker` is the subvolume `@docker`, so the snapshots do not contain the docker
  images [SNAP-LAYOUT].
- The snapshots are in the top-level subvolume `@snapshots`, outside `@`. A restore of `@` does
  not delete them [SNAP-MOUNT].
- snap-pac takes a pre and a post snapshot for each pacman transaction [SNAP-PAC].
- grub-btrfs shows the snapshots in the GRUB menu. The overlayfs hook makes a snapshot boot
  writable in RAM [SNAP-RO] [GB-INITRAMFS].
- Two pacman hooks copy `/boot` into `/.bootbackup` when a kernel changes, because `/boot` is
  vfat and no snapshot contains it [BOOTBACKUP].
- To restore `/`, read `RESTORE.md`.

## Order

| Step | What | How |
|---|---|---|
| 1 | Base install with the six subvolumes | by hand, `scripts/install/BASE-INSTALL.md` |
| 2 | Packages, root files, units | `just install`, then `just system-apply` |
| 3 | snapper config, repo files, initramfs, GRUB, timers, first snapshot | `just snapper-setup-dry`, then `just snapper-setup` |
| 4 | Boot one snapshot once | by hand, below |
| 5 | Check | `just snapper-check` (PASS or FAIL), `just snapper-status` (the values) |

`just system-apply` skips the root package `snapper/` while there is no snapper config.
`just snapper-setup` installs it. `just check` runs `setup.sh check` through `system.sh check`.

## 1. Subvolumes at install time

Make these subvolumes in the base install (archinstall: custom btrfs layout). B3 of
`scripts/install/BASE-INSTALL.md` checks them.

| Subvolume | Mount point |
|---|---|
| `@` | `/` |
| `@home` | `/home` |
| `@log` | `/var/log` |
| `@pkg` | `/var/cache/pacman/pkg` |
| `@snapshots` | `/.snapshots` |
| `@docker` | `/var/lib/docker` |

- Mount each subvolume by name (`subvol=/@snapshots`), not by ID. `RESTORE.md` replaces `@`
  and needs the names [SNAP-RESTORE].
- Do not enable btrfs quotas. `setup.sh apply` stops if they are on [SNAP-QUOTA].

If the machine already has a root file system without `@snapshots` or `@docker`, make them
first. Mount the top level (`mount -o subvolid=5 /dev/mapper/root /mnt/btrfs-top`) [BTRFS-MOUNT],
run `btrfs subvolume create` for each, and add the fstab lines with the options of the other
btrfs lines. Move the data of a `/var/lib/docker` that is not empty with
`cp -a --reflink=always` while docker is stopped [BTRFS-COPY]. Git commit `a403bdd` has the
full migration steps from Timeshift (stages 0, 1 and 6).

## 3. What `setup.sh apply` does

The script runs each step only when its check fails. Thus you can run it again. Steps S1 to
S3 change nothing, and the script stops before the first change if one of them fails.

| Step | Check | Change |
|---|---|---|
| S1 | `check-base.sh B1 B2 B3 B4` | none: read `BASE-INSTALL.md` |
| S2 | `snapper snap-pac grub-btrfs inotify-tools rsync` installed | none: `just install system` |
| S3 | HOOKS of the repo drop-in = HOOKS of `/etc/mkinitcpio.conf` + `grub-btrfs-overlayfs` | none: see "HOOKS" below |
| S4 | `/etc/snapper/configs/root` exists, `/.snapshots` is `@snapshots` | `umount /.snapshots`, `rmdir`, `snapper -c root create-config /`, delete the nested `.snapshots` subvolume, `mkdir`, `mount /.snapshots` [SNAP-NEW] [SNAP-MOUNT] |
| S5 | `/.snapshots` is `750 root:root` | `chmod 750 /.snapshots` [SNAP-MOUNT] |
| S6 | `root-config.sh check snapper` shows 6 lines `same` | `sudo root-config.sh install snapper` (answer `y`) |
| S7 | `snapper -c root list` works without `sudo` | `snapper -c root set-config ALLOW_USERS=<you> SYNC_ACL=yes` [SNAP-USER] |
| S8 | the initramfs has the `grub-btrfs-overlayfs` hook | `mkinitcpio -P` [SNAP-RO] |
| S9 | `/boot/grub/grub-btrfs.cfg` exists | `grub-mkconfig -o /boot/grub/grub.cfg` [GB-README] |
| S10 | the timers and `grub-btrfsd.service` are enabled and active | `systemctl enable --now` [SNAP-TIMER] [GB-README] |
| S11 | the config has a snapshot | `snapper -c root create -d baseline` |

- S4: `snapper create-config` makes the subvolume `.snapshots` and stops if the path exists
  (`EEXIST` in `Btrfs::createConfig`, snapper 0.13.2). Thus the script removes the mount point
  first, and replaces the nested subvolume with `@snapshots` after.
- S6 comes after S4 and after the packages. `create-config` writes `/etc/snapper/configs/root`,
  and the packages write `/etc/snap-pac.ini` and `/etc/default/grub-btrfs/config`. The repo
  files must replace them, not the other way round.
- S6: `snap-pac.ini` names `linux`, so the snapshots of a kernel update get `important=yes`
  [SNAPPAC-DOC].

### HOOKS

The drop-in `snapper/etc/mkinitcpio.conf.d/grub-btrfs-overlayfs.conf` sets the full `HOOKS=(...)`
line, and it overrides `/etc/mkinitcpio.conf` [mkinitcpio.conf(5)]. The line in the repo is the
line of the machine where it was written, plus `grub-btrfs-overlayfs`. On a new machine the
HOOKS can be different. Then S3 fails and prints the line to use. Change the repo file, read
the diff, and run `just snapper-setup` again.

Later changes of the HOOKS go in the drop-in in the repo. Then run `just snapper-setup` (S6
copies the file) and `sudo mkinitcpio -P`. S8 does not run again, because the old image has the
hook already. A change in `/etc/mkinitcpio.conf` has no effect.

## 4. Boot test of one snapshot

Do this once after `just snapper-setup`, and after a change of the HOOKS or of the kernel
line. The test changes nothing on the disk.

1. Reinstall one small package (for example `sudo pacman -S rsync`), so that a snap-pac pair
   exists. Run `sudo grub-mkconfig -o /boot/grub/grub.cfg` if the newest snapshot is not in
   the menu yet.
2. Run `sudo reboot`. In the GRUB menu, open the snapshots submenu and select the newest entry.
3. Press `e` [GRUB-EDIT]. The `linux` line must have `cryptdevice=UUID=...:root` and
   `rootflags=...subvol="@snapshots/<N>/snapshot"` [GB-SCRIPT]. Press `Esc`, then `Enter`.
4. Type the LUKS password and log in. Run:

```bash
findmnt -o TARGET,SOURCE,FSTYPE /
command grep -o 'subvol=[^ ]*' /proc/cmdline
findmnt -n -o SOURCE /home
```

**Check:** `/` has `FSTYPE` `overlay`. `/proc/cmdline` has `subvol="@snapshots/<N>/snapshot"`.
`/home` is `/dev/mapper/root[/@home]`.

Do not update packages or change files in the snapshot boot. `/home`, `/var/log`,
`/var/lib/docker` and `/.snapshots` are the real subvolumes, and changes to them stay. Run
`sudo reboot` and boot the first entry. Then `findmnt -n -o SOURCE /` prints
`/dev/mapper/root[/@]`.

If the snapshot boot stops (no LUKS prompt, or no root file system), boot the first entry and
write down the last message on the screen. Check the HOOKS (S3) and the kernel line.

## Maintenance: `/.bootbackup`

Each kernel update adds a `_pre` and a `_post` folder of about 120 MB. The Arch Wiki gives no
retention rule [BOOTBACKUP]. Keep the newest 6 folders (3 kernel updates). `just snapper-status`
shows the count. Read the list, then delete:

```bash
sudo find /.bootbackup -mindepth 1 -maxdepth 1 -type d -printf '%f\n' | sort | head -n -6
sudo find /.bootbackup -mindepth 1 -maxdepth 1 -type d -printf '%f\n' | sort | head -n -6 \
  | sed 's|^|/.bootbackup/|' | sudo xargs -r rm -r --
```

`just snapper-status` warns when `/` is 90 % used or more. snapper does not limit the space,
because quotas are off [SNAP-QUOTA].

## Sources

Read on 2026-12-04 for commit `a403bdd`, unless a row says otherwise. Arch Wiki pages read with
`action=raw`.

| Tag | Source |
|---|---|
| SNAP-NEW | Arch Wiki Snapper, "Creating a new configuration"; snapper 0.13.2 `snapper/Btrfs.cc`, `Btrfs::createConfig` (read 2026-12-28) |
| SNAP-TIMER | Arch Wiki Snapper, "Enable/disable" |
| SNAP-USER | Arch Wiki Snapper, "Using Snapper as regular user" (`set-config`, `SYNC_ACL`) |
| SNAP-PAC | Arch Wiki Snapper, "Wrapping pacman transactions in snapshots" |
| SNAP-RO | Arch Wiki Snapper, "Booting into read-only snapshots" |
| SNAP-LAYOUT | Arch Wiki Snapper, "Suggested filesystem layout" |
| SNAP-MOUNT | Arch Wiki Snapper, "Configuration of snapper and mount point" |
| SNAP-RESTORE | Arch Wiki Snapper, "Restoring / to its previous snapshot" |
| SNAP-QUOTA | Arch Wiki Snapper, "Disable quota groups" |
| BTRFS-MOUNT | Arch Wiki Btrfs, "Mounting subvolumes" (`subvolid=5`): https://wiki.archlinux.org/title/Btrfs#Mounting_subvolumes |
| BTRFS-COPY | Arch Wiki Btrfs, "Effect on copying" (`--reflink`, NOCOW): https://wiki.archlinux.org/title/Btrfs#Effect_on_copying |
| BOOTBACKUP | Arch Wiki System backup, "Snapshots and /boot partition": https://wiki.archlinux.org/title/System_backup#Snapshots_and_/boot_partition |
| SNAPPAC-DOC | snap-pac 3.0.1 docs: https://github.com/wesbarnett/snap-pac/blob/3.0.1/docs/source/configuration.rst |
| GB-README | grub-btrfs 4.14 README ("Manual usage", "grub-btrfsd systemd instructions"): https://github.com/Antynea/grub-btrfs/blob/v4.14/README.md |
| GB-SCRIPT | grub-btrfs 4.14 `41_snapshots-btrfs`: https://github.com/Antynea/grub-btrfs/blob/v4.14/41_snapshots-btrfs |
| GB-INITRAMFS | grub-btrfs 4.14 initramfs readme: https://github.com/Antynea/grub-btrfs/blob/v4.14/initramfs/readme.md |
| GRUB-EDIT | GRUB 2.16 manual, "Editing a menu entry" (`info grub`) |

Man pages: `snapper(8)`, `snapper-configs(5)`, `mkinitcpio.conf(5)`, `btrfs-subvolume(8)`,
`fstab(5)`.

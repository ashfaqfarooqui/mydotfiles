# Snapper runbook: move from Timeshift to snapper

You run this runbook by hand. Do the stages in order. Do not go to the next stage until the
**Check** of the stage passes. Each stage has a **Back out** line that undoes it.

Goal: Timeshift takes no snapshot on this machine. It runs from cron, but the cronie service is
off. Replace Timeshift with snapper, with these choices of the user:

- snapper takes snapshots of `/` (subvolume `@`) only. `/home` gets no snapper config.
- `/var/lib/docker` moves to a new subvolume `@docker` before the hourly snapshots start.
- snap-pac takes a pre and a post snapshot for each pacman transaction.
- grub-btrfs shows the snapshots in the GRUB menu.
- Two pacman hooks copy `/boot` into `/.bootbackup` when a kernel changes, because `/boot` is
  vfat and no snapshot contains it.
- Timeshift and cronie go away after the first snapper snapshot works.

Versions on 2026-12-04 (`pacman -Q`, `pacman -Si`):

| snapper | snap-pac | grub-btrfs | inotify-tools | btrfs-progs | docker | grub | mkinitcpio | linux |
|---|---|---|---|---|---|---|---|---|
| 0.13.2-2 | 3.0.1-3 | 4.14-1 | 4.26.291-1 | 7.3-1 | 1:29.10.1-1 | 2:2.16-1 | 42.2-1 | 7.3.6.arch1-2 |

The LUKS partition is `/dev/nvme0n1p2`, opened as `root`. The ESP is
`/dev/nvme0n1p1` on `/boot`.

## Before you start

- Run the commands from `~/mydotfiles` in a terminal (`cd ~/mydotfiles`).
- The interactive shell has aliases for `ls`, `cat`, `du`, `df` and `tr`. The commands use
  `command ls`, `command df` and so on to get the real tools. `sudo` does not use the aliases.
- Do not copy `/etc/default/grub` or `/etc/fstab` into the repository. They hold the LUKS UUID
  and the file system UUID.
- `scripts/snapper/check.sh` prints the state of the migration. It only reads, and it needs
  no `sudo`. The Check blocks use it.
- The tags in `# [...]` comments point to the sources at the end of this file.
- Stage 3 of `scripts/boot/RUNBOOK.md` (docker on demand) comes after stage 1 of this runbook.

| Stage | What | Root changes |
|---|---|---|
| 0 | Preflight | none |
| 1 | `@docker` for `/var/lib/docker` | subvolume, fstab, data move |
| 2 | `@snapshots` and the `root` config | package, subvolume, fstab |
| 3 | Packages and repository configs | packages, `/etc` files |
| 4 | Initramfs, GRUB, timers, first snap-pac pair | initramfs, `grub.cfg`, units |
| 5 | Boot test of one snapshot | none |
| 6 | Remove Timeshift and cronie | packages, `/etc` files |
| 7 | Restore of `/` from a live USB | reference only |

## Stage 0. Preflight

What: read the state of the disk, docker and the repository. Save the docker inventory to
compare with it in stage 1. This stage changes nothing.

```bash
mkdir -p ~/tr03
sudo btrfs subvolume list /                       # [btrfs-subvolume(8)] list
sudo btrfs qgroup show /                          # [SNAP-QUOTA] [btrfs-qgroup(8)] show
findmnt -no UUID /                                # [findmnt(8)]
command grep -n 'subvol' /etc/fstab               # [SNAP-RESTORE] subvol= by name, not subvolid=
command df -h /
sudo btrfs filesystem usage /                     # [btrfs-filesystem(8)] usage
sudo du -sh /var/lib/docker
stat -c '%a %U:%G' /var/lib/docker
command ls -d /.snapshots                         # [SNAP-MOUNT] must not exist
docker info --format '{{.Driver}}'                # [DOCKER-STORE]
docker info --format '{{.DriverStatus}}'          # [DOCKER-STORE] image store
docker ps -a --format '{{.ID}} {{.Names}} {{.Image}}' | sort > ~/tr03/docker-ps-before.txt
docker images --format '{{.ID}} {{.Repository}}:{{.Tag}}' | sort > ~/tr03/docker-images-before.txt
docker volume ls -q | sort > ~/tr03/docker-volumes-before.txt
wc -l ~/tr03/docker-*-before.txt
systemctl is-enabled cronie.service               # [SNAP-TIMER] cron and timers give duplicates
git -C ~/mydotfiles status --short -- snapper scripts
scripts/install/root-config.sh check snapper
scripts/snapper/check.sh > ~/tr03/check-stage0.txt; command cat ~/tr03/check-stage0.txt
```

**Check:** all of these are true. If one is false, stop and find the cause first.

- `btrfs subvolume list /` shows `@`, `@home`, `@log` and `@pkg`. It shows no `@snapshots`, no
  `@docker` and no `timeshift-btrfs` path. Lines that start with `@/` show subvolumes inside
  `@` that systemd makes (for example `@/var/lib/machines`). They are not a problem.
- `btrfs qgroup show /` stops with an error that says that quotas are not enabled. If quotas
  are on, run `sudo btrfs quota disable /` [SNAP-QUOTA].
- `findmnt` prints one UUID. Stages 1 and 2 read it again with the same command.
- The `grep` shows `subvol=/@`, `subvol=/@home`, `subvol=/@pkg` and `subvol=/@log`, and no
  `subvolid=`. Stage 7 needs names, not IDs.
- The free space in `btrfs filesystem usage` is larger than the size of `/var/lib/docker`.
  On 2026-12-04 the disk had 120 GB free (88 % used).
- `stat` prints `710 root:root`. Write down the value if it is different.
- `ls -d /.snapshots` says that the path does not exist.
- The docker driver is `overlay2`. `DriverStatus` does not contain
  `io.containerd.snapshotter.v1`. If the driver is `btrfs`, use branch B of stage 1. If the
  status contains `io.containerd.snapshotter.v1`, stop: the images are in `/var/lib/containerd`,
  and this runbook does not move them.
- cronie is `disabled`. Keep it disabled until stage 6.
- `git status` prints nothing. `root-config.sh check snapper` prints 6 lines `MISSING`.

**Back out:** none. The stage only reads state (and writes files in `~/tr03`).

## Stage 1. Subvolume `@docker` for `/var/lib/docker`

What: make a top-level subvolume `@docker` and move the docker data into it. Then the
snapshots of `@` do not contain the docker images [SNAP-LAYOUT].

Use branch A if the docker driver is `overlay2` (the case on 2026-12-04). Use branch B if the
driver is `btrfs`.

### Branch A: driver `overlay2`

A reflink copy shares the data blocks, so the copy is fast and uses almost no new space
[BTRFS-COPY]. The old folder stays as `/var/lib/docker.old` until stage 6.

```bash
# 1. Stop docker. Stop the socket too, so that no docker command starts the daemon again.
sudo systemctl stop docker.socket docker.service              # [systemctl(1)] stop
findmnt -rn -o TARGET | command grep '^/var/lib/docker' || echo "no mounts below /var/lib/docker"

# 2. Mount the top-level subvolume (ID 5) and make @docker.
sudo mkdir -p /mnt/btrfs-top
sudo mount -o subvolid=5 /dev/mapper/root /mnt/btrfs-top      # [BTRFS-MOUNT] [btrfs(5)] subvolid
sudo btrfs subvolume create /mnt/btrfs-top/@docker            # [btrfs-subvolume(8)] create

# 3. Copy the data with reflinks, then compare the number of entries.
sudo cp -a --reflink=always /var/lib/docker/. /mnt/btrfs-top/@docker/   # [cp(1)] -a, --reflink
sudo find /var/lib/docker | wc -l
sudo find /mnt/btrfs-top/@docker | wc -l

# 4. Move the old folder aside and make an empty mount point.
sudo mv /var/lib/docker /var/lib/docker.old
sudo mkdir /var/lib/docker

# 5. Add the fstab line. It uses the same options as the other btrfs lines.
sudo cp -a /etc/fstab /etc/fstab.bak-tr03-stage1
uuid=$(findmnt -no UUID /)
printf 'UUID=%s\t/var/lib/docker\tbtrfs\trw,relatime,compress=zstd:3,ssd,space_cache=v2,subvol=/@docker\t0 0\n' "$uuid" | sudo tee -a /etc/fstab   # [fstab(5)] [btrfs(5)] subvol
findmnt --verify                                              # [findmnt(8)] --verify
sudo systemctl daemon-reload                                  # [systemd-fstab-generator(8)]
sudo mount /var/lib/docker
sudo umount /mnt/btrfs-top

# 6. Start docker. This works for docker.service and for docker.socket (scripts/boot/RUNBOOK.md).
sudo systemctl start docker.service                           # [systemctl(1)] start
```

If `cp` stops with an error about reflinks, a file has the NOCOW attribute [BTRFS-COPY]. Then
delete the partial copy and the subvolume (`sudo btrfs subvolume delete
/mnt/btrfs-top/@docker`), make the subvolume again, and copy with `--reflink=auto`. That copy
uses new space for the NOCOW files.

`systemctl start` does not change what starts at boot. At boot, systemd mounts the fstab line
before it starts docker. The fstab mounts come before `local-fs.target` [systemd.special(7)],
and each service starts after `sysinit.target` by default [systemd.service(5)] [bootup(7)].

### Branch B: driver `btrfs`

The `btrfs` driver keeps each image layer and each container as a btrfs subvolume or snapshot
in `/var/lib/docker/btrfs/subvolumes/` [DOCKER-BTRFS]. `cp` makes plain folders from them, and
the driver cannot use plain folders. Thus do not copy the layers. Save the images, copy only
the volumes, and load the images again.

```bash
docker images --format '{{.Repository}}:{{.Tag}}' | command grep -v '<none>' > ~/tr03/images.txt
docker save -o ~/tr03/images.tar $(command cat ~/tr03/images.txt)   # [DOCKER-SAVE]
sudo systemctl stop docker.socket docker.service
sudo mkdir -p /mnt/btrfs-top
sudo mount -o subvolid=5 /dev/mapper/root /mnt/btrfs-top
sudo btrfs subvolume create /mnt/btrfs-top/@docker
sudo cp -a --reflink=always /var/lib/docker/volumes /mnt/btrfs-top/@docker/
sudo mv /var/lib/docker /var/lib/docker.old
sudo mkdir /var/lib/docker
# Then do steps 5 and 6 of branch A (fstab line, mount, umount, start).
docker load -i ~/tr03/images.tar                               # [DOCKER-LOAD]
```

Branch B loses the containers and their writable layers. Make the containers again from their
compose files or `docker run` commands. The named volumes stay.

**Check:**

```bash
findmnt -n -o SOURCE /var/lib/docker
stat -c '%a %U:%G' /var/lib/docker
docker info --format '{{.Driver}} {{.DockerRootDir}}'
docker ps -a --format '{{.ID}} {{.Names}} {{.Image}}' | sort | diff ~/tr03/docker-ps-before.txt -
docker images --format '{{.ID}} {{.Repository}}:{{.Tag}}' | sort | diff ~/tr03/docker-images-before.txt -
docker volume ls -q | sort | diff ~/tr03/docker-volumes-before.txt -
```

- `findmnt` prints `/dev/mapper/root[/@docker]`.
- `stat` prints the same value as in stage 0 (`710 root:root`). If not, set it with
  `sudo chmod 710 /var/lib/docker`.
- `docker info` prints `overlay2 /var/lib/docker` (branch B: `btrfs /var/lib/docker`).
- The three `diff` commands print nothing. In branch B, only the `docker ps` diff can show
  lines, for the containers that you must make again.
- In branch A, the two `find | wc -l` numbers of step 3 are the same.

**Back out:**

```bash
sudo systemctl stop docker.socket docker.service
sudo umount /var/lib/docker
sudo cp -a /etc/fstab.bak-tr03-stage1 /etc/fstab
sudo systemctl daemon-reload
sudo rmdir /var/lib/docker
sudo mv /var/lib/docker.old /var/lib/docker
sudo systemctl start docker.service
sudo mount -o subvolid=5 /dev/mapper/root /mnt/btrfs-top
sudo btrfs subvolume delete /mnt/btrfs-top/@docker
sudo umount /mnt/btrfs-top
```

## Stage 2. Subvolume `@snapshots` and the `root` config

What: install snapper and make the config `root` for `/`. Then replace the nested
`/.snapshots` subvolume with the top-level subvolume `@snapshots`. The snapshots then stay
outside `@`, so a restore of `@` does not delete them [SNAP-MOUNT].

```bash
sudo pacman -S snapper                                        # [SNAP-INSTALL]
sudo snapper -c root create-config /                          # [SNAP-NEW] [snapper(8)] create-config
sudo btrfs subvolume delete /.snapshots                       # [SNAP-MOUNT]
sudo mkdir /.snapshots                                        # [SNAP-MOUNT]
sudo mkdir -p /mnt/btrfs-top
sudo mount -o subvolid=5 /dev/mapper/root /mnt/btrfs-top      # [BTRFS-MOUNT]
sudo btrfs subvolume create /mnt/btrfs-top/@snapshots         # [btrfs-subvolume(8)] create
sudo umount /mnt/btrfs-top
sudo cp -a /etc/fstab /etc/fstab.bak-tr03-stage2
uuid=$(findmnt -no UUID /)
printf 'UUID=%s\t/.snapshots\tbtrfs\trw,relatime,compress=zstd:3,ssd,space_cache=v2,subvol=/@snapshots\t0 0\n' "$uuid" | sudo tee -a /etc/fstab   # [SNAP-MOUNT] [fstab(5)]
findmnt --verify                                              # [findmnt(8)] --verify
sudo systemctl daemon-reload                                  # [systemd-fstab-generator(8)]
sudo mount -a                                                 # [SNAP-MOUNT]
sudo chmod 750 /.snapshots                                    # [SNAP-MOUNT] 750
sudo snapper -c root create -d 'tr03 baseline'                # [snapper(8)] create
```

Do not enable a timer yet. cronie does not run, so snapper takes no timeline snapshot now.

**Check:**

```bash
findmnt -n -o SOURCE /.snapshots
stat -c '%a %U:%G' /.snapshots
sudo snapper list-configs                                     # [SNAP-LIST]
sudo snapper -c root list                                     # [SNAP-LIST]
sudo btrfs subvolume list / | command grep '@snapshots'
```

- `findmnt` prints `/dev/mapper/root[/@snapshots]`.
- `stat` prints `750 root:root`.
- `list-configs` shows the config `root` for the subvolume `/`.
- `snapper -c root list` shows snapshot 0 (`current`) and snapshot 1 of type `single` with the
  description `tr03 baseline`.
- `btrfs subvolume list` shows `@snapshots` and `@snapshots/1/snapshot`. If it shows
  `@/.snapshots`, the nested subvolume is still there: do the `delete` step again.

**Back out:**

```bash
sudo umount /.snapshots
sudo cp -a /etc/fstab.bak-tr03-stage2 /etc/fstab
sudo systemctl daemon-reload
sudo mount -o subvolid=5 /dev/mapper/root /mnt/btrfs-top
sudo btrfs subvolume delete -R /mnt/btrfs-top/@snapshots      # [btrfs-subvolume(8)] -R
sudo umount /mnt/btrfs-top
sudo rmdir /.snapshots
sudo rm /etc/snapper/configs/root
sudo sed -i 's/^SNAPPER_CONFIGS=.*/SNAPPER_CONFIGS=""/' /etc/conf.d/snapper   # [SNAP-NEW]
sudo pacman -Rns snapper
```

## Stage 3. Packages and the repository configs

What: install snap-pac, grub-btrfs and inotify-tools. Then install the files of the repository
package `snapper/` over the packaged files.

The order is important. `snapper create-config` (stage 2) writes `/etc/snapper/configs/root`.
`pacman -S snap-pac grub-btrfs` writes `/etc/snap-pac.ini` and `/etc/default/grub-btrfs/config`.
The repository files must come after these commands, or the packaged files replace them. The
mkinitcpio drop-in names the hook `grub-btrfs-overlayfs`, so install grub-btrfs before the
drop-in.

```bash
sudo pacman -S snap-pac grub-btrfs inotify-tools              # [SNAP-PAC] [GB-README] daemon needs inotify-tools
sudo pacman -D --asexplicit rsync                             # [pacman(8)] -D --asexplicit
scripts/install/root-config.sh check snapper
sudo scripts/install/root-config.sh install snapper           # answer y
sudo snapper -c root set-config ALLOW_USERS=ashfaqf SYNC_ACL=yes   # [SNAP-USER] [snapper-configs(5)]
scripts/install/root-config.sh check snapper
diff <(sudo snapper --csvout --no-headers --separator '=' -c root get-config | sort) \
     <(command grep -E '^[A-Z_]+=' snapper/etc/snapper/configs/root | command tr -d '"' | sort)   # [snapper(8)] get-config, --csvout
```

- The transaction that installs snap-pac can print a snap-pac message about the post snapshot.
  No pre snapshot exists for that transaction. Stage 4 checks snap-pac with a new transaction.
- `rsync` was only a dependency of timeshift. The two `/.bootbackup` hooks need it. Without
  `--asexplicit`, `pacman -Rns timeshift` in stage 6 removes rsync too [pacman(8)] `-s`.
- `set-config` gives the same values as the file. snapperd then knows them, and snapper sets
  the ACL of `/.snapshots` for the user [SNAP-USER].

**Check:**

- The first `root-config.sh check` shows `DIFF` for `/etc/snap-pac.ini`,
  `/etc/default/grub-btrfs/config` and `/etc/snapper/configs/root`, and `MISSING` for the two
  hooks and the drop-in.
- The second `root-config.sh check` shows 6 lines `same`. If `/etc/snapper/configs/root` shows
  `DIFF`, read `sudo diff /etc/snapper/configs/root snapper/etc/snapper/configs/root`.
  `set-config` can change the format of the file. A difference in a value is a problem.
- The `diff` of `get-config` with the repository file prints nothing.
- `snapper -c root list` works without `sudo`.
- `pacman -Qi rsync | command grep 'Install Reason'` prints `Explicitly installed`.

**Back out:** the repository files replace whole files. A reinstall leaves a changed config file
in place [pacman(8)] (section HANDLING CONFIG FILES). Thus delete the files first, then reinstall the
packages, so that pacman writes the packaged files again. Then delete the files that no package
owns:

```bash
sudo rm /etc/snap-pac.ini /etc/default/grub-btrfs/config
sudo pacman -S snap-pac grub-btrfs
sudo rm /etc/pacman.d/hooks/04-bootbackup_pre.hook /etc/pacman.d/hooks/95-bootbackup_post.hook
sudo rm /etc/mkinitcpio.conf.d/grub-btrfs-overlayfs.conf
sudo pacman -Rns snap-pac grub-btrfs inotify-tools            # only to remove the packages too
```

Reinstalling snapper does not write `/etc/snapper/configs/root`. To get the default values back,
copy `/usr/share/snapper/config-templates/default` to it [SNAP-NEW].

## Stage 4. Initramfs, GRUB, timers and the first snap-pac pair

What: build the initramfs with the overlayfs hook, add the snapshot menu to GRUB and start the
timers and the grub-btrfs daemon. Then reinstall the installed kernel package from the cache.
This transaction is a test: it makes a snap-pac pair and two `/.bootbackup` folders.

```bash
sudo mkinitcpio -P                                            # [SNAP-RO] [mkinitcpio(8)] -P
sudo grub-mkconfig -o /boot/grub/grub.cfg                     # [GB-README] manual usage
sudo systemctl enable --now snapper-timeline.timer snapper-cleanup.timer   # [SNAP-TIMER]
sudo systemctl enable --now grub-btrfsd.service               # [GB-README] grub-btrfsd systemd
sudo pacman -U "/var/cache/pacman/pkg/linux-$(pacman -Q linux | cut -d' ' -f2)-x86_64.pkg.tar.zst"   # [alpm-hooks(5)] reinstall = Upgrade
```

- `mkinitcpio -P` prints `Running build hook: [grub-btrfs-overlayfs]` for the image.
- `pacman -U` with the file from the cache installs the same version again. It is not a partial
  upgrade. A reinstall counts as `Upgrade` for the hooks [alpm-hooks(5)]. If the file is not in
  the cache, wait for the next kernel update and do the snap-pac and `/.bootbackup` checks
  after it.
- The drop-in `/etc/mkinitcpio.conf.d/grub-btrfs-overlayfs.conf` sets the full `HOOKS=(...)`
  line, and it overrides `/etc/mkinitcpio.conf` [mkinitcpio.conf(5)]. If you change the HOOKS
  later, change them in the drop-in, in the repository file
  `snapper/etc/mkinitcpio.conf.d/grub-btrfs-overlayfs.conf`. A change in `/etc/mkinitcpio.conf`
  has no effect.

**Check:**

```bash
snapper -c root list | tail -n 3
scripts/snapper/check.sh
command grep -c 'snapshots' /boot/grub/grub.cfg
command grep -m 1 -E '^[[:space:]]*linux' /boot/grub/grub-btrfs.cfg
```

- `snapper list` shows a `pre` snapshot with the description `pacman -U ...` and a `post`
  snapshot with the description `linux`. The userdata column has `important=yes`
  [SNAPPAC-DOC], because `snap-pac.ini` names `linux`.
- `check.sh`, section `units`: both timers and `grub-btrfsd.service` are `enabled` and `active`.
- `check.sh`, section `/.bootbackup`: 2 folders. The newest ends in `_post`.
- `check.sh`, section `mkinitcpio HOOKS`: `MATCH`, and the initramfs has the hook: `yes`.
- `check.sh`, section `grub-btrfs menu entries`: the three numbers are the same and larger
  than 0. Each snapshot entry has `cryptdevice=` and a `subvol="@snapshots/...` value.
- `grep -c 'snapshots' /boot/grub/grub.cfg` prints 1 or more. `grub.cfg` loads the entries
  from `/boot/grub/grub-btrfs.cfg`.
- The `linux` line has `cryptdevice=UUID=...:root` and
  `rootflags=rw,relatime,compress=zstd:3,ssd,space_cache=v2,subvol="@snapshots/<N>/snapshot"`.
  grub-btrfs copies `GRUB_CMDLINE_LINUX` into each entry, and it reads the other root options
  from the `/etc/fstab` of the snapshot [GB-SCRIPT].

**Back out:**

```bash
sudo systemctl disable --now snapper-timeline.timer snapper-cleanup.timer grub-btrfsd.service
sudo rm /etc/mkinitcpio.conf.d/grub-btrfs-overlayfs.conf
sudo mkinitcpio -P
sudo pacman -Rns grub-btrfs                                   # removes /etc/grub.d/41_snapshots-btrfs
sudo grub-mkconfig -o /boot/grub/grub.cfg
```

## Stage 5. Boot test of one snapshot

What: boot one snapshot entry once, and make sure that it starts. Then boot the normal entry.
The overlayfs hook keeps all changes of the snapshot boot in RAM [SNAP-RO] [GB-INITRAMFS].

1. Run `sudo reboot`.
2. In the GRUB menu, open the snapshots submenu. Select the newest entry (the `post` snapshot
   of stage 4).
3. Press `e` to open the entry editor [GRUB-EDIT]. Read the `linux` line. It must have
   `cryptdevice=UUID=...:root` and `rootflags=...subvol="@snapshots/<N>/snapshot"`.
4. Press `Esc` to go back to the menu without changes. Then press `Enter` to boot the entry.
5. Type the LUKS password and log in.

Run in the snapshot boot:

```bash
findmnt -o TARGET,SOURCE,FSTYPE /
command grep -o 'subvol=[^ ]*' /proc/cmdline
findmnt -n -o SOURCE /home
```

Do not update packages or change files in the snapshot boot. `/home`, `/var/log`, `/var/lib/docker`
and `/.snapshots` are the real subvolumes, and changes to them stay. Then run `sudo reboot` and
boot the normal entry (the first entry of the menu).

**Check:**

- In the snapshot boot, `findmnt /` shows `FSTYPE` `overlay`.
- `/proc/cmdline` has `subvol="@snapshots/<N>/snapshot"`, with the number of step 2.
- `/home` comes from `/dev/mapper/root[/@home]`.
- After the reboot into the normal entry, `findmnt -n -o SOURCE /` prints
  `/dev/mapper/root[/@]`.

If the snapshot boot stops (no LUKS prompt, or no root file system), reboot into the normal
entry. Write down the last message on the screen. Do not do stage 6.

**Back out:** none. The test changes nothing on the disk. Reboot into the normal entry.

## Stage 6. Remove Timeshift and cronie

What: remove Timeshift and cronie and their files. Do this stage only after stages 4 and 5
pass. Remove cronie too. Cron and the snapper timers together can make two sets of timeline
snapshots [SNAP-TIMER]. Only timeshift requires cronie (`pacman -Qi cronie`, 2026-12-04).

```bash
pacman -Rs --print timeshift                                  # [pacman(8)] -p, --print
sudo pacman -Rns timeshift                                    # [pacman(8)] -R -n -s
pacman -Q cronie && sudo pacman -Rns cronie
pacman -Qo /etc/cron.d/timeshift-hourly
sudo rm /etc/cron.d/timeshift-hourly
sudo rm -r /etc/timeshift
```

- Read the `--print` list before you remove. On 2026-12-04 it was: timeshift, xapp,
  xapp-symbolic-icons, python-setproctitle, libgnomekbd, libxklavier, cronie, run-parts and
  rsync. After stage 3 it must not contain rsync. If it contains rsync, stop and do
  `sudo pacman -D --asexplicit rsync`.
- `-s` removes cronie with timeshift if cronie is only a dependency. Then `pacman -Q cronie`
  fails, and the line does nothing more.
- `pacman -Qo /etc/cron.d/timeshift-hourly` must say that no package owns the file. Timeshift
  made it, and pacman does not remove it.

**Check:**

```bash
scripts/snapper/check.sh
```

- Section `packages`: timeshift and cronie are `not installed`. rsync shows a version.
- Section `units`: `cronie.service` is `not-found`. The timers and `grub-btrfsd.service` are
  `active`.
- Section `leftovers`: `/etc/timeshift` and `/etc/cron.d/timeshift-hourly` are `absent`.
- Section `snapper -c root list`: on the next day, `timeline` snapshots are in the list.

**Back out:** `sudo pacman -S timeshift` installs Timeshift and cronie again, with the default
settings. The old settings are gone. Timeshift took no snapshot on this machine (the cronie
service was off), so you lose no snapshot.

### One week later

Delete `/var/lib/docker.old` and the baseline snapshot after one week of normal use, not
before. The snapshots of `@` that contain `docker.old` keep its blocks until the cleanup
deletes these snapshots.

```bash
sudo rm -r /var/lib/docker.old                                # branch A
snapper -c root list | head -n 4                              # snapshot 1 must be 'tr03 baseline'
sudo snapper -c root delete 1                                 # [snapper(8)] delete
```

In branch B of stage 1, `docker.old` holds btrfs subvolumes. Delete them first: list them with
`sudo btrfs subvolume list / | command grep 'var/lib/docker.old/'`, and delete each path with
`sudo btrfs subvolume delete /<path without the leading @/>`. Then run the `rm -r`.

**Check:** `scripts/snapper/check.sh` shows `/var/lib/docker.old` as `absent`, and
`snapper -c root list` has no snapshot 1.

**Back out:** none. Older snapshots of `@` still hold `docker.old` until they expire.

### Maintenance: `/.bootbackup`

Each kernel update adds a `_pre` and a `_post` folder of about 120 MB. The Arch Wiki gives no
retention rule [BOOTBACKUP]. Keep the newest 6 folders (3 kernel updates). The folder names
sort by date.

```bash
sudo find /.bootbackup -mindepth 1 -maxdepth 1 -type d -printf '%f\n' | sort | head -n -6
```

Read the list. Then delete these folders:

```bash
sudo find /.bootbackup -mindepth 1 -maxdepth 1 -type d -printf '%f\n' | sort | head -n -6 \
  | sed 's|^|/.bootbackup/|' | sudo xargs -r rm -r --
```

If you change the HOOKS of mkinitcpio, change them in the drop-in (see stage 4).

## Stage 7. Restore `/` from a live USB (reference, do not run now)

What: replace `@` with a read-write copy of one snapshot, then put the matching kernel back on
`/boot`. Use this when `/` does not boot or an update broke it [SNAP-RESTORE].

The layout of this runbook is not for `snapper rollback`. The Arch Wiki says that the suggested
layout is "intended not to be used with snapper rollback" [SNAP-LAYOUT]. Use this manual
procedure.

`/boot` is not in the snapshots. After a kernel update, `/boot` has the new kernel, but the
snapshot has the modules of the old kernel. Thus copy back the `/.bootbackup` folder whose
kernel is the kernel of the snapshot.

The hook `04-bootbackup_pre.hook` runs before the snap-pac pre hook (`05-snap-pac-pre.hook`),
because pacman runs hooks in the alphabetical order of their names [alpm-hooks(5)]. Thus the pre
snapshot of a kernel update contains the `_pre` folder of the same update. The steps below take
the folder from the new `@`, which is the copy of the snapshot. If the snapshot has no matching
folder, take it from `@.broken`. The current `@` (later `@.broken`) contains all folders. A
snapshot from before this rename has no `_pre` folder of its own update.

Boot the Arch Linux live USB. Then:

```bash
cryptsetup open /dev/nvme0n1p2 root                           # [cryptsetup-open(8)]
mkdir -p /mnt/top /mnt/new
mount -o subvolid=5 /dev/mapper/root /mnt/top                 # [SNAP-RESTORE] [BTRFS-MOUNT]

# Find the snapshot number. The dates in info.xml are UTC.
grep -r -e '<date>' -e '<description>' /mnt/top/@snapshots/*/info.xml   # [SNAP-RESTORE]
N=<number>

mv /mnt/top/@ /mnt/top/@.broken                               # [SNAP-RESTORE]
btrfs subvolume snapshot /mnt/top/@snapshots/$N/snapshot /mnt/top/@   # [SNAP-RESTORE] [btrfs-subvolume(8)] snapshot

mount -o subvol=/@ /dev/mapper/root /mnt/new                  # [btrfs(5)] subvol
mount /dev/nvme0n1p1 /mnt/new/boot

# Find the /.bootbackup folder with the same kernel as the snapshot.
ls /mnt/new/usr/lib/modules
K=<the version from ls>
# First try the folders in the snapshot. If none matches, use /mnt/top/@.broken/.bootbackup.
for d in /mnt/new/.bootbackup/*/ /mnt/top/@.broken/.bootbackup/*/; do
  cmp -s "/mnt/new/usr/lib/modules/$K/vmlinuz" "$d/vmlinuz-linux" && echo "match: $d"
done
B=<the newest folder with "match">

cp "$B/vmlinuz-linux" "$B/initramfs-linux.img" "$B/amd-ucode.img" /mnt/new/boot/
arch-chroot /mnt/new mkinitcpio -P                            # [SNAP-RESTORE] [arch-chroot(8)] [mkinitcpio(8)]
umount /mnt/new/boot /mnt/new /mnt/top
reboot
```

- The fstab and the kernel line use `subvol=/@` by name. Thus no change is necessary after the
  restore [SNAP-RESTORE].
- The new `@` has an empty `/.snapshots`. At boot, the fstab line mounts `@snapshots` on it, and
  all snapshots are there.
- The restore copies only the kernel, the initramfs and the microcode. `grub/` and `EFI/` on
  `/boot` do not depend on the kernel.
- If no folder shows `match`, the kernel on `/boot` can already be the kernel of the snapshot.
  Compare with `cmp /mnt/new/usr/lib/modules/$K/vmlinuz /mnt/new/boot/vmlinuz-linux`.

**Check:** after the reboot, `uname -r` prints the version `K`, and
`findmnt -n -o SOURCE /` prints `/dev/mapper/root[/@]`. `snapper -c root list` shows all
snapshots.

**Back out:** boot the live USB again, open LUKS, mount the top level on `/mnt/top`, then
`mv /mnt/top/@ /mnt/top/@.restored` and `mv /mnt/top/@.broken /mnt/top/@`. Copy the newest
`/.bootbackup` folder of `@` back to `/boot` as above.

When the restored system works, delete the old root:
`btrfs subvolume delete -R /mnt/top/@.broken` (from the live USB, or with the top level mounted)
[SNAP-RESTORE].

## Sources

Read on 2026-12-04. Arch Wiki pages read with `action=raw`.

| Tag | Source |
|---|---|
| SNAP-INSTALL | Arch Wiki Snapper, "Installation": https://wiki.archlinux.org/title/Snapper#Installation |
| SNAP-NEW | Arch Wiki Snapper, "Creating a new configuration" |
| SNAP-TIMER | Arch Wiki Snapper, "Enable/disable" (timers; cron and timers give duplicates) |
| SNAP-LIST | Arch Wiki Snapper, "List configurations", "List snapshots" |
| SNAP-USER | Arch Wiki Snapper, "Using Snapper as regular user" (`set-config`, `SYNC_ACL`) |
| SNAP-PAC | Arch Wiki Snapper, "Wrapping pacman transactions in snapshots" |
| SNAP-RO | Arch Wiki Snapper, "Booting into read-only snapshots" |
| SNAP-LAYOUT | Arch Wiki Snapper, "Suggested filesystem layout" |
| SNAP-MOUNT | Arch Wiki Snapper, "Configuration of snapper and mount point" |
| SNAP-RESTORE | Arch Wiki Snapper, "Restoring / to its previous snapshot" |
| SNAP-QUOTA | Arch Wiki Snapper, "Disable quota groups" |
| BTRFS-MOUNT | Arch Wiki Btrfs, "Creating a subvolume", "Mounting subvolumes" (`subvolid=5`): https://wiki.archlinux.org/title/Btrfs#Mounting_subvolumes |
| BTRFS-COPY | Arch Wiki Btrfs, "Effect on copying" (`--reflink`, NOCOW): https://wiki.archlinux.org/title/Btrfs#Effect_on_copying |
| DOCKER-STORE | Arch Wiki Docker, "Storage driver", "Images location": https://wiki.archlinux.org/title/Docker#Images_location |
| DOCKER-BTRFS | Docker docs, btrfs storage driver: https://docs.docker.com/engine/storage/drivers/btrfs-driver/ |
| DOCKER-SAVE | https://docs.docker.com/reference/cli/docker/image/save/ |
| DOCKER-LOAD | https://docs.docker.com/reference/cli/docker/image/load/ |
| BOOTBACKUP | Arch Wiki System backup, "Snapshots and /boot partition": https://wiki.archlinux.org/title/System_backup#Snapshots_and_/boot_partition |
| SNAPPAC-DOC | snap-pac 3.0.1 docs: https://github.com/wesbarnett/snap-pac/blob/3.0.1/docs/source/configuration.rst |
| GB-README | grub-btrfs 4.14 README ("Manual usage", "grub-btrfsd systemd instructions"): https://github.com/Antynea/grub-btrfs/blob/v4.14/README.md |
| GB-SCRIPT | grub-btrfs 4.14 `41_snapshots-btrfs`, `kernel_parameters` and `detect_rootflags`: https://github.com/Antynea/grub-btrfs/blob/v4.14/41_snapshots-btrfs |
| GB-INITRAMFS | grub-btrfs 4.14 initramfs readme: https://github.com/Antynea/grub-btrfs/blob/v4.14/initramfs/readme.md |
| GRUB-EDIT | GRUB 2.16 manual, "Editing a menu entry" (`info grub`) |

Man pages (installed versions): `btrfs-subvolume(8)`, `btrfs-qgroup(8)`, `btrfs-filesystem(8)`,
`btrfs(5)` (`subvol=`, `subvolid=`), `cp(1)`, `findmnt(8)`, `fstab(5)`, `systemctl(1)`,
`systemd-fstab-generator(8)`, `systemd.special(7)`, `systemd.service(5)`, `bootup(7)`, `pacman(8)`, `alpm-hooks(5)`, `snapper(8)`,
`snapper-configs(5)`, `mkinitcpio(8)`, `mkinitcpio.conf(5)`, `cryptsetup-open(8)`. The
`arch-chroot(8)` page: https://man.archlinux.org/man/arch-chroot.8.

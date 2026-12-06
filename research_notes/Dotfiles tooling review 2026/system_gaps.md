Status: complete

# System gaps: Snapper migration facts and open system questions (2026-12-04)

Sources: [Arch Wiki Snapper](https://wiki.archlinux.org/title/Snapper) (AWS), [grub-btrfs README](https://github.com/Antynea/grub-btrfs) (GBR), [grub-btrfs initramfs readme](https://github.com/Antynea/grub-btrfs/blob/master/initramfs/readme.md) (GBI), [grub-btrfs config](https://github.com/Antynea/grub-btrfs/blob/master/config) (GBC), [snapper-configs(5)](https://man.archlinux.org/man/snapper-configs.5) (SC), [snap-pac docs](https://wesbarnett.github.io/snap-pac/configuration.html) (SPD), [Arch Wiki System backup](https://wiki.archlinux.org/title/System_backup#Snapshots_and_/boot_partition) (ASB), [Arch Wiki Timeshift](https://wiki.archlinux.org/title/Timeshift) (ATS). Items marked INFERENCE are mine, not stated by a source. Local checks were read-only.

Versions (pacman repo, `pacman -Si`): snapper 0.13.2-2 (upstream release v0.13.2, 2026-09-07), snap-pac 3.0.1-3, grub-btrfs 4.14-1 (upstream v4.14, 2025-09-17; its config file on master is dated 2026-08-24).

## Local facts checked

- /boot holds vmlinuz-linux, initramfs-linux.img, amd-ucode.img and grub/ on vfat, outside btrfs.
- Kernel cmdline: `root=UUID=... rw rootflags=subvol=@ cryptdevice=UUID=...:root rootfstype=btrfs`. HOOKS are `base udev autodetect microcode modconf kms keyboard keymap consolefont block encrypt filesystems fsck` (/etc/mkinitcpio.conf line 55). This is a busybox initramfs (no `systemd`, no `sd-encrypt`), so grub-btrfs-overlayfs is compatible (AWS, "Booting into read-only snapshots").
- linux-lts is not installed. snapper, snap-pac, grub-btrfs are not installed.
- Timeshift: /etc/timeshift/default.json and timeshift.json exist; /etc/cron.d/timeshift-hourly exists; cronie is disabled; `pacman -Qi cronie` shows Required By: timeshift only.

## Part A. Snapper migration facts

### A1. Layout, create-config, timers, rollback

1. Recommended layout (AWS, "Suggested filesystem layout"): subvolumes `@` -> `/`, `@home` -> `/home`, `@snapshots` -> `/.snapshots`, `@var_log` -> `/var/log`. Your layout already has `@`, `@home`, `@log`, `@pkg`; only `@snapshots` is missing. Why: snapshots live outside `@`, so `@` can be replaced or deleted without losing the snapshots, and a restore of `@` leaves `/home` and logs untouched (AWS).
2. The wiki states this layout is "intended not to be used with `snapper rollback`"; it is for a manual restore from a live USB, or for the AUR tool snapper-rollback (`/etc/snapper-rollback.conf`) (AWS, "Restoring / to its previous snapshot"). Plan for the manual restore, not `snapper rollback`.
3. Subvolume setup order for `/` (AWS, "Configuration of snapper and mount point"):
   - `umount /.snapshots; rm -r /.snapshots` (only if it exists).
   - `snapper -c root create-config /`. This creates /etc/snapper/configs/root, a nested subvolume `/.snapshots`, and adds `root` to `SNAPPER_CONFIGS` in /etc/conf.d/snapper (AWS, "Creating a new configuration").
   - `btrfs subvolume delete /.snapshots`, then `mkdir /.snapshots`.
   - Create the top-level `@snapshots` subvolume (mount the top level with subvolid=5, `btrfs subvolume create @snapshots`). The wiki does not show this create step; it is standard btrfs-progs. Add an fstab line for `/.snapshots` with `subvol=@snapshots` on the same `/dev/mapper/root` as the other lines, then `mount -a`.
   - `chmod 750 /.snapshots` (AWS says 750).
   - Check: `snapper -c root list` works; `snapper -c root create -d test` produces /.snapshots/1/snapshot as a subvolume of @snapshots.
4. Timeline (AWS, "Automatic timeline snapshots"): with no cron daemon use `snapper-timeline.timer` (hourly snapshots) and `snapper-cleanup.timer` (daily cleanup); enable both. If cronie runs as well, snapshots are duplicated (AWS note), another reason to remove cronie. `snapper-boot.timer` optionally snapshots at boot (AWS, "Snapshots on boot").
5. Config keys (all from SC; the wiki example sets the same keys):
   - `TIMELINE_CREATE`, `TIMELINE_CLEANUP` (default "no" in the man page; set both to "yes" explicitly), `TIMELINE_MIN_AGE` (default 3600).
   - `TIMELINE_LIMIT_HOURLY/DAILY/WEEKLY/MONTHLY/QUARTERLY/YEARLY` (man defaults 10/10/0/10/0/10). The wiki warns that many snapshots on a busy `/` cause slowdowns and suggests e.g. hourly 5, daily 7, monthly/yearly 0 (AWS, "Set snapshot limits", "Preventing slowdowns").
   - `NUMBER_CLEANUP`, `NUMBER_LIMIT` (default 50), `NUMBER_LIMIT_IMPORTANT` (default 10): these govern pre/post snapshots from snap-pac and need `NUMBER_CLEANUP="yes"` to take effect (default "no").
   - `QGROUP`, `SPACE_LIMIT` (0.5), `FREE_LIMIT` (0.2): space-aware cleanup needs btrfs quotas; the wiki reports quota groups cause big slowdowns, check with `btrfs qgroup show /`, disable with `btrfs quota disable /` (AWS, "Disable quota groups"). Use count limits, not qgroups.
   - `ALLOW_USERS` and `SYNC_ACL` let a normal user run snapper (AWS, "Using Snapper as regular user").
   - `/etc/updatedb.conf` should have `PRUNENAMES = ".snapshots"` if mlocate/plocate is installed (AWS, "updatedb").
6. Suggested starting values for this laptop (INFERENCE from the above): root config with `TIMELINE_LIMIT_HOURLY=5`, `DAILY=7`, `WEEKLY=2`, `MONTHLY=0`, `YEARLY=0`, `NUMBER_CLEANUP=yes`, `NUMBER_LIMIT=10`, `NUMBER_LIMIT_IMPORTANT=5`, `TIMELINE_MIN_AGE=1800`. Hourly snapshots on `/` are cheap only while `/` stays small; `@log` and `@pkg` are already separate, as the wiki advises (AWS, "Preventing slowdowns").
7. Rollback of `/` from a live USB (AWS, "Restoring / to its previous snapshot"):
   - Mount top level (no `subvol=`), find the number: `grep -r '<date>' /mnt/@snapshots/*/info.xml` (UTC times).
   - Move `@` away (`mv /mnt/@ /mnt/@.broken`) or `btrfs subvolume delete -R /mnt/@`.
   - `btrfs subvolume snapshot /mnt/@snapshots/<N>/snapshot /mnt/@` (makes a read-write copy of the read-only snapshot).
   - Fix fstab/bootloader only if they use subvolid. Yours uses `rootflags=subvol=@` (by name), so nothing to change. Confirm fstab uses `subvol=` and not `subvolid=`.
   - Unmount, mount `@` on /mnt and the vfat /boot on /mnt/boot, arch-chroot, regenerate initramfs (`mkinitcpio -P`), reboot.
   - Because the new `@` is a fresh snapshot copy, `/.snapshots` is empty inside it; the real snapshots stay in `@snapshots`, mounted by fstab. This is why the layout needs no snapper changes after a restore (AWS).
8. Pacman database `/var/lib/pacman` must stay on `@` (AWS, tip under "Suggested filesystem layout"). Nested subvolumes are not included in a snapshot of `@` (AWS note), and deleting `@` with children needs `-R` (AWS).

### A2. snap-pac

1. snap-pac installs pacman hooks that run snapper pre and post snapshots around every pacman transaction (snap-pac README: https://github.com/wesbarnett/snap-pac). By default only the snapper config named `root` is snapshotted; the `root` config must exist (SPD).
2. Config file: /etc/snap-pac.ini (Python ini; one section per snapper config; `[DEFAULT]` allowed). Keys: `desc_limit` (72), `important_packages`, `important_commands`, `pre_description`, `post_description`, `snapshot` (True for `root`, False otherwise), `userdata` (SPD).
3. Labelling: pre description = the parent command that called the hook (e.g. `pacman -Syu`); post description = the space-separated packages installed, upgraded or removed; snapshot type is `pre`/`post` and cleanup algorithm `number` (SPD defaults; the `number` algorithm is INFERENCE from snap-pac behaviour, check with `snapper -c root list` after the first update). `important=yes` userdata is added when a listed package or command is involved, e.g. `important_packages = ["linux", "linux-lts"]` (SPD). Those snapshots are then kept by `NUMBER_LIMIT_IMPORTANT` (SC).
4. Skip once: `sudo SNAP_PAC_SKIP=y pacman -Syu` (SPD, "Environment Variables").
5. Home: add `[home]` with `snapshot = True` only after a `home` snapper config exists (SPD example).

### A3. grub-btrfs

1. What it does: adds a snapshots submenu to GRUB; detects snapper/timeshift/yabsnap type, tag and description; detects a separate /boot automatically; lists kernel, initramfs and microcode found in the snapshot's /boot or on the separate boot partition (GBR, "What features").
2. Config: /etc/default/grub-btrfs/config. Keys that matter here: `GRUB_BTRFS_LIMIT` (50), `GRUB_BTRFS_IGNORE_SPECIFIC_PATH=("@")`, `GRUB_BTRFS_IGNORE_PREFIX_PATH` (docker/containers paths), `GRUB_BTRFS_IGNORE_SNAPSHOT_TYPE`, `GRUB_BTRFS_IGNORE_SNAPSHOT_DESCRIPTION` (e.g. `("timeline")` to hide hourly entries), `GRUB_BTRFS_OVERRIDE_BOOT_PARTITION_DETECTION`, `GRUB_BTRFS_ENABLE_CRYPTODISK` (GBC).
3. Daemon: `grub-btrfsd.service` watches `/.snapshots` by default with inotify and regenerates the GRUB config when a snapshot is created or deleted. It needs `inotify-tools` (optional dependency; GBR, "Automatically update grub"; AWS lists the same). Enable with `systemctl enable --now grub-btrfsd`. If grub-btrfs is installed, `snapper` is only an optional dependency (`pacman -Si grub-btrfs`), so install snapper explicitly.
4. Manual regeneration: `/etc/grub.d/41_snapshots-btrfs`, then `grub-mkconfig -o /boot/grub/grub.cfg` (GBR, "Manual usage"). `/boot/grub` is on the vfat partition, so grub.cfg is writable there.
5. LUKS: GBR says "By default, grub-btrfs generates entries that does not load modules for dealing with encrypted devices. Enable `GRUB_BTRFS_ENABLE_CRYPTODISK`" (GBR, "Snapshots on LUKS encrypted devices"). INFERENCE: here GRUB reads kernel and initramfs from the unencrypted vfat /boot, and the initramfs `encrypt` hook unlocks the root, so GRUB itself does not read the LUKS device and the option is probably not needed. It is needed only if GRUB must read the kernel from inside the encrypted btrfs. Test by booting a snapshot entry; verify the generated entry has `cryptdevice=` and a snapshot `rootflags=subvol=...` (open question 1).
6. Read-only boot problem: snapper snapshots are read-only; many services need a writable `/var`; the README says `/var/log` or `/var` must be a separate subvolume, else use writable snapshots (GBR warning; AWS). You already have `@log`. The project's own fix is the overlayfs hook: add `grub-btrfs-overlayfs` at the end of HOOKS and run `mkinitcpio -P`; changes in the booted snapshot live in RAM and are lost at reboot (AWS, "Booting into read-only snapshots"; GBI). It is a runtime hook for busybox initramfs and is not compatible with a systemd-based initramfs (AWS note). Your HOOKS suit it: result `... block encrypt filesystems fsck grub-btrfs-overlayfs`. GBI says a snapshot not containing the modified initramfs cannot use the hook "except for separate boot partitions", which is your case, so every snapshot entry benefits.
7. Kernel/module mismatch risk (INFERENCE, supported by ASB): /boot is vfat, so no snapshot contains kernels. A snapshot of `@` holds `/usr/lib/modules/<old-version>`, but /boot holds the newest vmlinuz. After a kernel update, booting an older snapshot (or a restored `@`) runs the new kernel with the old module tree, so modules fail to load (graphics, network, btrfs helpers). The snap-pac pre snapshot of the very update that changed the kernel is the most likely to hit this. ASB documents the mitigation: a pacman hook that rsyncs /boot into the root filesystem before and after kernel changes (`/etc/pacman.d/hooks/55-bootbackup_pre.hook` with `rsync -a --mkpath --delete /boot/ "/.bootbackup/<timestamp>_pre"/`, plus a `95-bootbackup_post.hook`). The backup then lives inside `@` and is captured by snapshots; AWS ("Backup non-Btrfs boot partition on pacman transactions") says it "plays nice together with snap-pac". Note: `/.bootbackup` would be inside `/.snapshots`' sibling tree, i.e. in `@`, not in `@snapshots`; check the hook text on the wiki before copying. grub-btrfs does not use the backup automatically; after a rollback copy the matching directory back to /boot (INFERENCE).
8. Is keeping linux-lts the standard mitigation? Not documented in any source I read; neither the Snapper wiki nor the grub-btrfs README mentions it. INFERENCE: linux-lts gives a second, independent kernel to boot if the main kernel update breaks, and `important_packages = ["linux", "linux-lts"]` is the example in SPD, but it does not fix the mismatch: lts modules are also rolled back with `@`, and /boot's vmlinuz-linux-lts is updated by pacman like the main kernel. It helps only when the lts kernel was not updated after the snapshot. The /boot rsync hook (item 7) is the documented fix; linux-lts is an optional extra fallback.
9. Alternative not evaluated here: moving /boot into btrfs needs `GRUB_BTRFS_ENABLE_CRYPTODISK` and `GRUB_ENABLE_CRYPTODISK=y`; too invasive for this plan.

### A4. Removing Timeshift

1. Packages: `pacman -Rns timeshift` (the Arch package has a hard dependency on cronie, ATS). `pacman -Qi cronie` shows only timeshift requires it, so cronie can be removed after (`pacman -Rns cronie`), or kept as it is already disabled. Remove it: with cron running snapper takes snapshots from cron and a second set from the systemd timers, giving duplicates (AWS note, "Enable/disable"). If cronie was explicitly installed, `-Rns timeshift` alone leaves it.
2. Files to check afterwards: `/etc/timeshift/default.json` and `/etc/timeshift/timeshift.json` (app-created, not owned by the package; delete by hand), `/etc/cron.d/timeshift-hourly` (listed locally; verify ownership with `pacman -Qo /etc/cron.d/timeshift-hourly`; if unowned, delete), plus `/etc/cron.d/0hourly` which belongs to cronie, not Timeshift. Timeshift snapshots would be under `/timeshift-btrfs` on the top-level volume or `/run/timeshift`; none were taken (no snapshot exists per the brief), so no subvolume cleanup is expected. Confirm with `sudo btrfs subvolume list /` (needs root, not run here).
3. ATS notes Timeshift btrfs mode does not support excludes and needs the `@`/`@home` layout; no impact on removal.
4. grub-btrfs also supports Timeshift via `--timeshift-auto`; not needed once Timeshift is gone (GBR).

### A5. /home snapshots

1. Docs: snapshots of `@` do not include other subvolumes; create a separate snapper config for each extra subvolume you want (AWS note). `snapper -c home create-config /home` makes `/home/.snapshots` as a nested subvolume (default layout; AWS "Restore using the default layout"). Restoring `/home` is a live-USB procedure (AWS "Restore using the default layout").
2. Excluding paths: "filters do not exclude files or directories from being snapshotted. For that, use subvolumes or mount points" (AWS, "Filter configuration"). The `/etc/snapper/filters/*.txt` patterns only hide paths from diffs. So the exclusion method is nested subvolumes or separate subvolumes mounted in place: AWS suggests subvolumes for `/var/cache`, `/var/tmp`, `/var/lib/docker`, `/var/lib/machines`, `/var/lib/postgres` and other `/var/lib` data (AWS tip). A nested subvolume inside `@home` (for `~/.cache`, `~/.cargo`, `~/.local/share/docker` or similar) is skipped in the `@home` snapshot.
3. Cargo target directories are scattered per project, so nested subvolumes per project are impractical (INFERENCE). One option: set `CARGO_TARGET_DIR` to a single directory inside a nested subvolume such as `~/.cache/cargo-target` (a cargo feature, not from the wiki; verify in the Cargo book before use).
4. Docker: `/var/lib/docker` is on `@`; the wiki tip lists it as worth a separate subvolume, and grub-btrfs ignores `var/lib/docker` paths by default (GBC `GRUB_BTRFS_IGNORE_PREFIX_PATH`). Daily docker image churn in `@` would bloat `@` snapshots. Make `/var/lib/docker` its own subvolume (and `/var/lib/containers` if podman) before enabling timeline snapshots on `@`. `@pkg` and `@log` already cover pacman cache and logs.
5. Recommendation for /home (INFERENCE): do not snapshot /home on the first iteration, or use a `home` config with low limits (daily 3, no hourly) and nested subvolumes for caches and build output. A btrfs snapshot shares extents, so churn, not size, drives the cost: every rewritten block that a snapshot still references is kept until the snapshot expires. The user has no off-machine backup noted in the brief; snapshots on the same disk are not backups.

### Recommended snapper layout (summary)

`@` -> `/` with snapper config `root` (hourly 5, daily 7, weekly 2, number limit 10); new top-level `@snapshots` -> `/.snapshots` (mode 750); keep `@log` and `@pkg`; add `@docker` -> `/var/lib/docker` (and `/var/lib/containers`) before turning on the timeline; `@home` stays without a snapper config at first (optional `home` config, daily 3, with nested subvolumes for caches). Services: `snapper-timeline.timer`, `snapper-cleanup.timer`, `grub-btrfsd.service`; packages: snapper, snap-pac, grub-btrfs, inotify-tools, rsync; HOOKS add `grub-btrfs-overlayfs`; pacman hook rsyncing /boot to `/.bootbackup`.

## Part B. Open system questions

### B6. Strix Halo kernel and power tuning

1. Local: `/sys/devices/system/cpu/amd_pstate/status` = `active`; scaling driver `amd-pstate-epp`; EPP `balance_performance`. This is the default on kernel >= 6.5 for supported Ryzen CPUs ([Arch Wiki CPU frequency scaling](https://wiki.archlinux.org/title/CPU_frequency_scaling)). Nothing to change. Cmdline has no extra tuning: only `zswap.enabled=0 loglevel=3 quiet`.
2. power-profiles-daemon 0.30 is installed. The wiki states tuned 2.23.0+ ships `tuned-ppd`, a compatibility layer for PPD clients, and PPD conflicts with TLP/tuned services (same wiki page, "tuned" section). Switch only if you want tuned's PCIe/GPU/sysctl profiles; PPD already drives the amd-pstate EPP. No source says tuned-ppd is better for Strix Halo.
3. Kernel parameters: no official or Arch source recommends parameters for Strix Halo laptops. A community setup guide for an ASUS ROG Flow Z13 (updated May 2026, [guide](https://th3cavalry.github.io/strix-halo-linux-setup/docs/technical/kernel-support.html)) lists `amd_pstate=guided`, `amdgpu.ppfeaturemask=0xffff7fff`, `amdgpu.gttsize=131072`, `amd_iommu=off`, and kernel 7.0+ as good. This is a different machine and the kernel docs do not endorse them; `amd_iommu=off` weakens DMA isolation. Recommendation: add none. `amdgpu.gttsize` matters only for large GPU memory use (local LLMs).

### B7. HP battery charge limit

1. `/sys/class/power_supply/` has `AC` and `BAT0`. BAT0 exposes no `charge_control_end_threshold`, `charge_control_start_threshold` or `charge_behaviour`; it has `alarm, capacity, capacity_level, cycle_count, energy_*, power_now, status, ...`. So it is not available on kernel 7.3.6 on this machine.
2. Upstream: RFC patches "[platform/x86: hp-wmi: Add charge behaviour support](https://patchew.org/linux/20260505200222.157144-1-navonjohnlukose@gmail.com/)" (May 2026, v2 follow-up in July 2026 on lkml.iu.edu) would expose `charge_behaviour` through HP WMI, not an end-threshold. I did not confirm that any version is merged or that it covers the G1a.
3. Practical route: the BIOS "Battery Health Manager" (named by a retailer Q&A for this model; [digitec Q&A](https://www.digitec.ch/en/s1/questionandanswer/is-there-a-setting-in-the-bios-to-limit-the-battery-charge-eg-to-80-792030)); not verified on this firmware. Treat as BIOS-only until a kernel exposes the attribute.

### B8. FIDO2 SSH keys

1. Already installed: libfido2 1.17.0-2 and openssh 10.6p2-1. `ed25519-sk` support came in OpenSSH 8.2 and needs libfido2 and a server that supports `ed25519-sk` ([Arch Wiki SSH keys, FIDO/U2F](https://wiki.archlinux.org/title/SSH_keys#FIDO/U2F)).
2. Needs a FIDO2 hardware key (whether you own one is unknown). Generate with `ssh-keygen -t ed25519-sk`; `-O resident` stores the key handle on the token so it can move between machines (`ssh-keygen -K` reads it back); `-O no-touch-required` is possible but not on all tokens; YubiKey needs firmware 5.2.3+ for ed25519-sk (same wiki section).
3. Caveat from the wiki: an open bug makes ssh-agent return "agent refused operation" for keys made with `-O verify-required` (SSH keys, Troubleshooting).
4. Worth it if you have a key: the private half never leaves the token, so malware cannot copy it, and each use needs a touch. Cost: a touch per connection (hurts scripted git/ssh in agents) and a lost token needs a second key registered. Not checked: whether GitHub/GitLab and the user's servers accept sk keys (they do in current OpenSSH servers; verify per service). I did not read ~/.ssh.

## Top recommendations

1. Adopt the wiki layout: create top-level `@snapshots` mounted at `/.snapshots`, then `snapper -c root create-config /`, delete the nested `.snapshots`, recreate and mount `@snapshots`; use systemd timers, not cron.
2. Add `@docker` (and containers) subvolumes before timeline snapshots; leave /home out at first.
3. Install snap-pac with `important_packages = ["linux", "linux-lts"]` style marking for the `linux` package, and add the ASB rsync hook that copies /boot into `@`, to cover the vfat /boot mismatch.
4. Install grub-btrfs plus inotify-tools, enable `grub-btrfsd`, add `grub-btrfs-overlayfs` to the end of HOOKS, run `mkinitcpio -P`; test one snapshot entry before relying on it.
5. Remove Timeshift (`pacman -Rns timeshift`, then cronie, then stale /etc/timeshift and /etc/cron.d/timeshift-hourly) only after the first snapper snapshot is verified.
6. Do a restore drill from a live USB once, following A1 item 7, before trusting the setup.
7. Part B: change nothing in kernel parameters; set the charge limit in the BIOS; FIDO2 only if a token is at hand.

## Open questions

1. Do the generated grub-btrfs entries carry `cryptdevice=...` and a snapshot subvol in `rootflags` for this encrypted root with a separate vfat /boot? Needs a test boot; if not, try `GRUB_BTRFS_ENABLE_CRYPTODISK`.
2. Does the ASB hook text need adapting for `/.bootbackup` location (inside `@`) and for snap-pac's pre snapshot ordering? Read the wiki hook pair in full before installing.
3. Is `/etc/cron.d/timeshift-hourly` owned by the timeshift package? `pacman -Qo` was not run.
4. Does fstab use `subvol=@` names (no `subvolid=`)? The cmdline does; fstab was not read.
5. Are btrfs quotas enabled (`btrfs qgroup show /` needs root)? Not checked.
6. Does the user own a FIDO2 token, and want a second token for backup?
7. Where is the off-disk backup? Snapshots on the same NVMe do not cover disk failure or theft.
8. Is the HP charge-behaviour patch merged in a kernel newer than 7.3.6, and is "Battery Health Manager" present in this BIOS?

# Restore `/` from a snapshot

Use this when `/` does not boot or an update broke it. It needs the setup of `RUNBOOK.md`. Read
it now, so that you know the steps before you need them. Run it from a live USB.

## Steps

What: replace `@` with a read-write copy of one snapshot, then put the matching kernel back on
`/boot`. Use this when `/` does not boot or an update broke it [SNAP-RESTORE].

The layout of `RUNBOOK.md` is not for `snapper rollback`. The Arch Wiki says that the suggested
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

Boot the Arch Linux live USB. The commands use the partitions of this laptop: LUKS on
`/dev/nvme0n1p2`, the ESP on `/dev/nvme0n1p1`. On another machine, find them with `lsblk -f`.
Then:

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
| SNAP-LAYOUT | Arch Wiki Snapper, "Suggested filesystem layout" |
| SNAP-RESTORE | Arch Wiki Snapper, "Restoring / to its previous snapshot" |
| BTRFS-MOUNT | Arch Wiki Btrfs, "Mounting subvolumes" (`subvolid=5`): https://wiki.archlinux.org/title/Btrfs#Mounting_subvolumes |

Man pages: `alpm-hooks(5)`, `btrfs(5)`, `btrfs-subvolume(8)`, `cryptsetup-open(8)`,
`mkinitcpio(8)`. The `arch-chroot(8)` page: https://man.archlinux.org/man/arch-chroot.8.

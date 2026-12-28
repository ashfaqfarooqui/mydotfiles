# Boot runbook: cut the GRUB wait, the network wait and the docker start

You run this runbook by hand, as root where a command has `sudo`. Do the stages in order. Do not
go to the next stage until the **Check** of the stage passes.

**Status on this host (2026-12-24):**

- Stage 1 (GRUB) is not applied: `grep -nE '^GRUB_TIMEOUT=' /etc/default/grub` shows `GRUB_TIMEOUT=5`.
- Stage 2 (wait-online) is not applied: `systemctl is-enabled NetworkManager-wait-online.service` shows `enabled`.
- Stage 3 (docker) is not applied: `systemctl is-enabled docker.service docker.socket` shows `enabled` and `disabled`.
- Stage 4 (ESP) is not checked.
- Stage 5 (after) is not run.

Goal: reduce the boot time that comes from three things (measured with `systemd-analyze` and
`journalctl -b -p warning` on 2026-12-04):

- GRUB waits 5 s at the menu (loader 5.3 s).
- `NetworkManager-wait-online.service` takes 5.9 s, then `docker.service` takes 5.4 s. This is one
  serial chain of 11.3 s in userspace.
- The ESP (`/boot`, `nvme0n1p1`) has its dirty flag set.

The LUKS password time is in the kernel + initrd stage. This runbook does not change it.

Versions checked on 2026-12-04: grub 2:2.16-1, docker 1:29.10.1-1, systemd 262.2-1.

Run stage 3 only after `/var/lib/docker` is the subvolume `@docker` (B3 of `scripts/install/BASE-INSTALL.md`).
That stage stops and starts docker with its current setup. Stages 1, 2, 4 and 5 can run at any time.

## Stage 0. Baseline

What: save the boot times, so that you can compare after stage 5.

```bash
mkdir -p ~/boot-baseline
{
  date
  systemd-analyze
  systemd-analyze critical-chain
} > ~/boot-baseline/before-$(date +%F).txt
cat ~/boot-baseline/before-$(date +%F).txt
```

**Check:** the file has a line that starts with `Startup finished in` and a `critical-chain`
tree. On 2026-12-04 the values were: firmware 6.7 s, loader 5.3 s, kernel 15.5 s, userspace
13.7 s, total 41.2 s. The chain was `NetworkManager-wait-online.service` +5.9 s, then
`docker.service` +5.4 s.

**Back out:** none. The stage only reads state.

Source: `man systemd-analyze` (https://man.archlinux.org/man/systemd-analyze.1).

## Stage 1. GRUB menu wait

What: shorten the wait at the GRUB menu, but keep the menu visible.

Choice: `GRUB_TIMEOUT=2` and `GRUB_TIMEOUT_STYLE=menu`.

- The GRUB manual says that with style `menu` the menu shows first, then the timeout runs, and a
  key press stops the countdown. You see the menu and you can stop it.
- With `hidden` or `countdown`, the menu shows only after ESC, F4 or SHIFT. A missed key press
  boots the default entry. This menu holds the snapshot entries that `scripts/snapper/RUNBOOK.md`
  adds with grub-btrfs. You need them most when the system does not boot, so keep the menu visible.
- `GRUB_TIMEOUT=0` skips the menu. Do not use it, because you could not reach the snapshot entries.
- 2 s instead of 5 s saves about 3 s. A value of 1 s saves 4 s, but you can miss the key press.
  Change the number in the `sed` line if you want a different value.

Do not copy `/etc/default/grub` into the repo. It holds the LUKS UUID.

```bash
grep -nE '^GRUB_TIMEOUT(_STYLE)?=' /etc/default/grub
sudo cp -a /etc/default/grub /etc/default/grub.bak-$(date +%F)
sudo sed -i 's/^GRUB_TIMEOUT=.*/GRUB_TIMEOUT=2/' /etc/default/grub
grep -nE '^GRUB_TIMEOUT(_STYLE)?=' /etc/default/grub
sudo grub-mkconfig -o /boot/grub/grub.cfg
```

**Check:** the second `grep` shows `GRUB_TIMEOUT=2` and `GRUB_TIMEOUT_STYLE=menu`. Then
`grep -n 'set timeout=' /boot/grub/grub.cfg` shows `set timeout=2`. `grub-mkconfig` ends with `done`
and no error.

**Back out:** this uses the newest backup from this stage.

```bash
sudo cp -a "$(ls -t /etc/default/grub.bak-* | head -n 1)" /etc/default/grub
sudo grub-mkconfig -o /boot/grub/grub.cfg
```

Source: GRUB manual, Simple configuration
(https://www.gnu.org/software/grub/manual/grub/html_node/Simple-configuration.html),
`GRUB_TIMEOUT` and `GRUB_TIMEOUT_STYLE`.

## Stage 2. NetworkManager-wait-online

What: stop the boot from waiting until the network is up.

`NetworkManager-wait-online.service` only has an effect when another unit pulls in
`network-online.target`. First list those units. Do not disable the service before you read the list.

```bash
systemctl list-dependencies --reverse network-online.target
systemctl is-enabled NetworkManager-wait-online.service
```

On 2026-12-04 the list had two units:

- `docker.service` (it has `Wants=network-online.target` and `After=network-online.target`).
- `archlinux-keyring-wkd-sync.service` (a timer job; it does not run at boot).

On 2026-12-24 the list also had `netbird@main.service`. Check it before you disable the service:
`systemctl cat netbird@main.service` shows `Wants=network-online.target` and `After=network-online.target`.

What to look for before you disable:

- A unit that must have a working network at its start (a network mount in `/etc/fstab`, a VPN
  or a sync tool that fails without a network). It would start before the network is up.
- A unit that you added after 2026-12-04. Run the first command again.
- `docker.service`: it starts local containers. Docker starts in parallel with the network
  after the change. A container that needs the network at start must retry. Containers with a
  restart policy restart when they fail.

The systemd docs say that only units that cannot work without a network pull in
`network-online.target`. If no unit in your list needs the network
at start, disable the service:

```bash
sudo systemctl disable NetworkManager-wait-online.service
```

**Check:** `systemctl is-enabled NetworkManager-wait-online.service` prints `disabled`. After
the reboot in stage 5, `systemctl status NetworkManager-wait-online.service` shows it as
`inactive (dead)`.

**Back out:** `sudo systemctl enable NetworkManager-wait-online.service`.

Source: systemd, "Running Services After the Network is Up" (https://systemd.io/NETWORK_ONLINE/).

## Stage 3. Docker on demand

What: start the docker daemon on the first `docker` command, not at boot.

Effect: containers with a restart policy `always` or `unless-stopped` no longer start at boot.
They start after the first docker command wakes the daemon. The docker docs say that such
containers start when the daemon starts. The first `docker` command is about 5 s slower.

First list the containers and their policies:

```bash
docker ps -a --format '{{.Names}} {{.Status}}'
docker inspect --format '{{.Name}} {{.HostConfig.RestartPolicy.Name}}' $(docker ps -aq)
```

If a container with policy `always` or `unless-stopped` must run after every boot, do not run
this stage. Start it from a small unit of your own instead, or keep docker enabled.

Then run:

```bash
sudo systemctl disable docker.service
sudo systemctl enable docker.socket
```

`docker.service` has `Requires=docker.socket` and `After=docker.socket`, and `docker.socket`
listens on `/run/docker.sock`. A connection to the socket starts the daemon.

**Check:**

```bash
systemctl is-enabled docker.service docker.socket
```

The output is `disabled` then `enabled`. After the reboot in stage 5, `systemctl is-active
docker.service` prints `inactive`. After `docker ps`, it prints `active`, and the containers
from the list above run again.

**Back out:**

```bash
sudo systemctl disable docker.socket
sudo systemctl enable docker.service
```

Source: Docker docs, "Start containers automatically"
(https://docs.docker.com/engine/containers/start-containers-automatically/);
`systemctl cat docker.service docker.socket` on this machine.

## Stage 4. ESP dirty flag

What: check and repair the vfat file system of `/boot` while you have it unmounted.

`dosfstools` (it holds `fsck.fat` and `fsck.vfat`) was not installed on 2026-12-04. Install it
first. Make a copy of `/boot` before you repair. Close all programs that use `/boot`.

```bash
sudo pacman -S dosfstools
sudo cp -a /boot /root/boot-copy-$(date +%F)
sudo umount /boot
sudo fsck.vfat -n -v /dev/nvme0n1p1
```

`-n` checks and writes nothing. Read the output. If it only reports the dirty bit, repair:

```bash
sudo fsck.vfat -a -w -V /dev/nvme0n1p1
```

- `-a` repairs with no questions and takes the least destructive fix.
- `-w` writes each change to disk at once.
- `-V` runs a second pass to confirm that no error remains.

If `-n` reports other errors (for example "differ" between FAT copies or lost clusters), stop and
read the output before you repair. Then mount again:

```bash
sudo mount /boot
```

`sudo mount /boot` works because `/boot` is in `/etc/fstab`. If it fails, check with `grep boot /etc/fstab`.

**Check:**

```bash
sudo umount /boot
sudo fsck.vfat -n /dev/nvme0n1p1; echo "exit $?"
sudo mount /boot
findmnt /boot
```

The `fsck.vfat -n` run ends with `exit 0` and no dirty-bit warning. `findmnt /boot` shows
`/dev/nvme0n1p1` with type `vfat`. After stage 5, `journalctl -b -p warning | grep -i dirty`
prints nothing.

**Back out:** the repair has no undo. Restore from the copy if a file is missing:

```bash
sudo sh -c 'cp -a "$(ls -dt /root/boot-copy-* | head -n 1)"/. /boot/'
```

Delete `/root/boot-copy-*` after one week of normal boots.

Source: `man fsck.fat` (https://man.archlinux.org/man/fsck.fat.8) for `-n`, `-a`, `-w`, `-V` and
the exit codes (0: no error found, 1: errors found).

## Stage 5. After

What: reboot and compare with stage 0.

```bash
sudo reboot
```

After the login:

```bash
{
  date
  systemd-analyze
  systemd-analyze critical-chain
} > ~/boot-baseline/after-$(date +%F).txt
cat ~/boot-baseline/after-$(date +%F).txt
diff ~/boot-baseline/before-*.txt ~/boot-baseline/after-$(date +%F).txt
```

**Check:**

- The `loader` time is about 3 s less (stage 1).
- The `critical-chain` no longer has `NetworkManager-wait-online.service` or `docker.service`
  (stages 2 and 3).
- `userspace` is lower by about 5 to 11 s.
- `journalctl -b -p warning` has no dirty-bit line for `/boot` (stage 4).
- `docker ps` works, and the containers from stage 3 run.

The kernel + initrd time stays about the same. It includes the LUKS password.

**Back out:** use the **Back out** of each stage.

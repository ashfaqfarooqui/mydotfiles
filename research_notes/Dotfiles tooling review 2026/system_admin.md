# System administration tooling review 2026 (Arch, single-user laptop)

Status: complete (with the gaps listed at the end)

Method note: Unauthenticated GitHub API was rate-limited, so release data below was fetched later with `gh api repos/<o>/<r>/releases/latest` (2026-12-04). Repo versions are the ones in the Arch repos, read on this machine with `pacman -Si` (read-only, 2026-12-04). Where a date is missing it is marked unconfirmed. Local checks are marked [local].

## Top recommendations (ranked by value to this user)

1. Fix backups first. [local] Timeshift 26.11.2 is installed and /etc/timeshift/timeshift.json has daily/weekly/monthly schedules on, but cronie 1.7.2 is installed and `disabled`, there are no systemd timers for it, and /timeshift-btrfs and /.snapshots do not exist. Result: no root snapshot is taken at all. Cheapest fix: `systemctl enable --now cronie` (user runs it) or switch to snapper (rec 3).
2. Add an off-machine home backup. [local] No restic/borg/kopia/rustic installed, no config in ~/.config/{restic,borg}. Only claude-archive (agent data) and Nextcloud (some files) leave the machine. Install restic (0.20.0 in extra) or rustic 0.12.0, with a systemd user timer, to a Hetzner Storage Box (SFTP) or B2. Back up ~/Documents, ~/papers, ~/Projects, ~/mail, ~/Library, ~/.gnupg (encrypted), ~/.ssh, ~/AmazingMarvinBackups. Exclude caches and ~/.claude (claude-archive covers it).
3. Optional switch: Timeshift to snapper + snap-pac + grub-btrfs (+ btrfs-assistant). Gain: pre/post snapshot on every `yay -Syu`, bootable snapshots in the existing GRUB. Cost: small. Do not run both (see sources). Keep Timeshift if simplicity wins; it only needs cronie enabled.
4. Make the rebuild one command: replace scripts/install/setup.sh by package lists. [local] 267 explicit packages, 79 foreign (AUR/-bin), setup.sh is a stale flat list (it still lists tlp/tlp-rdw/tlpui although power-profiles-daemon is installed, a typo `xdg-desktop-portal-hyperland`, and `jg`). Cheapest: `pacman -Qqen > pkglist.txt; pacman -Qqem > aur.txt` committed in the repo and a 2-line installer. Next step: pacdef or decman.
5. Remove 40+ `-debug` split packages and orphan junk from the foreign list [local]: e.g. gtk2, qt4, kirigami2, electron36/37, gconf, unrealtournament*, ut2004*, mongodb-*, `*-debug`. `pacman -Qqm | grep debug` shows the debug packages come from makepkg `debug` option, so set `!debug` in makepkg.conf OPTIONS to stop building them.
6. AUR safety routine (rec in section 1). Keep yay; review PKGBUILD and .install on every update (yay: `--diffmenu`, `--editmenu`); beware typosquats (a fake "yyay" in Oct 2026).
7. Wi-Fi: keep NetworkManager + iwd; wpa_supplicant is already masked [local]; do not uninstall it (NetworkManager depends on it).
8. VPN: [local] /usr/bin/netbird is not owned by any package (manual install, no update path) and its service is enabled. Either drop the trial or install `netbird` from the AUR/repo; keep Tailscale + WireGuard. Check DNS: /etc/resolv.conf is written by tailscale while systemd-resolved is also enabled (conflict risk, see section 8).
9. Dotfiles: keep GNU Stow (do not migrate). One small add: a `Makefile`/`bootstrap.sh` that runs the stow packages and root stows in order.
10. Boot/kernel: keep GRUB + stock linux for now. Optional: add `linux-lts` as a fallback kernel (cheap, GRUB picks it up).

## Release data (gh api, 2026-12-04, upstream GitHub)
- yay v13.1.0, 2026-10-28 (installed 13.1.0: current) - https://github.com/Jguer/yay
- paru v2.2.1, 2026-11-17 - https://github.com/Morganamilo/paru
- chezmoi v2.74.2, 2026-11-22 - https://github.com/twpayne/chezmoi
- restic v0.20.0, 2026-11-19; rustic v0.12.0, 2026-11-17; borg 1.4.5, 2026-07-18 (slow cadence); kopia v0.23.1, 2026-06-16 (no release for 5+ months)
- tailscale v1.106.4, 2026-12-04 (installed 1.104.7: two minor versions behind upstream, repo lag); netbird v0.84.1, 2026-12-01; headscale v0.29.8, 2026-11-26
- sbctl 0.18, 2025-10-07 (no release in 14 months, but works); timeshift tag master.mint27, 2026-11-24 (active); btrfs-assistant: no GitHub releases found
Takeaway: yay, paru, restic, rustic, chezmoi are all actively maintained; kopia and sbctl are quiet.

## 1. AUR helper and package hygiene

### Takeaway
Keep yay. It is the installed helper [local: yay 13.1.0-1, itself a foreign package]. The AUR was hit repeatedly (July 2025, June 2026, October 2026), so review of PKGBUILDs matters more than the choice of helper.

### Cited Findings
- July 2025: three "-bin" browser packages uploaded with RAT malware; June 2026: reportedly 400+ packages with credential stealers; a forum post says the pacman log did not record a package install after the malware was injected — [Manjaro forum thread](https://forum.manjaro.org/t/some-aur-packages-were-uploaded-containing-malware-2025-07-18-2026-06-11/179989/55?u=musdus), [GamingOnLinux](https://www.gamingonlinux.com/2026/06/the-arch-linux-aur-had-over-400-packages-compromised-with-malware/)
- October 2026: typosquatted packages imitating yay and paru ("yyay") with a trojanized .install that fetched and ran a remote script as root at build time — [Help Net Security](https://www.helpnetsecurity.com/2026/10/16/arch-linux-aur-malware-yay-paru/). The reports do not say upstream yay or paru was compromised.
- Declarative tools: decman (Python, in the AUR 1.2.2-2 per search snippet; manages pacman and AUR packages and config files; author says AUR building is not its main job) — [decman repo](https://github.com/kiviktnm/decman), [Linuxiac](https://linuxiac.com/decman-is-a-declarative-package-and-configuration-manager-for-arch-linux/). pacdef (Rust, group files under version control, can remove unmanaged packages; AUR 1.6.0-1 per snippet; default AUR helper paru is configurable) — [pacdef](https://github.com/steven-omaha/pacdef), [AUR page](https://aur.archlinux.org/pkgbase/pacdef). aconfmgr is the third Arch-native option (found in search only).
- [local] repo has paru? Not checked in the repo; `pacman -Si paru` returned nothing, so paru is AUR-only. chezmoi 2.74.2, restic 0.20.0, rustic 0.12.0, borg 1.4.5, borgmatic 2.2.1, sbctl 0.18, snapper 0.13.2, snap-pac 3.0.1, grub-btrfs 4.14, btrfs-assistant 3.1.0, limine 12.11.3, tuned-ppd 2.29.0 are all in the official repos [local pacman -Si].

### Inferences
- paru and aurutils give no safety advantage that matters here; yay already has the diff/edit menus. Switching would cost aliases (yaupg, yain, yarem) for no gain.
- The pacman-log gap means "check version" is not a defence; keep `-bin` packages few (about 25 here) and prefer official repo builds (e.g. `visual-studio-code-bin`, `zen-browser-bin`, `zotero-bin` are binary blobs from AUR).
- pacdef/decman gain depends on discipline; a committed `pacman -Qqen` list gives 80% of the value with no new tool.
- A stale-package check [local]: /usr/local/bin only has starship (12 MB, 25 Oct 2025). `pacman -Q starship` was not in my filtered list; if the official starship package is installed, this copy shadows it and never updates. Not confirmed.

### Gaps
- pacman 7.x feature list (not fetched).

## 2. Dotfile management

### Takeaway
Keep GNU Stow. Single machine, root stows into /etc, git-crypt package: chezmoi would need to rewrite all three, and the gain (templating for several machines) is not needed.

### Cited Findings
- chezmoi copies real files (not symlinks) and has templates, secrets integration and per-machine handling; Stow has no templating; home-manager needs Nix and is called overkill for dotfiles alone — [search roundup, mostly blogs](https://rednafi.com/misc/chezmoi/), [Nix forum](https://discourse.nixos.org/t/home-manager-or-stow/70529). Sources are individual blogs; no authoritative 2026 comparison found.
- [local] stow 2.4.1-1, chezmoi 2.74.2-1 (repo). Repo has `.gitattributes` encrypting `claude/**` and `sshs/**` with git-crypt.

### Inferences
- If a second machine appears (the user has ~/nixos-config dirs, so maybe a NixOS host), chezmoi is the first thing to revisit. Migration sketch then: `chezmoi init`, `chezmoi add` per package, convert /etc files to a `run_onchange_` script (chezmoi does not write outside $HOME without sudo). Not worth it now.
- Cost of home-manager: it would replace Stow for HOME but still not handle /etc on Arch.

### Gaps
- No official chezmoi.io page fetched; verify `run_onchange_` naming before use.

## 3. Snapshots and backups

### Takeaway
There is currently no working snapshot and no off-machine home backup. Fix both; the tool choice is secondary.

### Cited Findings
- [local] Root is btrfs `subvol=/@`, zstd:3. Timeshift config has daily/weekly/monthly true, hourly/boot false, but cronie is installed and disabled, `/etc/cron.d/timeshift-hourly` exists, no timeshift timer is active, and neither /timeshift-btrfs nor /.snapshots exists. `snap` in atuin is not snapper (snapper is not installed).
- Enabled system timers [local]: only tmpfiles-clean, shadow, man-db, archlinux-keyring-wkd-sync. fstrim.timer and btrfs-scrub are disabled or absent. User timer: claude-archive.timer (daily, last run 2026-12-04 00:00).
- Timeshift vs snapper: forums prefer snapper + btrfs-assistant for features, Timeshift is simpler and shows snapshots from a live USB; running both causes conflicts — [EndeavourOS thread](https://forum.endeavouros.com/t/comparing-recovery-features-of-timeshift-and-btrfs-assistant-snapper/74746), [CachyOS thread](https://discuss.cachyos.org/t/snapper-or-timeshift/3652.md), [Arch wiki Snapper](https://wiki.archlinux.org/title/Snapper). snap-pac hooks pacman to snapshot every transaction; grub-btrfs lists snapshots in GRUB.
- Backup tools: restic and kopia write to object stores directly, borg only to a local path or SSH; Borg 2.0 still beta, 1.4.5 stable; July 2026 article lists restic 0.19.1, kopia 0.23.1 — [WZ-IT](https://wz-it.com/en/blog/restic-borg-kopia-backup-comparison/), [techfuelhq](https://techfuelhq.com/homelab/restic-vs-borg-vs-kopia-2026/). Arch repo now has restic 0.20.0, borg 1.4.5, borgmatic 2.2.1, rustic 0.12.0 [local]. Opinion sources conflict (restic vs kopia); both are blog-level.

### Inferences
- Recommended: restic + a systemd user timer (like claude-archive) to a Hetzner Storage Box over SFTP, or B2. restic is in the official repo and the user already runs age-encrypted archives, so a second encrypted-repo tool is a small step. borg + borgmatic is the equal choice if the target is only SSH (Storage Box). Pika Backup/Vorta GUIs add little for a timer-based user.
- claude-archive fits as is: it is a push-only encrypted git archive of one data set; leave it, but exclude ~/.claude and ~/claude-archive from the restic job to avoid double storage. It protects against disk loss only if the git remote is off-machine (README says it pushes).
- Snapshots are not backups: same disk. Btrfs snapshots + restic cover different failures.

### Gaps
- Pricing and quota of Hetzner/B2 not checked. Whether /home is a subvolume is unknown (`findmnt /home` not run).

## 4. Boot loader, kernel, power, firmware

### Takeaway
Keep GRUB 2.16 and the stock kernel. No evidence found that Limine or systemd-boot would help this user enough to justify migration.

### Cited Findings
- [local] grub 2:2.16-1, linux 7.3.6.arch1-2, linux-firmware 20261124-1, fwupd 2.1.10, power-profiles-daemon 0.30-1; sbctl and limine and tuned-ppd are available but not installed. /boot holds EFI, grub, vmlinuz-linux, amd-ucode.img (not a UKI). No charge_control_end_threshold file under /sys/class/power_supply (no battery charge limit exposed to the OS, or a different path).
- Stale script [local]: setup.sh installs tlp, tlp-rdw and tlpui, which conflict with power-profiles-daemon; none is installed now.

### Inferences
- Secure Boot/UKI via sbctl is only worth it if disk encryption with TPM is wanted; root is `/dev/mapper/root`, so LUKS is in use [local]. A TPM-unlock plus UKI is a project, not a quick win; flagged as optional.
- grub-btrfs ties to rec 3.
- Run `fwupdmgr get-updates` yourself to see HP firmware; I did not run it (needs network, and not read-only in effect).

### Gaps
- Strix Halo kernel specifics (linux-zen/cachyos), battery limit on HP, amd-pstate status: not researched (budget).

## 5. Keys and secrets

### Takeaway
No change recommended from what I could verify; the main gap is that nothing is documented in the repo about SSH keys.

### Cited Findings
- [local] openssh 10.6p2, libfido2 1.17.0, gnome-keyring 51.1 installed. gpg-agent.conf in repo (50 bytes) has no ssh-support line. User units: ssh-agent.service reports `indirect`? (output was `indirect static static` for ssh-agent / gpg-agent.socket / gpg-agent-ssh.socket; the first is probably not an installed unit). So ssh-agent is not clearly enabled; which agent serves SSH is not confirmed.

### Inferences
- With libfido2 already installed, a `ed25519-sk` key on a FIDO2 token would give hardware-backed SSH keys; it requires a token (fprintd is not a FIDO2 token). Not checked whether the user has one.
- Do not read ~/.ssh (rule).

### Gaps
- GPG vs SSH auth, oo7/KeePassXC, passage: not researched.

## 6. Wi-Fi

### Takeaway
Keep NetworkManager with the iwd backend. Do not remove wpa_supplicant (NetworkManager depends on it); keep it masked.

### Cited Findings
- [local] /etc/NetworkManager/conf.d/wifi_backend.conf has `[device] wifi.backend=iwd` (dated 23 Nov); `systemctl is-enabled`: wpa_supplicant masked, iwd disabled, NetworkManager enabled. So the setup matches the README advice; iwd is started by NetworkManager on demand.
- NetworkManager still lists wpa_supplicant as a dependency; an Arch forum reply says neither service should be enabled when using NM; WPA2-Enterprise under iwd has failures reported in 2026 — [NM iwd search roundup incl. Arch forum threads](https://bbs.archlinux.org/viewtopic.php?id=314844), [iwd wiki](https://iwd.wiki.kernel.org/networkmanager). Forum-level evidence only.

### Inferences
- If this laptop uses eduroam/802.1X, the fallback is `wifi.backend=wpa_supplicant` and unmasking.

### Gaps
- Arch wiki NetworkManager page not fetched.

## 7. VPN and mesh

### Takeaway
Keep Tailscale (primary) and wg-quick for plain tunnels; finish or drop the NetBird trial.

### Cited Findings
- [local] tailscale 1.104.7-1, wireguard-tools 1.0.20260223-1, openresolv 3.17.4, dnsmasq 2.93 (service disabled). /usr/bin/netbird exists but `pacman -Qo` says no package owns it; the netbird service is enabled. /etc/resolv.conf header says "generated by tailscale", written 3 Dec 13:58, while systemd-resolved is also enabled.
- Tailscale docs: with NetworkManager and systemd-resolved, resolv.conf should link to the resolved stub; Tailscale says resolved gives the best experience; openresolv works only if registered DNS exists — [Tailscale Linux DNS](https://tailscale.com/docs/reference/linux-dns), [FAQ](https://tailscale.com/docs/reference/faq/dns-resolv-conf)
- Headscale needs no software fee but follows Tailscale's clients and has no official Tailscale support; NetBird self-hosted needs OIDC and several services; Tailscale moved to per-seat pricing April 2026 (blog-level) — [Tailscale vs NetBird](https://tailscale.com/compare/netbird), [bitdoze](https://www.bitdoze.com/netbird-vs-headscale-vs-tailscale/)

### Inferences
- Having resolved enabled but resolv.conf written by tailscale means two DNS managers compete; either `ln -sf /run/systemd/resolve/stub-resolv.conf /etc/resolv.conf` plus NM `dns=systemd-resolved`, or disable resolved. Pick one; this matches the documented source of Tailscale DNS flakiness.
- Self-hosting Headscale is not worth it for one user unless the free-tier limits bite.
- Tailscale SSH could replace ssh+keys between own nodes; not researched in detail.

### Gaps
- Tailscale SSH/exit-node/Mullvad docs and release dates not fetched.

## 8. SSH workflow

### Takeaway
Keep sshs (4.8.0-1 [local]) and add a `~/.ssh/config` `Host *` block with ControlMaster; no replacement needed.

### Cited Findings
- [local] sshs/ package is git-crypt encrypted in .gitattributes, so the host list is not readable without unlocking; I did not read it.
- ControlMaster/ControlPersist are OpenSSH client options documented in ssh_config(5) (not fetched here).

### Inferences
- With 480 ssh runs, `ControlMaster auto`, `ControlPath ~/.ssh/cm-%C`, `ControlPersist 10m` saves reconnect time; rsync and sshfs need no change.

### Gaps
- No alternative host pickers compared.

## Unused or removable [local]
- tlp lines in setup.sh; dnsmasq (service disabled; only needed for NM shared connections); `-debug` packages; qt4, gtk2, gconf, electron36/37 (verify no dependents with `pacman -Qi`); unrealtournament/ut2004 packages; stale /usr/local/bin/starship if the repo package also exists.

## Questions not answered
Release dates for decman, pacdef, aconfmgr, snapper (not fetched); pacman 7.x features; Strix Halo kernel and power tuning; HP battery limit; FIDO2 SSH keys and ssh-agent choice; KeePassXC/oo7/passage; Tailscale SSH and Mullvad; whether /home is a separate subvolume.

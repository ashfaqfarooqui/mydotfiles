# Startup measurement (shell and boot)

Status: complete

Date 2026-12-04. Local measurement, no files of the user edited. Scratchpad: /tmp/claude-1000/-home-ashfaqf-mydotfiles/5e9ed514-e53b-4df3-b1f2-86ab2baa05a7/scratchpad (zsh-bench clone, zd/.zshrc for zprof, t.zsh for timings).

Side effect to know: my timing loop ran `compinit -d ~/.cache/zsh/zcompdump` inside `zsh -f` (different fpath), which rewrote that cache file once. The next normal start rebuilt it. It is a cache, no harm, but the first zprof run (compdump 52 ms, 760 compdef) was a rebuild and is not representative; the numbers below are from later runs.

## Part A - zsh start-up

### A1. zsh-bench (`./zsh-bench`, defaults: login shell, 16 iters, git=yes)
| metric | measured | README threshold (indistinguishable from zero) | verdict |
|---|---|---|---|
| first_prompt_lag_ms | 97.4 | 50 | 1.9x over |
| first_command_lag_ms | 107.3 | 150 | OK |
| command_lag_ms | 32.6 | 10 | 3.3x over, the worst one |
| input_lag_ms | 2.9 | 20 | OK |
| exit_time_ms | 60.7 | (not rated) | |
Capabilities: compsys, syntax highlighting, autosuggestions, git prompt = 1. `zsh -i -c exit` averages 63 ms over 20 runs.

### A2. zprof (temporary ZDOTDIR, .zshrc = zmodload zsh/zprof; ZDOTDIR=real; source real .zshrc; zprof). Warm dump, 2 runs, top entries (ms, inclusive/self)
1. _plugin_load x5: 15-17 / 10-12 (fzf-tab, Extract, zsh-autosuggestions, you-should-use, fast-syntax-highlighting; the sudo plugin goes via _plugin_vendor 0.1-0.3)
2. compaudit x2: 5.1-6.1 self (called from compinit)
3. compinit: 9.4-10.5 incl, 4.3 self
4. _zsh_highlight_bind_widgets: 2.4-2.6 (fast-syntax-highlighting)
5. enable-fzf-tab: 1.5-1.6
6. add-zsh-hook x14: 0.55
7. fzf-tab anon: 0.25-0.3
8. compdef x4: 0.2
9. is-at-least: 0.1
10. _plugin_vendor: 0.1-0.3
zprof total about 25 ms. The rest of the 60 ms is not function time: forks of eval'd tools (A3), `source` of uv completions, and zsh startup itself (`zsh -f -c exit` baseline not measured separately).

### A3. Suspects (10-run loops, per-run ms)
| item | ms | note |
|---|---|---|
| `entire completion zsh` (process substitution at every start) | 15.5 | biggest single item, pure external process |
| source uv-completions.zsh (473 KB, cached) | 5.2 | cache already used; file is large |
| compinit with dump, no -C | 16.1 (in `zsh -f`) / about 10 in real config | does compaudit + dump check |
| compinit -C | 3.8 | saves about 6 ms vs. zprof's 10 ms |
| compinit no dump | 60.4 | not the case here; dump exists |
| starship init zsh | 1.1 | fine |
| atuin init zsh | 2.1 | fine |
| fzf --zsh | 1.7 | fine |
| zoxide init | 0.8 | already lazy; not run at start |
| direnv hook zsh | 1.9 | fine |
| opencode completion block (inline) | about 0 | only defines a function and a compdef; opencode is NOT run at start. Not a cost. |

Per-prompt costs (these explain command_lag 32.6 ms vs 10 ms target): `starship prompt` 7.7 ms (sync), `_zsh_autosuggest_start` 5.9 ms, `_direnv_hook` 1.9 ms, `atuin history start` (preexec) 5.6 ms, `_flush_ysu_buffer` 0.35 ms, the three `_check_*aliases` preexec hooks of you-should-use (not separately measured), fast-syntax-highlighting redraw. Sum of measured hooks is about 21 ms; the rest is highlighting/redraw and zsh-bench's own per-command overhead.

### A4. Ranked changes (zsh)
1. Cache `entire completion zsh` like the uv cache (write to ~/.cache/zsh/entire-completions.zsh when missing or when the binary is newer; `source` it). Saves about 15 ms at start (first_prompt_lag 97 -> about 82). Risk: stale after entire upgrades; use `[[ bin -nt cache ]]` test. Highest value, lowest risk.
2. compinit -C (plus a periodic full rebuild, for example when the dump is older than 24 h, via a glob qualifier `(#qN.mh+24)`). Saves about 6 ms (compaudit 5 ms + check). Risk: a new completion in fpath is not seen until the dump is rebuilt (`rm ~/.cache/zsh/zcompdump`). The uv/entire sourced files call compdef directly, so not affected.
3. command_lag: biggest miss (32.6 vs 10 ms). Candidates, each estimate from the loops above, not re-benchmarked as a config change: drop `_direnv_hook` if direnv is rarely used or lazy-load it (about 2 ms/prompt); starship `command_timeout`/disable slow modules (prompt 7.7 ms, `os` module alone 7 ms in `starship timings` - disable `[os]`, likely saves several ms/prompt); autosuggest async is already used, `_zsh_autosuggest_start` 5.9 ms is only the hook cost. Expect to get to about 20-25 ms, not to under 10, without dropping plugins. Risk: low.
4. zcompile the plugin files (`zcompile` of fzf-tab, fast-syntax-highlighting, autosuggestions, uv-completions.zsh, zcompdump). Estimated 3-6 ms total; not measured. Marginal, borderline; skip unless doing 1-2 anyway.
5. you-should-use: 3 preexec hooks. Not measured. Remove only if the reminders are not wanted.
Not worth it (below 5 ms): replacing atuin/fzf/starship/direnv `eval` init with cached output (1-2 ms each), zoxide (already lazy), the opencode completion block (0 ms), moving plugins to a manager.

## Part B - boot start-up

### B1. systemd-analyze
Startup finished in 6.739 s (firmware) + 5.265 s (loader) + 15.528 s (kernel) + 13.697 s (userspace) = 41.231 s. graphical.target at 13.697 s userspace.
- Firmware 6.7 s: vendor firmware (HP), not changeable from the OS except the BIOS settings (fast boot, no logo/network boot). `systemctl reboot --firmware-setup` to reach it.
- Loader 5.3 s: GRUB 2.16. Includes the GRUB menu timeout if not 0 and the LUKS-unlock-in-GRUB work if cryptodisk is used (cmdline has `cryptdevice=`, the encrypted-hook style, so the unlock is in the initrd, not in GRUB). Check `GRUB_TIMEOUT` in /etc/default/grub (not read: needs no sudo but was not looked at). Not measured further.
- Kernel+initrd 15.5 s: `systemd-analyze` does not split initrd here (boot loader does not pass the EFI stub timing). This stage contains the LUKS passphrase typing time, which is user time, not a defect. Kernel cmdline: `quiet loglevel=3 zswap.enabled=0 rootfstype=btrfs`; no `rd.` options.
- Userspace 13.7 s, but dominated by one chain (B2). Journal: first user-session login at 32.8 s monotonic, Hyprland session target at 35.7 s.

### B2. blame and critical chain (system)
Top: NetworkManager-wait-online 5.926 s, docker.service 5.366 s, man-db 1.15 s, systemd-binfmt 0.99 s, dev-mapper-root.device 0.35 s, tailscaled 0.28 s, ldconfig 0.25 s, NetworkManager 0.17 s.
Critical chain: graphical.target @13.697 s <- multi-user.target <- docker.service @8.33 s +5.37 s <- network-online.target @8.33 s <- NetworkManager-wait-online @2.40 s +5.93 s <- NetworkManager @2.23 s.
So 11.3 s of the 13.7 s userspace is one serial chain: wait-online (5.9 s) then docker (5.4 s). Docker waits on network-online.target (`After=network-online.target` in its unit). Docker has two running containers (sdb-cli) with restart policy; the 5.4 s is mostly daemon start plus container restore.
Note: sddm started at 17.9 s monotonic, which is during the chain, so the login screen is NOT blocked by it (display-manager does not wait for multi-user). The chain delays only `systemd-analyze`'s "finished" number and anything After=multi-user. So the felt saving is smaller than the number suggests; see B5.

### B3. User manager
`systemd-analyze --user blame`: claude-archive.service 2 min 48 s (a nightly oneshot at 00:00, not a boot item; ignore), xdg-desktop-portal 649 ms, xdg-desktop-portal-gtk 583 ms, rest under 25 ms. Critical chain: default.target @89 ms, nothing slow. graphical-session.target @17.76 s (user-session time base). User session start is fast.

### B4. Warnings and failures
`systemctl --failed` and `systemctl --user --failed`: 0 units each. Journal warnings (this boot, since Dec 3 13:58): mostly firmware/driver noise. Real or worth noting:
- Bluetooth: `hci0: Execution of wmt command timed out` at 13:58:35 (MediaTek chip firmware init, about 5 s late; Bluetooth still ran). Cosmetic unless Bluetooth fails.
- `FAT-fs (nvme0n1p1): Volume was not properly unmounted` - ESP was dirty after the previous power-off; run fsck.vfat on the ESP once (needs root; not done).
- `amdgpu EDID checksum invalid`, `AMD-Vi firmware bug`, `hp_wmi ... fan settings -22`, `ACPI BIOS Error ... EC0._Q0A.WCCD` (15:55): BIOS bugs, no action.
- `regulatory.db` load fails: install wireless-regdb (low value).
- dbus: `swaync` and `dunst` both ship org.freedesktop.Notifications service files; both packages installed, one is redundant. Cosmetic.
- `bluetooth.service ConfigurationDirectory mode 555 vs 755`: cosmetic; `chmod 755 /etc/bluetooth` clears it.
- `org.freedesktop.home1` not found (accounts-daemon, repeats): harmless noise.
- gnome-keyring "already registered" and xdg-desktop-portal "Inhibiting other than idle not supported" (repeats, about every 5-60 min): noise from the Hyprland portal backend.
No real boot-time failure.

### B5. Enabled services not needed at boot (system)
Enabled: bluetooth, docker, netbird, NetworkManager (+dispatcher, wait-online), sddm, sshd, systemd-resolved, systemd-timesyncd, tailscaled, getty@, nix-daemon.socket, resolved sockets, userdbd.socket. Also running but not in enabled list: iwd (dependency of NetworkManager wifi backend), containerd (dependency of docker), upower, power-profiles-daemon, accounts-daemon, rtkit.
| unit | boot cost | safe to disable? |
|---|---|---|
| NetworkManager-wait-online.service | 5.93 s on the critical chain | Yes for a desktop laptop. Needed only by units that use network-online.target; here that is docker (After/Wants) and perhaps tailscaled/netbird. Disable: `systemctl disable NetworkManager-wait-online`. Docker then starts in parallel with the network. Risk: docker starts before network, harmless for local containers. Saves 5.9 s of userspace time, and about 5.9 s "finished" time. Low risk. Felt boot time: small, since sddm is not behind it. |
| docker.service (+containerd) | 5.37 s +93 ms, serial after wait-online | Make it socket-activated only: `systemctl disable docker.service` and keep `docker.socket` enabled (it is already `enabled`). First `docker` command then starts the daemon. Saves 5.4 s of userspace and about 100 MB RAM until used. Risk: first docker call is 5 s slower; containers with restart policy (two sdb-cli containers are running) do not autostart until docker is first used. Needs the user's call. Safe otherwise. |
| tailscaled | 0.28 s | Not on critical path; keep if used. Save under 0.3 s: not worth it. |
| netbird.service | not in blame top (under 30 ms); running | Manual install. Both tailscale and netbird are running: one is likely redundant. Not a boot-time gain (under 30 ms) but removes a root daemon and a VPN interface. Safe to disable if netbird is unused. |
| man-db.service | 1.15 s | Not in the chain (timer-started, runs in parallel); `systemctl mask man-db.service` or disable man-db.timer. Little felt effect. |
| systemd-binfmt | 0.99 s | Parallel; from binfmt.d entries (qemu/wine/docker). Not worth it. |
| sshd | 41 ms | Disable only if not used. Not worth it for time. |
| bluetooth | small | keep if used. |
| dnsmasq, cliphist (user): dnsmasq is not enabled or running. cliphist.service is a user unit, enabled, not in blame (under 7 ms): keep. voxtype and campaign-dashboard user services: tiny cost. |
Mind the order: disabling only wait-online leaves docker at 5.4 s but now parallel; disabling docker.service but keeping wait-online still pays 5.9 s. To shorten the "finished" number you need both or wait-online alone (then graphical.target is limited by docker at about 5.4 s + 2.4 s = 7.8 s, i.e. save about 5.9 s).

### B6. Login to desktop
journalctl --user -b (monotonic): sddm helper session opened 32.83 s (after the user typed the password at the sddm greeter, greeter started about 19 s); user manager "Main User Target" reached 18.06 s (that is the greeter's user), Hyprland session target and graphical.target reached 35.73 s; xdg-desktop-portal-hyprland up at 35.19 s; voxtype OSD (quickshell) launched 36.2 s. So Hyprland session ready about 2.9 s after the password was accepted. DMS (DankMaterialShell) is started by the compositor config, not a systemd user unit, so there is no journal line for it; nearest evidence is quickshell activity at 36.2 s (voxtype's own OSD), so DMS readiness is not timed. To measure it, add a unit or log line to the Hyprland exec of DMS (not done, read-only task).
Total picture: power button to login screen about 18 s after kernel start (plus 12 s firmware + loader); password to desktop about 3 s. The login-screen time is dominated by firmware 6.7 s, loader 5.3 s and kernel/initrd/LUKS 15.5 s, all outside the services above.

## Ranked changes overall
| # | change | saving | risk |
|---|---|---|---|
| 1 | Check GRUB_TIMEOUT (loader 5.3 s); set to 0 or 1 with `GRUB_TIMEOUT_STYLE=hidden` | up to about 4-5 s (if timeout is 5) | low; not verified, /etc/default/grub not read |
| 2 | Disable NetworkManager-wait-online | 5.9 s userspace; little felt | low |
| 3 | docker socket-activated only | 5.4 s userspace; little felt | medium: containers do not autostart |
| 4 | Cache `entire completion zsh` | about 15 ms per shell | low |
| 5 | compinit -C with 24 h rebuild | about 6 ms | low |
| 6 | Starship `[os]` off, direnv lazy (command_lag) | about 5-10 ms per prompt, estimate | low |
| 7 | BIOS fast boot options; firmware 6.7 s | unknown, 1-3 s | low, in BIOS |
| 8 | Dirty ESP: fsck.vfat once | prevents a boot-time error | low |
| - | zcompile plugins, replacing eval inits, opencode block, zoxide | under 5 ms | not worth it |

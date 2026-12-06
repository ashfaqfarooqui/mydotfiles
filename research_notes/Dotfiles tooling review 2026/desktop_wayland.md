# Desktop / Wayland stack review (as of 2026-12-04)

Status: complete (budget-limited; see Gaps per section)

Note: the task budget was 30 tool calls; low-use tools get one line. GitHub API rate limit hit, so several versions come from secondary coverage.

## Compositor: stay on Hyprland, or move (niri, Sway, River, COSMIC, Mango, Plasma)

### Takeaway
Verdict: KEEP Hyprland 0.57.2. The Lua migration is already done on this machine, which was the main churn risk. Moving to niri would cost a rewrite of keybindings, window rules and the cycle-layout script for little gain on a keyboard-driven laptop; revisit only if scrolling layout appeals.

### Cited Findings
- Installed and latest: Hyprland 0.57.2, tag published 2026-11-09 (checked locally with `hyprctl version`, and GitHub releases API: https://github.com/hyprwm/Hyprland/releases). Local, read-only check.
- Hyprland 0.55 moved config to Lua; hyprlang was announced as supported for 1-2 releases after 0.55 — [hypr.land news](https://hypr.land/news/26_lua/). One secondary source says 0.57.0 dropped legacy hyprland.conf entirely (PR #15539) — [linuxcompatible](https://www.linuxcompatible.org/story/hyprland-0570-released-legacy-conf-dropped-window-wobble-arrives/); unconfirmed against official notes. This repo's hyprland.lua is already Lua. Leftover legacy files in hypr/.config/hypr (hypridle.conf, hyprlock.conf, hyprpaper.conf, hyprlock-colors.conf, empty monitors.conf and workspaces.conf) are separate programs' configs except the two empty ones, which are dead.
- Churn warning: community thread "Each new 0.5x version changes everything" — [forum.hypr.land](https://forum.hypr.land/t/each-new-0-5x-version-changes-everything/1622). Authoritative Lua reference is the wiki, versioned — [wiki.hypr.land](https://wiki.hypr.land/Configuring/Start/).
- niri: latest release found is 26.04 (about 2026-04-25) with background blur, optional config includes, screencast IPC; 25.11 added Alt-Tab switcher. Repo moved to niri-wm/niri — [AlternativeTo](https://alternativeto.net/news/2026/4/wayland-compositor-niri-26-04-adds-blur-effects-pointer-warping-and-optional-includes/), [Neowin](https://www.neowin.net/amp/niri-2604-lands-with-long-awaited-blur-support/). I could not confirm a later release.
- DMS supports niri as well as Hyprland (greeter docs show per-compositor config) — [danklinux.com](https://danklinux.com/docs/dankgreeter).

### Inferences
- Cost of niri: rewrite of 8 Lua config files into KDL, loss of Hyprland-specific rules, hyprctl-based scripts and `dms ipc` binds need re-mapping; xwayland-satellite needed for X11 apps (Electron apps here run native Wayland, so low impact). Gain: stable config format, no Lua-era breakage. Not worth it unless Hyprland breaks.
- Sway/SwayFX, River, MangoWC, COSMIC, Plasma: not researched in depth (budget); no evidence they beat the current fit.

### Gaps
- Sway/SwayFX, River, MangoWC, COSMIC, Plasma 6 releases not checked. niri after 26.04 not confirmed. hyprscrolling vs native scrolling layout status not checked.

## DankMaterialShell vs Noctalia, Caelestia, HyprPanel, Waybar

### Takeaway
Verdict: KEEP DMS. It is active, broad (bar, notifications, launcher, lock, idle, clipboard, wallpaper, night mode) and matches how the user already works. Noctalia v5 is the only serious rival and is a younger C++ rewrite, reportedly less customizable.

### Cited Findings
- Installed: `dms v2.1.2` CLI (local `dms version`), quickshell 0.3.2-1 (Quickshell release 2026-10-08, GitHub API). Coverage names DMS 1.5 (Aug 2026, Frame Mode, calendar, display profiles, Hyprland Lua configs) and 1.6 "Marble Tabby" (Dank Island bar, faster IPC, greeter split out) — [linuxiac 1.5](https://linuxiac.com/dankmaterialshell-1-5-adds-frame-mode-for-a-more-polished-wayland-desktop/), [linuxiac 1.6](https://linuxiac.com/?p=218768). The version numbers (CLI 2.1.2 vs shell 1.6) conflict or use separate schemes; unresolved.
- Noctalia: v5 is a native C++ rewrite (no Quickshell), 5.6 on 2026-12-01 — [LinuxToday 5.6](https://www.linuxtoday.com/blog/noctalia-5-6-wayland-shell-improves-fractional-scaling-and-performance/), [linuxcompatible 5.0.1](https://www.linuxcompatible.org/story/noctalia-501-stable-release-groundup-rewrite-and-6x-memory-reduction-for-linux/). Commenters call v5 lighter but less customizable than v4 — [lemmy](https://lemmy.world/post/51520871) (anecdotal).
- Fedora 44 MiracleWM spin defaults to DMS — [Fedora wiki](https://www.fedoraproject.org/wiki/Changes/DankFedoraMiracleWM).
- DMS idle covers auto-lock, screen off, suspend; its README claims it replaces hypridle/hyprlock — project claim only. This repo's DMS settings have acLockTimeout 300, lockBeforeSuspend true (local settings.json). Lock bound to `dms ipc call lock lock` in keybindings.lua.

### Redundancy check on this machine (read-only)
- Running now: only `dms`, `polkitd`, and `qs` (voxtype's own quickshell panel). NOT running: waybar, swaync, hypridle, hyprpaper, hyprlock, hyprsunset, nm-applet, hyprpolkitagent, polkit-kde-agent, blueman. So the whole fallback stack is idle; it is installed only for the `use_dms=false` path in autostart.lua.
- `cliphist.service` IS enabled and running (systemctl --user) even though autostart.lua says cliphist is only for the fallback. Redundant with the DMS clipboard: disable it (`systemctl --user disable --now cliphist`) unless something else uses it. Check keybindings first (none seen in the grep).
- No polkit agent process was running at all besides polkitd; autostart.lua comment says DMS provides polkit. Both hyprpolkitagent and polkit-kde-agent are therefore unneeded; polkit-kde-agent is not even started anywhere.
- Atuin history counts: rofi 5, hyprsunset 10, hyprshade 3, wlogout 3, nwg-displays 1, wofi 0, hyprpicker 0, tesseract 0, grim 0, slurp 0 (atuin local; shell-launched only, keybind use not counted).

### Per-tool verdicts
- waybar 0.16.0, wttrbar, swaync 0.12.6, wlogout 1.2.2, nm-applet, hyprpaper, hypridle, hyprlock: remove if you accept no fallback. Keep as a bundle only if the pre-dms fallback matters (a git tag `pre-dms` already preserves the old setup per autostart.lua, so removal is recoverable). wttrbar is waybar-only.
- wofi: unused (0), not referenced; remove.
- rofi 2.1.2: keep only for rofi-rbw (Bitwarden) and `rofi -show window` (SUPER+ALT+Tab) and keybind-help fallback. Needed while rbw flow stays.
- hyprsunset (10 uses) and hyprshade (3): DMS has a nightMode widget; test whether DMS night mode covers it, then drop hyprsunset/hyprshade. Not verified.
- xdg-desktop-portal-wlr: installed but autostart restarts only -hyprland and portal; -wlr is redundant on Hyprland. Remove (portal-hyprland + -gtk are the usual pair). Running services confirm only -gtk and -hyprland are active.
- blueman + bluetui: DMS has a Bluetooth widget; blueman tray not running; remove blueman if bluetui suffices.
- hyprpicker (0 uses), tesseract (0 uses): candidates to remove; not bound to keys.

### Gaps
- Caelestia, HyprPanel, AGS/Ignis shells not checked (no budget; HyprPanel status unknown). DMS plugin ecosystem and stability not verified. Whether DMS night mode and polkit actually work here untested (read-only).

## Launchers

### Takeaway
Verdict: keep the DMS launcher for apps and clipboard; keep rofi for rbw and window switching. No change needed.

### Cited Findings
- Vicinae (Raycast-like, C++/Qt): calculator with history, clipboard history via ext-data-control-v1 — [docs.vicinae.com](https://docs.vicinae.com/clipboard), [GitHub](https://github.com/vicinaehq/vicinae), AUR `vicinae` (https://aur.archlinux.org/packages/vicinae). Version/date not confirmed.
- Walker was tried by the user and removed (per brief).

### Inferences
- Vicinae would duplicate DMS launcher + clipboard; extra daemon, little gain. rofi-rbw has no DMS equivalent found.

### Gaps
- anyrun, fuzzel, walker v2 not researched; no DMS-native Bitwarden/rbw plugin search done.

## Screenshots, OCR, recording

### Takeaway
Verdict: keep hyprshot 1.3.0 for window/region-to-clipboard (it uses grim+slurp). Add satty only if annotation is wanted.

### Cited Findings
- Local: hyprshot 1.3.0, grim 1.5.0, slurp 1.5.0 installed; binds SUPER+P and SUPER+CTRL+P use `--clipboard-only`.
- DMS 1.6 coverage mentions screenshot operations being faster, implying DMS ships its own screenshot capability — [linuxiac 1.6](https://linuxiac.com/?p=218768); not verified as a replacement for hyprshot.

### Gaps
- satty, swappy, gpu-screen-recorder, wf-recorder, OBS versions not researched. tesseract unused in history; no OCR keybind exists.

## File managers

### Takeaway
Verdict: keep, but note Flux is pre-1.0 and installed as a -git AUR build.

### Cited Findings
- Flux v0.8.0 released 2026-11-02 (GitHub API killown/flux); installed `flux-filemanager-git v0.8.0.r35` (local pacman -Q), so active development. yazi 26.9.1 installed (local).

### Gaps
- Nautilus/Thunar/Dolphin/Nemo/COSMIC Files comparison and xdg-desktop-portal-termfilechooser not researched. Flux maturity (bugs, licence) unverified.

## Login, lock, session

### Takeaway
Verdict: keep sddm for now; greetd + dms-greeter is the only attractive switch, and only if you want DMS-themed login. The lock is already DMS.

### Cited Findings
- Installed: sddm 0.21.0, sddm-silent-theme 1.5.1 (not required by other packages; a recent commit scales the laptop panel on login), uwsm 0.27.2, hyprlock 0.9.7 and hypridle 0.1.8 (installed, not running).
- DMS greeter: greetd-based, docs at [danklinux.com/docs/dankgreeter](https://danklinux.com/docs/dankgreeter); AUR `greetd-dms-greeter-bin` / `-git` ([AUR](https://aur.archlinux.org/packages/greetd-dms-greeter-bin)). v1.4.4 notes mention fingerprint/U2F via Quickshell PAM for the greeter — [newreleases.io](https://newreleases.io/project/github/AvengeMedia/DankMaterialShell/release/v1.4.4). Setup needs a `greeter` user, symlinks and `dms greeter sync`.
- hyprlock supports fingerprint via libfprint (secondary summary only).

### Inferences
- Switching to greetd costs a login-path migration on a laptop with a fingerprint reader and a freshly tuned sddm scale fix; gain is cosmetic. Not recommended now.

### Gaps
- DMS lock fingerprint support not verified (fprintd is installed). ly/tuigreet/regreet not researched. uwsm best-practice doc not read.

## Top recommendations (ranked)
1. Disable cliphist.service: it runs although DMS has its own clipboard (local evidence).
2. Remove idle fallback bits you do not run: polkit-kde-agent, hyprpolkitagent, xdg-desktop-portal-wlr, wofi; consider wlogout, swaync, waybar, wttrbar, nm-applet, hyprpaper, hypridle, hyprlock only if you drop the `use_dms=false` fallback (the `pre-dms` tag preserves it).
3. Test DMS night mode against hyprsunset and hyprshade; remove them if it covers the use.
4. Keep Hyprland 0.57.2 + DMS; do not move to niri or Noctalia now. Re-check Noctalia v5 in a few months.
5. Keep rofi + rofi-rbw (no DMS equivalent found), hyprshot, Flux, yazi, sddm.
6. Delete dead empty hypr/monitors.conf and workspaces.conf if nothing sources them.

## Unanswered
Sway/River/Mango/COSMIC/Plasma, Caelestia/HyprPanel, anyrun/fuzzel, satty/recorders, file-manager comparison, termfilechooser, ly/regreet, niri post-26.04 releases, exact DMS release date and version scheme.

# Terminals, multiplexers and remote sessions

Status: complete (tool budget reached; gaps listed at the end)
Research date: 2026-12-04. Local checks were read-only (ghostty/kitty/tmux configs, tmux -V, pacman -Q and pacman -Si).

Local facts: ghostty 1.4.0-2 (Arch extra), kitty 0.51.1-1 (installed), tmux 3.8-1 (installed). Not installed: zellij, wezterm, foot, alacritty, rio, mosh, sesh, tmuxifier, eternal-terminal.
Config facts: ghostty/.config/ghostty/config sets `shell-integration-features = no-cursor,ssh-env`. Hyprland keybinds (hypr/.config/hypr/conf/keybindings.lua) open `ghostty`; yazi and lazygit open via `ghostty --class=dev.lazygit.float -e ...`. tmux/.tmux.conf loads 11 plugins (listed under tmux). Kitty config: kitty/.config/kitty/kitty.conf plus .bak.

## 1. Ghostty (terminal)
Verdict: KEEP (single terminal).
Evidence:
- Ghostty 1.4.0 is the current major release, Oct 2026 (release notes: https://ghostty.org/docs/install/release-notes/1-4-0 ; the month comes from the omgubuntu article URL /2026/10/, not from the primary page). Release notes say: 172 contributors, 2,889 commits, 7 months of work. Arch extra has 1.4.0-2 (pacman -Si, read locally).
- 1.4.0 adds a full Kitty graphics implementation incl. animation and relative placements ("first non-Kitty terminal to do so") (same release notes page). Big performance and memory gains.
- 1.4.0 fixes several security advisories, including a paste carriage-return bug (GHSA-4hwh-wx3w-3fqg) and tmux control-mode crashes (GHSA-hcr9-7hcr-mjm8, affecting 1.3.0 and 1.3.1). Local install is 1.4.0, so it is covered.
- 1.3.0 (Mar 2026) added scrollback search and click-to-move-cursor (search snippet, https://ghostty.org/docs/install/release-notes/1-3-0 , not fetched).
- SSH: `ghostty +ssh` is a drop-in ssh wrapper that sets up the remote terminal; it requires 1.4.0 (https://ghostty.org/docs/features/ssh). It forwards COLORTERM, TERM_PROGRAM, TERM_PROGRAM_VERSION via SendEnv; the remote sshd must AcceptEnv them.
- Shell integration documented at https://ghostty.org/docs/features/shell-integration : bash, elvish, fish, nushell, zsh; jump_to_prompt; prompt cursor bar; new terminals start in the previous cwd; optional sudo and ssh wrapping (off by default).
- Config options (https://ghostty.org/docs/config/reference): `ssh-env` and `ssh-terminfo` both exist. ssh-terminfo installs Ghostty's terminfo on remote hosts with infocmp locally and tic remotely; with both on, TERM becomes xterm-ghostty. The default of ssh-terminfo was not extracted (unconfirmed).
- Linux bugs found: only a keyboard/compose issue on wlroots compositors (Ghostty discussion #8894, https://github.com/ghostty-org/ghostty/discussions/8894). Its date is not confirmed. No Hyprland-specific crash, AMD-GPU, or fractional-scaling bug was found; the GTK OpenGL docs (https://ghostty.org/docs/help/gtk-opengl-context) say a GL context failure is an environment issue (Mesa 25.2.0 regression as a historical example).
- Packaging: Linux is GTK4 with Wayland and X11 since Ghostty 1.2 (search snippet).
Gain for this user: one terminal; Kitty graphics gives yazi image previews (inference: yazi uses the Kitty protocol, not verified here); ssh-env and +ssh cover the remote-env problem.
Cost: none beyond config edits.
Upgrade path: drop-in, same version.

## 2. Kitty (terminal) and kitten ssh
Verdict: REMOVE after the `s` alias moves to ghostty +ssh (or keep only if kitten-ssh features are needed).
Evidence:
- Kitty 0.51.1 dated 2026-11-23 (changelog: https://sw.kovidgoyal.net/kitty/changelog/). Arch: installed 0.51.1-1 (local).
- kitten ssh: "Truly convenient SSH" (https://sw.kovidgoyal.net/kitty/kittens/ssh/). Wraps ssh, copies shell and editor config to the remote, reuses connections, and sets per-host colour schemes. Limit: needs a pre-compiled kitten binary for the remote architecture. Configured in ~/.config/kitty/ssh.conf.
- Kitty-only features that might justify keeping it: kitten ssh (above) and kitty remote control (`kitten @`). This user's usage shows no sign of remote control (not researched in depth).
Gain of removing: one fewer terminal config to maintain; the `s` alias keeps working through ghostty +ssh.
Cost: the remote-side copy of shell config that kitten ssh does automatically is lost; the remote host must have AcceptEnv for the Ghostty variables.
Note: last direct use was Oct 2025 (from the brief; not re-verified with atuin).

## 3. WezTerm, foot, Alacritty, Rio (alternatives)
Verdict: no change; none needed.
Evidence:
- WezTerm: the GitHub releases page as cached shows 2024-02-03 as the newest release (https://github.com/wezterm/wezterm/releases). A Gentoo ebuild for a 2026-06-16 snapshot exists (search only). Maintenance status unconfirmed; the official changelog is https://wezterm.org/changelog.html.
- Arch extra: wezterm 20240203 (pacman -Si, 20240203.110809.5046fc22.r869.g76b606ec5-4), foot 1.28.0-2, alacritty 0.17.0-1, rio 0.5.32-1 (all pacman -Si, local).
- No upstream release dates for foot, alacritty or rio were checked.

## 4. tmux (multiplexer)
Verdict: KEEP (3.8 installed; use it for detach/attach and remote persistence).
Evidence:
- tmux 3.8 is the latest release on the GitHub releases page; the page lists 09 Sep for 3.8 without a year (https://github.com/tmux/tmux/releases). The year is not confirmed and search snippets give Oct 2026 dates (conflict; unconfirmed). Release notes are in the CHANGES file for 3.8 (https://raw.githubusercontent.com/tmux/tmux/3.8/CHANGES , linked from the release page, not fetched).
- 3.8 content (search snippets, linuxiac.com article, not the primary CHANGES): redesigned hooks, floating-pane move/resize/swap, built-in themes and a fuzzy switcher (one source only, unconfirmed). Upgrade note: a full restart of tmux is needed after upgrading; tmux-resurrect and tmuxinator need updates for the new format (linuxiac article, unconfirmed).
- Installed: tmux 3.8-1 (local), so no upgrade is needed.

## 5. Zellij (multiplexer)
Verdict: NOT NEEDED now; keep as an alternative only if tmux is dropped. Add nothing.
Evidence:
- 0.44.0 (native Windows, HTTPS attach to remote sessions with `zellij attach https://...`, read-only sharing `zellij watch`, CLI automation): https://zellij.dev/news/remote-sessions-windows-cli/
- 0.45.0 (nested-session handling, Kitty graphics protocol, convert-config and convert-layout subcommands removed; paste-buffer read is opt-in and explicitly warned about): search snippets (https://zellij.dev/news/nested-sessions-kitty-graphics-new-ui/ , not fetched). 0.45.1 patch exists.
- 0.46 per AlternativeTo (Nov 2026): built-in terminal, attention inbox for AI agents, session previews (search snippet; fetch returned 403, unconfirmed).
- Arch extra: zellij 0.46.1-1 (pacman -Si).
- Gain for this user: none that Herdr plus tmux do not already cover. Zellij's HTTPS remote attach is the only feature that could replace a remote tmux, and it needs the web server running on the remote host.
Cost: tmux plugins and layouts would need rewriting.

## 6. tmux plugins (from tmux/.tmux.conf)
Plugins: 27medkamal/tmux-session-wizard, christoomey/vim-tmux-navigator, dreamsofcode-io/catppuccin-tmux, jimeh/tmuxifier, joshmedeski/tmux-nerd-font-window-name, sainnhe/tmux-fzf, tmux-plugins/tmux-resurrect, tmux-plugins/tmux-sensible, tmux-plugins/tmux-yank, tmux-plugins/tpm, wfxr/tmux-fzf-url.
- catppuccin-tmux: the config loads dreamsofcode-io/catppuccin-tmux. The official repo is catppuccin/tmux, which the search returned with a pinned v2.3.0 tag in its install docs (https://cdn.jsdelivr.net/gh/catppuccin/tmux@main/README.md). Verdict: REPLACE the source with the official catppuccin/tmux (unconfirmed which is newer; fork status not checked).
- tmux-resurrect: AUR tmux-resurrect 4.0.0-1 (https://aur.archlinux.org/pkgbase/tmux-resurrect). 3.8 compatibility not confirmed. Verdict: KEEP, but check it after the 3.8 upgrade (restart tmux fully).
- tmux-session-wizard, tmuxifier: no maintenance data found (unconfirmed). Verdict: OVERLAPS with sesh (see 7). Consider REMOVE if sesh is adopted.
- tmux-sensible, vim-tmux-navigator, tmux-yank, tmux-nerd-font-window-name, tmux-fzf, tmux-fzf-url, tpm: not researched (gap).

## 7. Session managers
- sesh: joshmedeski/sesh, MIT, zoxide-based (https://github.com/joshmedeski/sesh ; search snippet). Latest seen: v2.29.0 (newreleases.io, date unconfirmed). Not in Arch extra (pacman -Si empty); AUR package name not confirmed.
- Name collisions: willothy/sesh is an unrelated Rust terminal session tool.
- tmuxifier: not in Arch extra; AUR status unconfirmed.
Verdict: ADD sesh only if tmux is kept and session switching is still a daily action; otherwise keep tmux-session-wizard. Gain: one tool that merges wizard and zoxide jumps. Cost: a rewrite of the session bindings.

## 8. Remote persistent sessions
- mosh: latest stable 1.4.0 (Oct 2022) per mosh.org and Wikipedia snippets (search only; https://mosh.org/ not fetched). Arch extra: mosh 1.4.0-36 (pacman -Si, local). Mosh is UDP and survives roaming and Wi-Fi/VPN changes. The search snippet says 1.4.0 added OSC 52 clipboard copy (unconfirmed). Verdict: ADD for flaky links; the remote side needs mosh-server and UDP ports open. Gain: solves the Wi-Fi/VPN drop problem that the brief cites. Cost: no native Ghostty integration check; not tested here.
- Eternal Terminal: upstream MisterTea/EternalTerminal, latest v7.0.0 per releasealert.dev (unconfirmed on GitHub). Not in Arch extra (pacman -Si empty); AUR unconfirmed. Verdict: OPTIONAL alternative to mosh (TCP, so it does not survive IP changes the way mosh does; it is for connections that need reconnects). Probably not needed given mosh.
- ssh ControlMaster/ControlPersist: standard OpenSSH options; no official source fetched. Verdict: KEEP (general ssh option, speeds up scp/rsync/sshfs; host config is out of scope).

## 9. Terminal features worth enabling (Ghostty options)
- ssh-terminfo = true alongside existing ssh-env (documented in https://ghostty.org/docs/config/reference). Gain: remote hosts get xterm-ghostty TERM with the terminfo installed.
- `ghostty +ssh --` as the ssh alias (https://ghostty.org/docs/features/ssh) in place of `kitten ssh` (the `s` alias).
- Not verified in this research: clipboard-write (OSC 52) default, notify-on-command-finish, image protocol for yazi, quick-terminal on Wayland. Config keys exist in the reference page (clipboard-write confirmed present; defaults unconfirmed).

## Gaps (could not answer or confirm)
- WezTerm maintenance status in 2026 (cached releases page shows 2024; no primary 2026 changelog read).
- Ghostty: AMD GPU, fractional-scaling and quick-terminal Wayland bugs; no primary bug tracker was searched.
- Kitty remote-control use: no evidence in usage data. The atuin query returned 0 rows for zellij/mosh/sesh/et, but the query was not validated, so usage conclusions from atuin are unconfirmed.
- Newcomers (Rio, others beyond the pacman list): not researched beyond Arch packages.
- Exact release dates for tmux 3.8 (year) and Zellij 0.45/0.46: sources conflict or are secondary.
- Maintenance of tmux-session-wizard, tmuxifier, catppuccin fork, sesh AUR packages: unconfirmed.
- Hacker News / Lobsters / Reddit sentiment: not searched (budget).

## Top recommendations (ranked by value to this user)
1. KEEP Ghostty 1.4.0. Add `ssh-terminfo` next to `ssh-env` in ghostty/.config/ghostty/config (ghostty.org/docs/config/reference).
2. REMOVE Kitty after moving the `s` alias to `ghostty +ssh --` (ghostty.org/docs/features/ssh). Keep kitty only if kitten ssh's copy-config behaviour is needed.
3. KEEP tmux 3.8 as the general multiplexer for remote persistence. Do not add Zellij.
4. ADD mosh (Arch extra 1.4.0-36) for remote sessions over flaky Wi-Fi or VPN, used with tmux on the remote host.
5. REPLACE the catppuccin-tmux source with the official catppuccin/tmux (verify it against the dreamsofcode-io fork first).
6. After the 3.8 upgrade, check tmux-resurrect. Consider replacing tmux-session-wizard and tmuxifier with sesh (unconfirmed AUR package) only if you want fewer plugins.

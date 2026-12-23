# dotfiles

My personal dotfiles, managed with [GNU Stow](https://www.gnu.org/software/stow/).

Run `just --list` to see the commands of this repo. Read `scripts/README.md` for what each script does.

## Layers

The repo has three layers. Each layer runs alone.

- **Dotfiles.** The stow packages with the tag `cli` or `desktop`, `zsh/` and `scripts/dotfiles/`. They work on any Linux where you installed the tools by hand. They call no package manager.
- **Arch packages.** The lists in `scripts/install/packages/` and `scripts/install/packages.sh`. This layer is for Arch Linux only.
- **Arch system.** The `/etc` packages, `scripts/install/system.sh`, the runbooks and the service lists. This layer is for Arch Linux only.

```mermaid
flowchart TD
  OS["3. Arch system<br/>/etc packages, root-config.sh,<br/>system.sh, network.sh, runbooks"]
  PKG["2. Arch packages<br/>packages.sh, package lists"]
  DOT["1. Dotfiles (any Linux)<br/>stow packages in ~"]
  OS -- "system.sh: checks that packages exist" --> PKG
  PKG -- "installs the tools" --> DOT
```

The diagram shows the order of an Arch install: system, then packages, then dotfiles. The dotfiles layer needs nothing from the other two. A missing tool does not break the shell.

## Dotfiles (any Linux)

1. Clone the repo to any path.
2. Install the tools by hand with the package manager of your distro. The next table lists the command names.
3. Export the GPG key `7A804BCB51DE2D88` from the Bitwarden vault to a file. Then run `gpg --import <file>` and delete the file.
4. Run `git-crypt unlock` in the repo.
5. Run `scripts/dotfiles/bootstrap.sh`. Add `--desktop` for the Hyprland session.
6. Run `scripts/dotfiles/check-shell.sh`. It exits 0 if zsh starts in a bare home folder with no error.

```sh
git clone <url> ~/mydotfiles
cd ~/mydotfiles
gpg --import <key-file>
git-crypt unlock
scripts/dotfiles/bootstrap.sh --desktop
scripts/dotfiles/check-shell.sh
```

| Use | Commands |
|-----|----------|
| Needed by `bootstrap.sh` | `zsh`, `git`, `stow` |
| Needed for the secrets | `gpg`, `git-crypt` |
| Needed by `zsh/conf/plugins.zsh` | `curl` |
| Used by the `cli` packages | `fzf`, `bat` (or `batcat`), `fd` (or `fdfind`), `eza`, `zoxide`, `atuin`, `starship`, `trash-put`, `dust`, `btm`, `duf`, `procs`, `uv`, `direnv`, `nvim`, `lazygit`, `yazi` |

`bootstrap.sh check` shows the tools that are missing and the lock state of each encrypted package. `bootstrap.sh --dry-run` prints each command and changes nothing. `--no-chsh` keeps the login shell.

`bootstrap.sh` skips `claude` and `sshs` if you did not run `git-crypt unlock`, and prints the unlock steps. Run it again after `git-crypt unlock`. The manifest `stow-packages.txt` tags each folder (`cli`, `desktop`, `system`, `none`) and gives its flags.

A missing tool does not break the shell. Each alias and each `eval` in `zsh/conf/` runs only if the tool exists.

For settings of one machine, add `zsh/hosts/<hostname>.zsh`. `.zshenv` loads it last, and stow does not link it. The file `zsh/hosts/42.zsh` is the example.

## Arch packages

The lists in `scripts/install/packages/` come from the packages of the laptop. Each group has its own file: `base`, `system`, `desktop`, `cli`, `dev`, `apps` and `aur`. The file `local.txt` holds the packages that you install by hand.

```sh
scripts/install/packages.sh install [--dry-run] [group...]
scripts/install/packages.sh drift
scripts/install/packages.sh prune [--dry-run]
scripts/install/packages.sh adopt [--dry-run] [group name...]
```

- `install` installs the groups. It builds `yay` from the AUR if `yay` is missing.
- `drift` compares the lists with `pacman -Qqe`. Exit 0 means that they match.
- `prune` removes the packages that no list names.
- `adopt` adds the packages that no list names to a list. With no names, it asks for the group of each package. A repo package goes at the end of `<group>.txt`. An AUR package goes in `aur.txt`, in the `# <group>` block.

To add a package, add its line to a list, or install it and run `adopt`. To remove a package, delete its line, then run `prune`.

## Tools outside pacman

These tools have no package, or they update themselves. Update each one with its own command.

| Tool | Where | Update command |
|---|---|---|
| pi | `~/.pi/agent/bin` | `pi update self` |
| claude | `~/.local/share/claude/versions` | `claude update` |
| llmctl | `~/.cargo/bin` (built from `~/playground/dockercompose/llmctl`) | `cargo install --path ~/playground/dockercompose/llmctl --locked --force` |

`~/.cargo/bin` stays on `PATH` for `llmctl`, so `zsh/.zshenv` reads `~/.cargo/env`.

## Arch system

Do these steps in order:

1. Do `scripts/install/BASE-INSTALL.md` for a new machine.
2. Run `scripts/install/system.sh check`. It needs no root. It runs `scripts/install/check-base.sh`, the checks of the base install.
3. Run `scripts/install/system.sh apply`. Use `--dry-run` first.
4. Do `scripts/snapper/RUNBOOK.md`, then `scripts/boot/RUNBOOK.md`.

`apply` does these steps in order: the base install checks, the package check, the root files, `network.sh` and the units in `services.txt` and `user-services.txt`. The `snapper` root package installs only after `scripts/snapper/RUNBOOK.md` stages 2 and 3. Before `apply`, copy `campaign-dashboard.service` to `~/.config/systemd/user/`.

The `networkmanager`, `pacman`, `sddm`, `systemd` and `snapper` packages hold files for `/etc`. Do not stow them. Root reads these files, and a link into the home folder lets a user process change what root runs. Install them as root-owned copies:

```sh
scripts/install/root-config.sh check
sudo scripts/install/root-config.sh install networkmanager pacman sddm systemd
```

The `check` mode shows if each target is `same`, `DIFF`, `MISSING` or a `LINK`. The `install` mode shows the diff and asks once for each package.

### Network (Hyprland / WiFi)

NetworkManager drives `iwd` (DMS uses `iwd`). Only one program may manage the Wi-Fi card. If `wpa_supplicant` or `systemd-networkd` also runs, Wi-Fi drops about once a minute.

Run once after install, and again if Wi-Fi starts to drop:

```sh
bash scripts/install/network.sh
```

The script:

1. Installs the root package `networkmanager` as root-owned copies with `root-config.sh`.
2. Masks `wpa_supplicant` and `systemd-networkd`.
3. Enables `iwd` and `NetworkManager`.
4. Disables `NetworkManager-wait-online` again if you disabled it before. Enabling `NetworkManager` also enables it (`Also=`). See stage 2 of `scripts/boot/RUNBOOK.md`.

Check: `systemctl is-active iwd NetworkManager wpa_supplicant systemd-networkd` shows `active active inactive inactive`, and `iw dev wlan0 get power_save` shows `off`.

## Configs managed

The tag comes from `stow-packages.txt`.

| Directory | Tag | Description |
|-----------|-----|-------------|
| `aerc/` | cli | [aerc](https://aerc-mail.org/) TUI email client |
| `agents/` | cli | The shared global skills, one copy in `.agents/skills/<name>/`. Stow puts them in `~/.agents/skills/`, where opencode reads them; the links in `claude/` make them visible to Claude Code. `git-crypt` encrypts all files in this package. See the section "Agent skills". |
| `atuin/` | cli | [atuin](https://github.com/atuinsh/atuin) shell history |
| `bat/` | cli | [bat](https://github.com/sharkdp/bat) cat replacement |
| `btop/` | cli | [btop](https://github.com/aristocratsoftware/btop) resource monitor |
| `chromium/` | desktop | Chromium browser flags |
| `claude/` | cli | [Claude Code](https://code.claude.com/docs) configuration: `settings.json`, `CLAUDE.md`, the status line script, `hooks/` and links to the shared skills in `agents/` (`skills/<name>`). `git-crypt` encrypts all files in this package. `bootstrap.sh` skips it while the repo is locked, because links to encrypted data make Claude Code show a Settings Error. Use `--no-folding`, because Claude Code writes its data (`projects/`, `plans/`) into `~/.claude`. |
| `claude-archive/` | cli | Daily job that keeps a copy of the Claude Code data off the machine: the script `claude-archive` and a systemd user timer. It compresses (`zstd`) and encrypts (`age`, public key only) the idle transcripts, the plans, the auto memory and `history.jsonl` into the git repo `~/claude-archive`, then pushes. It never deletes from the archive. After a good push it writes the time to `~/.local/state/claude-archive/last-push`. The script `claude-archive-restore` restores the archive into `~/.claude` with the key file. Test: `bash claude-archive/test/run-test.sh`. |
| `direnv/` | cli | [direnv](https://direnv.net/) `direnvrc`: loads nix-direnv |
| `dms/` | desktop | [DankMaterialShell](https://danklinux.com/) settings and plugin lock. Targets `~/.config/dms` (`~/.config/DankMaterialShell` is a link to it). Installed plugins are not tracked |
| `doom/` | cli | [Doom Emacs](https://github.com/doomemacs/doomemacs) config |
| `electron/` | desktop | Electron app flags (Wayland) |
| `fastfetch/` | cli | [fastfetch](https://github.com/fastfetch-cli/fastfetch) system info |
| `ghostty/` | desktop | [Ghostty](https://ghostty.org/) terminal emulator |
| `git/` | cli | Git config and aliases, global ignore file (`~/.config/git/ignore`), global pre-push secret scan (`~/.config/git/hooks/pre-push-secrets`, needs `gitleaks`; turned on by `[hook "secret-scan"]` in `.gitconfig`) |
| `gpg/` | cli | GPG agent config |
| `gtk/` | desktop | GTK theme config |
| `herdr-app/` | desktop | [Herdr](https://herdr.dev) app: keys, settings and the Catppuccin Mocha theme (the rest of `~/.config/herdr-app` is written by the app) |
| `himalaya/` | cli | [himalaya](https://github.com/pimalaya/himalaya) CLI email client (password from `secret-tool`) |
| `hypr/` | desktop | [Hyprland](https://hyprland.org/) compositor (Lua config), hypridle, hyprlock. The desktop shell is DankMaterialShell (`dms/`, `conf/dms.lua`); set `use_dms = false` in `conf/autostart.lua` to fall back to the waybar stack. The git tag `pre-dms` has the old `hyprland.conf` setup |
| `kitty/` | desktop | [Kitty](https://sw.kovidgoyal.net/kitty/) terminal config |
| `lazygit/` | cli | [lazygit](https://github.com/jesseduffield/lazygit) TUI |
| `mbsync/` | cli | [mbsync/isync](https://isync.sourceforge.io/) email sync |
| `networkmanager/` | system | `/etc` drop-ins: `iwd` Wi-Fi backend, Wi-Fi power saving off. `scripts/install/network.sh` installs them as root-owned copies |
| `nix/` | cli | `nix.conf`: flakes and `nix-command` |
| `nvim/` | cli | [Neovim](https://neovim.io/) config |
| `opencode/` | cli | [opencode](https://opencode.ai/) AI coding assistant |
| `pacman/` | system | `/etc/pacman.conf` (parallel downloads etc.) |
| `qt6ct/` | desktop | Qt 6 theme config |
| `rofi/` | desktop | [rofi](https://github.com/davatorium/rofi) launcher |
| `scripts/` | none | Install, check and runbook scripts. Not a stow package |
| `sddm/` | system | `/etc` drop-in for the SDDM login screen: scales only the laptop panel (`eDP`) to 1.5x. |
| `snapper/` | system | `/etc` files for snapper (root config). Install them only after `scripts/snapper/RUNBOOK.md` stages 2 and 3 |
| `sshs/` | cli | [sshs](https://github.com/quantumsheep/sshs) SSH host manager |
| `starship/` | cli | [Starship](https://starship.rs/) shell prompt |
| `swaync/` | desktop | [SwayNC](https://github.com/ErikReider/SwayNotificationCenter) notifications |
| `systemd/` | system | `/etc` logind drop-in: lid and charger behaviour |
| `tmux/` | cli | [tmux](https://github.com/tmux/tmux) terminal multiplexer |
| `voxtype/` | desktop | [Voxtype](https://github.com/peteonrails/voxtype) offline push-to-talk dictation |
| `vscode/` | desktop | VS Code / Cursor settings (`.config/Code/User/settings.json`) |
| `Wallpapers/` | none | Wallpaper images; `hyprpaper.conf` and `hyprlock.conf` point here. Not a stow package |
| `waybar/` | desktop | [Waybar](https://github.com/Alexays/Waybar) status bar (fallback when DMS is off) |
| `wlogout/` | desktop | [wlogout](https://github.com/ArtsyMacaw/wlogout) logout menu |
| `xdg/` | desktop | `mimeapps.list`: default applications |
| `yazi/` | cli | [yazi](https://yazi-rs.github.io/) terminal file manager (`SUPER+ALT+E`; `y` in zsh changes directory on quit) |
| `zed/` | desktop | [Zed](https://zed.dev/) editor settings and keymap |
| `zsh/` | cli | Zsh config: plain zsh, Starship prompt, self-managed plugins (`conf/plugins.zsh`) |

Apps write into the folders of some packages. The manifest gives these packages the flag `no-folding`, and `bootstrap.sh` sets it.

## Agent skills

Each global skill has one copy, in `agents/.agents/skills/<name>/`. Claude Code and opencode both read this copy.

- Stow puts the package `agents` into `~/.agents/skills/`. opencode reads that folder ([opencode skills](https://opencode.ai/docs/skills/)).
- `claude/.claude/skills/<name>` is a relative link to `../../../agents/.agents/skills/<name>`. Claude Code reads `~/.claude/skills/` and follows links ([Claude Code skills](https://code.claude.com/docs/en/skills)).
- opencode also reads `~/.claude/skills/`. It loads each skill name one time, so the two paths do not give two copies.
- `git-crypt` encrypts all files in `agents/`, as it does in `claude/`.
- `opencode/.config/opencode/skills/` holds no skills. Do not put skills there.

To add a global skill:

1. Make the folder `agents/.agents/skills/<name>/` with a `SKILL.md`.
2. In `claude/.claude/skills/`, run `ln -s ../../../agents/.agents/skills/<name> <name>`.
3. Run `git add agents/.agents/skills/<name> claude/.claude/skills/<name>`.
4. Run `scripts/dotfiles/bootstrap.sh` to restow `agents` and `claude`.

Some skills come from upstream projects (Readwise, Herdr, Obsidian). `scripts/skills/vendored-skills.txt` lists them. To update them, run `just skills-update`, review the changes that it prints, then commit them by hand.

A skill for one repo goes in `<repo>/.agents/skills/<name>/`, with the link `<repo>/.claude/skills/<name>` → `../../.agents/skills/<name>`.

## Lines that stay machine-specific

These lines hold an absolute path. The tool that reads each one does not expand `~` or `$HOME`.

- `gtk/.config/gtk-3.0/bookmarks:1` has `file:///home/ashfaqf/Nextcloud`. GTK reads each line as a URI, and a `file://` URI does not expand `~` or `$HOME`.
- `gtk/.gtkrc-2.0:4` has `include "/home/ashfaqf/.gtkrc-2.0.mine"`. GTK2 expands neither `~` nor `$HOME` in `include`. nwg-look writes this file.

The file `qt6ct/.config/qt6ct/qt6ct.conf` holds `~`. If you save in the qt6ct GUI, qt6ct writes an absolute path.

## Steps after an update of the repo

- Merge your live VS Code settings into `vscode/.config/Code/User/settings.json` before you restow `vscode`. Stow reports a conflict if the live file is a regular file.
- Run `sudo pacman -D --asexplicit fzf curl tailscale`. The lists name these packages, but pacman has them as dependencies, so an orphan cleanup can remove them.
- Restow `vscode`, `opencode`, `hypr` and `ghostty` with `scripts/dotfiles/bootstrap.sh --desktop`. They use `--no-folding` now. Then delete the old app files in the repo folders. List them with `git status --short --ignored -- opencode hypr ghostty`.

## tmux plugin manager

```sh
git clone https://github.com/tmux-plugins/tpm ~/.tmux/plugins/tpm
```

## GTK theme

```sh
# git clone https://github.com/Fausto-Korpsvart/Catppuccin-GTK-Theme
# cd theme && ./install.sh
```

## Mail (aerc + mbsync + davmail)

For Exchange/Office365 email setup, see [scripts/install/mail.sh](scripts/install/mail.sh).

## Fingerprint

[scripts/install/fingerprint.sh](scripts/install/fingerprint.sh) sets up the fingerprint
sensor. A fingerprint unlocks these:

- the DMS lock screen (`"enableFprint": true` in `dms/.config/dms/settings.json`; DMS uses its
  own PAM file)
- `sudo` (one `pam_fprintd` line in `/etc/pam.d/sudo`)
- polkit (the root package `fingerprint/`, installed as `/etc/pam.d/polkit-1`)

The SDDM login asks for the password only. gnome-keyring holds the mail password and unlocks
only from the login password. After a fingerprint login, the keyring stays locked and the mail
tools cannot read the password. Do not add `pam_fprintd` to `system-auth`, `system-login` or
`login`, because SDDM, `su` and the TTY login include them.

If `/etc/pam.d/sudo.pacnew` exists, merge it first (`sudo pacdiff`). Keep a root shell open
(`sudo -i`) while you change a PAM file. If the change is wrong, that shell can repair it.

```sh
scripts/install/fingerprint.sh check            # PASS, FAIL or WARN for each item; no root
scripts/install/fingerprint.sh enable --dry-run # show the root steps; change nothing
scripts/install/fingerprint.sh enable           # run the root steps with sudo
scripts/install/fingerprint.sh enroll           # enroll right-index-finger, then verify it
```

`fingerprint.sh disable` removes the `pam_fprintd` lines and `/etc/pam.d/polkit-1`. It keeps the
packages and the enrolled prints.

## Other notes

- Ensure `~/.authinfo` exists with credentials for Emacs/mail tools.
- Scala: use [Coursier](https://www.scala-lang.org/2020/06/29/one-click-install.html) for Scala toolchain management.
- Retired configs (i3, xmonad, GNOME install scripts, etc.) are in the git tag `old-configs`.

# Tools runbook: move the tools that are outside pacman into packages

You run this runbook by hand, as root where a command has `sudo`. Do the stages in order. Do not
go to the next stage until the **Check** of the stage passes.

Goal: `yay -Syu` must update every tool that has a package (findings F3, F4, F6 and F25, and the
"F4 refresh" section). Four old copies hide a newer pacman copy. Six more tools have a package
but come from an installer.

Decisions (D8): remove entire and llama. pi stays outside pacman (it has no package). netbird
stays and moves to an AUR package.

Versions checked on 2026-12-04:

- starship 1.27.0-1, uv 0.13.12-1, herdr-bin 0.9.5-1, protobuf 36.1-1 (installed)
- atuin 18.25.1-1, ty 1.1.0-1, yt-dlp 2026.11.23-1, git-filter-repo 2.47.0-3
- rustup 1.29.3-1, cargo-insta 1.49.0-1
- cargo-mutants 27.1.0-1 and netbird 0.84.1-1 (AUR)

The config edits for this runbook are already in the repo. `zsh/.zshenv` does not read
`~/.atuin/bin/env` any more. `zsh/.zshrc` does not have the entire completion block any more.
Do not run `scripts/install/root-config.sh install` for this runbook.

## Stage 0. Baseline

What: save the state before you change anything.

```bash
mkdir -p ~/tools-baseline
{
  date
  for c in starship uv uvx herdr protoc atuin ty yt-dlp git-filter-repo cargo rustc rustup \
           cargo-insta cargo-mutants netbird entire llama; do
    printf '%-16s' "$c"; which -a "$c" 2>/dev/null | tr '\n' ' '; echo
  done
  uv tool list
  cargo install --list
  rustup toolchain list
  netbird version
} > ~/tools-baseline/before-$(date +%F).txt
cat ~/tools-baseline/before-$(date +%F).txt
```

**Check:** the file lists each tool with its path. On 2026-12-04 `which -a starship` showed
`/usr/local/bin/starship` and then `/usr/bin/starship`.

**Back out:** none. The stage only reads state.

Source: the "F4 refresh" section of `FINDINGS.md` (campaign `tooling-review-2026`).

## Stage 1. Delete the copies that hide pacman copies

What: remove five old binaries. The pacman copy in `/usr/bin` is newer and is already installed.

| Path | Owner | Hidden pacman copy |
|---|---|---|
| `/usr/local/bin/starship` | none (root) | `starship` 1.27.0-1 |
| `~/.local/bin/uv` | none (installer) | `uv` 0.13.12-1 |
| `~/.local/bin/uvx` | none (installer) | `uv` 0.13.12-1 |
| `~/.local/bin/herdr` | none (installer) | `herdr-bin` 0.9.5-1 |
| `~/.local/bin/protoc` | none (installer) | `protobuf` 36.1-1 |

```bash
pacman -Q starship uv herdr-bin protobuf
sudo rm /usr/local/bin/starship
rm ~/.local/bin/uv ~/.local/bin/uvx ~/.local/bin/herdr ~/.local/bin/protoc
hash -r
```

Close the Herdr panes that run now. A running process keeps its old binary, and the new
`/usr/bin/herdr` starts after you open a new pane.

**Check:** `which -a starship uv uvx herdr protoc` shows only `/usr/bin` paths.

The uv completion cache (`~/.cache/zsh/uv-completions.zsh`) comes from uv 0.9.11. Delete it so
that the next shell makes a new one: `rm ~/.cache/zsh/uv-completions.zsh`.

**Back out:** `sudo pacman -S starship`, `sudo pacman -S uv`, `yay -S herdr-bin` and `sudo
pacman -S protobuf` put back the packaged copies. The old installer copies have no package. Get
them again from the old installers only if you need the old versions.

Source: `man pacman` (`-Q`, `--query`); `which -a` output of 2026-12-04 (F3).

## Stage 2. Repo packages, and remove the installer copies

What: install five packages from `extra`, then remove the installer copies.

| Tool | Installer copy | Remove with |
|---|---|---|
| atuin | `~/.atuin` (curl installer) | `rm -r ~/.atuin` |
| ty | `uv tool` | `uv tool uninstall ty` |
| yt-dlp | `~/.local/bin/yt-dlp` (single file) | `rm ~/.local/bin/yt-dlp` |
| git-filter-repo | `pip install --user` (python 3.14) | `python3 -m pip uninstall git-filter-repo` |
| cargo-insta | `cargo install` | `cargo uninstall cargo-insta` |

The history database of atuin is not in `~/.atuin`. On this machine `~/.atuin` holds only `bin`.
The atuin uninstall page says that the data is in `~/.local/share/atuin` and the config is in
`~/.config/atuin`. The config is a stow link to `atuin/.config/atuin/config.toml` in this repo.
Do not delete `~/.local/share/atuin`.

```bash
ls ~/.atuin                      # only: bin
ls ~/.local/share/atuin/history.db
cp -a ~/.local/share/atuin ~/atuin-data-backup
sudo pacman -S atuin ty yt-dlp git-filter-repo cargo-insta
rm -r ~/.atuin
uv tool uninstall ty
rm ~/.local/bin/yt-dlp
python3 -m pip uninstall git-filter-repo
cargo uninstall cargo-insta
hash -r
```

`pacman -S cargo-insta` needs `cargo`. The `rust` package on this machine provides it, so
this works before stage 3. Stage 3 swaps `rust` for `rustup`, which also provides `cargo`.

How you installed it: `~/.local/bin/git-filter-repo` has the line `#!/usr/bin/python`, and
`pip list --user` shows `git-filter-repo 2.47.0`. So it is a `pip --user` install. If `pip
uninstall` says that it is not installed, delete `~/.local/bin/git-filter-repo` by hand.

**Check:**

```bash
which -a atuin ty yt-dlp git-filter-repo cargo-insta
pacman -Q atuin ty yt-dlp git-filter-repo cargo-insta
atuin --version
atuin history list | head -3
uv tool list
```

`which -a` must show only `/usr/bin` for atuin, ty and yt-dlp, and `/usr/bin/git-filter-repo`.
`cargo-insta` shows `/usr/bin/cargo-insta` and also `~/.cargo/bin/cargo-insta` until you finish
`cargo uninstall`. `atuin history list` must show your old history. `uv tool list` must not list
`ty`.

**Back out:** the data in `~/.local/share/atuin` is not touched. If atuin history is wrong, copy
`~/atuin-data-backup` back over `~/.local/share/atuin`. To go back to the installer copy of
atuin, run `sudo pacman -R atuin` and the installer from `atuin.sh`. Delete `~/atuin-data-backup`
when you are sure that all is fine.

Source: atuin uninstall page (https://docs.atuin.sh/latest/uninstall/, data and config
directories); `uv tool uninstall --help`; `cargo uninstall --help`; `pacman -Si` for each
package.

## Stage 3. rustup: move to `extra/rustup`

What: install the `rustup` package. It replaces the `rust` package and the files in
`~/.cargo/bin` that come from the installer. The toolchains in `~/.rustup` stay.

Facts, from `pacman -Si rustup` and the package file list at
https://archlinux.org/packages/extra/x86_64/rustup/files/json/:

- `rustup` has `Conflicts With: rust cargo rustfmt` and `Provides: rust cargo rustfmt rust-analyzer`
  (and others). you have `rust 1:1.100.1-1` now, so pacman asks you to remove it. Answer `y`.
- `cargo-nextest` and `cargo-tarpaulin` need `rust`. Because `rustup` provides `rust` and `cargo`,
  they stay installed.
- The package puts the proxies in `/usr/bin`: `cargo`, `cargo-clippy`, `cargo-fmt`,
  `cargo-miri`, `clippy-driver`, `rust-gdb`, `rust-lldb`, `rustc`, `rustdoc`, `rustfmt` and
  `rustup`. It puts `rust-analyzer` in `/usr/lib/rustup/bin`, which is not on `PATH`.
- `~/.cargo/env` (read by `zsh/.zshenv`) puts `~/.cargo/bin` first in `PATH`. The installer copies
  in `~/.cargo/bin` hide the new proxies until you delete them.

The files in `~/.cargo/bin` that the package replaces (all 14 are in the folder now):

- `cargo`, `cargo-clippy`, `cargo-fmt`, `cargo-miri`, `clippy-driver`, `rustc`, `rustdoc`,
  `rustfmt`, `rust-gdb`, `rust-lldb`, `rust-analyzer`: symlinks to `rustup`. Each has a package
  copy in `/usr/bin` (`rust-analyzer`: see the note below).
- `rls`, `rust-gdbgui`: symlinks to `rustup` with no package copy. They are old. Delete them.
- `rustup`: the installer binary.

Do not delete `~/.cargo/bin` itself. `llmctl` and `whiskers` stay in it. Do not delete
`cargo-insta` and `cargo-mutants` here (stage 2 and stage 4 remove them with `cargo uninstall`).
Do not delete `~/.rustup`, `~/.cargo/credentials.toml`, `~/.cargo/registry` or `~/.cargo/git`.

```bash
rustup toolchain list                     # stable (default), 1.90.0, 1.96.1
cp ~/.rustup/settings.toml ~/rustup-settings.toml.bak
sudo pacman -S rustup                     # answer y to "remove rust"
cd ~/.cargo/bin
rm cargo cargo-clippy cargo-fmt cargo-miri clippy-driver rustc rustdoc rustfmt \
   rust-gdb rust-lldb rust-gdbgui rls rustup
cd ~
hash -r
rustup toolchain list
rustup default                            # shows the default toolchain
cargo --version
```

`rust-analyzer` needs one more step. The toolchain `stable` has a `rust-analyzer` binary in
`~/.rustup/toolchains/stable-x86_64-unknown-linux-gnu/bin`, but the package has no proxy for it in
`/usr/bin`. Run `which -a rust-analyzer` after the commands above. If it shows nothing, run
`rustup component add rust-analyzer` and `rustup which rust-analyzer`. Then delete the old link:
`rm ~/.cargo/bin/rust-analyzer`. Do not delete the link before you know what the editor needs.

**Check:**

```bash
which -a cargo rustc rustup rustfmt
rustup toolchain list
cargo --version && rustc --version
pacman -Q rustup cargo-nextest cargo-tarpaulin
ls ~/.cargo/bin
```

`which -a` shows `/usr/bin` paths only. `rustup toolchain list` shows the same three toolchains as
before. `ls ~/.cargo/bin` shows only `cargo-insta`, `cargo-mutants`, `llmctl`, `whiskers` and
(maybe) `rust-analyzer`. `pacman -Q` shows the two cargo tools still installed.

**Back out:** the toolchains are not touched. To go back: `sudo pacman -S rust` (it replaces
`rustup`), then run the installer from `rustup.rs` again to get `~/.cargo/bin/rustup`. Restore
`~/rustup-settings.toml.bak` to `~/.rustup/settings.toml` if the default toolchain is wrong.

Sources:

- `pacman -Si rustup`
- the package file list at https://archlinux.org/packages/extra/x86_64/rustup/files/json/
- the rustup book, "Other installation methods": the Arch package gives the `rustup` command and
  the proxies, and `rustup default stable` selects the toolchain

I could not read the Arch Wiki
"Rust" page when I wrote this stage: the site returned an access-denied page. Read its rustup
section before you run this stage.

## Stage 4. AUR: cargo-mutants and netbird

### 4a. cargo-mutants

What: install `cargo-mutants` 27.1.0-1 from the AUR, then remove the `cargo install` copy.

```bash
yay -S cargo-mutants
cargo uninstall cargo-mutants
hash -r
```

**Check:** `which -a cargo-mutants` shows only `/usr/bin/cargo-mutants`. `pacman -Q cargo-mutants`
shows 27.1.0-1.

**Back out:** `sudo pacman -R cargo-mutants`, then `cargo install cargo-mutants`.

Source: `yay -Si cargo-mutants`; `cargo uninstall --help`.

### 4b. netbird

What: replace the manual binary with an AUR package and keep the config and the state.

Choice: `netbird` (from source), not `netbird-bin`. Facts from the PKGBUILDs (`yay -Gp netbird`,
`yay -Gp netbird-bin`) and `yay -Si`:

| | `netbird` | `netbird-bin` |
|---|---|---|
| Version | 0.84.1-1 | 0.84.1-1 |
| Build | `go build` from the tag tarball, sha256 pinned | upstream release tarball, sha256 pinned |
| Votes, popularity | 34, 2.72 | 14, 0.17 |
| Conflicts | none | `netbird` |
| Needs | `go` at build time | nothing |

- Both give the same unit (`netbird@.service`) and the same files.
- `netbird` is the main package, has more users, and builds with the Arch hardening flags (`-buildmode=pie`).
- The cost is the `go` build, which is about one minute. The VPN daemon runs as root, so a build
  from the source tag is the better choice. If you do not want to build, take `netbird-bin`. The
  steps below are the same except the package name.
- The PKGBUILD of `netbird` makes two packages (`netbird`, `netbird-server`). Install only
  `netbird`. If yay offers a list, select `netbird`.

Facts about the unit in the package (netbird v0.84.1, `release_files/systemd/netbird@.service`):

- The package has no `netbird.service`. It has the template `netbird@.service`. Use the instance
  `netbird@main.service` (the NetBird Linux install page names `netbird@main.service` for the
  Arch packages).
- The unit has `StateDirectory=netbird` and `ConfigurationDirectory=netbird`. These are
  `/var/lib/netbird` and `/etc/netbird`, the same folders as today. So the state stays.
- The unit starts the daemon with `--daemon-addr unix:///var/run/netbird/main.sock`. The CLI
  default is `unix:///var/run/netbird.sock`. The CLI reads each flag from an `NB_<FLAG>`
  environment variable (`SetFlagsFromEnvVars` in `client/cmd/root.go`, v0.84.1). `zsh/.zshenv`
  sets `NB_DAEMON_ADDR` when `/var/run/netbird/main.sock` exists. So after the move, a new shell
  can run plain `netbird status`. The commands below give `--daemon-addr` in full, so that they
  also work in the shell that was open before the move.

What stays: `/var/lib/netbird` (root only; state), `/etc/netbird` (config) and
`~/.config/netbird` (the user profile: `active_profile.txt` and `default.state.json`).

```bash
netbird status                                       # note: Management: Connected
sudo cp -a /var/lib/netbird ~/netbird-state-backup
sudo cp -a /etc/netbird ~/netbird-etc-backup
sudo systemctl stop netbird.service
sudo systemctl disable netbird.service
sudo rm /usr/bin/netbird /etc/systemd/system/netbird.service
sudo systemctl daemon-reload
yay -S netbird
sudo systemctl enable --now netbird@main.service
netbird --daemon-addr unix:///var/run/netbird/main.sock status
```

**Check:**

```bash
pacman -Qo /usr/bin/netbird
netbird version
systemctl is-enabled netbird@main.service
systemctl is-active netbird@main.service
netbird --daemon-addr unix:///var/run/netbird/main.sock status
sudo ls /var/lib/netbird
```

`pacman -Qo` names the package `netbird`. `netbird version` shows 0.84.1. `is-enabled` shows
`enabled`, `is-active` shows `active`. `status` shows `Management: Connected`. If `status` shows
`NeedsLogin`, run `netbird --daemon-addr unix:///var/run/netbird/main.sock up`.

**Back out:** run `sudo systemctl disable --now netbird@main.service`, then `sudo pacman -R
netbird`. Download the 0.78.1 tarball from the NetBird releases page. Put `netbird` in
`/usr/bin`, then run `sudo netbird service install` and `sudo netbird service start`. Copy back
`~/netbird-state-backup` and `~/netbird-etc-backup` if the files are gone. Delete both backups
when all is fine.

Sources:

- the PKGBUILDs from `yay -Gp netbird` and `yay -Gp netbird-bin`. The AUR web pages returned an
  access-denied page.
- the unit file https://github.com/netbirdio/netbird/blob/v0.84.1/release_files/systemd/netbird@.service
- the NetBird Linux install page https://docs.netbird.io/get-started/install/linux. It names
  `netbird@main.service` and the upgrade with the package manager.

That page does not name the config and state folders. I took `/etc/netbird` and `/var/lib/netbird` from the unit file and from the
folders on this machine.

## Stage 5. Remove entire and llama

What: delete both tools and their data. First look at what they leave in your repos.

### 5a. Entire: look first

`entire disable --uninstall` removes these items in one repository:

- the `.entire/` folder
- the git hooks `prepare-commit-msg`, `commit-msg`, `post-commit` and `pre-push`
- the files in `.git/entire-sessions/`
- the shadow branches `entire/<hash>`
- the agent hooks

The `entire doctor` help names the branch `entire/checkpoints/v1`, which it compares
with the remote. Per F25, the docs say that checkpoint branches push to the code remote.

I searched `~` five levels deep on 2026-12-04 for a `.entire` folder and found none. That does
not cover every repo. For each repo you work in, do this:

```bash
cd <repo>
entire status
ls .entire .git/entire-sessions 2>&1
git branch -a | grep -i entire
git ls-remote --heads origin | grep -i entire
```

Look at these things:

- `entire status` says "enabled" for the repo: run `entire disable --uninstall` in the repo.
- A local branch `entire/checkpoints/v1` or `entire/<hash>`: the checkpoints are on it. Keep or
  delete it by your choice. Delete with `git branch -D <name>`.
- A remote branch `entire/...` on `origin`: it is public to everyone who can read the remote.
  Delete it with `git push origin --delete entire/checkpoints/v1` only if you want it gone.
  The command changes the remote. Do it by hand.
- Git hooks in `.git/hooks` that contain "entire": `disable --uninstall` removes them.

### 5b. Delete the files

You delete each path below. All of them exist on this machine on 2026-12-04.

| Path | What it is |
|---|---|
| `~/.local/bin/entire` | the binary, 0.6.0 (42 MB) |
| `~/.config/entire` | holds `version_check.json` only |
| `~/.cache/zsh/entire-completions.zsh` | the old completion cache |
| `~/.local/bin/llama` | the binary, llama.cpp b10217 (79 MB) |
| `~/.llama-app` | holds `llama` (same file as `~/.local/bin/llama`), `cuda-probe`, `rocm-probe` |

Entire has no other config or cache folder: I searched `~/.config`, `~/.cache`, `~/.local/share`
and `~/.local/state`. llama has no model folder or `~/.cache/llama.cpp` on this machine. I
found no `.gguf` file in `~` to a depth of 4. If you keep models elsewhere, `llama` does not
delete them.

```bash
ls -la ~/.local/bin/entire ~/.config/entire ~/.cache/zsh/entire-completions.zsh
ls -la ~/.local/bin/llama ~/.llama-app
rm ~/.local/bin/entire ~/.local/bin/llama
rm -r ~/.config/entire ~/.llama-app
rm ~/.cache/zsh/entire-completions.zsh
hash -r
```

The completion block for entire is already out of `zsh/.zshrc`. No other file in this repo
calls `entire` or `llama` (checked with `grep` outside `claude/`, `sshs/` and `research_notes/`).

**Check:** `which -a entire llama` prints nothing. `grep -rn -E 'entire|\.atuin' ~/mydotfiles/zsh/`
prints nothing. A new shell starts without a message.

**Back out:** none for the files; get the tools from their sites again if you need them. The
repo data (branches, `.entire/`) is only gone if you ran the commands in 5a.

Sources:

- `entire disable --help`, `entire doctor --help` and `entire status --help` (installed 0.6.0)
- `llama --help`
- the Entire docs https://docs.entire.com/cli/overview. They do not name the folders. F25 cites
  them for the push to the code remote.

## Stage 6. Tools that stay outside pacman

What: these tools have no package, or update themselves. Update each with the command below.

| Tool | Where | Update command | Source |
|---|---|---|---|
| pi | `~/.pi/agent/bin` (1.1.0) | `pi update self` | `pi --help`: "pi update [source\|self\|pi]  Update pi, extensions, or model catalogs" |
| claude | `~/.local/share/claude/versions` | `claude update` | `claude update --help`: "Check for updates and install if available" |
| llmctl | `~/.cargo/bin` (path crate) | `cargo install --path ~/playground/dockercompose/llmctl --locked --force` | `cargo install --help`; `cargo install --list` shows the source path |
| whiskers | `~/.cargo/bin` (catppuccin-whiskers 2.9.0) | `cargo install catppuccin-whiskers --locked --force` | `cargo install --help`; the crate name is in `cargo install --list` |
| tmuxifier | `~/.tmuxifier` (git clone of jimeh/tmuxifier) | `git -C ~/.tmuxifier pull` | `git -C ~/.tmuxifier remote -v` |

`~/.cargo/bin` stays on `PATH` for `llmctl` and `whiskers`, so `zsh/.zshenv` keeps the line that
reads `~/.cargo/env`. The `PATH` line for pi stays in `zsh/.zshrc`.

I did not run any of these update commands. Run `pi update --help` first to see what `self`
does with your extensions.

**Check:** `pi --version`, `claude --version`, `llmctl --help`, `whiskers --version` and
`git -C ~/.tmuxifier log -1 --format=%cd` each run without an error.

**Back out:** none. Each command only updates the tool.

Source: the commands in the table; "F4 refresh" in `FINDINGS.md`.

## Stage 7. Final check

```bash
for c in starship uv uvx herdr protoc atuin ty yt-dlp git-filter-repo cargo rustc rustup \
         cargo-insta cargo-mutants netbird entire llama; do
  printf '%-16s' "$c"; which -a "$c" 2>/dev/null | tr '\n' ' '; echo
done
yay -Qua
```

**Check:** each tool except `entire` and `llama` shows only a `/usr/bin` path. `entire` and `llama`
show nothing. `yay -Qua` lists AUR updates, and now includes `netbird`, `cargo-mutants` and
`herdr-bin`.

**Back out:** none. The stage only reads state.

Source: `man pacman`, `yay --help`.

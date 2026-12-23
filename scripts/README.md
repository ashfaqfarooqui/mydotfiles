# Scripts

Each script answers `--help`. To list the commands with `just`, run `just --list` in the repo root.

| Script | What it does | Root | Safe to run again | `just` recipe |
|---|---|---|---|---|
| `dotfiles/bootstrap.sh` | Links the stow packages into `~` and sets zsh as the login shell. `check` compares the manifest with the tracked folders. | no | yes | `bootstrap` |
| `dotfiles/check-shell.sh` | Starts zsh in a temporary home and reports each error. | no | yes | `check` (one step) |
| `install/check-base.sh` | Checks the base Arch install against `install/BASE-INSTALL.md`. | no | yes | `check` (through `system.sh`) |
| `install/fingerprint.sh` | `check` shows the fingerprint state. `enable` and `disable` change sudo and polkit. `enroll` records a finger. | `check`: no. `enable`, `disable`: asks for `sudo` | yes | `fingerprint-check`, `fingerprint-enable` |
| `install/mail.sh` | Makes the mail folders and stores the mailbox.org password in the keyring. | no | yes, but it asks for the password again | none |
| `install/network.sh` | Makes NetworkManager with iwd the only network stack. | asks for `sudo` | yes | none (`system-apply` runs it) |
| `install/packages.sh` | `install` installs the package lists. `drift` shows the difference from this machine. `prune` removes unlisted packages. `adopt` adds unlisted packages to the lists. | `drift`, `adopt`: no. `install`, `prune`: asks for `sudo` | yes | `drift`, `install`, `adopt` |
| `install/root-config.sh` | `check` compares the root packages with `/etc`. `install` copies them to `/etc`. | `check`: no. `install`: must run as root | yes | none (`system-apply` runs it) |
| `install/system.sh` | `check` shows the state of the system setup. `apply` sets it up in a fixed order. | `check`: no. `apply`: asks for `sudo` | yes | `system-check`, `system-apply-dry`, `system-apply` |
| `snapper/check.sh` | Prints the state of the snapper migration. | no | yes | `snapper-check` |
| `skills/update-vendored.sh` | Copies each upstream skill in `skills/vendored-skills.txt` into `agents/.agents/skills/`, then prints the changes. It does not commit. | no | yes | `skills-update` |

## Runbooks

The runbooks are manual on purpose. Do each stage by hand, in order.

- `snapper/RUNBOOK.md`: run it once, after `system.sh apply`. It moves the backups from Timeshift to snapper.
- `boot/RUNBOOK.md`: run it after the snapper runbook. It cuts the GRUB wait, the network wait and the docker start.

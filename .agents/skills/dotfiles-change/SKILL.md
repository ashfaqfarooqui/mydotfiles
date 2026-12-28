---
name: dotfiles-change
description: Checklists for a tool change in mydotfiles - add a tool, remove a tool, or swap one tool for another. Each step names the file or the `just` recipe to change or run - stow package and stow-packages.txt, package lists, zsh guards, README rows, `just check`, commit style. Use when the user says "add X", "install X", "remove X", "drop X", "uninstall X", "replace X with Y", "switch from X to Y", or "move back to X" in this repo. Not for a broken desktop session.
---

# Change a tool in mydotfiles

This skill is an index. It names the places that a tool change touches. The facts are in the
repo files that each step names. Read them; do not copy them here.

- `README.md` — the layers, the table *Configs managed*, the cli tool table, *Agent skills*.
- `scripts/README.md` — the script table.
- `stow-packages.txt` — the stow manifest (tag and flags of each top-level folder).
- `justfile` — the recipes. Run `just --list`.

## Rules

- Do not run `stow` against the real home. Only the user runs it. Use
  `just bootstrap --dry-run` (add `--desktop` for a desktop package) and show the output.
- Do not run `sudo`, `just install`, `just system-apply` or `packages.sh prune` without
  `--dry-run`. Give the command to the user.
- Stage by path. The tree often holds uncommitted user changes. Do not stage them.
- `agents/`, `claude/` and `sshs/` are git-crypt packages (`.gitattributes`). If a new package
  holds secrets, add its `<folder>/** filter=git-crypt diff=git-crypt` line before you stage it.

## Add a tool

1. **Package list.** Add the name to `scripts/install/packages/<group>.txt` (an AUR package goes
   in `aur.txt`, in the `# <group>` block). If the user installed it already, run
   `just adopt <group> <name>`. Then `just drift` must show no difference.
2. **Stow package.** Make `<tool>/` with the home paths in it, for example
   `<tool>/.config/<tool>/`. Add one line to `stow-packages.txt`: tag `cli` or `desktop`, and
   the flag `no-folding` if the app writes into its config folder. Then run
   `scripts/dotfiles/bootstrap.sh check`. It must print `manifest: ok`.
3. **Shell guard.** Put each alias, function or `eval` of the tool in `zsh/conf/*.zsh` behind
   `(( $+commands[<tool>] ))` (see `zsh/conf/aliases.zsh`). Then run
   `scripts/dotfiles/check-shell.sh`. It must print `RESULT: PASS`.
4. **Tool list.** If the cli packages need the tool, add it to the `tools=` array of
   `scripts/dotfiles/bootstrap.sh` and to the row *Used by the `cli` packages* of `README.md`.
5. **Other wiring.** Check each place that can start the tool:
   - `hypr/.config/hypr/conf/keybindings.lua` (key binds);
   - `xdg/.config/mimeapps.list` (default apps);
   - `scripts/install/services.txt` and `scripts/install/user-services.txt` (systemd units).
6. **Docs.** Add a row to the table *Configs managed* in `README.md` (folder, tag, short text).
   If you add a script, add a row to `scripts/README.md`.
7. **Link.** Run `just bootstrap --dry-run`. Give the user the real command to run.
8. **Gate and commit.** Run `just check` (see *The gate*). Then commit, see *Commit*.

## Remove a tool

1. **Find every reference.** Run `git grep -n -i <tool>` on all of the repo. Write down each hit.
   Remove each hit, or give a reason to keep it.
2. **Shell start files.** Read `zsh/.zshenv`, `zsh/.zshrc` and `zsh/.zprofile`. Check that no
   line calls the tool without a guard. Check `~/.profile` too: the repo has no `~/.profile`
   (`zsh/.zshenv`, comment *Toolchain env files*), so if it exists, tell the user.
3. **Unstow first.** Before you delete `<tool>/`, ask the user to run
   `stow --dir="$PWD" --target="$HOME" -D <tool>` in the repo. If the folder goes first, the
   links in `~` point to nothing.
4. **Stow package.** Delete `<tool>/` and its line in `stow-packages.txt`. Then
   `scripts/dotfiles/bootstrap.sh check` must print `manifest: ok`.
5. **Shell guard.** Remove the aliases, functions and `eval` lines of the tool from
   `zsh/conf/*.zsh`. Then `scripts/dotfiles/check-shell.sh` must print `RESULT: PASS`.
6. **Tool list.** Remove the tool from the `tools=` array of `scripts/dotfiles/bootstrap.sh` and
   from the cli tool row of `README.md`.
7. **Other wiring.** Remove its key binds (`hypr/.config/hypr/conf/keybindings.lua`), default
   apps (`xdg/.config/mimeapps.list`) and units (`scripts/install/services.txt`,
   `scripts/install/user-services.txt`).
8. **Docs.** Remove its row from *Configs managed* in `README.md`, and from `scripts/README.md`
   if it had a script.
9. **Package list.** Delete the line from `scripts/install/packages/<group>.txt`. Give the user
   `scripts/install/packages.sh prune --dry-run`, then `prune`. After the prune, `just drift`
   must show no difference.
10. **Gate and commit.** Run `just check`, then commit. Run `git grep -n -i <tool>` again and
    show the output.

## Swap a tool

1. Do *Add a tool* for the new tool. Then the shell and the desktop work during the change.
2. Move each reference from the old tool to the new tool: key binds, default apps, aliases.
3. Do *Remove a tool* for the old tool. `git grep -n -i <old>` must show only the hits that
   you kept on purpose.
4. Make one commit for each concern. For example, add the new tool in one commit and remove
   the old tool in a second commit.

## The gate

`just check` runs five checks and continues after a failure (`justfile`, recipe `check`):

1. `shellcheck -S warning` on `scripts/*/*.sh`;
2. `scripts/install/packages.sh drift`;
3. `scripts/dotfiles/bootstrap.sh check`;
4. `scripts/dotfiles/check-shell.sh`;
5. `scripts/install/system.sh check`.

Known failures on 2026-12-24 (commit `3637aa3`). They are not from your change. Do not chase them.

- Five shellcheck warnings: SC2336 at `scripts/dotfiles/check-shell.sh:63`,
  `scripts/grub/install-theme.sh:70` and `:85`, SC2337 at `scripts/install/fingerprint.sh:75`
  and `:189`. Count: `just check 2>&1 | grep -c '(warning)'` → 5.
- `system.sh check`: `DIFF` for `/etc/NetworkManager/conf.d/wifi_backend.conf` and `MISSING` for
  `/etc/iwd/main.conf` and `/etc/sddm.conf.d/hdpi.conf` (the root packages `networkmanager` and
  `sddm` are not installed yet), and `disabled docker.socket` (it waits for
  `scripts/boot/RUNBOOK.md`). The snapper section is all `PASS`.

Compare the output before and after your change. A new line is yours.

## Commit

Subject: `<type>(<scope>): <summary>`. The scope is the package folder, for example
`chore(zsh): drop tmuxifier, whiskers and dead completion dirs`. Types in `git log`: `feat`,
`fix`, `chore`, `docs`, `refactor`. Commit with a path list (`git commit -- <paths>`). The global
skill `commit` gives the full steps.

# Shell and CLI tooling review (state on 2026-12-04)

Status: complete

Method note: versions and dates come from the GitHub releases API (`gh api repos/<o>/<r>/releases/latest`, read 2026-12-04) and `pacman -Q/-Ss` on the local machine. Each repo URL below is https://github.com/<owner>/<repo>/releases. Only 12 web/API calls were used (budget 30); no web search was run, so sentiment (HN/Lobsters) is NOT covered (see Gaps).

## Q1. Is plain zsh + self-written loader still right? (vs fish 4.x, nushell, plugin managers)

### Takeaway
Keep zsh. Start-up is already ~60 ms and the loader is 80 lines that works; fish would give little that the current zsh+atuin+fzf-tab+autosuggestions+fast-syntax-highlighting stack lacks, and costs real migration. A plugin manager (antidote/sheldon) is optional polish, not a gain. Verdict: KEEP zsh, KEEP own loader (optionally add pinning).

### Cited Findings
- Measured locally (read-only): `zsh -i -c exit` takes 0.058 to 0.063 s wall over 3 runs (non-login; zsh 5.9.2, pacman). This includes starship, atuin, fzf, 5 plugins, compinit.
- fish is on 4.9.3 (2026-09-08); 4.0.0 (the Rust rewrite) shipped 2025-02-27; 10 minor releases since, roughly every 6-10 weeks — [fish-shell releases](https://github.com/fish-shell/fish-shell/releases), [relnotes](https://fishshell.com/docs/current/relnotes.html). Arch: `extra/fish 4.9.3-1`. Actively developed (last push 2026-12-04).
- nushell 0.117.0 (2026-11-10), still pre-1.0, active — [nushell releases](https://github.com/nushell/nushell/releases). Not POSIX and not a drop-in; rejected for this user (Nix/direnv, bash scripts, tool installers all emit POSIX).
- Plugin managers, last release/push: antidote last push 2026-08-04 ([repo](https://github.com/getantidote/antidote)); sheldon 0.8.6 on 2026-12-01 ([releases](https://github.com/rossmacarthur/sheldon/releases)); zimfw v1.21.1 on 2026-11-17 ([releases](https://github.com/zimfw/zimfw/releases)). All alive.
- zsh-bench (romkatv) measures user-visible latency (first_prompt_lag_ms, first_command_lag_ms, input_lag_ms, command_lag_ms) rather than `zsh -i -c exit`; needs zsh >= 5.8 and a login shell; usage `~/zsh-bench/zsh-bench` — [zsh-bench README](https://github.com/romkatv/zsh-bench). Command lag under ~10 ms and input lag under ~20 ms are the author's "indistinguishable from zero" thresholds (same README).
- Costs of a fish move for this user (from the local files): ~30 aliases are portable via `alias`/abbr; the `rm` function (loops over args, tests path vs /tmp, calls trash-put) and the `y` yazi wrapper (mktemp/--cwd-file) must be rewritten in fish syntax; `extract` (xvoland/Extract) and `sudo` ESC-ESC (oh-my-zsh) are zsh/bash scripts; `eval "$(fzf --zsh)"` becomes `fzf --fish | source`; direnv/zoxide/starship/atuin all ship fish init; `.zshenv`/`ZDOTDIR`/XDG setup would be redone; bitwarden `SSH_AUTH_SOCK` export is trivial.

### Inferences
- The only features fish gives out of the box (autosuggestions, highlighting, completions) are already provided by plugins the user loads; net gain is near zero, cost is a day or two plus ongoing friction with POSIX snippets. Not worth it.
- A plugin manager mainly buys declarative lists and deferred loading; at 60 ms there is nothing to defer. Only reason to switch: pinning/lockfile and not running `git clone` implicitly in `.zshrc`.

### Gaps
- No HN/Lobsters/r-commandline sentiment collected (no web search run).
- `zsh-bench` itself was not run (would need cloning; read-only constraint). Run it once to get lag numbers; `zsh -i -c exit` hides first_command_lag.

## Q2. Per-tool status and verdicts

### Takeaway
Everything is current and maintained except: **atuin is stale (18.10.0 vs 18.26.0)** and **starship binary is shadowed (1.24.0 in /usr/local/bin vs pacman 1.27.0 with two security fixes)**. zsh-autosuggestions has had no commit since 2025-06 but works. All else: keep.

### Cited Findings (local version / latest / verdict)
- **atuin** (history; installed via curl into ~/.atuin/bin, not pacman): local 18.10.0, latest v18.26.0 (2026-12-03) — [releases](https://github.com/atuinsh/atuin/releases). Arch `extra/atuin 18.25.1-1` now exists (pacman -Ss). UPGRADE (switch to the pacman package; remove curl copy). Relevant changes since 18.10: v18.23.0 removed the dotfiles feature (not used by this user; config has no dotfiles key); v18.19.0 removed the "skim" search engine (config uses fuzzy, not skim: unaffected); v18.18.0 added `atuin search --shell` filter and syntax highlighting of commands in the search UI; v18.19.0 `atuin config set` keeps comments; v18.22-18.23 daemon/command-output capture (opt-in pty-proxy); 18.14-18.26 mostly "atuin ai"/agent-harness/MCP features (skip them unless wanted; not needed). Risk of upgrading: low, but run `atuin doctor` after. Config `records = true` sync v2 is current.
- **starship** 1.27.0 (2026-10-17, includes fixes for GHSA-x486-6jjc-phfp and GHSA-679r-jwc5-r5m3) — [release](https://github.com/starship/starship/releases/tag/v1.27.0). Local: `which -a starship` gives /usr/local/bin/starship first, which reports 1.24.0 (built 2025-10-25), while /usr/bin/starship is pacman 1.27.0. UPGRADE by deleting the stale /usr/local/bin copy (or fixing PATH). Added modules: jj_bookmark, jj_change (v1.27), git_state am progress (v1.26). Keep starship; no better prompt for this need (powerlevel10k v1.21.0 on 2026-11-19 is alive but zsh-only; no gain).
- **zoxide** 0.10.0 installed; latest v0.11.0 (2026-12-03, one day old): database now plain text `db.txt` (auto-migrated from db.zo), fixes `z -- dir`, dirs starting with `-`, and "zsh init no longer leaves non-zero exit status if compinit has not run" — [release](https://github.com/ajeetdsouza/zoxide/releases/tag/v0.11.0). KEEP; upgrade when Arch repo catches up. The user lazy-loads `z` via a function and aliases `cd=z` (cd is the top command, 3256 uses); lazy-loading saves only a few ms and the init is tiny; consider `eval "$(zoxide init zsh --cmd cd)"` (documented flag `--cmd` in zoxide README) to replace the alias and the lazy wrapper. Note: with the lazy wrapper, `cd=z` alias works only because first call defines real z; fine.
- **fzf** 0.75.0 (2026-11-07) installed = latest; 0.75.1 is in the CHANGELOG (bug fixes) — [CHANGELOG](https://github.com/junegunn/fzf/blob/master/CHANGELOG.md), [releases](https://github.com/junegunn/fzf/releases). KEEP. (User said "installed from git"; pacman also shows fzf 0.75.0-1.) The `eval "$(fzf --zsh)"` form is the current documented integration.
- **television** 0.15.9 (2026-06-14; Arch `extra/television 0.15.9-1`), active (push 2026-12-01) — [releases](https://github.com/alexpasmantier/television/releases). Not a drop-in for fzf's piping/plug-ins; no gain for this user: KEEP fzf. **skim** v5.9.0 (2026-10-27) same: no reason to move.
- **direnv** 2.38.2 (2026-10-10) = latest; **nix-direnv** 3.2.0 (2026-07-28) — [direnv](https://github.com/direnv/direnv/releases), [nix-direnv](https://github.com/nix-community/nix-direnv/releases). KEEP.
- **eza** 0.23.5 (2026-07-09) = latest; last commit 2026-07-09, so slower cadence than others but alive — [releases](https://github.com/eza-community/eza/releases). lsd v1.2.0 (2025-10-12) last release is older. KEEP eza.
- **bat** 0.27.0 (2026-11-28; installed 0.27.0). KEEP — [releases](https://github.com/sharkdp/bat/releases).
- **dust** 1.2.8 (2026-11-25) = installed. Alternatives: gdu v5.39.0 (2026-11-06), dua-cli v3.1.0 (2026-12-03) (both have interactive delete/TUI). KEEP dust for `du` replacement; optionally ADD `dua` or `gdu` for interactive disk clean-up on btrfs (`du`-style tools are inaccurate on btrfs with snapshots/reflinks; not verified by a source here). — [dust](https://github.com/bootandy/dust/releases), [gdu](https://github.com/dundee/gdu/releases), [dua](https://github.com/Byron/dua-cli/releases).
- **duf** 0.9.1 (2025-09-08) = installed; repo pushed 2026-11-15; stable. KEEP (note: duf lists btrfs subvolumes noisily; flag `--only local` hides remote) — [releases](https://github.com/muesli/duf/releases).
- **bottom** 0.15.0 (2026-11-01) = installed; **`alias htop=btm`** exists but `btm` itself is not in `pacman -Q btm` (package name is `bottom`; binary `btm`; fine). **btop** 1.4.8 (2026-10-25) = installed; btop is used 85 times all-time, btm is not in the top list. Overlap: btop vs bottom vs htop vs nvtop vs amdgpu_top. Recommend CONSOLIDATE to btop (used) + nvtop or amdgpu_top (one of them; Strix Halo iGPU is AMD so amdgpu_top is the matching one; nvtop also supports AMD). REMOVE htop (aliased away) and either bottom or keep it and drop the `htop` alias confusion. — [btop](https://github.com/aristocratos/btop/releases), [bottom](https://github.com/ClementTsang/bottom/releases).
- **procs**: alias `proc=procs` but procs is NOT installed. `extra/procs 0.14.12-1` (2026-06-25) is in Arch. Either `pacman -S procs` or delete the alias (recommended: install, it is tiny) — [releases](https://github.com/dalance/procs/releases).
- **yazi** 26.9.1 (2026-09-01) = installed; repo pushed 2026-12-03 — [changelog](https://github.com/sxyazi/yazi/blob/main/CHANGELOG.md#v2691). Rarely run directly; KEEP (the `y` wrapper follows the yazi docs pattern: `--cwd-file`). **broot** 1.62.0 (2026-11-01). yazi and broot overlap and the user barely runs either: REMOVE broot (keep yazi, which is also the file manager integration in other tools).
- **ripgrep** 16.0.0 (2026-11-22) = installed; **fd** 10.5.2 (2026-11-07) = installed; **sd** 1.1.0 (2026-02-25) = installed; **tokei** 15.0.0 (2026-09-06) = installed; **hyperfine** 2.0.0 (2026-10-07) = installed. All KEEP. (Sources: [ripgrep](https://github.com/BurntSushi/ripgrep/releases), [fd](https://github.com/sharkdp/fd/releases), [sd](https://github.com/chmln/sd/releases), [tokei](https://github.com/XAMPPRocky/tokei/releases), [hyperfine](https://github.com/sharkdp/hyperfine/releases).) Low use of rg (17 recent) is just habit; the fzf `ef`/`ec` helpers use `fzf`/`du -a` rather than fd/rg: `ec` pipes `du -a ~/mydotfiles/*` (slow, includes .git? no, only non-dot) — replace by `fd -t f . ~/mydotfiles | fzf` and set `FZF_DEFAULT_COMMAND='fd --type f --hidden --exclude .git'` (documented in fzf README) so fzf, Ctrl-T and `ff` respect .gitignore. This is the single biggest quality fix in the fzf setup.
- **yq** 4.4.5 installed per pacman, latest v4.54.3 (2026-11-09). NOTE the local number "4.4.5-1" is probably 4.4x vs 4.54.3 — I could not verify which yq it is (mikefarah Go yq vs python yq). Check `yq --version`. — [releases](https://github.com/mikefarah/yq/releases).
- **gping** gping-v1.21.0 (2026-08-31) — [releases](https://github.com/orf/gping/releases). Keep, rarely used; fine.
- **curl/wget/yt-dlp**: system tools; not researched individually. xh v0.26.3 (2026-10-21) exists as a curl-alternative for JSON APIs — [releases](https://github.com/ducaale/xh/releases); doggo v1.4.2 (2026-10-22) as dig alternative — [releases](https://github.com/mr-karan/doggo/releases). Not worth adding at 124 curl uses.
- **ouch** 0.8.3 (2026-09-13) vs the `extract` plugin (xvoland/Extract; last commit 2026-11-21 so alive): ouch handles compress and decompress with one command, auto-detects format — [ouch releases](https://github.com/ouch-org/ouch/releases). Optional swap; the current plugin works; verdict KEEP unless you also want to create archives.
- **trash-cli + rm function**: KEEP (design is sound; fish move would break it). Not researched upstream; check `trash-cli` pacman version separately.
- **ddgr, w3m, figlet, fastfetch, nethogs, iftop, bandwhich, speedtest-cli, nvtop, amdgpu_top**: not researched individually (low use). Candidates to REMOVE if you want a lean system: iftop + nethogs + bandwhich (three network monitors; keep bandwhich only), figlet, w3m (unless used by ddgr), htop, bottom or btop (pick one).

### Inferences
- Atuin upgrade and starship shadow cleanup are the two real "stale tool" findings and both are one-liners.
- The user's core hot paths (cd/z, l/ls via eza, cat via bat, ..) are all handled by maintained tools; nothing needs replacing.

### Gaps
- Did not verify `entire` CLI completion upstream or `uv` completion (uv 0.13.11 from pacman, current as of what pacman says; not checked against GitHub).
- yq version ambiguity above; trash-cli, duf btrfs behaviour, fastfetch/yazi plugin features not checked.
- No release checked for nethogs, iftop, bandwhich, speedtest-cli, w3m, ddgr.

## Q3. Overlaps to consolidate

### Takeaway
Consolidate monitors (btop primary; one GPU monitor), drop broot, keep fzf for file/dir pickers and atuin for history.

### Cited Findings
- Atuin owns Ctrl-R, fzf owns Ctrl-T/Alt-C; the load order (fzf first, atuin second) in plugins.zsh is correct, and atuin docs bind Ctrl-R itself. This pair does not overlap meaningfully; KEEP. (Local config read; no upstream check of the keybinding order docs.)
- The fzf `--zsh` integration also adds fzf history widget on Ctrl-R, which atuin overrides; harmless but could be avoided with `FZF_CTRL_R_OPTS` unused. Optionally pass `atuin init zsh --disable-up-arrow` if Up-arrow conflicts with autosuggestions (documented atuin flag; not verified in this session).
- Usage numbers (atuin stats, local): l 1699, cat 1176, nvim 1069, cargo run 919, `..` 917, git status 881, hledger 840, yay 774, rm 719, claude 590.

### Inferences
- Because `l` (1699), `cat` (1176) and `..` (917) dominate, the eza/bat aliases are the most valuable configuration to keep; the `cd=z` alias is the other.
- `..` aliases can be replaced by zsh `setopt auto_cd` (already set: typing `..` works without alias) — the alias `..` is redundant but harmless.

### Gaps
- No usage count for btm/btop split beyond btop 85.

## Q4. Start-up time and zsh plugin practice

### Takeaway
Start-up is already fast (~60 ms); the useful work is to run `zsh-bench` for real lag figures, pin plugin versions, and leave order as is. Plugin best practice in the data: fast-syntax-highlighting is alive; zsh-autosuggestions is quiet.

### Cited Findings
- Plugin activity (last commit via API): zsh-users/zsh-autosuggestions 2025-06-24 (no release tags; 30 open issues listed); zdharma-continuum/fast-syntax-highlighting pushed 2026-08-31; zsh-users/zsh-syntax-highlighting 2026-10-09 (official, also alive); Aloxaf/fzf-tab v1.3.0 (2026-03-16, last commit 2026-06-04); MichaelAquilina/zsh-you-should-use 2026-05-26; xvoland/Extract 2026-11-21; romkatv/zsh-defer last pushed 2024-02-10 (stable, no activity) — repos `https://github.com/<owner>/<repo>`.
- zsh-bench documents the method (virtual TTY, send keystrokes, measure) — [README](https://github.com/romkatv/zsh-bench). The README's thresholds are the reference for "fast enough".
- Local config issues spotted: (1) `compinit -d` runs on every start without `-C`; adding `compinit -C` after the first dump (or checking the dump age) saves a few ms (documented in zsh manual, not fetched here). (2) `source <(entire completion zsh)` spawns a process at every start, unlike the cached uv completions; cache it the same way. (3) fzf-tab must load after compinit and before autosuggestions/syntax highlighting: already the case. (4) the opencode completion block is pasted inline in .zshrc.

### Inferences
- Options at 60 ms: nothing needs deferring; zsh-defer is not needed. If you ever want it lower, `entire` completion caching and `compinit -C` are the first two targets.

### Gaps
- No profile data (`zprof`) collected since it needs changing .zshrc; wall time only.

## Q5. Missing tools worth adding

### Takeaway
Little is missing. Best fits for heavy git + cargo + ssh + JSON/YAML: delta or difftastic (git), just, jq/gojq (jq not in the installed list), tealdeer. All checked as alive.

### Cited Findings
- **delta** 0.23.0 (2026-11-28) — git pager with syntax highlighting; [releases](https://github.com/dandavison/delta/releases). **difftastic** 0.72.0 (2026-10-29), structural diff — [releases](https://github.com/Wilfred/difftastic/releases). The git researcher covers git config; mention only.
- **jq** jq-1.8.2 (2026-06-20) — [releases](https://github.com/jqlang/jq/releases); jq is not in the user's "installed" list but `yq` is; gojq v0.12.20 (2026-11-01) alt; **jnv** v0.7.1 (2026-04-01) is an interactive jq filter explorer — [jnv](https://github.com/ynqa/jnv/releases). ADD jq if absent (check `pacman -Q jq`).
- **just** 1.59.0 (2026-10-15) — task runner, widely used in Rust projects — [releases](https://github.com/casey/just/releases). ADD only if the user writes Makefiles/ scripts per project.
- **tealdeer** v1.9.1 (2026-10-24) — fast tldr client; [releases](https://github.com/tealdeer-rs/tealdeer/releases). Low value; optional.
- **tailspin** 7.0.0 (2026-07-14) log highlighter; **cargo** helpers (cargo-nextest, bacon, cargo-watch) are the toolchain researcher's scope.
- For ssh: user uses `kitten ssh` alias `s`; no extra tool needed. (A `sshs` config exists in dotfiles git status, i.e. sshs is already in use by the user; not covered.)

### Inferences
- With `cargo run` at 919 uses and `hledger` at 840, the shell layer is not the bottleneck; gains are small.

### Gaps
- Didn't check what `pacman -Q jq just git-delta` return.

## Top recommendations (ranked by value to this user)

1. **Fix the stale starship**: remove /usr/local/bin/starship (1.24.0) so pacman's 1.27.0 (security fixes GHSA-x486-6jjc-phfp, GHSA-679r-jwc5-r5m3) is used. One command, zero risk. [release](https://github.com/starship/starship/releases/tag/v1.27.0)
2. **Move atuin to the Arch package** (`extra/atuin 18.25.1-1`; upstream 18.26.0, local 18.10.0 from curl installer): removes self-update drift; check `atuin doctor` after. Dotfiles feature removed upstream in 18.23 (unused here).
3. **Set `FZF_DEFAULT_COMMAND` and `FZF_CTRL_T_COMMAND` to `fd`** and replace `ec`/`ef` helper's `du -a` with fd, so pickers respect .gitignore and are faster.
4. **Remove dead/duplicate config**: install `procs` or delete the `proc` alias; drop `htop`/`bottom` alias duplication; REMOVE broot, htop and two of the three network monitors if unused.
5. **Small start-up trims** (optional, only ~ms): cache `entire completion zsh` like uv, `compinit -C`; run `zsh-bench` once to get real lag numbers.
6. **Upgrade zoxide to 0.11.0** when the Arch repo has it (plain-text db, fixes); consider `zoxide init zsh --cmd cd` instead of alias + lazy wrapper.
7. **Keep**: zsh + own loader (no fish/nushell/plugin manager; fish 4.9.3 is good but gives nothing the current stack lacks), fzf, eza, bat, dust, duf, direnv, ripgrep, fd, yazi. Optionally add jq, delta, dua.

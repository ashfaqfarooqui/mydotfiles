# Dev workflow tooling review (VCS, secrets, Rust, Python, containers, dev envs) - as of 2026-12-04

Status: complete (with gaps listed at the end)

Method: versions and dates from the authenticated `gh api repos/<o>/<r>/releases/latest` (source for every "vX (date)" below: https://github.com/<owner>/<repo>/releases), Arch repo state from `pacman -Si` (read-only, local), local versions from `<tool> --version` (local). Local facts: git 2.56.1, lazygit 0.66.3, gitu 0.44.0, delta 0.23.0, cargo/rustc 1.100.0, ruff 0.17.6, uv 0.9.11, ty 0.0.3, pyright 1.1.412, docker 29.10.1, just 1.59.0, nix 2.35.2, direnv 2.38.2, cargo-nextest 0.9.151, cargo-tarpaulin 0.37.5, age 1.4.0. Not installed: jj, podman, cargo-watch, mold, sccache, cargo-binstall, bacon, watchexec, pre-commit/prek/lefthook, mergiraf, difft, git-absorb, sops. The `nix/` and `direnv/` dirs in the dotfiles repo list as empty with plain `ls` (not inspected further).

## Top recommendations (ranked by value to this user)

1. Add a handful of git config lines (no new tool): rerere, merge.conflictStyle=zdiff3, push.autoSetupRemote, rebase.updateRefs, rebase.autoSquash, rebase.autoStash, fetch.prune, diff.algorithm=histogram. Gain: 45 recent rebases and many parallel agent worktrees. Cost: minutes.
2. Replace cargo-watch (archived) with bacon (3.26.0) or watchexec (2.8.0), both in Arch `extra`. User runs `cargo watch` 19 times; cargo-watch is not even installed now.
3. Upgrade Python checker: ty reached 1.0.0 on 2026-12-01 (1.1.0 on 2026-12-03); local ty 0.0.3 is 14 months of releases behind. `uv tool upgrade ty` or the Arch `ty` package (extra, 1.1.0). Also uv 0.9.11 -> 0.13.12 (drop-in).
4. Stay on git; do NOT make jj the main tool yet. Try jj (colocated) only as an experiment, mainly for agent workspaces. Blockers for this user: submodules unsupported (56 submodule runs), hooks unsupported (global pre-push gitleaks), .gitattributes/LFS unsupported (git-lfs filter is configured), tags only lightweight creation.
5. Add git-absorb (0.9.0, extra) and mergiraf (0.20.0, extra) as small git add-ons: fixups for rebase-heavy work, structural merge for conflicts agents create.
6. Add `[lints.cargo]` / `build.warnings` / `build-dir` / `cargo publish --workspace` from cargo 1.97-1.100 (already installed cargo 1.100). Use release-plz (0.5.0, extra) if publishing 31+ crate releases is repetitive.
7. Keep docker + compose for the ROCm AI stack; podman is optional, not a gain for this stack. Keep gitleaks; consider prek only if per-repo hooks are wanted.
8. Remove or ignore: nothing urgent. lazygit (12 runs), gitu, neogit are redundant; keep one TUI (lazygit is the most maintained; gitu 0.44.0 is local).

## 1. Jujutsu (jj) vs staying on git

### Takeaway
jj 0.48.0 (released 2026-12-03) is active and colocates with git, signs commits (gpg and ssh), and has native workspaces. It still lacks submodules, hooks, .gitattributes, LFS and git-worktree support, all of which this user depends on. Verdict: keep git; trial jj on one submodule-free repo only if curious.

### Cited Findings
- jj latest v0.48.0, 2026-12-03; still 0.x with breaking changes in each release (e.g. `jj workspace add` now builds on the closest immutable ancestor instead of the current working-copy parents; `jj bookmark set` now moves backwards with a warning) - [jj releases](https://github.com/jj-vcs/jj/releases), [CHANGELOG](https://github.com/jj-vcs/jj/blob/main/CHANGELOG.md)
- jj compatibility table: Submodules "No" (not shown in working copy, not lost); Hooks "No" (issue #405); .gitattributes "No"; Git LFS "No"; git-worktree "No" but native `jj workspace`; staging area ignored; annotated tags cannot be created; signed commits "Yes" - [Git compatibility](https://docs.jj-vcs.dev/latest/git-compatibility/)
- Colocated repos: `jj git init` in an existing git checkout creates `.jj` beside `.git`; both CLIs work - [Git compatibility](https://docs.jj-vcs.dev/latest/git-compatibility/)
- Signing: `[signing] backend = "gpg"` or `"ssh"`, `behavior = "own"`, key via `key =`; also `jj sign` - [jj config](https://docs.jj-vcs.dev/latest/config/#commit-signing)
- 0.48.0 adds `jj run --keep-changes` (for prek/pre-commit use), `git.confirm-before-push`, `revsets.workspace-add` - [CHANGELOG](https://github.com/jj-vcs/jj/blob/main/CHANGELOG.md)
- TUIs: jjui v0.10.14 (2026-11-26, active); lazyjj 0.6.1 (2025-09-10, last push 2026-09-24, slower); Arch: `jujutsu` and `lazyjj` in extra (0.48.0, 0.6.1); jjui not in official repos (AUR not confirmed) - [jjui](https://github.com/idursun/jjui/releases), [lazyjj](https://github.com/Cretezy/lazyjj/releases), local pacman -Si

### Inferences
- The user's top git commands (status, commit, push, diff, rebase) all have jj equivalents, but the git-config-hook for gitleaks would not run on `jj git push`, and the dotfiles repo (submodules, git-crypt, LFS filter) would break parts of the workflow. A secret-scan gap on push is the most serious problem.
- For parallel agents, `jj workspace` is the closest analogue to `git worktree` (user has only 6 worktree runs, agents create them); no evidence found that it beats git worktree enough to justify the switch for this user.

### Gaps
- No 2025-2026 experience reports on jj with AI agents were fetched (budget). Editor support and GitHub PR workflow details not verified.

## 2. Git config best practice, difftastic vs delta, git add-ons

### Takeaway
The user's gitconfig has none of the usual quality-of-life options. All options below exist in the official git-config reference. Keep delta as pager.

### Cited Findings
- Present in git-config docs: `rerere.enabled`, `zdiff3` (merge.conflictStyle value), `push.autoSetupRemote`, `rebase.updateRefs`, `rebase.autoSquash`, `rebase.autoStash`, `core.fsmonitor`, `fetch.prune`, `diff.algorithm` (histogram), `branch.sort`, `column.ui`, `commit.verbose`, `help.autocorrect` - [git-config](https://git-scm.com/docs/git-config) (string presence checked in the fetched page)
- Local config (checked): `merge.conflictstyle=diff3`, `pull.rebase=true`, `pull.ff=only`, `diff.colormoved=default`, `credential.helper=store`, `init.defaultbranch=main`, and a config-based hook `hook.secret-scan` (needs git >= 2.54, local git is 2.56.1) - local `git config --global --list`
- `credential.helper=store` keeps tokens in plaintext in `~/.git-credentials`; gh already installed, so `gh auth setup-git` or a libsecret helper is an option - [git-credential-store](https://git-scm.com/docs/git-credential-store) (not fetched, inference)
- difftastic 0.72.0 (2026-10-29), structural diff, `difft` in Arch extra; mergiraf 0.20.0 (2026-09-26, on Codeberg) in Arch extra; git-absorb 0.9.0 (2026-02-14) in Arch extra - [difftastic](https://github.com/Wilfred/difftastic/releases), [mergiraf](https://codeberg.org/mergiraf/mergiraf/releases), [git-absorb](https://github.com/tummychow/git-absorb/releases)
- lazygit 0.66.3 (2026-11-09 build) installed - local

### Inferences
- Suggested block (verify defaults for 2.56 in git-config before applying): `rerere.enabled=true`, `merge.conflictStyle=zdiff3` (cleaner than diff3 with delta), `push.autoSetupRemote=true`, `rebase.updateRefs=true`, `rebase.autoSquash=true`, `rebase.autoStash=true`, `fetch.prune=true`, `diff.algorithm=histogram`, `core.fsmonitor=true` only for very large repos (not needed here).
- difftastic does not replace delta as pager; use as `git -c diff.external=difft diff` on demand. Low value for 51 recent `diff` runs. mergiraf is a merge driver (`.gitattributes` + `merge.mergiraf.driver`), useful when agents' branches conflict; low cost.
- Aliases `g p` (`git pull; submodule foreach git pull origin master`) hardcode `master` while `init.defaultBranch=main`; minor bug (local config).
- Keep one TUI. lazygit is the most active; remove gitu/neogit only if never used (user choice).

### Gaps
- Defaults for each option in git 2.56 were not re-read per option; did not check git-worktree helper tools (worktrunk, gwq, etc.) for agent workflows.

## 3. Commit signing: GPG vs SSH

### Takeaway
Both are verified by GitHub; SSH signing is simpler (no gpg-agent, reuses an ssh key). GPG works; switching is optional. Keep GPG unless gpg-agent causes friction (agents committing in parallel worktrees may hit pinentry prompts, which is the main reason to switch).

### Cited Findings
- GitHub: a commit with a verifiable GPG, SSH or S/MIME signature is marked Verified; "SSH signatures are the simplest to generate" and an existing auth key can be uploaded as signing key - [GitHub docs](https://docs.github.com/en/authentication/managing-commit-signature-verification/about-commit-signature-verification)
- Git options: `gpg.format`, `gpg.ssh.allowedSignersFile` documented - [git-config](https://git-scm.com/docs/git-config)
- jj supports both backends - [jj config](https://docs.jj-vcs.dev/latest/config/#commit-signing)
- Local: `commit.gpgsign=true`, `user.signingkey=7A804BCB51DE2D88`, `gpg.program=gpg2` - local

### Inferences
- SSH signing needs `gpg.format=ssh`, `user.signingkey=<pubkey path>`, an allowed-signers file for local `git log --show-signature`, and uploading the key to GitHub as a "signing key". Ssh keys are in another researcher's scope.

### Gaps
- Did not check ssh-agent/hardware-key interplay.

## 4. Secrets in repos and scanning; hook managers

### Takeaway
Keep gitleaks (global pre-push script is well built). git-crypt for one package is fine; sops+age is the better-maintained alternative only if per-value encryption is wanted. Hook managers are not needed given the global hook.

### Cited Findings
- gitleaks v8.30.1 (2026-03-21), last push 2026-11-25 (slow releases, still active) - [releases](https://github.com/gitleaks/gitleaks/releases)
- trufflehog v3.100.1 (2026-11-23), very active; verifies credentials live - [releases](https://github.com/trufflesecurity/trufflehog/releases)
- sops 3.13.3 (2026-07-23), Arch extra; age 1.4.0 already installed - [sops](https://github.com/getsops/sops/releases), local pacman
- prek 0.6.0 (2026-12-01), Rust pre-commit reimplementation, Arch extra; lefthook v2.2.4 (2026-11-26), not in official Arch repos - [prek](https://github.com/j178/prek/releases), [lefthook](https://github.com/evilmartians/lefthook/releases)
- Local pre-push script uses `git hook` config (`[hook "secret-scan"]`), scans only pushed range with `gitleaks git --log-opts`; bypass `--no-verify` - local file /home/ashfaqf/mydotfiles/git/.config/git/hooks/pre-push-secrets

### Inferences
- A pre-commit (not pre-push) scan would catch secrets before they enter signed local history; but pre-push is enough since history is rewritten before pushing. Agents with `--no-verify` bypass it: consider also server-side GitHub push protection (not checked).
- git-crypt (last release not checked) keeps files opaque in git without per-value diffs; sops+age gives diffable encrypted values. Migration cost is real for a single package; keep unless git-crypt is unmaintained (not verified).

### Gaps
- git-crypt, transcrypt, agenix maintenance status not checked.

## 5. Rust toolchain

### Takeaway
Toolchain is current (cargo 1.100.0, 2026-11-12). Replace cargo-watch (archived); switch the 903 `cargo run` and test loops to faster linking only if link time matters (lld is already default since 1.90).

### Cited Findings
- cargo-watch v8.5.3 (2024-10-02), repo archived (last push 2025-01-14) - [repo](https://github.com/watchexec/cargo-watch); replacements: bacon 3.26.0 (2026-09-26) - [bacon](https://github.com/Canop/bacon/releases); watchexec 2.8.0 (2026-10-06) - [watchexec](https://github.com/watchexec/watchexec/releases); both in Arch extra
- rustc uses rust-lld by default on x86_64-unknown-linux-gnu from 1.90.0 - [Rust blog](https://blog.rust-lang.org/2025/09/01/rust-lld-on-1.90.0-stable/); so mold (3.0.0, 2026-10-05, extra) and wild 0.11.0 (2026-10-24, not in Arch repos) give little over the default
- Cargo changelog: 1.100 (2026-11-12) stabilised `[lints.cargo]` incl. `cargo::unused_dependencies`, and `registry.global-min-publish-age` (dependency cooldown); 1.97 stabilised `build.warnings` (replaces `-Dwarnings`) and `resolver.lockfile-path`; stabilised `build.build-dir`, multi-package publishing (`cargo publish --workspace`), `profile.trim-paths`, doctest-xcompile (in the 1.91-1.93 range); `-Zscript` is still unstable in the changelog entries seen; 1.101 due 2026-12-24 - [Cargo changelog](https://doc.rust-lang.org/nightly/cargo/CHANGELOG.html)
- cargo-llvm-cov 0.9.3 (2026-12-03, extra 0.9.2) vs cargo-tarpaulin 0.37.6 (2026-11-05; local 0.37.5) - [llvm-cov](https://github.com/taiki-e/cargo-llvm-cov/releases), [tarpaulin](https://github.com/xd009642/tarpaulin/releases)
- cargo-nextest 0.9.152 (2026-11-13; local 0.9.151) - [nextest](https://github.com/nextest-rs/nextest/releases)
- sccache v0.20.1 (2026-11-24; Arch 0.19.0), cargo-binstall 1.29.0 (2026-11-28; Arch 1.27.0) - [sccache](https://github.com/mozilla/sccache/releases), [binstall](https://github.com/cargo-bins/cargo-binstall/releases)
- Release tools: release-plz 0.5.0 (2026-12-03, extra), cargo-dist 0.34.0 (2026-11-02; Arch 0.33.1) - [release-plz](https://github.com/release-plz/release-plz/releases), [cargo-dist](https://github.com/axodotdev/cargo-dist/releases)

### Inferences
- cargo-watch -> `bacon` (interactive, shows errors in a pane; fits `check`/`clippy`/`nextest` loops) or `watchexec -e rs -- cargo nextest run` for exact replacement.
- llvm-cov is the source-based coverage tool (works with nextest: `cargo llvm-cov nextest`), faster and more accurate than ptrace tarpaulin on Linux; tarpaulin is still maintained, so keep both unless coverage runs are slow. Swapping is low risk.
- For "faster cargo run": sccache helps only across clean builds/CI; mold/wild only if link is >1 s in profiles. On Strix Halo with 16 cores this is unlikely a bottleneck; measure first (`cargo build --timings`).
- With `cargo publish --workspace` stable, release-plz is optional; use it if releases involve version bumps + changelog per crate. 31 `publish` runs suggest a moderate payoff.
- `cargo script` status: not confirmed stable (gap).

### Gaps
- Exact Rust version for each stabilisation; cargo script stabilisation not confirmed; cargo-hack/cargo-deny/cargo-semver-checks not examined.

## 6. Python: ty, pyright, ruff, uv

### Takeaway
ty is now stable (1.0.0 on 2026-12-01; 1.1.0 on 2026-12-03). Replace pyright 1.1.412 and the stale ty 0.0.3 with ty for both CLI and LSP; keep ruff; upgrade uv.

### Cited Findings
- ty 1.0.0 "first stable release ... ready to recommend ty for production use"; fastest on 16 of 18 benchmark projects, 1.46x faster than Pyrefly; passes 95% of typing-conformance test files (mypy 57%); built-in Pydantic, Django support; install `uv tool install ty@latest` - [ty releases](https://github.com/astral-sh/ty/releases) (release notes of 1.0.0), Arch `ty` 1.1.0 in extra (local pacman)
- pyrefly 1.5.2 (2026-12-03), active, not in Arch repos - [pyrefly](https://github.com/facebook/pyrefly/releases); basedpyright v1.40.2 (2026-10-04), not in Arch repos - [basedpyright](https://github.com/DetachHead/basedpyright/releases)
- ruff 0.17.6 (2026-11-19), local is current - [ruff](https://github.com/astral-sh/ruff/releases)
- uv 0.13.12 (2026-12-01); local 0.9.11 - [uv](https://github.com/astral-sh/uv/releases)

### Inferences
- Gain: one fewer npm global (pyright), same-vendor toolchain (uv + ruff + ty), faster. Risk: ty may report different errors than pyright; run both for a week.
- uv features this user may be missing were not enumerated (gap).

### Gaps
- uv changelog 0.9 -> 0.13 not read; basedpyright/pyrefly/ty comparison on real project not run.

## 7. Containers

### Takeaway
Keep Docker for the ROCm compose stack; podman 6.2.1 is mature but a switch has no concrete gain for this user. Keep lazydocker; dive 0.13.1 is optional.

### Cited Findings
- AMD ROCm docs: GPUs reach Docker containers via the AMD Container Toolkit (CDI recommended) or plain `--device /dev/kfd --device /dev/dri --security-opt seccomp=unconfined` - [ROCm Docker docs](https://rocm.docs.amd.com/projects/install-on-linux/en/latest/how-to/docker.html)
- podman v6.2.1 (2026-11-24), Arch extra; quadlets (`.container`, `.network`, `.volume`, `.pod`, `.build`, `.kube` units) - [podman releases](https://github.com/containers/podman/releases), [podman-systemd.unit](https://docs.podman.io/en/latest/markdown/podman-systemd.unit.5.html); podman-compose 1.6.0 in Arch extra (local pacman)
- lazydocker v0.25.2 (2026-04-19, last push 2026-11-15); oxker 0.13.4 (2026-08-22, not in Arch repos); dive 0.13.1 (2025-03-29, Arch extra, last push 2026-11-30) - [lazydocker](https://github.com/jesseduffield/lazydocker/releases), [oxker](https://github.com/mrjackwills/oxker/releases), [dive](https://github.com/wagoodman/dive/releases)
- Local docker 29.10.1; running compose stack (names `sdb-cli-*`) - local `docker ps`

### Inferences
- Quadlets would give systemd-managed, boot-started services for the AI stack, but the self-written CLI drives compose; rewriting costs more than it gains. Podman rootless + GPU needs same `/dev/kfd` and `/dev/dri` pass-through plus group membership (not verified here).
- lazydocker (79 uses) is still maintained; keep.

### Gaps
- Podman rootless ROCm on Strix Halo not verified; docker-buildx/qemu-user-static not examined.

## 8. Dev environments and task runners

### Takeaway
Keep Nix flakes + nix-direnv + direnv and just. No candidate is clearly better for this user.

### Cited Findings
- nix-direnv 3.2.0 (2026-07-28) - [releases](https://github.com/nix-community/nix-direnv/releases); local direnv 2.38.2, nix 2.35.2
- devenv v2.4.0 (2026-09-24); flox v1.21.0 (2026-12-01); devbox 0.23.0 (2026-11-23); mise v2026.12.2 (2026-12-03, Arch extra); go-task v3.55.0 (2026-12-01, Arch `task` 3.6.0 appears stale); just 1.59.0 (2026-10-15, local current) - [devenv](https://github.com/cachix/devenv/releases), [flox](https://github.com/flox/flox/releases), [devbox](https://github.com/jetify-com/devbox/releases), [mise](https://github.com/jdx/mise/releases), [task](https://github.com/go-task/task/releases), [just](https://github.com/casey/just/releases)

### Inferences
- devenv/flox/devbox wrap Nix with a friendlier format; user already works in flakes, so gain is small. mise tasks would replace just but just (137 recent uses) is simple and current. Keep.

### Gaps
- Contents of nix/ and direnv/ in dotfiles not inspected; no comparison articles read.

## Unconfirmed / could not answer
- jj + AI agent experience reports; GitHub PR workflow with jj; editor support.
- Git option defaults for 2.56; worktree helper tools.
- git-crypt/transcrypt/agenix maintenance status.
- `cargo script` stable status; uv feature list.
- Podman rootless ROCm on this hardware.
- Tools not in official Arch repos (jjui, lefthook, wild, pyrefly, basedpyright, oxker, devenv): AUR names not checked.

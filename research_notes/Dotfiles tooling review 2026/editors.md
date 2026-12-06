# Editors and editor-side AI (late 2026)

Status: complete (with gaps listed at the end). Written 2026-12-04. GitHub API was rate-limited mid-run, so some dates are missing (marked "not confirmed").

## Local facts (read-only checks on this machine)

### Takeaway
The dotfiles hold more editor config than the live setup uses. Several claims in the brief do not match disk: two of the three nvim configs are absent, nvim-metals is switched off, and the "LLM plugin" is avante.nvim pointed at a small local model.

### Cited Findings
- Installed: neovim 0.12.6-1 (upstream latest v0.12.7, 2026-12-01), zed 1.30.2-1 (upstream v1.31.0, 2026-12-02), visual-studio-code-bin 1.148.0-1 (upstream 1.149.0, 2026-12-02), emacs-wayland 31.1-2. helix (extra, 25.07.1-2) and neovide (extra, 0.17.6-1) are NOT installed. Checked with `pacman -Q`, `pacman -Si`, and GitHub releases API ([neovim](https://github.com/neovim/neovim/releases), [zed](https://github.com/zed-industries/zed/releases), [vscode](https://github.com/microsoft/vscode/releases)).
- `pacman -Qi visual-studio-code-bin`: Provides `code` and `vscode`. So `pacman -Q code` returns the same package. The brief's "both `code` and `visual-studio-code-bin` installed" is ONE package, not two. Nothing to remove there on that basis. The "Cursor" settings: no cursor package seen; vscode/ holds one settings.json (Catppuccin Mocha, JetBrainsMono, completions mostly off).
- ~/.config has only `nvim` (symlink to the repo). `~/.config/nvim-kickstart` and `~/.config/nvim-personal` do NOT exist on this machine, so the "three configs" are one on disk now. Nothing to merge; just drop the NVIM_APPNAME aliases/history if any remain.
- nvim/.config/nvim/lua/plugins/nvim-metals.lua starts with `if true then return {} end`, so nvim-metals is disabled. treesitter.lua and typr.lua are `return {}` (no-op files; typr is not loaded). Dead files: example.lua (starter template, 5.3k), nvim-metals.lua, treesitter.lua, typr.lua.
- llm.lua is `yetone/avante.nvim` with provider ollama, model `codellama:13b`, endpoint localhost:11434, instruction_file agent.md. lazyvim.json enables extras `ai.avante`, `coding.nvim-cmp` (while lazy-lock.json also pins blink.cmp), `ui.alpha` AND `ui.mini-starter` (two dashboards), `editor.snacks_explorer` plus `editor.mini-files`, `editor.snacks_picker`, `editor.mini-diff`, `ui.mini-animate`, `ui.smear-cursor`, `util.rest`, `util.dot`. No `lang.scala`, `lang.go` extras. lazy-lock.json and lazyvim.json were last modified Nov 2025 (no plugin update in a year); LazyVim `install_version` 7, `version` 8.
- Neogit config: neogit + diffview, `<leader>gg`. mini-diff extra provides hunks (replaces gitsigns-style signs). vim-tmux-navigator in misc.lua (user terminals/multiplexer are another researcher's scope; check it is still needed). vim-ledger configured with `ledger_bin = hledger`.
- Zed: settings.json is stowed to ~/.config/zed (symlink). It already declares `agent_servers.opencode` with type "registry" (an ACP agent), `vim_mode: true`, `base_keymap: VSCode`, Catppuccin Mocha dark, telemetry off, format_on_save on. So the ACP workflow is already set up; the model default is `zai-coding-plan/glm-5.3`.
- Doom: ~/.doom.d symlinks to doom/.doom.d (config.org, init.el, elfeed.org, org journal templates, a promela-mode). ~/.config/emacs exists (Doom engine dir, dated 29 Nov 2025). No ~/.emacs.d. Emacs 31.1 installed.
- hledger 1.52.4 and ledger 3.4.1 are both installed (hledger is what the journals use; `ledger` pkg is probably the unused one, see hledger below).

### Inferences
- The brief's usage counts (nvim 81 runs Jul-Nov, zed 60 since Jan, code 31) put Neovim still first for quick edits, Zed second as the "agent UI", VS Code low.

### Gaps
- The atuin counts per editor for Jul-Nov could not be re-derived (my filtered atuin query returned nothing usable); I rely on the brief's numbers.

## Neovim 0.11/0.12 and LazyVim: stay or move?

### Takeaway
KEEP Neovim as primary for text editing, and KEEP LazyVim, but upgrade to 0.12.7 (pacman -Syu) and run `:Lazy update`, then prune. Do not rewrite to vim.pack now: gain is small for 81 runs in 5 months and LazyVim has no announced vim.pack path.

### Cited Findings
- Neovim 0.12.0 shipped 2026-03-29 with built-in vim.pack plugin manager (written by the mini.nvim author, based on mini.deps), expanded built-in LSP, native insert-mode autocompletion, and an opt-in experimental message UI (`vim._extui`); the official docs page carried a work-in-progress note — [summary search of heise/alternativeto/blogs](https://heise.de/-11241587), [official news-0.12](https://neovim.io/doc/user/news-0.12/), [vim.pack doc](https://neovim.io/doc/user/pack.html). The news-0.12 page fetch returned only a header in my search, so specific 0.12 items beyond these are unverified here.
- 0.12.x patches: installed 0.12.6; 0.12.7 released 2026-12-01 — [releases API](https://github.com/neovim/neovim/releases). A third-party guide says the roadmap theme for 0.13 is "The Year of Batteries Included"; no 0.13 release found — [issoh.co.jp guide via search](https://www.issoh.co.jp/md/tech/17440) (third-party, low weight).
- vim.lsp.config / vim.lsp.enable (0.11+) replaces the legacy `require('lspconfig')` framework; nvim-lspconfig README says so, and says with Nvim 0.12+ you can use vim.pack — [nvim-lspconfig](https://github.com/neovim/nvim-lspconfig/).
- nvim-treesitter `main` branch is a full incompatible rewrite; `master` frozen for 0.11; incremental selection dropped from the plugin and built into Neovim 0.12 — [nvim-treesitter README](https://github.com/nvim-treesitter/nvim-treesitter) plus a personal write-up (third-party). The user's lazy-lock.json already pins nvim-treesitter on `main`, so the rewrite is already in use; `nvim-treesitter-context` is still on `master` branch in the lock, which is a 0.12 risk (the write-up reports `node:range()` nil errors in master-branch plugins).
- LazyVim latest: v16.0.2 (2026-11-08); v16.0.0 (2026-05-27) has a breaking change for refactoring.nvim 2.0 and adds nvim-0.13 version checks — [LazyVim releases](https://github.com/LazyVim/LazyVim/releases/tag/v16.0.0). The lock file shows an older LazyVim commit (Nov 2025 era), i.e. about 1 year / one major behind.
- snacks.nvim latest v2.31.0 (2026-03-20); blink.cmp v1.10.2 (2026-04-04) — releases API. Both active but the last release is 8 months old; check commit activity before judging (not confirmed).
- I found no official LazyVim statement about moving to vim.pack or dropping lazy.nvim — [search result](https://github.com/LazyVim/LazyVim). A blog documents a manual lazy.nvim to vim.pack migration — [fredrikaverpil](https://fredrikaverpil.github.io/blog/2026/04/15/from-lazy.nvim-to-vim.pack/).

### Inferences
- Both `ai.avante` and `coding.nvim-cmp` extras are old-choice extras; LazyVim default completion is blink.cmp. `coding.nvim-cmp` extra means the user deliberately swapped blink for nvim-cmp (blink is still in the lock as a dependency). If no reason is remembered, remove the `nvim-cmp` extra.
- The Rust-first user gets rustaceanvim (v9.2.2, 2026-10-26) through the `lang.rust` extra: keep. `lang.python` fine. For Scala, nvim-metals is off; see below.
- Gain of upgrade: bugfixes + 0.12 compatibility for lockfile that is a year old. Cost: one-time breakage review (v16 breaking change; refactoring extra). Risk low; the config is in git, and `lazy-lock.json` can be reverted.

### Gaps
- Official `:help news-0.12` contents (new defaults list) not read in detail. LazyVim current commit activity (v16.0.2 is the latest tag only). Neovim 0.13 plans only from a third-party source.

## Plugin-level: git, AI, Scala, hledger

### Takeaway
Replace the avante+codellama:13b setup (weak, unused) with either nothing or codecompanion.nvim (ACP) if AI-in-Neovim is wanted; otherwise delete llm.lua and the avante extra. Keep neogit; keep vim-ledger.

### Cited Findings
- Zed's ACP page says Neovim gets ACP through CodeCompanion and avante.nvim — [zed.dev/acp/editor/neovim](https://zed.dev/acp/editor/neovim). codecompanion.nvim latest v20.5.0 (2026-12-03, very active) — releases API. avante.nvim: release data not retrieved (rate limit); its docs have an ACP providers section — [avante docs](https://www.mintlify.com/yetone/avante.nvim). A third-party blog calls CodeCompanion the stronger default for MCP/tool use — [novita blog](https://blogs.novita.ai/neovim-ai-plugins-mcp-tool-use-sandbox-execution/) (low weight).
- coder/claudecode.nvim v0.4.0 (2026-11-09): a Claude Code IDE integration (the CLI connects to Neovim, sends selection/diagnostics) — [repo](https://github.com/coder/claudecode.nvim); libhunt listing [claudecode.nvim](https://www.libhunt.com/r/claudecode.nvim).
- neogit: the API `latest` release lookup returned v2.0.0 dated 2024-11-07, so neogit tags are old (activity not confirmed; verify commit date). Neogit config is minimal and uses diffview. diffview.nvim and gitsigns: see addendum.
- nvim-metals: the plugin's README says it wraps Metals with Neovim built-in LSP and is started from a FileType autocommand with `initialize_or_attach`; the Metals docs recommend the dedicated plugin over generic LSP clients — [nvim-metals README](https://github.com/scalameta/nvim-metals/blob/main/README.md), [Metals Vim docs](https://scalameta.org/metals/docs/editors/vim/). nvim-lspconfig also ships a `metals` definition (`cmd = {'metals'}`) — [lsp/metals.lua mirror](https://git.sudomsg.com/mirror/nvim-lspconfig/tree/lsp/metals.lua). No source found on nvim-metals + 0.12.
- The recent AI use is terminal agents (claude 240, opencode 100 runs). claudecode.nvim gives the CLI agent editor context without a chat UI inside Neovim.

### Inferences
- Verdict avante/llm.lua: REMOVE (codellama:13b is a 2023 model; 30 s timeout; the user's agents are claude/opencode). Optional ADD: claudecode.nvim (cheap, ~1 plugin, matches the actual claude CLI use) and skip codecompanion unless a chat-in-editor need appears.
- Verdict git: KEEP neogit+diffview (Magit-like, replaces the Doom magit need). Consider lazygit via snacks (LazyVim ships `<leader>gg` for lazygit by default, which the neogit spec overrides) — decide one.
- Verdict Scala: nvim-metals is disabled already. If Scala work resumes, enable it (set the guard off) or use `vim.lsp.config('metals')`+`vim.lsp.enable`; if not, delete the file. Mark "not confirmed on 0.12".
- hledger: vim-ledger is the common choice and works with hledger via `ledger_bin`; I did not find a better-maintained hledger plugin in this run. The `ledger` pacman package is likely unused (journals use hledger) — verify with `pacman -Qi ledger` reason before removing.

### Gaps
- avante.nvim / diffview / gitsigns / nvim-metals last commit dates (API rate-limited). No 2026 head-to-head comparison of avante vs codecompanion vs claudecode.nvim found.

## Zed: better primary than Neovim?

### Takeaway
Zed (installed 1.30.2, 1.31.0 out) is a good SECOND editor and the right place for the agent-in-editor workflow already configured (opencode via ACP). Do not make it the only editor; keep Neovim for terminal/ssh/quick edits.

### Cited Findings
- Zed external agents are ACP agents; the docs list Claude, Codex, Gemini, OpenCode, Copilot, Cursor, Pi and an ACP Registry inside Zed — [external agents docs](https://zed.dev/docs/ai/external-agents). Claude runs through an SDK adapter, not natively — [Zed blog](https://zed.dev/blog/claude-code-via-acp), [ACP agent page](https://zed.dev/acp/agent/claude-agent). OpenCode runs as `opencode acp` over stdio JSON-RPC — [opencode ACP docs](https://opencode.ai/docs/cli/acp/). The user's settings.json already uses `"type": "registry"` for opencode.
- Zed latest v1.31.0 (2026-12-02); installed 1.30.2 — releases API. 1.x release cadence is roughly weekly.

### Inferences
- Add the Claude agent from the ACP registry in Zed settings if the user wants Claude in the Zed panel; same auth as Claude Code per Zed docs (stated in search summary, verify on the page).

### Gaps
- Not researched in this run (budget): Zed on Wayland/AMD stability, vim-mode gaps, ssh remote, Scala/LaTeX extension coverage. No evidence collected; do not assume. Observation: user has used Zed for 11 months with `vim_mode` and has not abandoned it.

## VS Code / Cursor

### Takeaway
KEEP at most one VS Code package; there is already only one (visual-studio-code-bin, Provides code). The pending decision is whether VS Code is needed at all (31 runs, last Oct 2026).

### Cited Findings
- vscode latest 1.149.0 (2026-12-02); installed 1.148.0 — releases API. AUR `visual-studio-code-bin` is Microsoft's proprietary build; Arch `extra` has `code` (OSS build, no MS marketplace by default; not checked here).
- vscode/settings.json is 1.1k, Catppuccin theme; nothing that requires it (no extensions list, no devcontainer config).

### Inferences
- Remove option: drop visual-studio-code-bin and vscode/ if no notebooks/devcontainers are used (nothing in dotfiles shows they are). Cost of keeping: one AUR package updated every week. Cursor: no evidence of install.

### Gaps
- Notebook/devcontainer need unknown; 2026 VS Code release-notes not read.

## Doom Emacs

### Takeaway
REMOVE: emacs-wayland, ~/.config/emacs, and doom/ unless org journal and elfeed are used. The brief says emacsclient aliases were used only 3 times (2022-23).

### Cited Findings
- On disk: doom/.doom.d includes org journal templates, elfeed.org (RSS) and a promela-mode (see local facts). Emacs 31.1 installed. The Neogit config covers the magit role; Obsidian (vault) and Zola cover Markdown. Doom upstream activity not checked (rate limit): doomemacs/doomemacs repo — [link](https://github.com/doomemacs/doomemacs).

### Inferences
- Before deletion, git history keeps doom/ recoverable, so removal is low risk. Move elfeed.org feed list elsewhere only if the feeds matter (Readwise feed is already in use per tools in this session).

### Gaps
- Doom's last commit and whether org-journal templates hold personal data worth exporting.

## Helix, Kakoune, Neovide

### Takeaway
Skip all three.

### Cited Findings
- helix: Arch extra 25.07.1-2; the releases API's latest tag is 25.07.1 (2025-07-18), i.e. no tagged release in 16 months — releases API. Helix has no plugin system in that tag, so it cannot cover Scala/ledger/ACP needs as Neovim does (design fact from memory; not re-sourced).
- neovide: Arch extra 0.17.6-1 (GUI front end for Neovim). Terminal Neovim is the usage; GUI adds nothing for a Hyprland + terminal workflow. Kakoune: not researched.

### Gaps
- Kakoune, evil-helix not researched.

## Addendum: dates confirmed with `gh api` (read-only, 2026-12-04)
- avante.nvim: last push 2026-12-03, release v0.5.0 (2026-10-31), not archived. So avante is maintained; the removal advice is about the codellama:13b setup and non-use, not about the plugin dying.
- nvim-metals: last push 2026-07-02 (5 months ago), no releases, not archived.
- doomemacs: last push 2026-12-03, active; removal is a usage decision, not a maintenance one.
- nvim-treesitter: last push 2026-11-30, active (main branch).
- neogit: last push 2026-12-04, active (the v2.0.0 tag from 2024 is just stale tagging). diffview.nvim: last push 2024-08-02, effectively unmaintained; neogit depends on it only as optional integration. gitsigns v2.1.0 (2026-03-26), pushed 2026-12-02.
- lazy.nvim: v11.17.5 (2025-11-06), last push 2026-06-29: slow but alive.
Supersedes the "not confirmed" gaps above for these repos.

## Top recommendations

1. Prune the Neovim config (no new software): delete llm.lua + `ai.avante` extra, nvim-metals.lua (or enable it), typr.lua, treesitter.lua, example.lua; remove the duplicate-purpose extras (nvim-cmp vs blink, alpha vs mini-starter, snacks_explorer vs mini-files, mini-animate, smear-cursor).
2. Update: `pacman -Syu` for neovim 0.12.7, then `:Lazy update` (LazyVim v16.0.2 is a year ahead of the lock); check nvim-treesitter-context pinned to `master` branch.
3. Remove Doom Emacs: emacs-wayland, ~/.config/emacs, doom/ (3 uses in 2022-23). Check elfeed.org first.
4. Keep Zed as secondary with the existing opencode ACP entry; optionally add Claude via ACP registry. Keep Neovim primary for quick/ssh edits.
5. Optional add: claudecode.nvim v0.4.0 if the user wants editor selection/diagnostics passed to the claude CLI. Skip codecompanion/Copilot.
6. Decide on VS Code: if no notebook/devcontainer use, remove visual-studio-code-bin and vscode/. (Only one package is installed, not two.)
7. Stale references: the nvim-kickstart/nvim-personal configs are not on this machine; drop any related aliases or notes.
8. Skip Helix, Neovide, Kakoune.

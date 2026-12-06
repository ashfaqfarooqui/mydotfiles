# AI tooling (terminal agents, orchestration, provenance, sandboxing, dictation, local inference)

Status: complete (30-call budget; items under each Gaps heading could not be confirmed)

Local facts (read-only checks, 2026-12-04): claude 2.1.332, opencode 2.4.3, pi 1.1.0, herdr 0.9.1, entire 0.6.0, voxtype 1.3.2 (voxtype-bin AUR), handy-debug 0.9.5 (pacman, probably unrelated to cjpais/Handy; `handy` binary not on PATH), bubblewrap 0.13.1, ROCm 10.2 packages, vulkan-radeon 26.3.1, kernel 7.3.6-arch1-2, linux-firmware 20261124. No llama.cpp/ollama/lemonade packages. MemTotal 54.7 GiB; `/sys/module/ttm/parameters/pages_limit` = 7167529 pages (27.3 GiB), GTT total 29.36 GB; `/dev/accel/accel0` exists (NPU driver loaded). Voxtype config uses model `base.en` (148 MB ggml file) and the Hyprland bind Super+Ctrl+V runs `voxtype record toggle`. opencode config.json defines a provider "local" at http://localhost:8081/v1 (llama.cpp, OpenAI-compatible), so the local stack already feeds opencode.

## 1. Terminal coding agents: Claude Code, opencode, pi, and the rest

### Takeaway
Keep Claude Code as the primary agent. Keep opencode, but for one defined job: the agent that reaches local llama.cpp and other vendors' models. Pi is a credible, fast-moving minimal harness; the installed 1.1.0 is far behind v1.8.0. Do not add Codex/Gemini/Crush/Goose/others as daily drivers; at most install Codex CLI for an occasional second opinion.

### Cited Findings
- Claude Code latest v2.1.336 released 2026-12-03 (installed 2.1.332) — [releases](https://github.com/anthropics/claude-code/releases)
- opencode latest v2.4.4, 2026-12-03; repo now at anomalyco/opencode; v2.4.4 adds an `session.http.request` plugin hook that can answer model HTTP requests directly, and `experimental.permission.save` managed-policy actions — [releases](https://github.com/anomalyco/opencode/releases)
- Pi: minimal terminal agent by Mario Zechner, MIT, four tools (read, write, edit, bash), sub-1,000-token system prompt, TypeScript extensions; package moved to an @earendil-works scope; Earendil acquired it in April 2026 (secondary sources) — [search summary of pi.dev/readthedocs/eesel](https://agentic-ai.readthedocs.io/en/latest/AgentHarness/pi-dev/), [author post](https://www.mariozechner.at/posts/2025-11-30-pi-coding-agent/)
- Pi v1.8.0 (2026-12-03) added MCP 2026-07-28 support, an `mcp.json` schema, a documented llama.cpp provider that lists unloaded router models in `/model`, and `pi.appendUsage()` for extensions — [releases](https://github.com/earendil-works/pi/releases)
- Codex CLI rust-v0.174.0, 2026-12-04: `codex --cloud` for cloud chats, Agent Command Center, Apache-2.0 per comparison articles — [releases](https://github.com/openai/codex/releases)
- Gemini CLI: nightly v0.73.0 on 2026-12-04 (stable version not read) — [releases](https://github.com/google-gemini/gemini-cli/releases)
- GitHub repo activity (pushed_at / stars, API, 2026-12-04): Crush 2026-12-04 / 29k; Goose 2026-12-03 / 57k; Qwen Code 2026-12-04 / 31k; Kilo Code 2026-12-04 / 28k; Cline 2026-12-03 / 72k; Kimi CLI 2026-09-22 / 11k (quiet 2.5 months); Aider last push 2026-05-22, last release v0.86.0 on 2025-08-09 (effectively dormant) — GitHub API: [crush](https://github.com/charmbracelet/crush), [goose](https://github.com/block/goose), [qwen-code](https://github.com/QwenLM/qwen-code), [kilocode](https://github.com/Kilo-Org/kilocode), [cline](https://github.com/cline/cline), [kimi-cli](https://github.com/MoonshotAI/kimi-cli), [aider](https://github.com/Aider-AI/aider)
- Comparison articles (mid-2026, vendor-neutral status unclear, model names partly unverifiable): Claude Code favoured for reasoning depth, Codex for autonomous completion, opencode for provider flexibility — [Composio](https://composio.dev/blog/codex-vs-opencode), [Medium harness comparison](https://medium.com/tech-stackups/coding-agent-harness-comparison-2026-claude-code-codex-amp-opencode-gemini-cli-pi-command-ba441d499bc3)
- Claude Code under-used features, all in official docs: agent view `claude agents` (research preview; dispatch and monitor background sessions) — [agent-view](https://code.claude.com/docs/en/agent-view); five parallel approaches (subagents, agent view, agent teams, dynamic workflows, projects) — [agents](https://code.claude.com/docs/en/agents); agent teams need `CLAUDE_CODE_EXPERIMENTAL_AGENT_TEAMS=1`, experimental — [agent-teams](https://code.claude.com/docs/en/agent-teams); cross-session messaging — [docs](https://code.claude.com/docs/en/cross-session-messaging); dynamic workflows (a rerunnable script that runs many subagents and cross-checks) — [workflows](https://code.claude.com/docs/en/workflows); `--worktree` and `.worktreeinclude` — [worktrees](https://code.claude.com/docs/en/worktrees); channels, `/loop` and cron — [channels](https://code.claude.com/docs/en/channels), [scheduled-tasks](https://code.claude.com/docs/en/scheduled-tasks); scheduled cloud tasks (routines) — [routines](https://code.claude.com/docs/en/routines); mods (UI/behaviour plugins, `$.process.open` in v2.1.336) — [mods](https://code.claude.com/docs/en/plugins/mods/create); `claude plugin eval`, `/skill-doctor` (what each skill costs in context), `--restricted`, `modelPicker`, `maxEffortLevel`, `/diff` live panel — [what's new digests](https://code.claude.com/docs/en/whats-new)
- Claude Code docs state: "In every approach the workers are Claude sessions"; other tools are involved through MCP — [agents](https://code.claude.com/docs/en/agents)

### Inferences
- Claude Code: KEEP, upgrade 4 patch versions (drop-in). Gains for this user: `/skill-doctor` is directly useful with "many user skills" (find skills that waste context); `claude plugin eval` can test the custom campaign plugin/skills; dynamic workflows could replace part of the home-made campaign "in-session subagent" dispatch (audits, migrations) while worktree/Herdr dispatch stays; agent view is the first-party alternative to Herdr panes for Claude-only work, but cannot host opencode/Codex, so Herdr remains better for mixed fleets. Cost: agent view and teams are preview/experimental; token cost is higher (docs say so).
- opencode: KEEP, narrowed. Distinct value: local llama.cpp provider already wired, any vendor, plugin hooks (Herdr state plugin exists). 100 recent runs show real use. Check that custom agents (11 agent files dated May 2026, from the OpenAgents project) are still used; the README in the package is the upstream OpenAgents README, not a user doc (cleanup candidate). Drop-in upgrade 2.4.3 to 2.4.4.
- pi: KEEP only if the 5 runs were useful; it is a cheap upgrade (1.1.0 to 1.8.0; version gap is large so check the package scope change, `@mariozechner/...` to `@earendil-works/...`, before updating). Its unique fit is a hackable minimal harness for local models with a tiny system prompt (small prompt matters on a 27 GiB GPU budget). If not used in a month, remove.
- Others: Codex CLI is the only one worth a trial for a second-model opinion (Apache-2.0, very active, Herdr has a Codex integration per release notes). Gemini CLI, Crush, Goose, Qwen Code, Kilo/Cline CLI, Kimi CLI: no gain over Claude Code + opencode for this user; Aider dormant (no release since Aug 2025): do not adopt. Amp, Factory Droid: no official repo found under the guessed paths; not assessed.

### Gaps
- Amp, Factory Droid, Cursor CLI: not researched (budget).
- No measured quality comparison for local models inside agents; comparison articles contain model names that could not be verified.
- Pi: no official-repo review of extension API read; claims come from secondary summaries.

## 2. Multi-agent orchestration and multiplexers (Herdr and alternatives)

### Takeaway
Herdr is the best Linux-compatible fit for a mixed-agent, worktree-per-agent workflow, and it is actively maintained, but the installed 0.9.1 is behind 0.9.5 and the project has split into app/core/TUI repos. Keep it.

### Cited Findings
- Herdr: Apache-2.0; native app plus `herdr-core` server so agents survive closing the window; spaces per repo and tabs per task; status via the open OSC 7501 protocol; SSH machines in one sidebar; settings, keys, layouts, mods as plain files under `~/.config/herdr-app` with an `AGENTS.md` — [herdr.dev](https://herdr.dev), [core](https://herdr.dev/core/)
- `hc run --bg --name X codex "..."`, `hc wait`, `hc read`, `hc send`: an agent can start and read helper agents; `hc --skill` prints the manual for agents — [herdr.dev/core](https://herdr.dev/core/)
- Releases: v0.9.5 hotfix 2026-10-14, v0.9.4 2026-10-13, v0.9.3 and v0.9.2 2026-09-29; repo pushed 2026-12-01, 54k stars, 546 open issues; v0.9.5 fixed Claude Code questions showing as blocked in named sessions and removed Codex turn hooks in favour of screen detection (`herdr integration install codex` to update) — [releases](https://github.com/herdrdev/herdr/releases), [GitHub API](https://api.github.com/repos/herdrdev/herdr)
- claude-squad: pushed 2026-11-13, AGPL-3.0, 8.9k stars; vibe-kanban 2026-12-01, Apache-2.0, 29k; worktrunk 2026-12-04, Apache-2.0, 12.9k; container-use (Dagger) 2026-12-03, Apache-2.0, 4.1k; emdash 2026-12-04, 6.3k; superset 2026-12-04, 17k — GitHub API pages: [claude-squad](https://github.com/smtg-ai/claude-squad), [vibe-kanban](https://github.com/BloopAI/vibe-kanban), [worktrunk](https://github.com/max-sixty/worktrunk), [container-use](https://github.com/dagger/container-use)
- Conductor: macOS app, not available on Linux per Nimbalyst page; Crystal renamed Nimbalyst (claims Linux build); Sculptor (Imbue) claims Mac and Linux; Superset Linux is an experimental AppImage — [Nimbalyst](https://nimbalyst.com/conductor-for-windows-and-linux/), [Imbue](https://imbue.com/product/sculptor), [Conductor-alternatives roundup](https://nimbalyst.com/blog/best-conductor-alternatives-2026/) (vendor claims)
- Codex cloud tasks: `codex --cloud`; Claude Code on the web and scheduled tasks run in cloud VMs — [codex releases](https://github.com/openai/codex/releases), [routines](https://code.claude.com/docs/en/routines)

### Inferences
- Herdr: KEEP; drop-in update 0.9.1 to 0.9.5 (fixes Claude "blocked" status, relevant since the campaign runs Claude in Herdr panes). Note the Herdr `herdr-core`/`hc` CLI offers `hc run --bg`/`wait`/`read`: the campaign dispatcher could use these instead of ad-hoc pane scripting (the `herdr` skill already exists). The opencode plugin `herdr-agent-state.js` (Sep 2026) may be replaceable by OSC 7501 native reporting; check herdr integration docs.
- Do not add claude-squad, vibe-kanban or GUI orchestrators: they duplicate Herdr plus the campaign workflow. Worktrunk (worktree manager, active) is the only one worth reading if worktree creation/cleanup in campaign scripts is clumsy; that overlaps the git-tooling researcher.
- Claude `claude agents` view: try once for Claude-only batches; no migration.

### Gaps
- Herdr's own problem list and maturity beyond release notes (546 open issues) not analysed. Latest herdr-app/herdr-core release lists were empty via API (separate repos may not publish releases there); newest confirmed release tag is v0.9.5 (2026-10-14), and nothing newer than that was found, so "no release in 7 weeks" is likely but not verified from the app/core repos.
- Sculptor/Nimbalyst Linux status is vendor-claimed only.

## 3. Agent provenance and history (Entire and alternatives)

### Takeaway
Entire CLI is git-integrated agent-session checkpointing; its company is pivoting to a hosted "agent git forge". The CLI is MIT and active (nightly 2026-12-04). The installed 0.6.0 is very old (latest line is 0.13.x). For this user (private dotfiles and papers, plus campaign files that already record outcomes), value is modest; decide by whether `entire enable` is actually active in repos.

### Cited Findings
- Entire CLI records AI coding sessions as checkpoints via Git and agent hooks; metadata lives on a separate branch `entire/checkpoints/v1` (or one ref per checkpoint with the git-refs backend), pushes with your code remote by default (visible if repo is public); commands: `entire enable`, `entire checkpoint` (list, explain, rewind, search), `entire session resume`, `entire disable`; supports Claude Code, Codex, Gemini CLI, OpenCode, Cursor, Copilot CLI — [docs.entire.io](https://docs.entire.io/cli/overview), [checkpoints](https://docs.entire.io/cli/checkpoints.md) (via search summary)
- Entire the company: "Git forge for agent-human collaboration" with Trails, evals review, hosted regions; SOC 2 audit in progress — [entire.io](https://entire.io)
- Repo stats (2026-12-04): entireio/cli MIT, 5.4k stars, pushed 2026-12-04; git-ai Apache-2.0, 3.0k, 2026-12-03; SpecStory Apache-2.0, 1.4k, 2026-12-04 — [entire cli](https://github.com/entireio/cli), [git-ai](https://github.com/git-ai-project/git-ai), [getspecstory](https://github.com/specstoryai/getspecstory)
- Nightly releases at v0.13.7 on 2026-12-04 — [releases](https://github.com/entireio/cli/releases)

### Inferences
- Installed 0.6.0 is about 7 minor versions behind; if kept, update; if no repo has `.git/hooks` from `entire enable` (check `git config --get-regexp entire` / `entire status`), remove the package and its zsh completion. Risk: checkpoints push to the code remote; do not enable on public repos with private prompts.
- Alternatives (git-ai: line-level AI authorship in git notes; SpecStory: saves chat history as markdown) were not read in depth; the thesis/paper work gains more from git-ai-style authorship only if a journal or supervisor requires AI-use disclosure.

### Gaps
- What the 0.6.0 install is configured with, and which repos use it: not checked (read-only budget). git-ai and SpecStory features not read from their docs.

## 4. Sandboxing on Linux

### Takeaway
Turn on the built-in Claude Code sandbox (`/sandbox`, bubblewrap is already installed); it is the lowest-effort option. For unattended campaign agents running with fewer prompts, add container/VM isolation or the sandbox runtime.

### Cited Findings
- The sandbox is OS-enforced around Bash, PowerShell and Monitor commands and their children; runs on macOS, Linux, WSL2; off by default; enable with `/sandbox` or `sandbox.enabled`; file tools, MCP servers and hooks run outside it — [sandboxing](https://code.claude.com/docs/en/sandboxing)
- Comparison table: sandboxed Bash tool (no Docker, low effort on Linux), sandbox runtime (whole process incl. MCP/hooks/file tools, no Docker), dev container, custom container, VM, cloud sessions — [sandbox-environments](https://code.claude.com/docs/en/sandbox-environments)
- Egress can still leak readable data; a writable project mount can still be modified — same page.
- container-use (Dagger) is active (pushed 2026-12-03) — [repo](https://github.com/dagger/container-use)

### Inferences
- Add: enable `sandbox.enabled` in user settings (the claude/ package is encrypted, so edit via the normal flow). Gain: fewer permission prompts with bounded blast radius for campaign agents. Cost: some tools (docker, git over ssh, wl-copy) need `excludedCommands`/allowlists; test per repo.
- For worktree-per-agent, container-use is probably overkill; the sandbox runtime option is a better fit for fully unattended runs.

### Gaps
- The exact settings keys for the allowlists were not read (only the page head); read the settings-reference page before writing config. Linux bubblewrap details and any needed `socat`/package dependency not verified.

## 5. Offline dictation (voxtype vs others)

### Takeaway
Settle on voxtype (current, MIT, active, Hyprland-aware, already bound). The biggest immediate gain is the model: the config uses Whisper `base.en`; switch engine/model, since voxtype now ships Parakeet, Cohere Transcribe and Vulkan/MIGraphX GPU builds.

### Cited Findings
- Voxtype v1.3.2; MIT; pushed 2026-12-02; 1.9k stars; nine engines (Whisper, Parakeet, Moonshine, SenseVoice, Paraformer, Dolphin, Omnilingual, Cohere, OpenVINO Whisper); Cohere Transcribe claimed 9-11x realtime on CPU and #1 on the Open ASR Leaderboard; Parakeet on AMD via MIGraphX (since 0.7.0); Vulkan build for Whisper; post-process command pipe through any LLM; replacement tables; `voxtype setup gpu`, `voxtype setup onnx`, `voxtype setup skill` (installs a `voxtype-setup` skill for Claude Code/Codex) — [README](https://github.com/peteonrails/voxtype), [releases](https://github.com/peteonrails/voxtype/releases)
- Voxtype's built-in evdev hotkey needs the `input` group; README says not to use it on Hyprland and to use compositor binds (what the user does) — [README](https://github.com/peteonrails/voxtype)
- Variants via AUR: `VOXTYPE_VARIANTS=onnx-migraphx paru -S --rebuild voxtype-bin` — [INSTALL.md](https://github.com/peteonrails/voxtype/blob/main/docs/INSTALL.md)
- hyprwhspr: pushed 2026-12-01, 1.3k stars; local models Cohere Transcribe, Parakeet TDT V3, Whisper, Qwen3-ASR; Vulkan on AMD; unload on demand — [README](https://github.com/goodroot/hyprwhspr)
- Handy v0.10.2, 2026-11-24 (Tauri GUI app, cross-platform) — [releases](https://github.com/cjpais/Handy/releases)
- NPU: whisper.cpp NPU acceleration is Windows-only per AMD docs, Lemonade's whisper NPU backend (XDNA2) is Windows-only; Linux speech-to-text backends are CPU, Vulkan, ROCm — [AMD Ryzen AI docs](https://ryzenai.docs.amd.com/en/main/whisper_cpp.html), [Lemonade README](https://raw.githubusercontent.com/lemonade-sdk/lemonade/main/README.md) (via search summary)

### Inferences
- Run `voxtype setup gpu` (Vulkan) or try the `onnx-migraphx` Parakeet variant and a larger model; base.en is the main accuracy limit, and the churn from hyprwhspr to voxtype is plausibly about accuracy/latency or install weight (cause not documented; no source found on why). Note hyprwhspr remains maintained and has Parakeet/Qwen3-ASR; it is a valid fallback, no need to return.
- Remove: Handy (6 runs, `handy` not on PATH; `handy-debug` pacman package is a different thing, verify with `pacman -Qi handy-debug`) and dsnote if unused; keep one dictation tool. NPU is not usable for dictation on Linux today.
- Use voxtype's post-process pipe to a local llama.cpp model for cleaning dictation for agent prompts (optional).

### Gaps
- No measured accuracy/latency numbers for Whisper large-v3-turbo vs Parakeet vs Cohere on Radeon 8050S. Moonshine and Voxtral/Canary not assessed individually. Reasons for hyprwhspr churn unknown.

## 6. Local LLM inference on Strix Halo (gfx1151)

### Takeaway
Vulkan (RADV) llama.cpp is the safe default; ROCm helps prompt processing in some builds. The first lever for this machine is memory: the default GTT limit is about half of RAM (27 GiB here), so models above about 25 GB cannot be fully GPU-resident until the TTM limit is raised. Best coding picks in about 40-50 GB are MoE models.

### Cited Findings
- AMD docs: on gfx1151, GTT defaults to about 50% of system RAM; raise with the kernel `ttm.pages_limit` (`/sys/module/ttm/parameters/pages_limit`) using `amd-ttm --set <GB>`, and keep the BIOS VRAM carve-out small (about 0.5 GB) — [ROCm Strix Halo/RDNA3.5 optimization](https://rocm.docs.amd.com/en/latest/how-to/system-optimization/strixhalo.html)
- Kernel: AMD lists 6.18.4+ for other distributions, and says Arch ships the fixes in native packaging — [same family of pages](https://rocm.docs.amd.com/en/latest/reference/system-optimization/rdna3-5.html) (via search summary); local kernel 7.3.6 satisfies this
- NPU on Linux (Lemonade/FastFlowLM): kernel 7.0+ with amdxdna, firmware 1.1.0.0+, IOMMU must be on, high memlock — [Lemonade guide](https://lemonade-server.ai/flm_npu_linux.html) (via search summary)
- llama.cpp tips: `-ngl 999`, `--mmap 0` (mmap is "catastrophically slower" on ROCm), `-fa 1` — [kyuz0 notes](https://raw.githubusercontent.com/kyuz0/strixhalo-homelab/HEAD/AI/llamacpp-performance.md)
- Backend comparison: Phoronix found Vulkan fastest on Lemonade's llama.cpp tests; ROCm gave lower latency; a Level1Techs post with ROCm nightlies saw ROCm 46 vs Vulkan 32 tok/s at empty context but Vulkan more stable at full context; one repo says ROCm often better prompt throughput, RADV better token generation — [Phoronix](https://www.phoronix.com/review/lemonade-vulkan-rocm), [visorcraft](https://github.com/visorcraft/strix-halo-llm-perf), [Level1Techs](https://forum.level1techs.com/t/strix-halo-llm-inference-notes/249466/9)
- Measured community numbers on Ryzen AI Max+ 395 (128 GB, 40-CU; this laptop has a smaller 8050S iGPU and 54 GiB, so expect lower): Qwen3-Coder-Next 80B-A3B Q4_K_M, 45 GiB, about 43 tok/s generation and 531 tok/s prompt; Qwen3-Coder 30B-A3B UD-Q4_K_XL RADV about 97 tok/s; gpt-oss-120b about 30-55 tok/s — [slb350 benchmarks](https://slb350.github.io/strix-benchmarks/), [visorcraft](https://github.com/visorcraft/strix-halo-llm-perf) (via search summary)
- Lemonade v2026.50.2 (2026-12-04): server with GPU/NPU backends, vLLM ROCm bundle, MCP tools, local token usage log; Linux packages for Ubuntu/Debian/Fedora (no Arch package seen on the release page) — [releases](https://github.com/lemonade-sdk/lemonade/releases)

### Inferences
- 80B-A3B at Q4 (45 GiB) leaves about 9 GiB for OS and context on a 54.7 GiB machine, which is too tight with Hyprland, browsers and a docker stack. A 30B-A3B class coder (about 17-20 GB) or a ~35B-A3B at Q4 fits comfortably even within the 27 GiB default GTT and gives about 60-100 tok/s on the full Max+ per benchmarks (laptop number unmeasured). Steps: (1) `amd-ttm --set 40` only if a bigger model is wanted; (2) test Vulkan vs ROCm with `llama-bench` on the same GGUF; (3) point opencode/pi at the existing localhost:8081 endpoint.
- The user's own CLI+docker-compose stack covers serving; Lemonade adds only NPU (FastFlowLM, LLM-only) and multi-modal APIs. Not worth replacing the home-made stack. ROCm 10.2 here is newer than the 7.0/7.13 versions in the benchmarks cited, so ROCm numbers from those sources may not transfer; benchmark locally.
- Remove candidate: rocm-hip-sdk and rocm-opencl-runtime if the llama.cpp containers use Vulkan or bring their own ROCm (large packages); verify nothing outside docker uses them first.

### Gaps
- No measured tok/s for the 8050S/Ryzen AI MAX PRO 390 (smaller than the 395). ollama, LM Studio, ramalama, vLLM-ROCm and FastFlowLM performance not compared. Which models are best for coding in late 2026 beyond the Qwen3-Coder and gpt-oss families could not be confirmed (search results mentioned newer Qwen3.6/3.8 variants, unverified).

## Top recommendations (ranked by value to this user)
1. Fix voxtype's model: move from `base.en` to Parakeet/Cohere or a larger Whisper with the Vulkan or `onnx-migraphx` variant (`voxtype setup gpu`, `voxtype setup onnx`); highest gain per minute for daily agent dictation. Then remove Handy and dsnote if unused.
2. Enable the Claude Code sandbox (`/sandbox`; bubblewrap already installed) and run `/skill-doctor` plus `claude plugin eval` against the many custom skills; update Claude Code (2.1.332 to 2.1.336).
3. Update Herdr 0.9.1 to 0.9.5 (fixes Claude "blocked" status) and use `hc run --bg/wait/read` plus OSC 7501 in the campaign dispatcher; keep Herdr over claude-squad, vibe-kanban, Conductor (macOS only).
4. Local inference: raise `ttm.pages_limit` only if needed (currently 27 GiB), run a Vulkan vs ROCm `llama-bench`, and choose a 30B-35B A3B-class coder rather than 80B (too tight for 54 GiB); point opencode (already wired to :8081) at it. Do not adopt Lemonade; remove ROCm SDK packages if unused outside docker.
5. Keep opencode (local/other-vendor jobs); update to 2.4.4. Update or remove pi (1.1.0 vs 1.8.0; 5 recent runs).
6. Entire: update 0.6.0 to the 0.13 line or remove; confirm any repo uses it and that checkpoint branches do not push to public remotes.
7. Do not add Codex/Gemini/Crush/Goose/Aider; optional trial of Codex CLI as a second-model reviewer.

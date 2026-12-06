# Productivity and communication apps on Linux (early Dec 2026)

Status: complete (24 of 30 tool calls used). Open questions are listed in the Gaps of each section and in the last section.

Installed versions (pacman -Q, read this session): aerc 0.22.0, isync 1.5.1, msmtp 1.8.34, himalaya 2.2.1, zen-browser-bin 1.25b, firefoxpwa 2.20.1, chromium 158.0.8127.107, teams-for-linux 2.32.1, discord 1.0.171, obsidian 1.15.1, zotero-bin 10.0.8, bitwarden 2026.3.1, bitwarden-cli 2026.2.0, rbw 1.15.0, hledger 1.52.4, paisa-bin 0.7.6, zola 0.23.6, hugo 0.170.1, nextcloud-client 2.35.0, localsend-bin 1.19.0, mpv 0.42.0, vlc 3.0.24, beets 2.14.1, picard 3.0.6, shotwell 33.2, gimp 3.2.8, inkscape 1.4.4, converseen 0.15.2.9. Not installed: vesktop, syncthing, yt-dlp (pacman), pinta. Setup.sh installs via yay: zen-browser-bin, zotero-bin, bitwarden-cli, rofi-rbw, amazingmarvin-appimage, bitwarden, aerc, nextcloud-client, localsend-bin. Autostart (autostart.lua) launches amazingmarvin, bitwarden-desktop, nextcloud, teams-for-linux, zotero.

## 1. Email (mbsync + msmtp + aerc + himalaya)

### Takeaway
Keep the mbsync + msmtp + aerc stack. Himalaya 3.0.0 is a breaking redesign that removes the wizard and makes unknown config keys fail, so the installed himalaya 2.2.1 is on a line being replaced. Remove himalaya unless a script depends on it.

### Cited Findings
- Himalaya 3.0.0 (GitHub release, dated 26 Nov; the year is not on the page) is a low-level CLI. Daily-mail comfort moves to frontends (himalaya-tui) and to mml. The wizard and m2dir backend are removed. Unknown config keys fail the load. A MIGRATION.md covers upgrades from 2.x. — [pimalaya/himalaya releases](https://github.com/pimalaya/himalaya/releases)
- Korben.info says himalaya 2.2.1 was released 2 Oct 2026. The page is marked as AI-generated and no primary source confirmed it. — [Korben](https://korben.info/en/download/himalaya-email-in-the-terminal/) (unconfirmed)
- himalaya 1.2.0 is dated 2026-02-19 on docs.rs. — [docs.rs himalaya](https://docs.rs/crate/himalaya/latest)
- Thunderbird 154.0 released 18 Aug 2026. It adds Microsoft Graph for Microsoft 365 and an optional system-tray mode. — [Thunderbird 154 release notes](https://www.thunderbird.net/en-US/thunderbird/154.0/releasenotes/)
- Thunderbird's 2026 plans: EWS-only Exchange support now, with Graph API, calendar and address book support planned. — [Phoronix](https://www.phoronix.com/news/Thunderbird-2026-Plans) (search snippet only, not opened)
- aerc upstream release: not checked. aerc 0.22.0 is installed. (unconfirmed)

### Inferences
- For light use (16 aerc runs since Jan 2026), mbsync + msmtp + aerc is a stable, low-change stack. Keep it.
- Himalaya (5 runs) adds little beyond aerc for this user. Remove it, or keep it pinned to 2.x if a script uses it.
- Thunderbird is a bigger switch. It helps only if the user needs Exchange or Graph, which the usage facts do not show.

### Gaps
- neomutt, meli, Geary, Betterbird, notmuch: not searched (budget). aerc upstream version not checked.

## 2. Browsers and chat clients

### Takeaway
Keep Zen Browser 1.25b, the current release on its official changelog. Discord: the official client gained Linux improvements in 2026, so Equibop is an option, not a need. Vesktop is not installed; Equibop is its maintained fork.

### Cited Findings
- Zen 1.25b is the latest entry on the official changelog. It cites Mozilla advisory mfsa2026-131 for security fixes. — [Zen release notes](https://zen-browser.app/release-notes)
- Zen 1.25b moves to a Firefox 161 base and adds a floating "Little Zen" window. A dated news report (Nov 2026) says so. — [AlternativeTo news](https://alternativeto.net/news/2026/11/zen-web-browser-1-25b-launches-with-firefox-161-base-and-new-little-zen-companion-window/) (secondary)
- Zen 1.24.x and 1.23b (Oct 2026, adds a Library) appear in third-party sources, which disagree on numbering. (unconfirmed)
- Equibop is a Vesktop fork with Equicord preinstalled. It has Wayland screen share with audio. — [Equibop README](https://raw.githubusercontent.com/Equicord/Equibop/main/README.md)
- AUR equibop-client-bin 3.2.0-2, last updated 2026-05-23 (search snippet). — [AUR](https://aur.archlinux.org/packages/equibop-client-bin)
- Vesktop is GPLv3 and is the upstream project. — [Equibop README](https://raw.githubusercontent.com/Equicord/Equibop/main/README.md)
- Discord announced Linux client improvements in May 2026. Its Rust updater now runs on Linux. — [PC Gamer](https://www.pcgamer.com/software/linux/linux-century-marches-on-as-discord-brings-updater-parity-with-windows-and-easy-installs-for-more-distros/) (secondary, search snippet)
- firefoxpwa 2.20.1 and teams-for-linux 2.32.1 installed: upstream versions not checked. (unconfirmed)

### Inferences
- Keep Zen. Keep Discord as is. Equibop is an optional swap if Discord's Linux client keeps lagging.
- teams-for-linux stays for work chat; its upstream status is unconfirmed, so check its release page before updating.

### Gaps
- Helium, Floorp, Brave, Vivaldi, Firefox base stability: not searched (budget). Teams-for-linux and firefoxpwa upstream versions: not checked.

## 3. Plain-text accounting and finance

### Takeaway
hledger 2.0 was released 2026-12-01. The installed hledger 1.52.4 is one major version behind. Upgrade is a drop-in for most data. The user stopped using hledger on 2026-05-21, and the new `init`, `get` and `import` commands target the setup and import friction. Keep hledger; do not switch to beancount or Fava on this evidence.

### Cited Findings
- hledger 2.0 release notes, 2026-12-01: lot tracking and capital gains, a holdings report, charts, twelve UI languages, assert rules, new queries, `init`, `get` and `import` commands, custom commands, and 2-3x speed. — [hledger release notes](https://hledger.org/relnotes.html); [GitHub release 2.0](https://github.com/hledgerorg/hledger/releases)
- "If you have been using hledger 1, upgrading to hledger 2 normally requires no changes to your data." — [hledger release notes](https://hledger.org/relnotes.html); [upgrade guide](https://hledger.org/upgrading.html)
- hledger 2 is the first hledger release developed with AI assistance. Its runtime uses no AI. — [hledger 2 and AI](https://hledger.org/whatsnew.html#hledger-2-and-ai); [AI policy](https://hledger.org/AI.html). The user should weigh this against their own policy.
- Preview 1.99.5 was announced 1 Oct 2026. — [hledger announcement](https://groups.google.com/g/hledger/c/TFB17l_cdN0) (search snippet)
- Enable Banking: one API for 2,700+ banks in 30 European countries. Swedish banks support redirect and decoupled auth flows. Swedbank gives the account holder name only at authorisation. American Express Sweden and Finland API decommissioned 17 Mar 2025. Requests use RS256 JWTs signed with an eIDAS-backed certificate. A live test environment exists without a contract. — [Enable Banking Sweden](https://enablebanking.com/docs/markets/se/); [API reference](https://enablebanking.com/docs/api/latest/)
- GoCardless Bank Account Data: a July 2026 third-party post says new signups are disabled and lists alternatives. GoCardless's own page is undated and says to contact sales. No official sunset notice was found. — [DEV post](https://dev.to/johnfrandsen/gocardless-bank-account-data-alternatives-what-to-use-when-signups-are-disabled-326d); [GoCardless Bank Account Data](https://gocardless.com/bank-account-data) (unconfirmed status)
- paisa-bin 0.7.6 installed: upstream release not checked. (unconfirmed)

### Inferences
- Upgrade hledger to 2.x. The friction that stopped use in May 2026 is probably the bank import. hledger 2's `import` is the light route. Enable Banking is a heavier route (certificate, JWT, backend) that needs a Swedish-bank test first.
- GoCardless Bank Account Data may not accept new users, so do not plan around it.
- Paisa (5 runs, last Feb 2026): a candidate for removal once hledger 2's import covers the need.

### Gaps
- Actual Budget, Firefly III, Fava, beancount v3: not searched (budget). Tink and other Swedish import options: not searched (budget). Swedish CSV formats: not checked.

## 4. Notes, tasks and references

### Takeaway
Keep Obsidian and upgrade to 1.16.0 (desktop, dated 2026-12-02 on the official changelog). Keep Zotero; it is installed at 10.0.8. Amazing Marvin was not checked.

### Cited Findings
- Obsidian changelog: "Includes all new features and bug fixes up to Obsidian Desktop v1.16.0" (dated 2026-12-02). Mobile native interface and a formatting keyboard are in the same entry. — [Obsidian changelog](https://obsidian.md/changelog)
- Obsidian 1.15 highlights: relevance sort, accent-insensitive search in Backlinks and Outline, faster canvas and Reading mode, new vaults hide the ribbon by default. — [Obsidian changelog](https://obsidian.md/changelog) (snippet; some items are mobile 1.15.1)
- Zotero 8.0 was released 22 Jan 2026. It adds a unified citation dialog, note tabs, annotations as independent items, reading mode for snapshots, a Linux ARM64 build, and drops macOS 10.14 and Windows 7/8. Release cadence moves to roughly every 6-10 weeks. — [Zotero 8.0 changelog](https://www.zotero.org/support/8.0_changelog); [Zotero 8 blog](https://www.zotero.org/blog/zotero-8/)
- Zotero 8.0.4 (6 Mar 2026) blocks old Better BibTeX versions that can crash Zotero. — [Zotero 8.0 changelog](https://www.zotero.org/support/8.0_changelog)
- Zotero notes for 9.x and 10.x were not opened. The installed zotero-bin is 10.0.8 (pacman, local).

### Inferences
- Obsidian: keep; update to 1.16.0. The AI agents write into the vault, so the 1.16 CLI and Bases changes are worth a read.
- Zotero: keep. Check that the Better BibTeX version is compatible with Zotero 10.

### Gaps
- Amazing Marvin vs Todoist, TickTick, Super Productivity, Vikunja, Obsidian task plugins: not searched (budget). Obsidian CLI and Bases details: not read.

## 5. Passwords (Bitwarden desktop, bw, rbw)

### Takeaway
Keep bw. The installed bitwarden-cli 2026.2.0 is behind the upstream cli-v2026.11.1 (24 Nov 2026). Keep rbw for now, but its upstream is quiet and a fork named bwx-cli reportedly took over in April 2026. Check the fork before relying on rbw.

### Cited Findings
- Bitwarden clients release page: cli-v2026.11.1 released 24 Nov (Secrets Manager commands added). — [Bitwarden clients releases](https://github.com/bitwarden/clients/releases)
- rbw changelog: last entry 1.15.0, dated 2025-12-31 (matches the installed version). — [rbw releases](https://github.com/doy/rbw/releases)
- docs.rs lists rbw 1.8.3, which conflicts with GitHub's 1.15.0. Treat docs.rs as stale. — [docs.rs rbw](https://docs.rs/crate/rbw/1.8.3)
- A fork called bwx-cli renamed rbw in its 2.0.2 changelog, dated 2026-04-25. Binaries are bwx and bwx-agent. 2.3.0 is listed on docs.rs. — [bwx-cli changelog](https://docs.rs/crate/bwx-cli/2.0.2/source/CHANGELOG.md) (fork status not verified beyond the changelog)
- Bitwarden CLI 2026.6.0 dated June 25, 2026 by Chocolatey (third-party). — [Chocolatey](https://community.chocolatey.org/packages/bitwarden-cli/2026.6.0) (secondary)
- Bitwarden's SDK repo says the password-manager SDK is not intended for public use. (mirror, unverified)

### Inferences
- bw (46 runs all-time): update to 2026.11.1 through the AUR.
- rbw (14 recent runs): still works. If scripts call `rbw`, plan a migration to bwx-cli before it is removed.
- Proton Pass, KeePassXC, 1Password: not checked. The usage facts do not show a need.

### Gaps
- Bitwarden desktop latest: not confirmed (2026.3.1 installed). bwx-cli maintenance: not confirmed.

## 6. Files and sync (Nextcloud, Syncthing, LocalSend)

### Takeaway
Keep Nextcloud desktop (2.35.0, autostarted). Syncthing is latest at 2.1.7 but is not installed and is needed only for peer-to-peer sync.

### Cited Findings
- Syncthing v2.1.7 is the top release on the GitHub releases page. It is built with Go 1.27.3. Its release date is not on the page; a third-party lifecycle page gives 21 Oct 2026, which other snapshots contradict. — [Syncthing releases](https://github.com/syncthing/syncthing/releases); [Versio](https://www.versio.io/en/product-release-end-of-life-eol-syncthing-foundation-syncthing.html) (secondary)
- Syncthing 2.0 switched the database from LevelDB to SQLite. — [Neowin](https://www.neowin.net/news/syncthing-20-released-with-major-changes-switching-from-leveldb-to-sqlite/) (secondary)
- LocalSend 1.19.0 and Nextcloud client 2.35.0 installed: upstream releases not checked. (unconfirmed)

### Inferences
- Keep Nextcloud. Syncthing is an optional add. Nothing in the usage facts shows a need for peer-to-peer sync.

### Gaps
- Nextcloud and LocalSend latest releases: not checked. Seafile and OpenCloud: not searched.

## 7. Publishing (Zola, Hugo)

### Takeaway
Keep Zola, which is the main tool (124 runs). Zola 0.23.6 is the top release on the GitHub releases page; the release page gives it as 12 Sep without a year. Hugo 0.170.1 is installed (30 runs) and is a second option; its release date is contested.

### Cited Findings
- Zola v0.23.6 is the top release, shown as "12 Sep"; v0.23.5 is "11 Sep" and v0.23.4 "20 Aug". The year is not on the page. — [Zola releases](https://github.com/getzola/zola/releases)
- A blog post dated 16 Aug 2026 discusses Zola 0.23 and is critical of how the project is managed. The author says they may move to another generator or fork. — [flufftech.net](https://flufftech.net/posts/updated-thoughts-on-zola/) (secondary; the year on this post is from the search snippet)
- A dev.co listing says Zola's latest is 0.22.1 dated 2026-01-22. It is stale. — [dev.co](https://dev.co/cms/open-source/zola) (contradicted)
- Hugo: Wikipedia lists 0.170.1 as stable from 17 Nov 2026. The page also says "11 days ago", which conflicts with today's date. — [Wikipedia](https://en.wikipedia.org/wiki/Hugo_(software)) (unconfirmed)
- Hugo has 89,451 stars on GitHub (Aug 2026 per the official site). Embedded LibSass was deprecated in 0.153.0. — [gohugo.io](https://gohugo.io/) (snippet)

### Inferences
- Keep Zola. It is actively released and matches the user's 124 runs. Hugo (30 runs) is secondary; keep it only if an existing site needs it.
- Astro, Eleventy and Typst-based sites were not searched.

### Gaps
- Zola release years: confirm on the changelog. Astro, Eleventy, Typst sites: not searched (budget).

## 8. Media and images

### Takeaway
Keep mpv (0.42.0). Keep VLC only if the user needs a fallback for disc or streaming formats; otherwise remove it. rmpc 0.11.0 is in Arch extra (built 2026-02-05) and is the MPD terminal client candidate, not in the user's current setup.

### Cited Findings
- rmpc 0.11.0-2 in Arch extra, built 2026-02-05. — [Arch Linux packages](https://archlinux.org/packages/extra/x86_64/rmpc/)
- rmpc upstream: docs at [mierak.github.io/rmpc](https://mierak.github.io/rmpc/); the project is still described as maturing on the Snap listing. — [Snap](https://snapcraft.io/rmpc) (secondary)
- GIMP 3.2.8 and Inkscape 1.4.4 installed; beets 2.14.1 and Picard 3.0.6 installed. Upstream releases not checked. (unconfirmed)

### Inferences
- The music stack (ampcast, beets, Picard) is the user's current choice. Replacing it with rmpc only makes sense if the user wants an MPD setup; the usage facts do not show one.
- The `music` alias for cliamp is not installed; remove the alias or install cliamp.

### Gaps
- mpv vs VLC: not searched. Feishin, termusic, Pinta: not searched. yt-dlp: not installed as pacman package (usage count 41 suggests it runs from elsewhere; not checked).

## Top recommendations (ranked by value to this user)

1. Upgrade hledger 1.52.4 to 2.0 (released 2026-12-01). Drop-in for most data, and its `import` targets the friction that stopped use in May 2026. Source: [hledger release notes](https://hledger.org/relnotes.html).
2. Update bitwarden-cli 2026.2.0 to 2026.11.1 (released 24 Nov 2026). Keep bw. Source: [Bitwarden clients releases](https://github.com/bitwarden/clients/releases).
3. Check the rbw to bwx-cli fork before relying on rbw. Upstream rbw has had no release since Dec 2025. Source: [rbw releases](https://github.com/doy/rbw/releases); [bwx-cli changelog](https://docs.rs/crate/bwx-cli/2.0.2/source/CHANGELOG.md).
4. Keep mbsync + msmtp + aerc. Remove himalaya 2.2.1 unless a script uses it; do not adopt himalaya 3.0.0 without migration (breaking config). Source: [himalaya releases](https://github.com/pimalaya/himalaya/releases).
5. Update Obsidian to 1.16.0 (2026-12-02). Keep Zotero (10.0.8 installed; check Better BibTeX compatibility). Sources: [Obsidian changelog](https://obsidian.md/changelog); [Zotero 8.0 changelog](https://www.zotero.org/support/8.0_changelog).
6. Keep Zen Browser 1.25b. Source: [Zen release notes](https://zen-browser.app/release-notes).
7. Keep Zola (0.23.6, 124 runs). Hugo is secondary. Source: [Zola releases](https://github.com/getzola/zola/releases).
8. Remove paisa if hledger 2's import covers the need (last run Feb 2026; upstream not checked).
9. Optional adds only: Equibop (Discord), Syncthing (peer-to-peer sync). Nothing in the usage facts requires either.
10. Remove or fix the `music` alias for cliamp (not installed).

## Open questions (could not answer within budget)
- Latest versions for aerc, teams-for-linux, firefoxpwa, Nextcloud, LocalSend, paisa, Bitwarden desktop, GIMP, Inkscape, beets, Picard, mpv, VLC: not checked.
- Amazing Marvin alternatives, neomutt/meli/Geary, Thunderbird as a switch: not searched.
- Actual Budget, Firefly III, Fava, beancount v3, Tink and Swedish CSV import options: not searched.
- Proton Pass, KeePassXC, 1Password fit: not searched.
- Seafile and OpenCloud: not searched. Astro, Eleventy, Typst sites: not searched.
- GoCardless successor status: not confirmed; third-party reports say signups are disabled.
- Hugo's release date conflicts between sources; Syncthing 2.1.7 release date not confirmed.

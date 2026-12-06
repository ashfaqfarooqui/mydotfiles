# Email clients on Linux, early December 2026

Status: complete
Date of research: 2026-12-04

## Current setup (structure only, no values)

- mbsync 1.5.1: 1 IMAPAccount, 1 Channel, PassCmd-based password, AuthMechs LOGIN, SSLType NONE set in config.
- aerc 0.22.0 (built with notmuch 5.7.0): 1 account, source=imaps://, password via secret-tool. Config in aerc/.config/aerc/.
- himalaya CLI (config.toml): 1 account, IMAP and SMTP backends, password auth via cmd, v2-style `backend.*` keys.
- Host check: the IMAP host is neither Gmail nor Microsoft 365, so this is a generic IMAP provider. Gmail is reachable only through the Claude connector.

## Verdict per tool

- aerc: KEEP. Upstream homepage lists IMAP, JMAP, Maildir, Notmuch and Mbox backends, with IMAP/JMAP/SMTP transfer (https://aerc-mail.org/). aerc's own IMAP backend connects directly, so mbsync is no longer required. Gain: one tool less to run. Cost: no offline Maildir copy, unless the mbsync step is kept.
- mbsync: REPLACE (optional). Keep only if offline mail or notmuch indexing over a local Maildir is wanted. Otherwise remove the step and point aerc at imaps://.
- himalaya 3.0.0: REMOVE for this light use, unless scripts or the Claude agent need the CLI. Breaking changes from https://github.com/pimalaya/himalaya/releases/tag/v3.0.0: unknown config keys now fail the load; `-c` takes one path per flag; several `default = true` accounts are refused; `--json` keys are camelCase; `--json` writes return data instead of a message sentence; byte outputs become `{data,size,mime}`; the m2dir backend and the setup wizard are removed. The current config.toml uses v2-style `backend.*` keys, so it needs rewriting before 3.0 will load it. MIGRATION.md is referenced by the release but was not read. Gain of keeping it: scriptable `--json`, and `himalaya mcp` for agents. Cost: a config rewrite and a second mail stack. With 5 runs total, the cost is larger than the gain.
- neverest 1.0.0 and mirador 1.0.0 (Pimalaya): REMOVE. Neverest syncs the pimdir store that himalaya 3 reads; that is only useful with himalaya as the main client. Source: GitHub API, releases/latest, published 2026-11-26.
- Thunderbird 156 (GUI fallback): ADD only if a GUI is needed for Exchange/M365. Release 156.0 released 2026-09-15 (https://www.thunderbird.net/en-US/thunderbird/156.0/releasenotes/). Relevant changes: custom OAuth issuer/client secret for IMAP and POP3; fixed custom OAuth setup for Exchange; Microsoft Graph for Microsoft 365 in 154 (Linux Journal, https://www.linuxjournal.com/index.php/content/thunderbird-154-released-system-tray-mode-microsoft-graph-support-and-major-mail-fixes, secondary source). Gain: Exchange/M365 with OAuth without custom code. Cost: a large GUI app for light use.
- Betterbird: NOT NEEDED. Community fork of Thunderbird, built from the latest Thunderbird stable (https://betterbird.eu/). Latest confirmed build found: 140.8.0esr-bb18, 2026-02-22; a 153.7.0esr-bb13 build exists but is undated. Gain over Thunderbird: a Linux system tray. Only relevant if Thunderbird is added.
- Geary: NOT RECOMMENDED. Stable 46.0 released 2024-05-20 (Wikipedia, https://en.wikipedia.org/wiki/Geary_(e-mail_client)); no new upstream release found in 2026; GNOME commits last seen 2026-03-30 (search summary, unverified). Arch package geary 1:46.0-9 is packaging-only (https://archlinux.org/packages/extra/x86_64/geary/). Replace-candidate: Postcard, Convey and Hylki are 2026 GNOME newcomers (OMG Ubuntu and UbuntuHandbook 2026 articles); not evaluated.
- meli: WATCH. Debian shows 0.9.0+dfsg-1 accepted into unstable 2026-11-09 and migrated to testing 2026-11-15 (https://tracker.debian.org/pkg/meli). Upstream 0.9.0 changelog not read; GitHub latest-release lookup returned 404, so upstream version is unconfirmed. Supports Maildir, mbox, notmuch, IMAP, JMAP. Arch package name: unconfirmed (AUR listing exists as meli and meli-git per linux-meta mirror, not verified on AUR itself).
- neomutt: NOT NEEDED. GitHub release 20260616 published 2026-06-16 (gh api, neomutt/neomutt). The search result found 20260105 (docs.neomutt.org), an older one; the 20260616 release shows as newer. Gmail OAuth2 needs the external mutt_oauth2.py helper and `imap_authenticators` set to "oauthbearer:xoauth2" (https://docs.neomutt.org/tutorials/gmail-setup.html). Gain: mature, scriptable. Cost: heavier config, no clear gain over aerc for one light account.

## Gmail and M365 OAuth status

- aerc: Gmail OAuth2 is supported through `imaps+oauthbearer` (or `imaps+xoauth2`) in accounts.conf, with `token_endpoint`; setup is community-documented, not official (aerc man page excerpts via search: https://man.archlinux.org/man/aerc-imap.5.en). M365 OAuth in aerc: unconfirmed.
- neomutt: Gmail OAuth2 via mutt_oauth2.py (see above). M365: unconfirmed.
- Thunderbird: custom OAuth for IMAP/POP3 and Exchange, Graph for M365 (see above).
- himalaya 3: `tls` and OAuth not checked in the release notes beyond the Graph and Gmail backends named in the changelog.

## Release facts confirmed this session

- pimalaya/himalaya v3.0.0, published 2026-11-26T17:26:36Z (GitHub API, releases/latest; notes at https://github.com/pimalaya/himalaya/releases/tag/v3.0.0)
- pimalaya/neverest v1.0.0, published 2026-11-26T14:54:49Z (GitHub API)
- pimalaya/mirador v1.0.0, published 2026-11-26T17:26:45Z (GitHub API)
- neomutt/neomutt 20260616, published 2026-06-16T11:57:45Z (GitHub API)
- meli 0.9.0 in Debian testing, 2026-11-15 (https://tracker.debian.org/pkg/meli)
- aerc: upstream 0.21.0 dated 2025-08-28 (https://git.sr.ht/~rjarry/aerc/refs/0.21.0, seen in search snippet only). Debian notice dated 2026-08-02 for aerc 0.22.0-1 (https://tracker.debian.org/news/1781453/accepted-aerc-0220-1-source-into-unstable/). Upstream 0.22.0 release date: unconfirmed. Local binary reports 0.22.0.
- Thunderbird 156.0 released 2026-09-15 (https://www.thunderbird.net/en-US/thunderbird/156.0/releasenotes/)
- Geary 46.0 released 2024-05-20 (https://en.wikipedia.org/wiki/Geary_(e-mail_client))

## Recommendation for lowest maintenance

Use aerc alone, with a direct imaps:// IMAP source, and drop mbsync and the himalaya CLI. Keep Thunderbird installed only if Exchange or M365 is needed. Re-check the himalaya migration only if a scripted interface is needed later.

Migration steps (high level):
1. Back up aerc accounts.conf and mbsync rc.
2. Point aerc's account source at the same IMAP host with imaps://, keeping the secret-tool credential command.
3. Test that aerc lists folders and sends mail through SMTP, then retire the mbsync channel and its timer.
4. Remove the himalaya config and the neverest/mirador packages if installed.
5. For Gmail, decide between app password and aerc's imaps+oauthbearer with token_endpoint.

Open items: aerc 0.22.0 upstream date, aerc M365 OAuth, meli Arch package name, Thunderbird Linux-specific OAuth notes, Betterbird current version.

## Top recommendations

1. KEEP aerc, use its direct IMAP backend; this removes the need for mbsync.
2. REMOVE the himalaya CLI and the Pimalaya neverest/mirador tools for this light use (3.0 breaks the current config).
3. ADD Thunderbird only if Exchange or M365 is needed; skip Betterbird.
4. WATCH meli (Debian 0.9.0 in testing); do not switch.
5. Skip Geary and neomutt for this setup.

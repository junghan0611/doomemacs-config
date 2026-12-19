# Changelog

All notable changes to this project will be documented here. Format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/). The repo uses CalVer
(`vYYYY.M.D`).

## Unreleased

## v2026.12.19 — Safe dynamic-block updates and Elfeed cleanup

### Fixed

- **`agent-org-dblock-update` no longer saves partial results or reports success after an update fails.** Missing or failing writers and malformed blocks return `ERROR` without saving the target file, even when an earlier block succeeded. A successful empty result is valid. This does not roll back effects outside the target file or change the editor's `C-c C-c` and `run.sh dblock` paths. Thanks to oneingan for reporting [#13](https://github.com/junghan0611/doomemacs-config/issues/13).

### Removed

- **Removed the disabled Elfeed web interface**, its vendored files, and obsolete setup comments. The in-Emacs Elfeed reader is unchanged.

### Documentation and verification

- Updated the fresh-install instructions, Doom GUI launcher, optional agent-server health check, and ERT entry points for new users.
- **162/162 ERT tests passed** on Cyborg, including ten new dynamic-block tests. The original synthetic regression was verified on Emacs 31.1 / Org 9.8.7 by comparing file bytes before and after failure. The existing Org 9.8.7 error on some indented blocks now fails without saving; it is not fixed upstream by this change. No live daemon or personal Org files were used for the regression test.

## v2026.12.13 — Denote signature synchronization

### Fixed

- **Headless front-matter renames no longer silently drop filename signatures.** Single-file rename, bulk rename and `agent-denote-set-front-matter :rename t` share a template-aware preflight. Missing, empty or conflicting front-matter signatures are refused before writing when the declared template would otherwise lose or implicitly change an existing signature. Legacy filename-mode templates remain supported.
- **GUI and agent-server now share the Org front-matter template**, including Denote's standard signature component. Empty signatures are omitted by Denote. Existing notes must be reconciled before activating this template: synchronize migrated Org files before updating/restarting another host. No running daemon or GUI was restarted as part of this release work.

### Added

- **`agent-denote-set-signature ID SIG`** adds, changes or removes a signature through Denote's official API (`""` removes it). Copy preflight rejects unrelated edits; unsaved buffers, duplicate fields and unknown template modes are refused. `SKIP` means no changes written; `ERROR(changed)` / `ERROR(changed?)` require inspection.
- **A guarded signature audit/migration tool** classifies legacy notes, tests changes on copies, checks expected Git HEAD, clean worktree, locks and snapshot hashes, and backs up only the affected files. Signature-only insertion handles notes whose official rename would normalize unrelated metadata. Private corpus changes are not part of this source release and were not committed or pushed.

### Verification

- The vanilla ERT suite passed **152/152**; installed-Denote rename/API and migration integration tests passed **21/21**. Tests cover both template modes, add/change/remove, pre-save refusal, unrelated-edit rejection, concurrent changes, lock files and recovery without deleting unrelated files.
- On Oracle, **188 signed Org notes** were migrated with exactly one signature line added per note, no removed lines and no renamed files. A separate read-only audit confirmed all 188 filename/front-matter signatures match. Target-file backups were retained outside the Org repository; Org commit/push was explicitly excluded.
- Independent integration checks used **Denote 4.2.3**. The reporter's Denote 4.3.1 reproduction is external evidence, not an independently tested version. The earlier September repair remained on `attempt/11`, outside main; this release closes the mainline gap described in [#11](https://github.com/junghan0611/doomemacs-config/issues/11).

## v2026.12.8 — NixOS 26.11 pin and Neomacs separation

### Removed

- **The Neomacs launcher, bare comparison profile, and probes were removed from this repository.** [neomacs-config](https://github.com/junghan0611/neomacs-config) owns current setup and validation. The old measurements and scripts remain in `v2026.11.25`.

### Changed

- **The Nix build now uses the same Nixpkgs revision as NixOS 26.11 in `nixos-config`** (`dd3cfcafd3168dacca0c76edcb40f60247041ade`). The `emacs-31` and `emacs-unstable` outputs still select `emacs31-gtk3`; the separate Doom profile is unchanged.
- **`F7` opens the pass menu**, including in Ghostel's default semi-char mode. `C-c C-p` is left to the current mode, and Ghostel raw char mode still forwards `F7` to the terminal application.
- **Emacs URL commands follow the system's default browser** rather than forcing Firefox. This does not change which application opens local images.

### Verification

- `nix flake check` passed. On `cyborg`, the pinned build ran Emacs 31.1 GTK3 and loaded the native vterm module. The development shell imported PyYAML and ran lychee 0.24.2. The vanilla ERT suite passed **148/148** after removing the Neomacs files.

## v2026.11.25 — Cyborg setup and garden export

### Fixed

- **Doom and Denote export now resolve the current installation.** Sync and the exporter honor `EMACSDIR`, prefer `~/doomemacs` when it exists, and fall back to `~/.config/emacs`. The exporter no longer looks for `doomemacs-starter`.
- **Whisper no longer overrides `M-a`.** The normal sentence-motion binding is preserved; Whisper remains available through its command and existing menu.

### Changed

- **`G` updates stable Doom only.** Use `./run.sh doom-pull unstable` or `./run.sh doom-pull all` to include the separate comparison profile. The usual stable update remains `G → 2`.
- **The new `cyborg` machine joined the desktop configuration.** Its device handling follows ThinkPad for Org startup indentation, file notifications, and desktop integrations. Default line-number hooks are kept only on `nuc`, and the Unicode insertion menu now includes `π`.
- **GPTel defaults to `gpt-6.1-terra` for both regular and fast requests** on the existing OpenAI subscription backend. `gpt-6.1-sol` remains a manual choice; the quick toggle still switches between the two. No backend was added.
- **Teams ships in offline mock mode.** `M-x teams4e` opens synthetic conversations by default. Live account integration and the read-only adapter experiment are not part of this release.
- **The bilingual project introduction completed editorial review and was published by the homepage maintainers.** The homepage is a separate repository; this tag does not deploy it.

### Verification

- On `cyborg`, a fresh `G → 2` synchronized 358 packages and generated the Emacs 31.1 profile. Both the X11 `user` instance and the `pi` terminal daemon loaded this configuration without startup errors. The separate headless `server` answered status and UTF-8 RPC calls and found a known public Denote note. The EKG database was not opened.
- The operator confirmed that the **full garden export passed acceptance** on `cyborg` and previously confirmed GPTel worked in daily use. This release does not publish the garden itself.
- **148/148 vanilla ERT tests passed** on Emacs 31.1. The batch run emitted an Org version-mismatch warning but had no test failures.

## v2026.10.31 — EKG question workbench and OpenClaw reading

### Added

- **Standalone EKG 0.9.2 with VUI 1.0.0**, pinned as a compatible pair, using a fresh `~/org/ekg/ekg-2026.sqlite`. The old database is untouched; no garden migration, embeddings, LLMs, or automatic Denote export were enabled. Inline tags use brackets: `#[과학] #[무엇]인가`. Tags remain separate clues combined with AND, not a merged sentence tag or an automatic synonym map.
- **Three headless agent-server read doors:** `agent-ekg-notes` for exact AND/date-tag listings, `agent-ekg-read` for a typed ID's raw text, and `agent-ekg-tags` for visible/hidden text-note counts. Keyword-plist replies distinguish failures from empty searches, carry provenance and paging, and preserve upstream hidden-note rules. Each call closes its own handle without closing the caller's. No door edits notes/tags, evaluates inlines, or fetches resources.
- **Terminal-copy repair with M-backtick** in text, Org and Markdown: normal mode joins hard wraps without inventing spaces; prefix mode removes ASCII whitespace for URLs. Paragraphs, region boundaries and one-step undo are preserved. Existing word-boundary unfill remains available separately.

### Fixed

- **EKG list/edit compatibility and cancellation:** VUI 1.4 removed keyword-property colons required by EKG 0.9.2. The compatible pin restored list actions; Evil maps target real commands, and closing an existing edit buffer confirms unsaved changes rather than calling a nonexistent abort command.
- **Recovery copies and fresh-store indexes:** every-change backups keep 30 local numbered copies outside Syncthing, verify a newly created copy with read-only `quick_check`, and support backup-before-close handoff. A bounded connection acceptance check restores four indexes lost by the installed triples rebuild; no vendor source was patched. Backup errors can occur after a note was saved.
- **Reader contract gaps found in cross-review:** listings and counts now use the same text-note set as explicit reads, and failure provenance cannot replace the original classified error.

### Changed

- **The LSP/Eglot Doom module was disabled** in `init.el`.
- **OpenClaw routing was aligned with the actual container socket.** The companion Emacs skill shipped in [agent-config `61ea588`](https://github.com/junghan0611/agent-config/commit/61ea5889585fec843b8a007d10e537aaf904c35b) preserves `PI_EMACS_AGENT_SOCKET` (including `/run/emacs/server`), rejects named `pi`/`user`, and verifies server identity/API before reading. Native `emacs_eval` is conditional; existing exec/client capability is sufficient. This config tag does not package that separate skill repo. The earlier forced-`server` alias test criterion was retired after container evidence exposed its limit.

### Verification and operating boundary

- **144/144 vanilla ERT passed**, along with the new installed-package reader fixture and the existing EKG list/edit/backup/restore fixture. Tests covered AND/date tags, typed IDs, hidden notes, counts, paging, missing-store non-creation, handle isolation, error classification, and execution of the shipping server load form. Oracle's coordinator independently reported the same ERT/reader fixture success on Emacs 31.1.
- **Companion-skill routing passed 84 shell cases and 480 generated-guard cases** in an isolated, network-denied fixture. Oracle's coordinator reported matching host/container skill bytes and success running the document's exact helper with the absolute socket. These checks are distinct from a bot tool trace.
- **Oracle live acceptance:** its coordinator reported authorized host/container date/AND/raw-note/tag queries and closed connections after GLG closed the competing EKG instance. GLG then supplied the actual care bot's successful AND-query and text-based summary reply, reporting the absolute-socket correction without a restart. The bot reply was user-provided evidence; its native tool trace/argv was not independently inspected. See [#12](https://github.com/junghan0611/doomemacs-config/issues/12).
- **Read API is not immutable SQLite or a daemon sandbox.** On the measured EKG 0.9.2/triples fixture, the first official connection in a fresh process increased SQLite's change counter by 5 with identical triples; later connects in that process changed it by 0. Re-measure on upgrade. Syncthing remains transport, not SQLite replication: preserve single-instance ownership, verified backup/close, and completed synchronization before handoff. Missing-store/header checks and equal rows do not prove concurrent-sync safety. Install the pinned packages with Doom sync and restart the relevant Emacs before use.

## v2026.10.16 — The shared editing house, Entwurf, and CDLaTeX

### Added

- **CDLaTeX was re-enabled for human equation entry** through `(latex +cdlatex)`. Doom's module hooks cover LaTeX and Org buffers. Applying the module change requires `doom sync` and an Emacs restart; this cut does not claim a live typing acceptance test.
- **Telega chat localleader actions** added thread/topic navigation, message actions, chat filters, and search, with letters aligned to Slack. Duplicate voice-seek bindings on `,` and `.` were removed from the message keymap so localleader remains reachable over messages; `<` and `>` retain voice seeking.

### Changed

- **README now describes the shared human editing house and current Entwurf boundary**, replacing the retired pi-shell-acp integration. agent-config owns shared skills and working principles; Entwurf owns sibling lifecycle and delivery; andenken owns retrieval. pilish and pimacs are Pi clients, not harnesses, and their different Emacs socket targets are documented.
- **The writing-to-garden loop distinguishes ox-hugo conversion from Quartz publication.** The README also records the separate Doom profile on the same Emacs 31, the GNU/Neomacs bare comparison boundary, optional shell aliases and fonts, and historical export timing versus the current four-worker default.
- **The bilingual homepage introduction was prepared and handed off** to the homepage maintainer after Opus cross-review. The homepage owns those files and publication; this tag does not ship or publish them. Its maintainer reported an isolated site gate PASS, while browser visual acceptance remained unmeasured at handoff.
- **Pimacs model choices moved to `xai/grok-4.7` and `openai-codex/gpt-6.1-sol`.**

### Fixed

- **Slack alerts no longer assume a desktop notification service.** Desktop environments use notifications; other environments use the echo-area notifier. The alert category is an anchored regexp string rather than a symbol, avoiding `wrong-type-argument stringp slack`.
- **Documentation no longer promises working Neomacs daemon operations or universal remote clipboard delivery.** AGENTS points the comparison daemon to GNU Emacs, and the README preserves the unresolved remote OSC 52 boundary and tmux copy-mode workaround without claiming a new runtime fix. Stale gptel model/fallback text and a dead monitoring pointer were removed.

### Verification

- `./tests/run-tests.sh`: 110/110 ERT tests passed on 2026-10-16. Opus independently re-ran the four keybinding lint tests during cross-review. CDLaTeX live typing and homepage browser acceptance were not part of this gate.

## v2026.10.8 — Slack bot DM in Emacs, consult-ghostel

### Added

- **emacs-slack for the personal workspace** (`lisp/ai-bot-config.el`), a second bot channel next to telega. The team registers lazily from `~/.authinfo.gpg` (an `xoxc` token plus the browser session's `d` cookie), so Emacs startup makes no network call. `SPC j s` connects and picks a room, `SPC j S` opens a bot DM directly, and thread replies are shown inline because the agent answers in threads even in a DM.
- **Slack message and thread buffers get localleader actions** (`,` in normal state, `C-,` while typing): thread, reaction add/remove, edit, delete, quote-reply, compose in a buffer, attach, copy link and unread rooms, plus `M-j`/`M-k` message navigation. Neither evil-collection nor Doom covers slack or lui, and the package itself binds little beyond `RET` and `TAB`.
- **consult-ghostel**: `C-x m` terminal picker, `m` in `project-prefix-map` for the project's terminals, and `C-c h` shell history in ghostel buffers. The extension shares the ghostel monorepo checkout.

### Changed

- **The smart-punctuation display table is shared** as `my/chat-display-table-setup`, so Slack buffers get the same ASCII substitution as telega.
- **Line numbers are on only on nuc, laptop and thinkpad**; on oracle, termux or an unknown device Doom's `display-line-numbers-mode` hook is dropped.
- **agent-shell runs the Claude ACP adapter pinned by entwurf** (`node_modules/.bin/claude-agent-acp`) instead of a global install, drops local Pi ACP settings now provided by agent-shell-pi, and `agent-shell-manager` follows the `jethrokuan` fork.
- **Neomacs validation moved to `neomacs-config`**; this repo keeps only the builtin-only GNU/Neomacs comparison profile and its probes.

### Fixed

- **Neomacs is detected by `neomacs-core-backend`**, because its version strings are GNU-compatible. `bin/neomacs.sh --daemon`/`--kill` now fail closed, since 0.0.19 rejects `--daemon=NAME` and continues as a GUI session.
- **`bin/bib-urldate.pl` reads titles that open with a literal quote mark** instead of skipping those entries.

## v2026.9.27 — Garden NBSP pipeline, emphasis fix, Neomacs 0.0.19

### Added

- **`M-f6` / `f6` save and return to one working place** (`my/bookmark-save-place`, `my/bookmark-jump-saved`), a fixed `SAVED` bookmark overwritten on each save.
- **`tests/test-export-nbsp.el`** locks the export NBSP contract: particle rules, hashtag boundaries, emphasis padding, literal blocks, hook order, and no NBSP literal in the source (110 tests in total).

### Changed

- **gptel moved to the 6-series models** and the expired Copilot trial backend was removed; the ripfd binding moved to `M-s F`.
- **Theme setup was simplified**: tinted light theme, mixed-pitch, line numbers, an Org initial buffer and a `consult-theme` binding; Doric and EF themes are off.
- **The Neomacs K-review was repinned to 0.0.19**: 64 OK / 1 FAIL against GNU Emacs 31.1 on the same profile, and the ELPA gate closed upstream (#121), so `package-install` works. AGENTS.md records the trap that `~/.emacs` shadows every `init.el` while `early-init.el` still loads.

### Fixed

- **Source NBSP no longer leaks into the garden.** A lint pass in `a3168bc` (2026-03-14) had turned the NBSP literals into plain spaces and the removal filter stayed off, so `M-m` inserted a space and 2,236 hangul-NBSP-hangul pairs reached the garden md. `my/org-export-normalize-source-nbsp` now drops an NBSP before a particle and turns every other one into a space (word spacing in pasted text, and after a `#hashtag`, whose particle stays apart). It runs after org-glossary (GUI only; the garden daemon does not load it) and before the emphasis fix, whose NBSP must survive. After a full re-export the garden holds 0 such pairs.
- **The CJK emphasis fix pads only real emphasis.** It paired any two markers on a line, so `된다/안 된다` or `힣맨=아빠펭귄` rendered with stray spaces (346 NBSP in the garden). A pair now needs an opener at line start or after whitespace or `-({'"`, the NBSP goes only after the closer, `**bold**` is rewritten before the pass so `**강조**는` is bold too, and src/example/export blocks are left alone as judged by the org parser. 1 case remains, an ambiguous `+` in source text.
- **org-glossary detects and fontifies terms again**; `org-glossary-automatic nil`, mislabelled as disabling auto-export, had turned off term detection.
- **`g SPC` jumps to a tag again.** Projectile 3.0 removed `projectile-find-tag`, but Doom still remapped `evil-jump-to-tag` to it; the dead remaps are dropped.
- **llmlog backlinks reach the journal day** by linking to its `h-YYYY-MM-DD` CUSTOM_ID instead of the retired `#2026-09-26-sat` form.
- **Forge loads its database API before a global refresh**, and **Doom themes keep the tab-bar global text visible**.

### Reverted

- **The OSC 52 clipboard changes** (`4f5b47a`, `54f1e3f`) were dropped as unmeasured; `lisp/tty-config.el` is byte-identical to `dd30f96`, and NEXT.md keeps the receipts and the measurement that gates any retry.

## v2026.9.11 — Botschaft reader and agent surface upkeep

### Added

- **Botschaft as an installed Doom package.** The GitHub recipe carries both
  `lisp/botschaft.el` and its `bin/cwaq` query shim into the straight build, while
  `lisp/botschaft-config.el` discovers that installed layout and the adapter under
  the XDG data directory. The three commands — `botschaft-projects`,
  `botschaft-search`, and `botschaft-open` — read the canonical ChatGPT web history
  without a checkout on `load-path`, a local conversation store, or a write path.
- **Forge whole-inbox refresh with a staleness gate.** `my/forge-pull-all` walks the
  tracked repositories because stock `forge-pull` is repository-scoped, and skips
  polling while the shared database is younger than six hours unless forced.
- **Pimacs Entwurf control.** New sessions start addressable and send Emacs agent
  work to the dedicated `server` socket.
- **Repository steward report.** README and AGENTS now point to the public
  `§doomemacs-config` report and document the split between the outward report and
  the standing in-repository baseline. The garden tag-pool contract and the dated
  Copilot exception were corrected against the live code.

### Changed

- **The Emacs Pi frontend follows the Pilish rename.** Package declarations,
  commands, variables, modes, documentation, and adjacent launch references moved
  from `pi-coding-agent` to `pilish` and its upstream GitHub recipe.
- **Language modules reflect actual editor use.** Clojure uses tree-sitter, shell
  and Clojure no longer request LSP, and the unused Lua module is disabled. Markdown
  returned to the classic mode after its tree-sitter integration proved unsuitable.
- **Edge TTS output moved to `~/org/transcript/`**, the current transcript home.

### Fixed

- **`agent-denote-add-heading` no longer mistakes a lowercase one-word body for
  tags.** Tag detection is explicitly case-sensitive, all supported argument shapes
  are parsed in a vanilla-testable helper, and tags can still combine with placement
  after an existing heading.
- **Generated Denote link and last-modified blocks exclude transcript notes**, so
  generated meta, daily, and weekly views do not absorb the transcript corpus.

## v2026.9.2 — Emacs 31.1 becomes the default

### Changed

- **Emacs 31.1 is now the system default**, not a side channel. Every device moved
  over through the `nixos-config` unstable overlay, so the three daemons this repo
  drives — `"user"` (GUI), `"pi"` (TTY attach target) and `"server"` (agent RPC) —
  all run 31.1. A version bump rebuilds the whole straight tree
  (`.local/straight/build-31.1/`), the eln cache, and the generated profile init, so
  a daemon that predates the bump is not evidence of anything.
  - `doom-unstable` keeps its separate `EMACSDIR` and socket, but it is no longer
    "the new version" — it is a second Doom profile on the same Emacs.
  - Verified after the move: agenda day/week/todo, denote search, citar, and the
    `org-attach-id-dir` / `org-download-image-dir` appliers that headless daemons
    need. `README.md` and `AGENTS.md` version rows updated to match.
- **TRAMP comes from Emacs, not ELPA.** `(unpin! tramp)` + `(package! tramp)` existed
  to satisfy `tramp-rpc`'s `(tramp "2.8.1.4")` requirement, but measurement showed it
  never did: what actually loaded was the built-in copy — 2.7.3.30.2 under Emacs 30.2,
  and 2.8.2.31.1 under 31.1, which is already newer than the ELPA 2.8.2.2 straight was
  installing. All the pin bought was two TRAMP versions in one session
  (`load-history` held the store's `tramp.elc`/`tramp-compat.elc` alongside straight's
  `tramp-gvfs.elc`/`tramp-compat.elc`). Now `(package! tramp :built-in t)`.
  - Deleting the declaration alone is not enough: straight reads `Package-Requires`
    and pulls ELPA tramp straight back in as a `tramp-rpc` dependency. `:built-in t`
    becomes `(straight-override-recipe '(tramp . (:type built-in)))`, which stops the
    dependency at Emacs's own copy. Confirmed by the generated `init.31.1.el` losing
    every `build-31.1/tramp` load-path entry.

### Fixed

- **`tramp-rpc` never registered its `rpc` method**, so any bookmark or path under
  `/rpc:host:/…` raised `Method 'rpc' is not known` — surfacing as a vertico
  backtrace from `nerd-icons-completion` the moment `consult-bookmark` listed one.
  The registration lives in `tramp-rpc-autoloads.el` inside
  `(eval-and-compile (require 'tramp) (when (boundp 'tramp-rpc-method) …))`, which
  only holds when the neighbouring `defconst` is a preceding *top-level* form. Doom
  inlines every package's autoloads into one defun in a `no-byte-compile` profile
  init; loading that source eagerly macro-expands the body, the `eval-and-compile`
  runs before the `defconst` in the same body ever executes, the guard is false, and
  the form is then replaced by a constant so it is never retried. `lisp/project-config.el`
  now loads the autoloads file itself once TRAMP is up.
  - Measured on both Emacs 30.2 and 31.1 daemons (`"rpc"` absent from `tramp-methods`,
    `tramp-rpc-file-name-p` unbound): this was never a 31.1 regression, it had been
    broken since the package was enabled (`fd1fbaf`, 2026-05-16, first shipped in `v2026.6.9`).
- **agent-server's boot log reported an agenda-file count that could not be right.**
  In a headless daemon `my/org-agenda-files-rebuild` is deferred to
  `emacs-startup-hook` (denote's cache is not ready earlier), but the count was taken
  right after loading `workflow-shared` — reporting 0 on the agent daemon and 1 under
  Doom while the settled value was 19. The count now runs behind the rebuild and says
  so: `agenda-files: 16 (+journals on first agenda call)`.

## v2026.8.23-forge.1 — Magit Forge as the local issue inbox

### Added

- **Magit Forge inbox** (`init.el`, `+user-info.el`, `lisp/project-config.el`).
  `(magit +forge)` is on and the local SQLite db is seeded, so GitHub issues
  are readable with the network down — bodies, comments, labels and assignees
  all land locally. Measured on adoption: 19 repos, 65 open issues, 295 issue
  comments, 2.3 MB db, ~12 s for a full pull of every tracked repo.
  - `my/forge-seed-repositories` asks `gh` which owned repos currently carry an
    open issue, so the seed list cannot go stale in config.
  - Archived repos are kept out on the way in (`--archived=false`) and pruned
    on the way out by `my/forge-prune-archived-repositories`, since forge has
    no notion of archived.
  - `SPC g i` / `SPC g I` open the inbox. Refresh is stock: `forge-pull`
    resolves the repository at point, so `SPC g ' f f` on an inbox line pulls
    that repo and `f t` pulls the single topic.
- **Workspace and tab navigation keys** (`lisp/keybindings-config.el`).
  `M-[` / `M-]` switch workspaces, reclaimed on `dired-mode-map` after
  `casual-dired-setup` rebinds them; `gb` / `gB` move between tabs.

### Changed

- **consult-gh scoped to discovery.** `consult-gh-favorite-orgs-list` now
  holds only the two accounts in use. It is deliberately *not* wired to
  `consult-gh-forge`: that mode inserts every selected search hit's repo into
  the forge db and overrides `ghub--token`/`--username`/`--host` globally.
  Global search and the local inbox are different axes.
- **tab-bar config** trimmed; dead centaur-tabs face handling removed.

## v2026.8.23 — Korean writing hygiene SSOT, gptel Copilot, smaller UX fixes

### Added

- **GitHub Copilot backend on gptel** for the trial subscription rail
  (`lisp/ai-gptel.el`).
- **`:lang lean` and `:lang ledger`** enabled in `init.el`.
- **`korean/nfc-normalize-buffer`** alias (was documented, missing as a command).

### Changed

- **Korean writing hygiene SSOT** in `lisp/korean-input-config.el`.
  Interactive cleanup that used to live in `functions.el`
  (`my/clear-nbsp-and-ascii-punctuations`, `my/insert-nbsp-simple-all`,
  `my/fix-markdown-bold-to-org`) now sits with input/NFC under one agent-facing
  catalog. Export-time CJK emphasis and batch `fix-bold` stay on the export
  path (daemon-readable). Docs point here: `AGENTS.md`, `README.md`,
  `bin/fix-org-mdbold.el`.
- **casual**: drop the per-mode `<f12>` table; use `casual-init` instead.
- **agent-shell**: remove unused `meta-agent-shell` / `agent-shell-attention`
  wiring.
- **keycast** re-enabled in `packages.el`.
- **org-element cache** turned off for a trial (`org-element-use-cache` /
  `org-element-cache-persistent` nil) after intermittent org cache pain.
- AGENTS note: run `./run.sh fix` right after export while the ox-hugo anchor
  leak still needs the safety net.

### Fixed

- **elfeed-show `q`** → `kill-buffer-and-window`. evil-collection bound
  `kill-current-buffer`, which left an empty window after reading an entry.
- **Pi start key** moved off the sticky `SPC j j` chord to `SPC j M-j` so it
  stops stealing the double-tap.
- **Bibliography paths** follow `.bib` files under `resources/bib/`
  (`+user-info.el`).
- **TTS / transcript** output directory paths updated (`ai-tts-edge.el`,
  `denote-functions.el`).
- **emacs-unstable launcher** uses Doom's emacs command for launches.
- **pimacs** requires its package before reading `pimacs-flags`.

## v2026.8.11 — measured model tiers, tightened docs

From here on, new entries are written in English: this is a public repo and the
changelog ships as release notes. Older sections are left as they were written.

### Fixed

- **gptel summarize/translate failing as "요청 실패 — HTTP/2 200".** The
  subscription rail answers a congested request with HTTP 200 and a payload-level
  `server_is_overloaded`, so reporting `:status` alone hid the real cause and made
  remote congestion look like a local regression. `my/gptel-error-message` now reads
  `:error` first, and all eight failure sites in `ai-gptel.el` and `elfeed-config.el`
  go through it.
- **agent-server never applied the workflow-shared org contract.** It loaded
  `workflow-shared.el` but called neither `my/apply-org-download-image-dir` nor
  `my/apply-org-attach-id-dir`, so a headless daemon — which loads no Doom modules —
  resolved `[[attachment:…]]` and `[[download:…]]` against org defaults. AGENTS.md had
  documented the applier contract as if all three contexts honored it. Found by
  cross-review; verified after the fix that the daemon now reports the SSOT paths.
- **ELFEED_LINK (Stage 3 F).** ox-hugo leaks org `elfeed:` links as
  `[desc](host#https://article…)` dead targets. Export is left alone; verify-content
  rewrites them to the embedded https URL, handled in one `F` pass.

### Changed

- **`my/gptel-model-fast` moved from `gpt-5.6-luna` to `gpt-5.6-terra`.** Interleaved
  sequential probes on 2026-08-11 measured luna at 11/36 successes (~31%, 5–9s even
  when it answered) against terra at 15/15 (100%, median 2s) — prompt length, system
  prompt, and the `Originator` header were all ruled out, leaving tier as the only
  variable. A congested cheap tier is the slot that fails most and answers slowest.
  This one constant also fixes `gptel-quick` and magit commit messages. End-to-end
  elfeed summarize went from 19–32s with retries to a flat 8s.
- **AGENTS.md rewritten and cut from 468 to ~330 lines, now in English.** It keeps
  structure, coding conventions, contracts, and recurring traps; frequently-changing
  operational detail (verify/fix categories, deploy stages, org-hygiene tables,
  lychee tuning, neomacs measurements) now lives only in `README.md` and in code SSOT,
  with pointers left behind. A precedence table at the top settles conflicts: the code
  wins, and a doc that contradicts it is a bug.
- **Documentation corrected against the code** after cross-review by a peer agent:
  the neomacs profile is builtin-only *except* for an on-disk pure-Elisp Denote
  checkout; `--gnu` cannot be combined with `--probe` (tracked in `NEXT.md`); the
  socket table counts five, not four; the retry's model fallback is inert while fast
  and default are the same model; and `packages.el` also requires `doom sync`.
- Config no longer loads `andenken-config`.

### Added

- **`my/gptel-request-retry`** — exponential backoff for transient overload codes,
  with the final attempt falling back to a less contended model. This is what a Codex
  CLI does internally; without it a single first failure was all the user ever saw.
- **Pimacs** — one-buffer Pi client that picks its model at start.
- Keybinding lint now also catches a command bound where another file opens a prefix.
- User and assistant callout templates.

### Fixed (UI)

- Vertico renders completion icons in GUI only.

### Added

- **`./run.sh fix-bold` (B)** — 가든 퍼블리시 면(`notes/bib/meta/botlog`)에서
  마크다운 `**bold**` → org `*bold*`. **journal 제외.** org-element로
  src/drawer/code 보호. dry-run → y/N → apply. 구현: `bin/fix-org-mdbold.el`.

### Fixed

- **INTERNAL_PATH: `~/` 틸드 홈 전체.** Stage 3가 `~/repos/`만 봐서 ox-hugo가
  내보내는 `~/sync/...`, `~/claude-memory/...` dead md 링크를 놓쳤다. SSOT
  `site-policy.el` 패턴을 `^~/`로 넓혀 F(content fix)가 plain text로 접게 한다.
- **elfeed → remember Org 안전.** 요약의 `* item` / `**bold**` / `# heading`이
  remember.org 헤딩을 박살 내던 문제. (1) 요약·번역 프롬프트를 hyphen-list only로
  고정 (2) 삽입 전 `+elfeed--org-safe-summary` sanitize (3) 요약을 `#+begin_quote`
  `[!note]`로 감쌈 (4) `remember-text-format-function`으로 `* [stamp] title` 헤딩.
- **consult-gh transient 메뉴.** `consult-gh-transient`는 sibling 파일이라
  `:commands` autoload가 깨졌다. `my/consult-gh-menu` 래퍼로 `SPC g h h` 복구.

## v2026.8.2 — 인간 검색면만 얇게, 작업면은 나눈다

### Added

- **consult-gh — human GitHub search surface.** 예전 omni/forge 묶음으로 지저분해져
  걷어냈던 패키지를 **MELPA core만** 다시 들인다. 역할은 하나: 브라우저 대신
  Emacs 안에서 repo/code/issue를 찾고, 타깃을 에이전트에 넘긴다. 이슈·PR 본작업은
  에이전트 `ghcli` / Magit 쪽 자리로 둔다.

  | 키 | 명령 |
  |---|---|
  | `SPC g h s` | `consult-gh-search-repos` |
  | `SPC g h c` | `consult-gh-search-code` |
  | `SPC g h i` | `consult-gh-search-issues` |
  | `SPC g h a` | `consult-gh-auth-switch` (멀티 계정) |
  | `SPC g h h` | `consult-gh-transient` (필요할 때만) |

  clone 기본 경로 `~/repos/3rd/`, 선택 액션은 브라우저가 아니라 파일 브라우즈.
  embark / forge / pr-review / consult-omni / default view-mode 키는 **안 켬**.
  `ox-gfm`은 hard dep이라 같이 선언. 문서: README § GitHub work surfaces,
  설정: `lisp/project-config.el`.

### Changed

- **Emacs preview channel → 31.0.91 (pretest 2).** 핀을 브랜치 중간 커밋에서
  태그 `emacs-31.0.91`(`57581b8b`)로 옮겼다. 다음 pretest도 태그 자리에서만 올린다.
  빌드·GC root까지 완료. 첫 `./run.sh unstable` 기동(straight/eln 재빌드)만 GLG 자리.

### Docs

- NEXT 상단을 **NOW** 한 블록으로 압축. 완료된 31.0.91 빌드 체크리스트는 여기로 이전.
- README에 GitHub 작업면 분담 표 (consult-gh / magit-gh / git-link / ghcli).
- telega `telega-server-libs-prefix` 해시순 정렬 취약점 관찰 기록 (NEXT, 미해결).

## v2026.7.22 — 표면을 줄이고, 상류를 따라간다

### Changed

- **gptel: 백엔드 하나, 모델 셋.** 모델은 닷파일이 따라갈 수 없는 속도로 나온다. 새
  릴리즈가 나올 때마다 백엔드가 하나씩, 손으로 베낀 스펙 블록이 하나씩,
  `my/gptel-switch-to-*` 명령이 하나씩 늘었고 — 안 쓰게 된 것들은 그대로 남았다.
  표면을 **OpenAI-sub** (ChatGPT 구독 OAuth, Codex Responses endpoint) 하나로 자르고
  모델을 셋으로 줄였다: `gpt-5.6-terra`(기본), `gpt-5.6-sol`(무거운 것),
  `gpt-5.6-luna`(빠른 것 — quick / magit 커밋 메시지 / 인라인 번역 / elfeed).
  `my/gptel-models` 한 줄이 SSOT다.

  `:models`를 명시하는 게 중요한 자리였다 — 안 넘기면 backend가 upstream 기본
  목록(9개, `gpt-5.2`까지)을 그대로 광고해서 메뉴가 안 쓰는 모델로 찬다.

  스펙은 다시 적지 않는다. `gptel--process-models`는 모델이 **cons cell로 올 때만**
  심볼 plist를 붙인다 — 맨 심볼은 빈 plist로 착지해서 메뉴가 컨텍스트·비용·capabilities를
  잃는다. `my/gptel--model-specs`가 upstream `gptel--openai-models`에서 스펙을 끌어오므로
  수치가 gptel을 따라가고, 모르는 모델은 에러 대신 맨 심볼로 degrade한다.

  검증: `gpt-5.6-{terra,sol,luna}` 모두 ctx 1050k / caps `(media tool-use json url
  responses-api)` 실측 확인. GLG 실사용 — elfeed 요약, magit 커밋 메시지.

### Removed

- gptel 레거시 백엔드 일체: DeepSeek, OpenRouter(하드코딩된 Gemini 4종 + `gpt-5.1-chat`
  스펙 75줄), Claude-Code docker wrapper(`docker/claude-wrapper/` + `enable_tools`
  advice + health check), CLIProxy(`lisp/ai-gptel-local-proxy.el`, `config.el`에서 이미
  주석 처리돼 있던 것). elfeed 6모델 번역 벤치마크(77줄)도 함께 — 백엔드가 하나면 비교할
  것이 없다. `my/gptel-switch-to-*` 4개는 `my/gptel-switch-model` 하나로 접었다.
  Gemini **이미지 생성**(`my/gemini-generate-image`)은 남겼다 — 채팅 모델이 아니다.

### Added

- **Neomacs 바닐라 프로파일 + K-review 프로브** (`neomacs/`, `bin/neomacs.sh`).
  Emacs 코어(~300K줄 C)를 Rust로 재작성한 [Neomacs](https://github.com/eval-exec/neomacs)
  위의 빌트인 전용 프로파일. Doom과 완전 분리 — 별도 `--init-directory`, 별도 server
  name, 공유 상태 없음. **Neomacs와 stock GNU Emacs 양쪽에서 동일하게 돌아야 한다**는
  게 핵심 규약이라, 갈라짐이 나왔을 때 `--gnu` 한 번으로 런타임 탓인지 우리 설정 탓인지
  갈린다. 프로브는 파일마다 별도 프로세스로 돌아 런타임을 죽이는 버그가 나머지 보고를
  막지 않는다 — 크래시 자체가 산출물이다.

  실측 (Neomacs 0.0.13 vs GNU Emacs 31.0.50): 61 OK / 4 FAIL, 실제 837노트 코퍼스는
  0 FAIL. **GUI는 아직 못 쓴다** (메뉴 흔들림) — 그래서 데일리 드라이버가 아니라 2주
  관찰 레인이 붙은 기록으로 들어간다. 갈라짐 2건은 재현 케이스로 프로브에 박아뒀다:
  #121의 뿌리는 핸드셰이크가 아니라 `:nowait` (blocking connect는 TLS를 협상하는데 async는
  안 해서 url-http가 평문으로 폴백 → ELPA 빈 archive), 그리고 `org-table-align`이 링크를
  표시 폭이 아니라 원시 대괄호 형태로 재서 링크 든 표를 부풀리는 것. upstream 이슈·PR은
  내지 않았다.
- `my/org-link-to-headline` — 같은 버퍼의 다른 헤딩으로 fuzzy `[[*Heading][desc]]` 링크.
  저널의 시각 헤딩들이 앞선 생각과 한 타임라인 위에서 엮인다. 이전 텍스트를 고쳐 쓰지
  않고, 소스 파일을 받은 에이전트는 이미 타깃 전체를 들고 있어 추가 fetch가 없다.
  `SPC m l h` (org localleader) / `SPC n M-l` (denote leader).
- Denote ID로 가든 짝 이동 — Org 소스 ↔ Hugo export ↔ 가든 미러 페이지 토글. prefix
  인자로 미러 선택, 모든 경로 ERT 커버.
- `tests/test-agent-denote-link.el` — 정규식을 소스에서 직접 읽어 게이트가 실제 코드와
  드리프트할 수 없게 한다.
- `tests/` 를 README 구조 트리에 노출. 키바인딩 절이 `test-keybinding-lint.el`을
  참조하는데 정작 트리에 없었다.

### Fixed

- **`evil-collection`이 껐던 RET 전송을 조용히 되살려놨다.** 커밋 `c9d9217`
  ("Prevent `RET` from sending message in gptel")에서 끈 동작이 되돌아와 있었다. upstream이
  gptel 전용 옵션 `evil-collection-gptel-want-ret-to-send`를 **삭제하고** REPL 공통
  `repl-submit` 추상 바인딩으로 옮겼는데, `evil-collection-repl-submit-state` 기본값이
  `normal`이라 normal state RET이 다시 `gptel-send`로 갔다. 죽은 `setq`는 아무 신호도
  주지 않아서 방패처럼 보였다. 지금은 `evil-collection-binding-overrides`의 per-map
  `:enabled` 람다로 gptel에서만 끈다 — cider/eshell/vterm은 그대로. 전송은 `C-c RET`
  (gptel이 minor mode 키맵에 직접 박아둔 기본), `M-RET`, `S-RET`(menu).
- 행(hang)에 빠진 agent/pi 데몬 복구. `stop`이 5s `timeout`으로 묶이고, 안 죽으면 PID
  강제 종료(`-9`까지 에스컬레이션) + stale socket 정리 후 `start`. 데몬 PID는
  start-anchored emacs cmdline으로 매칭해서 토큰을 언급한 셸 명령이 잡히는 일이 없다.
- `agent-denote-add-link`가 링크를 엉뚱한 섹션에 넣던 것. 표준 heading은 **붙여쓴
  `* 관련노트`**(코퍼스 442건)인데 옛 regex가 이걸 못 잡고 `관련메타`·`관련링크`·
  `관련 레퍼런스` 같은 형제 섹션을 오매칭했다. heading 전체를 앵커하는 regex로 교체.
- `rename-by-front-matter`가 새 경로 대신 rename 함수의 dired-buffer 반환값을 보고하던 것
  (`old -> old`으로 찍혔다). `denote-get-path-by-id`로 실제 경로를 보고한다.
- `denote-dired-mode` hook 복원. `e200ee2`에서 denote 3.x `-extras` require 마이그레이션과
  함께 지워진 뒤 돌아오지 않았고, 손으로 토글하지 않으면 Dired가 포맷되지 않았다.
  scoped 변종(`denote-dired-mode-in-directories`) 대신 무조건 hook을 쓴다 — scoped 쪽은
  `denote-dired-directories` 기본값이 `~/org/` 정확히라 정작 노트가 사는 하위
  디렉터리(`notes/`, `journal/`, `llmlog/`)를 빼고, `denote-silo-discover-repo-docs`가
  런타임에 찾는 silo도 못 따라간다. 비용은 무시할 만하다 — font-lock은 JIT이라 보이는
  영역만 칠한다. 71,696줄 `/nix/store` Dired 실측: 화면당 1ms, 줄당 ~18us, 앵커 매처는
  Denote 아닌 파일에서 첫 이름 검사에 빠진다.
- README의 은퇴한 `junghanacs` org 링크 2곳. 가든 리포는 `junghan0611/garden`이고 옛
  URL은 이미 `oldorg` remote로 밀려나 있었다.

### Docs

- README `One backend, three models` 절 — 왜 표면을 잘랐는지, terra/sol/luna 역할,
  `my/gptel-models` SSOT, 스펙을 손으로 안 베끼는 이유.
- 실측 수치 갱신: ~20K 라인, 3,500+ 노트, 2,200+ 게시, `lisp/` 43파일.
- `AGENTS.md` § Things to Watch 두 항목 — gptel 백엔드/모델 표면을 넓히지 않는다,
  그리고 evil-collection이 gptel 키를 가져가면 죽은 옵션부터 의심한다.
- upstream 대응 자세를 리포의 기본 자세로 명문화 — 상류가 움직이면 따라가는 게 우리
  일이다. `map!` prefix 재편은 감시 레인으로 열어뒀다 (Henrik이 `de2a3364a`에서
  doomemacs/modules 후속을 예고했고, 그러면 우리가 얹는 leader 그룹이 또 움직인다).

## v2026.7.12 — 키바인딩은 얹는다, 덮지 않는다

### Fixed

- `map!`에서 prefix에 이름을 달지 않는다. `./run.sh G`로 Doom을 당긴 뒤 leader가
  무너졌다 — `SPC f`가 `doom-leader-file-map` 19키를, `SPC h`가 표준 `help-map`
  62키를, `SPC o`가 `doom-leader-open-map` 15키를 잃었고, `SPC j`를 나눠 쓰던 다섯
  파일이 서로를 지워 1키만 남았다. 원인은 upstream
  [`de2a3364a`](https://github.com/doomemacs/doomemacs/commit/de2a3364a): which-key가
  Emacs 30.1에 내장되자 Doom이 `map!`에서 general.el을 걷어내고 라벨을 전역 regexp
  테이블에서 네이티브 cons cell로 옮겼다. 그 결과 설명 붙은 `:prefix`가 **라벨만 다는
  no-op에서 새 `make-sparse-keymap`을 바인딩하는 동작으로** 바뀌었다. 문법이 그대로라
  조용히 깨졌다.

  규칙은 한 줄이 됐다 — 키는 `(:prefix "f" …)`로만 밀어 넣는다. 이 형태는 그 키에 이미
  있는 keymap 안으로 걸어 들어가므로 Doom의 바인딩이 살아남고 우리 것이 그 위에 얹힌다.
  충돌 시엔 `config.el`이 나중에 로드되니 우리가 이기되, 그룹을 통째로 데려가지 않는다.
  `:prefix-map`도 배제했다 — 그 키에 맵을 바인딩하는 건 똑같아서, Doom이 언젠가 그 키를
  가져가는 날 같은 사고가 난다.

  실측 복구: `SPC f`는 다시 `doom-leader-file-map` 본체(`eq`), `SPC h`는 `help-map`
  본체, Doom 자체 라벨(file/notes/help/open/project/buffer) 보존, `SPC j`에 다섯 파일
  바인딩 전부 누적, `SPC f y`는 여전히 Doom 기본을 이김.

### Added

- leader 그룹 라벨 SSOT (`lisp/keybindings-config.el`). 빌드인 which-key의
  `which-key-add-keymap-based-replacements`는 기존 바인딩을 **제자리에서 이름만 바꾼다**
  (`(106 keymap …)` → `(106 "pi-agent" keymap …)`). 맵을 교체하지 않고, 아직 없는
  그룹에도 라벨을 심어둔다 — 비파괴적이면서 로드 순서와 무관하다. 그래서 11개 그룹
  라벨을 파일마다 흩지 않고 한 블록에 모았다. leader 구성이 한 화면에 읽힌다.
- `tests/test-keybinding-lint.el` — `lisp/`·`autoload/`를 스캔해 이름 붙은 prefix
  두 형태를 모두 `file:line`으로 잡는 Tier A 게이트. 위반 파일을 넣어 실제로 잡히는
  것까지 확인했다.

### Changed

- edge-tts leader 바인딩 비활성, `SPC -`를 whisper에 온전히 반환. 두 모듈이 `SPC - w`를
  두고 다퉜고(`whisper-run` vs TTS org 워크플로우) 나중에 로드되는 TTS가 이겨 whisper의
  녹음 키가 닿지 않았다 — TTS 맵이 whisper prefix를 통째로 덮고 있어 가려져 있던
  충돌이다. TTS는 요즘 거의 안 쓰고 whisper는 매일 쓰니 `SPC -`를 넘겼다. 지우지 않고
  주석 처리했으며, 주석 안의 형태는 이미 비파괴형이라 되살릴 때 빈 leader 자리만 고르면
  된다.
- 문서: `AGENTS.md § map! prefix 규약`(금지형/사용형/배경/게이트), `README § Keybindings
  — layer, never replace`, "Things to Watch"에 진단 한 줄 —
  `(lookup-key doom-leader-map "f")`가 `doom-leader-file-map`과 `eq`인지 보면 즉시 갈린다.

- 가든 meta 태그 풀을 `meta/`가 바뀔 때 다시 만든다 (`4c7b77d`). 풀이 프로세스 수명 동안
  캐시돼, meta 노트를 새로 쓴 뒤 export하면 새 자석이 반영되지 않았다.

## v2026.7.9 — 가든 태그를 meta 자석으로 제한

### Added

- Garden tags are now restricted to the tag pool that `meta/*.org` headers
  define (`lisp/denote-export-config.el` § 1.7).  A tag is a magnet —
  `/tags/emacs` links to `meta/†-이맥스` — so a tag no meta note defines is a
  dead URL.  Org sources may still accumulate stray tags; the filter drops them
  at export time and never touches the org files.  No allowlist and no special
  case: to publish a tag, write its meta note; to retire one, remove the
  filetag.  Control lives in the notes, not in the export code.
  Measured on the live garden: 2,437 unique tags → 1,213, nothing surviving
  outside the pool.
- Fail-closed guard: a pool below 500 tags aborts the export with a
  `user-error`.  The headless daemon loads no Doom modules, so a wrong
  `denote-directory` has happened before; silently wiping every tag in the
  garden would otherwise look like a successful run.
- `run.sh` asks before the lychee pass in `verify`/`fix` `[4/4]`.  Answering `n`
  skips only the network check — the local content checks (host alias, internal
  path, private endpoint, credential) still run in ~0.5s, so the step keeps its
  value instead of being abandoned with C-c.
- `jinx` spell checking config, `f10 O`/`f10 S` scratch bindings.

### Changed

- `org-export-with-tags` is now nil.  Heading tags carry Org bookkeeping
  (`ARCHIVE`, `IMPORTANT`), render as `<span class="tag">` in the body, and never
  create a `/tags/` page — tag curation belongs in `#+filetags:`.  This also
  keeps `org-hugo-tag-processing-functions` from running on heading tags
  (ox-hugo.el:2128), so the § 1.7 filter needs no guard against them.
- `evil-disable-insert-state-bindings` enabled via `setopt` so the `:set`
  handler rebuilds `evil-insert-state-map` live and evil-markdown skips its
  `M-*`/`M-b`/`M-i` insert bindings.

### Fixed

- Five `test-denote-export.el` tests had never run.  `:expected-result` was
  evaluated at load time, when `my/denote-link-ol-export` was still unbound,
  freezing the result as `:failed`, while the matching `skip-unless` is
  evaluated at run time.  Dropping the marker exposed two real defects:
  `no-wrong-type-argument-error` asserted `(should-not (should-error ...))`,
  which cannot pass because `should-error` itself fails the test when no error
  is raised; and `normal-link` depended on `org-hugo-base-dir`, which only the
  export daemon sets.  This settles the NEXT item "denote-export test dead-path
  Tier 결정" in favour of Tier C — straight build on `load-path`, guarded by
  `skip-unless`, inside the existing runner (`tests/test-hugo-tag-filter.el`).

## v2026.7.7 — ghostel 공식 :term 모듈 이관 + telega 리치 메시지 + export refs 브리지

### Added

- Migrated the in-Emacs terminal to Doom's official `:term ghostel` module with
  the `+everywhere` flag: comint/compile/eshell integration, solaire/persp
  handling, and `evil-ghostel` now come from the module, so `lisp/term-config.el`
  shrinks to an override-only layer (`doom-real-buffer-modes`, `ghostel-shell`,
  `ghostel-eval-cmds`, OSC 9;4 spinner, `ghostel-ime`, `evil-ghostel-escape`).
- Replaced the retired vterm toggle/here with ghostel equivalents
  (`my/ghostel-toggle`/`my/ghostel-here`), a popup rule, and the
  `my/pi-ghostel-start`/`my/zmx-launch` agent launchers — kept over the module's
  `+ghostel/toggle`, which references `buffer-name` as a variable and wires
  neither evil-insert nor the Korean IME.
- telega `messageRichMessage` renderer: serializes TDLib 1.8.64+ rich content
  (headings, lists, tables, code blocks, superscript/subscript, marked text) to
  markdown source so OpenClaw/Gemini bot messages render instead of showing
  `<TODO: messageRichMessage>`.  Pure serializer extracted to
  `lisp/telega-rich-md.el` with a `tests/fixtures/rich/` Txx matrix + ERT gate.
- Export-side `#+reference:` → md frontmatter refs bridge — vanilla core
  (`lisp/denote-export-refs.el`: split/dedupe, resolve) with garden-independent
  fixtures and ERT (foundation; export glue still pending).
- `jinx` spell checking config.
- `f10 O`/`f10 S` scratch bindings for org/markdown buffers.

### Changed

- ghostel Korean Lisp-IME read-only compose fix merged upstream
  ([dakra/ghostel PR #510](https://github.com/dakra/ghostel/pull/510), shipped as
  the documented `ghostel-ime` extension).  Retired the `junghan0611/ghostel`
  fork; `packages.el` now tracks `dakra/main` via `(unpin! ghostel evil-ghostel)`
  — the official module pins a stale SHA (Doom's reproducibility policy) and
  ghostel iterates faster, so we version-manage it ourselves.
- Unpinned telega to track upstream, required for the rich-message TDLib schema.

### Fixed

- agent-server: `org-agenda-skip-unavailable-files t` stops the headless daemon
  from hanging on a missing-agenda-file prompt.
- agent-server: pin git cwd for denote rename and read files fresh (issue #9).
- telega: desurrogate rich-message output so emoji render.
- korean-input: guard `set-fontset-font` for `emacs-nox` builds.
- keys: disable the alice-keyboard backtick → `toggle-input-method` bind.
- init: drop the dead `+smartparens` flag (moved to `:doom` compat).
- term-config: use the `pit` command for the pi launcher.

## v2026.6.15 — zmx 라이브 세션 + 데몬/export 보강

### Added

- Persistent terminal sessions via `term-sessions`
  (ArthurHeymans/emacs-term-sessions), with zmx as the backend: Emacs is the
  client, zmx owns session lifecycle/PTYs/history. The ghostel frontend keeps
  Korean IME working; `SPC j z` opens the consult session picker (the Emacs
  analog of the `zx` fzf picker) and `my/zmx-launch` (`SPC j a`) ports the
  `zcc`/`zcx`/`zagy`/`zpi` harness launchers as per-project
  `<prefix>.<project>` sessions.
- `run.sh doom-pull` command.
- Keep an empty `modules/` directory (`modules/.gitkeep`) so Doom's post-v3
  `doctor` path check succeeds and future local Doom modules have a stable
  landing zone.

### Fixed

- Restored `server-start` for non-daemon GUI instances; the daemon-only guard
  had prevented the `user` GUI socket from starting.
- denote-export dblock save now skips writing when the rendered content is
  unchanged, preserving the source file's mtime.

### Documentation

- Clarified in `NEXT.md` that `lisp/` remains the personal concern-split layer;
  only stable, opt-in/out units should graduate to `$DOOMDIR/modules`.

## v2026.6.9

### Removed

- Superseded parallel-export wrapper `bin/denote-export.sh` and its bash-trap
  test `tests/test_bash_cleanup.sh`. The live path is
  `run.sh export → bin/denote-export-parallel.py` (run.sh calls the Python
  orchestrator directly); the wrapper's SIGINT/SIGTERM daemon cleanup is
  already duplicated by run.sh's own trap.
- `bin/gh-starred-to-bib.sh` (GitHub stars → BibTeX) — migrated to
  zotero-config.
- `tests/test_daemon_cleanup.py` — it tested a string-embedded
  reimplementation of the cleanup logic (written by its own
  `create_testable_module()` into `bin/`), not the live
  `bin/denote-export-parallel.py`, so it covered no real code and littered
  `bin/` on each run. Genuine coverage would require making parallel.py
  importable first.
- `DENOTE-EXPORT-ISSUES.md` resolved-issue log — folded into this changelog
  (the entries below).

### Added

- Test harness: `tests/run-tests.sh` auto-discovers `test-*.el` (ERT). Tier
  A/B/C testing model documented in `tests/TESTING-GUIDELINES.org`;
  `tests/test-andenken.el` characterization tests added.
- Export pipeline Understanding pinned in `NEXT.md` and the garden guide note:
  live path, legacy/manual surface, stale references, and Tier C test boundary.
- `CHANGELOG.md` as the release/change-history SSOT; completed NEXT entries now
  move here so NEXT stays focused on remaining work.

### Fixed (denote-export daemon hardening, 2026-03-12)

- `after!` → `with-eval-after-load` in the export config so the `--quick`
  standalone daemon (no Doom macros) loads `oc` advice correctly.
- dblock mode missing GC counter: `denote-dblock-update-file` now shares the
  export GC-interval logic.
- Daemon crash root cause: `debug-on-error t` raised the debugger inside a
  frameless headless daemon on any dblock error → process crash. Set
  `debug-on-error nil`, scope the dblock scan to `^#\+BEGIN: denote`, and
  revert-buffer on error.
- meta NBSP filename cleanup: 344 files carried U+00A0 in titles; normalized
  to a plain space then bulk `denote-rename-file-using-front-matter` (wrapped
  with `denote-rename-confirmations nil` / `denote-save-buffers nil`).

### Changed

- Coding conventions: `my/` namespace, env-based Termux detection (no `uname`
  subprocess at init), Doom-v3-aware compat-shim avoidance, vanilla-first logic,
  and characterization-test gate. See AGENTS.md and the public convention note.
- `NEXT.md` trimmed back to pending work only; completed cleanup/test/export
  history lives in this changelog.

# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html)

## v0.12.5 - 2026-12-28

### Added
- #481: Abort a running command with `C-c C-x C-a` on the Agda Language Server too, except on its WASM build
- #488: Color and link the errors, warnings and running info from the Agda Language Server, once it sends Agda's annotations with them

### Fixed
- #486: Bind `C-u C-c C-d` to Infer Type on macOS, where the key did nothing
- #488: Keep the rest of a response from the Agda Language Server when one goal, warning or error in it cannot be read, instead of showing nothing
- #488: Keep colors and links in place after a CRLF in a message from Agda 2.9

## v0.12.4 - 2026-12-22

### Added
- #481: Abort a running command with `C-c C-x C-a`, without restarting Agda
- #474: Run Auto on every goal with `C-c C-a` outside a goal, as in Emacs; the panel says how many goals it solved
- #9, #475: Refine into a pattern-matching lambda with `C-u C-c C-r`, reported by [@rjmk](https://github.com/rjmk)
- #478: Give without rechecking termination with `C-u C-c C-SPC`
- #479: Commands to show or hide implicit arguments (`C-u C-c C-x C-h`, `C-u 0 C-c C-x C-h`) and irrelevant arguments (`C-u C-c C-x C-i`, `C-u 0 C-c C-x C-i`); the panel header names the arguments Agda shows
- #472: Highlight type errors in the editor
- #480: Highlight an opened import from Agda's cache, without loading it

### Fixed
- #477: Send the whole expression to Agda when Give takes it from the prompt, and the whole solution when Solve Constraints fills a goal
- #471: Keep the highlighting of an error in an imported file off the loaded file, on Agda 2.9
- #482: Keep the other open files working when Restart or Switch closes Agda during a load; Agda now gets a chance to exit before it is killed

## v0.12.3 - 2026-12-15

### Added
- The `Compute head normal form` command, on `C-u C-u C-u C-c C-n` as in Emacs
- The `show-constraints[Instantiated]` command, to show constraints neither normalised nor simplified on Agda 2.9

### Changed
- Use the same levels as Emacs for Show Constraints on Agda 2.9: `C-c C-=` now simplifies, and `C-u C-c C-=` neither normalises nor simplifies; `show-constraints[AsIs]` no longer has a key binding

### Fixed
- #468: Show goal types, inferred types and All Goals again when ALS sends links in them, reported by [@shortc1rcuit](https://github.com/shortc1rcuit)
- Simplify the solution when Solve One runs inside a goal with `C-u C-c C-s`, instead of giving the same solution as `C-c C-s`

## v0.12.2 - 2026-12-12

### Added
- The `agdaMode.highlighting.enabled` setting, to turn off Agda's highlighting in the editor; toggling it repaints every open editor of the file
- #381: Make the names and web links Agda 2.9 annotates clickable in the panel: names jump to their definitions, web links open in the browser
- #381: Color and link the running info and debug messages Agda 2.9 annotates

### Fixed
- #458: Tell a loaded file apart from its copies by URI instead of file name, so read-only copies (such as diff views) are left alone and commands on a copy of a loaded file are refused, reported by [@fredrik-bakke](https://github.com/fredrik-bakke)
- Stop string literals in the panel from becoming hole and file links

## v0.12.1 - 2026-12-11

### Added
- #381: Color Agda names in goal types, contexts and other panel displays with the colors of the editor's theme, using the annotations Agda 2.9 sends

### Changed
- Color bound variables with the theme's parameter color and constructors with its constant color when the theme has no color of its own for them, in the editor and the panel

### Fixed
- Restore semantic highlighting with ALS `dev` builds, which changed the shape of highlighting responses

## v0.12.0 - 2026-12-03

### Removed
- Support for Agda 2.6.4.3 and earlier, including ALS builds that embed them: agda-mode now refuses to connect to them and no longer downloads them
- The `agdaMode.libraryPath` setting, which did nothing since Agda 2.5.0; configure libraries with `.agda-lib` files instead

### Fixed
- #441: Refresh the goal's range after the case-split prompt, so splitting no longer corrupts the code around the hole, contributed by [@GregoryLi360](https://github.com/GregoryLi360)

## v0.10.13 - 2026-12-02

### Changed
- #428: Offer the native ALS download on Linux only on Ubuntu 24.04+ x86_64; other Linux hosts get the WASM build, and download errors name the check that failed
- #429: Offer to install or enable the ALS WASM Loader extension before using the WASM ALS, instead of failing after the download

### Fixed
- #430: Keep a diff or `(Working Tree)` view focused on Load and `\`, without opening a second tab of its file, and share space 70:30 with the bottom panel, reported by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #139: Enable semantic highlighting by default for Agda languages, reported by [@bzm3r](https://github.com/bzm3r)
- Skip ALS responses with an unknown tag, or that cannot be decoded, instead of ending the command
- Send ALS an empty capability list in its init options

## v0.10.12 - 2026-11-09

### Fixed
- #422: Scan Agda's tokens when case splitting a function clause, so the code after the hole on its line, like the `)` in `S ({! !})`, is replaced instead of duplicated, and char literals, a trailing comment or `where` are kept, reported by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #264: Keep every hole as `{!   !}` when loads overlap, by snapshotting each load only after it owns the connection, reported by [@kontheocharis](https://github.com/kontheocharis)

## v0.10.11 - 2026-11-02

### Fixed
- #417: Keep the text after a symbol when browsing from one candidate to a longer or shorter one, like `ⓐ` to `🅐`, also with two cursors on one line, reported by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #418: Keep a symbol whole when it replaces one that shares its high surrogate, like `𝐆A` to `𝚨`, instead of leaving a lone low surrogate, reported by [@fredrik-bakke](https://github.com/fredrik-bakke)

### Removed
- #418: Remove the `agdaMode.inputMethod.directEdit` setting; input method rewrites now always go through `TextEditor.edit`

## v0.10.10 - 2026-10-28

### Added
- #87: Send `AGDA_MODE_GITHUB_TOKEN`, when set, as a Bearer token with the GitHub requests for ALS releases

### Fixed
- #76: Let a backslash typed while the input method is active reach the input method, so `\==\<\>` gives `≡⟨⟩`; activating it again with an empty buffer inserts one literal backslash and turns it off, reported by [@natronium](https://github.com/natronium)
- #77: Highlight the text filled by Give and Refine right away, without a reload, reported by [@natronium](https://github.com/natronium)
- #78: Bind the input method keys and Escape only in the Agda editor whose input method is on, and unbind them after Quit, Restart or closing the Agda panel, reported by [@barrettj12](https://github.com/barrettj12)
- #87: Use the downloaded native ALS on Windows (`als.exe`) instead of falling back to WASM, reported by [@eeoam](https://github.com/eeoam)
- Place new goals and send goal ranges of Give, Refine, Auto and Case correctly in CRLF documents and after non-BMP characters

## v0.10.9 - 2026-10-19

### Added
- #69: Refuse agda-mode commands on a Live Share guest document with "Agda commands are not available to a Live Share guest. Ask the host to run them.", instead of starting the guest's own Agda on a path it cannot read, reported by [@glangmead](https://github.com/glangmead)

### Fixed
- #69: Keep Live Share guest documents away from the state of a local file with the same path, and let a guest type a backslash in a shared Agda file, reported by [@glangmead](https://github.com/glangmead)
- #47: Move Switch Version to `ctrl+c ctrl+x ctrl+s` and Lookup Symbol to `ctrl+u ctrl+x ctrl+=`, so no keybinding starts with a bare `ctrl+x` and Cut works again, reported by [@ice1000](https://github.com/ice1000)
- #34: Make source-location links in the panel work: open the target file, reusing an editor that already shows it, select the range by code points, and show an error when the file can't be opened, reported by [@jonaprieto](https://github.com/jonaprieto)
- Give `lagda-org` and `lagda-forester` documents semantic tokens, go-to-definition and the language server
- Fix the Org and Forester grammars so VS Code can load them

## v0.10.8 - 2026-10-15

### Fixed
- Shrink the extension icon from 1330×1330 to 1024×1024, so the Marketplace stops rejecting the publish

### Changed
- Fix intermittent before-all timeouts on Windows CI: compile the mock Agda launcher before Mocha starts, with `execFile` instead of `execFileSync`, and log how long it takes

## v0.10.7 - 2026-10-15

### Fixed
- #387: Spawn Agda without a shell, so Quit kills Agda itself instead of leaving it orphaned and busy; `connection.commandLineOptions` are now passed as is, without shell expansion of `~`, `$VAR` or quotes, reported by [@jespercockx](https://github.com/jespercockx)
- #387: Show the signal that killed Agda instead of exit code `null`, reported by [@jespercockx](https://github.com/jespercockx)
- #396: Stop `Goals.scanAllGoals` from overflowing the stack when two scans overlap

### Changed
- #389: With `agdaMode.inputMethod.directEdit` on, apply input method rewrites only through `TextEditor.edit`, without falling back to `workspace.applyEdit`, and turn the input method off when a rewrite can't be applied, keeping the text as typed, reported by [@tripack45](https://github.com/tripack45)

## v0.10.6 - 2026-10-12

### Added
- #389: Add an opt-in `agdaMode.inputMethod.directEdit` setting, off by default, that applies input method rewrites directly through `TextEditor.edit`, falling back to `workspace.applyEdit`
- Contribute theme colors for problem markers, so themes and users can override the hardcoded backgrounds
- README: Explain how to override highlighting colors with `semanticTokenColorCustomizations` and `colorCustomizations`

### Fixed
- #156: Map the `Primitive` aspect to the type token instead of string, and `Record` to class, so built-in sorts stop looking like strings
- #391: Let shutdown cancel a connection that is still being established, and destroy the late result instead of letting it overwrite the registry

## v0.10.5 - 2026-10-08

### Added
- #382: Add `ErrorWarning`, `ShadowingInTelescope`, `MissingDefinition`, `InstanceProblem` and `CosmeticProblem` highlighting aspects, with Emacs-matching styles and underlines
- Support Agda 2.9.0, verified in CI against a build from a pinned Agda master commit

### Fixed
- #152: Start native Agda in the workspace folder, or the file's directory, instead of the host's working directory
- #371: Accept the labeled `———— Context ————` delimiter introduced by Agda 2.9 when parsing goal types
- #380: Read the `agda2-status-action` flags in the order Agda declares them, so `Checked` and `ShowImplicit` are no longer swapped
- #380: Read the `ShowIrrelevant` flag from Agda, and accept both 2- and 3-flag ALS statuses
- #382: Color `UnsolvedConstraint` yellow, matching `agda2-highlight-unsolved-constraint-face`

### Changed
- Add regression tests for #152, #228, #371 and #380, and cover `InferTypeGlobal`, `ShowConstraints` and `ShowGoals` against Agda in every normalization mode
- Cache `node_modules` in CI, key the VS Code cache on the pinned version alone, stop saving an empty Agda cache when the install fails, and allow 90 minutes per Build and Test job

## v0.10.4 - 2026-10-05

### Fixed
- #129: Place the Agda panel with VS Code's own new-group commands, and size the bottom panel with a 70/30 split
- #243: Fix stale background highlighting that stayed painted after reloading with `C-c C-l`

### Changed
- #129: Add regression tests for the panel layout
- #215: Add a regression test for `Agda: Auto` removing the next hole in literate files
- #248: Add a regression test for duplicate goal numbers on rapid loads
- Release from the Test workflow, with the git tag as a third release target
- Make the Agda presence check report found instead of failing, and give workflow jobs readable names

## v0.10.3 - 2026-09-25

### Added
- #292: Add `JS`, `HTML`, and `Dot` as selectable `agdaMode.backend` options, alongside the existing `GHC`, `GHCNoMain`, `LaTeX`, and `QuickLaTeX`

### Fixed
- Suppress a misleading "Starting server failed" error when the automatic `didClose` notification races ALS shutdown
- Stop Agda requests from hanging when the backend writes to stderr mid-compile
- Stop Windows command discovery from falsely reporting Agda as missing on a loaded machine, and from leaking orphaned processes
- Cap the ALS artifact-download fetch at 2 minutes instead of hanging indefinitely

### Changed
- Modernize the CI toolchain: Node 24 across all workflows, direct `ovsx`/`vsce` publishing, and patched dependency advisories
- Harden the Test workflow: scoped permissions, working caches, job timeouts, and a clean `actionlint` pass, with `ci-success` now requiring every dependency to succeed
- Make releases safer: gate on a single required CI check, idempotent tagging, `workflow_dispatch` dry-run retries, and stop a partial release from publishing as green
- Merge the auto-tag and release workflows to fix a `GITHUB_TOKEN` recursion bug
- Fix flaky tests: the onOpenEditor/Refresh timeout, a HighlightingInfo/edit race, and the onOpenEditor routing tests racing a fixed sleep

## v0.10.2 - 2026-09-02

### Fixed
- #346: Fix a goal's decoration landing on the wrong hole after a chained refine by [@banacorn](https://github.com/banacorn)
- #335: Fix an edit racing the case-split widening from dropping goals instead of rescanning them by [@banacorn](https://github.com/banacorn)
- #342: Fix Agda's own quoting corrupting escape decoding in the S-expression parser by [@banacorn](https://github.com/banacorn)
- #337: Fix Agda's line-wrap whitespace corrupting string literals when parsing an expression by [@banacorn](https://github.com/banacorn)
- #338: Fix copying a Rich-mode expression to yield space-separated text by [@banacorn](https://github.com/banacorn)
- Fix `Vert` to stack its items and keep nested `Horz` groups rigid by [@banacorn](https://github.com/banacorn)

### Changed
- Automate release tagging and pre-merge publish checks by [@banacorn](https://github.com/banacorn)

## v0.10.1 - 2026-08-15

### Fixed
- #328: Stop token rebasing from degenerating into an O(n²) rebuild, fixing input method/typing latency that worsened over an editing session (including under VSCodeVim) by [@banacorn](https://github.com/banacorn)
- #300: Route document, selection, and definition events through the current editor instead of registering per-file, fixing stale editor decoration warnings by [@banacorn](https://github.com/banacorn)
- Place highlighting correctly when a file changes mid-load (edits, deletions, and CRLF-normalized files) by [@banacorn](https://github.com/banacorn)
- Dispose decorations on `ClearHighlighting` by [@banacorn](https://github.com/banacorn)
- Deduplicate merged token aspects to prevent accumulation by [@banacorn](https://github.com/banacorn)
- Record the load baseline before any await to avoid a race that could lose an edit between save and snapshot by [@banacorn](https://github.com/banacorn)

### Changed
- Bump `@vscode/test-electron` to 3.1.0 to support VS Code's renamed Electron binary by [@banacorn](https://github.com/banacorn)

## v0.10.0 - 2026-06-07

### Changed
- #319: Publish the fixes from the 0.9.x pre-release line on the stable channel, including the fixed ALS download flow for stable users by [@banacorn](https://github.com/banacorn)
- #318: Shorten VS Code test runner temp paths on Unix to avoid IPC socket limits during local test runs by [@banacorn](https://github.com/banacorn)

### Fixed
- #316/#317: Show a panel warning when a cached Agda load reports no goals even though the source file still contains holes by [@banacorn](https://github.com/banacorn)
- #318: Fix input method slowdown by rebasing token offsets after document edits, including cross-file definition offsets for Unicode and CRLF files by [@banacorn](https://github.com/banacorn)

## v0.9.2 - 2026-05-28

### Added
- Connection lifecycle observability: structured events for establishment, probing, and download flows by [@banacorn](https://github.com/banacorn)

### Changed
- #309: Disable E2E compilation testing on Windows (avoid flakiness on CI) by [@banacorn](https://github.com/banacorn)

### Fixed
- #264: Prevent infinite goals multiplication upon reload when edits occur during case-split by [@banacorn](https://github.com/banacorn)
- #292: Preserve GHC compile backend selection by [@banacorn](https://github.com/banacorn)
- #305: Restore ALS WASM stdlib fallback when managed library list is empty by [@banacorn](https://github.com/banacorn)
- #259: Use layout-independent Backslash for input method activation (fixes `ISO_Level3_Shift` triggering) by [@banacorn](https://github.com/banacorn)
- #234: Suppress unsafe input method previews (e.g., unsafe newline symbols mid-input) by [@banacorn](https://github.com/banacorn)
- #314: Prevent double activation in test harness by routing through live extension activation by [@banacorn](https://github.com/banacorn)
- Input method: Filter out non-leaf newline sequences like `\par` (but accept leaf-node ones like `\newline`) by [@banacorn](https://github.com/banacorn)

## v0.9.1 - 2026-05-01

### Fixed
- #301: Hardcode ALS WASM download URL to workaround CORS restrictions by [@andy0130tw](https://github.com/andy0130tw)

## v0.9.0 - 2026-04-29

### Added
- #282: Overhauled connection management with channel-based download flow and native-to-WASM fallback on desktop by [@banacorn](https://github.com/banacorn)
- #297: Allow WASM-based ALS connections to be forcefully terminated by [@andy0130tw](https://github.com/andy0130tw)
- #298: Integrate ALS WASM Loader library management API by [@andy0130tw](https://github.com/andy0130tw)

### Changed
- #291: Update semantic token definitions to allow styling more token types by [@andy0130tw](https://github.com/andy0130tw)
- Switch Version UI overhauled: downloads are now variant-based (native/WASM), active channel is shown in the download header, and native download options are hidden on VS Code for the Web by [@banacorn](https://github.com/banacorn)
- "Delete Downloads" now removes downloaded paths from `agdaMode.connection.paths` by [@banacorn](https://github.com/banacorn)

### Fixed
- Windows: Normalize connection candidate paths and URI handling by [@banacorn](https://github.com/banacorn)
- Download robustness: verify binary exists after unzip, clean up orphaned in-flight files on startup and on "Delete Downloads" by [@banacorn](https://github.com/banacorn)
- #297: Switch Version UI robustness — re-show QuickPick after channel selection, fix stale `onDidHide` destroying the view, always show "Select other channel" in picker by [@andy0130tw](https://github.com/andy0130tw)

## v0.8.0 - 2026-03-23
### Added
- #280: Fix #244: Implement window-scoped singleton connection sharing by [@vic0103520](https://github.com/vic0103520)
- #288: Support normalisation levels for `show-constraints` for Agda nightly (to be added in Agda v2.9.0) by [@ncfavier](https://github.com/ncfavier)

### Changed
- #272: Don't add path to the config when obtained via command lookup
- #277: `connection.paths` should support bare commands like `agda` by [@ncfavier](https://github.com/ncfavier)

### Fixed
- #287: README: remove stale reference to `agdaMode.highlighting.getHighlightWithThemeColors` by [@andreasabel](https://github.com/andreasabel)
- #289: Fix WASM loader, notably the process to setup stdlib
- #290: Fix URI-to-path encoding in WASM LSP connection

## v0.6.8 - 2026-02-08

### Added
- WebAssembly ALS support - Full WASM language server support for VS Code for the Web

### Changed
- Version switching UI:
    - Renamed "Clear cache" → "Delete Downloads"
    - Removed "Open Download Folder" option
    - Hidden "Other downloads" submenu
- Improved error messages - Shows source of connection paths for easier debugging

### Fixed
- #252: Coloring of clickable items in panel
- #261: Fix GitHub release assets' API schema
- #271: Fix #254: Force refresh semantic tokens after highlighting is generated by [@vic0103520](https://github.com/vic0103520)
- #265: Replace @datastructures-js/binary-search-tree with an iterative fork implementation
- Web platform issues:
    - CORS errors when downloading from GitHub (now uses UNPKG CDN)
    - Browser file path handling
    - SharedArrayBuffer availability check

## v0.6.7 - 2025-09-12

### Added
- #258: provide hover text about how to type a symbol #258 by [@dannypsnl](https://github.com/dannypsnl)
- Clickable connection status: the connection status in the panel is now clickable and opens the version switching UI for quick access

### Changed

- CI improvements:
    - Added Agda 2.8.0 support and removed Agda 2.6.3 from CI
    - Upgraded GHC to 9.10.2 and Stack to lts-24.1

### Fixed

- Agda 2.8.0 compatibility - Handle different output format from Agda 2.8.0
- Made connection status at the top right of the panel clickable and opens version switching UI when clicked 

### Changed
- GHC & Stack: Upgraded to GHC 9.10.2 and Stack lts-24.1 in CI

## v0.6.6 - 2025-08-31

### Added
- Allow users to clear the cache in the version switching UI
- Infrastructure and UI for displaying and downloading the ALS development builds (including the WASM)

### Changed
- Allow connection to ALS v6 with version number decoding from handshake

### Fixed
- #108: agda-mode suppresses implicit markdown support from vscode by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #247: Missing language configuration for literate files by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #257: Add built-in markdown preview keybindings for literate agda markdown files by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #256: Add language configurations for individual literate file types by [@fredrik-bakke](https://github.com/fredrik-bakke)

## v0.6.5 - 2025-08-22

### Fixed
- #250: Misplaced hole when a line contains some special characters
- #255: Entries are forcibly added to agdaMode.connection.paths again 

## v0.6.4 - 2025-08-11

### Added
- #251: Add weak head normalisation mode for these commands:
    - Goal type
    - Goal type and context
    - Goal type, context and inferred type
    - Goal type, context and checked type
    - Context
    - Infer type
    - Elaborate and give
    - Module contents
    - Search about

### Fixed
- #253: Syntax highlighting broken on windows

### Changed
- Keybindings for differenet levels of normalization changed for these commands:
    - Helper function type
    - Show goals
    - Solve constraints
- Improved UI for connection/version switching

## v0.6.3 - 2025-07-31

### Added
- Experimental support for VS Code for the Web (GitHub Codespaces, vscode.dev)

### Fixed
- #249: Bugs when giving twice in a row without reloading

## v0.6.2 - 2025-07-19

### Changed
- Replaced Node.js filesystem operations with VSCode FileSystem API for web compatibility
- Release on EVEN minor versions, pre-release on ODD minor versions
- Dev mode flag in settings

### Fixed
- #239: Holes in commented out code (v0.6.1)
- #240: "Next goal" doesn't move the view
- #241: Giving an expression with two question marks is broken 
- #242: No syntax highlighting until first edit 
- #243: Background highlighting does not reevaluate upon loading file with C-c C-l as it should 
- #245: Can't toggle Agda comments under markup comments in literate Agda files by [@ncfavier](https://github.com/ncfavier)
- #246: .lagda.{md,tex}: recognise Agda blocks under comments by [@ncfavier](https://github.com/ncfavier)
- Windows filepath normalization issues in Registry that caused test failures
- Mock Agda executable creation on Windows

## v0.6.1 - 2025-07-04

### Changed
- CI: Cache VS Code & NPM dependencies

### Added
- Better UI for managing connection/installation of Agda/ALS:
    - Display popup message on the result of the download lastest ALS request
    - Display and provide the latest ALS for download
    - Display connection targets in the download folder as installations
    - Display agda/als in PATH as installed targets

### Fixed
- #236: Refine keeps inserting new holes 
- Invalidate cache of ALS release manifest when it does not exist
- Settings `agdaMode.highlighting.IPC`

## v0.6.0 - 2025-06-23

### Changed
- New algorithm for adjusting token highlightings on document changes
- Source goal positions from highlighting information from Agda instead of parsing them with our crappy parser
- Revamped goal/hole management

### Added
- More testings for:
    - `agda-mode.next-goal`
    - `agda-mode.previous-goal`
    - `agda-mode.refine`
    - `agda-mode.helper-function-type`
    - `agda-mode.infer-type`
    - `agda-mode.context`
    - `agda-mode.goal-type`
    - `agda-mode.goal-type-and-context`
    - `agda-mode.goal-type-context-and-inferred-type`
    - `agda-mode.goal-type-context-and-checked-type`
    - `agda-mode.module-contents`
    - `agda-mode.why-in-scope`

### Fixed
- Highlighting & Go-to-definition
- #157: Nested holes are not highlighted properly
- #159: Holes spanning multiple lines are not handled (in literate files)
- #211: Nested comments confuse the parser
- #214: Too permissible hole matching in literate markdown files
- #222: How is the Agda Syntax implemented in agda-mode-vscode?
- #229: Refining a hole can modify other tokens containing the character '?'
- #230: Upgrade @datastructures-js/binary-search-tree to v5.3.2 by [@andy0130tw](https://github.com/andy0130tw)
- #231: Markdown code blocks without agda identifier by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #232: Revert "agda mandatory for md" by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #233: Error message `a.getOr(...).filter is not a function` when I load an Agda file
- #235: Fix character offset when jumping to error by [@ncfavier](https://github.com/ncfavier)

## v0.5.7 - 2025-05-15

### Fixed
- #180: agda-mode suppresses implicit markdown support from vscode by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #184: Workaround for "Deactivation of latex-input?" by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #225: Add idiom brackets to language configuration by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #226: Agda as an embedded language by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #227: Make spellcheck ignore package-lock.json by [@fredrik-bakke](https://github.com/fredrik-bakke)

## v0.5.6 - 2025-04-23

### Added
- #221: [ misc ] setup codespell workflow by [@dannypsnl](https://github.com/dannypsnl)

### Fixed
- #184: Deactivation of latex-input? #184
- #186: can't type into the normalize expression's text input  
- #144: Most of the times input field for any command does not work 
- #117: Allow numeric input to complete ambiguous keyboard shortcuts by [@vic0103520](https://github.com/vic0103520)
- #220: ALS expected behaviour?

### Removed
- Experimental option for ALS connection from the settings

## v0.5.5 - 2025-04-04

### Fixed
- #180: Highlighting breaks on pretty much any edit
- #204: Bad state after C-c C-s (solve)

## v0.5.4 - 2025-03-19

### Added
- New UI for switching between Agda/ALS installations
- New UI for downloading prebuilt ALS from GitHub
- Testings for Agda/ALS connection on all supported platforms

### Changed 
- Drop support for connecting with ALS through TCP temporarily

### Fixed
- #217: Add Forester language support by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #212: [ fix ] update Interval format for upcoming 2.8.0 by [@ncfavier](https://github.com/ncfavier)
- #210: [ fix ] Don't add padding to goal brackets by [@ncfavier](https://github.com/ncfavier)
- #209: agda-mode should work offline
- #208: Basic lagda.typ support by [@mzhang28](https://github.com/mzhang28)
- #206: Update README.md to reflect the changes made in bea7cbe by [@tsung-ju](https://github.com/tsung-ju)
- #200: Fix year in CHANGELOG.md by [@fredrik-bakke](https://github.com/fredrik-bakke)

## v0.5.1 - 2024-11-28

### Fixed
- #202: Pressing Enter in Compute normal form input field opens the current file in another tab every time
- #200: Fix year in CHANGELOG.md by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #199: Fix '\n' in panel and refinement output by [@jiangsy](https://github.com/jiangsy)
- #198: Address several warnings during build by [@jiangsy](https://github.com/jiangsy)
- #197: When reopening a folder, the panel created by Agda-mode is restored as an empty window #197
- #178: \n has started appearing in messages #178 by [@jiangsy](https://github.com/jiangsy)
- #158: C-c C-s and C-c C-a inserts \n instead of newlines by [@jiangsy](https://github.com/jiangsy)

### Changed 
- Deprecated the legacy ReScript Belt & JS modules
- CI: Speedup and reduce cache size by caching Agda artefacts instead of the whole build directory
- CI: Add Agda-2.6.3 to the mix

## v0.5.0 - 2024-11-13

### Fixed
- #196: Improve the logic related to buffer's font size adjustment by [@jiangsy](https://github.com/jiangsy)
- #195: Remove all usage of deprecated api @bs.send.pipe by [@jiangsy](https://github.com/jiangsy)
- #191: Add more detailed splitting command description by [@ChAoSUnItY](https://github.com/ChAoSUnItY)
- #181: Use multi-chord shortcuts to match Emacs #181
- #169: Custom Agda buffer font size in the extension's setting by [@vic0103520](https://github.com/vic0103520)
- #47: Ctrl-X doesn't work as cut with agda-mode

### Changed
- Upgrade ReScript to v11
- Deprecated "reason-promise" in favor of the new async/await syntax in ReScript
- CI overhaul: allow testings be be conducted on all major platforms (Windows, macOS, Ubuntu) and on multiple versions of Agda
- All keybindings of commands are the same as the ones in Emacs

### Added
- More testings for some of the commands

## v0.4.7 - 2023-12-16

### Changed
- Fetch the latest release of Agda Language Server from GitHub

### Fixed
- #172: "Connection Error: Unable to find Agda Language Server" Error downloading language server?
- #176: Many Unicode input sequences no longer work by [@szumixie](https://github.com/szumixie)
- #177: Update `asset/keymap.js` by [@szumixie](https://github.com/szumixie)

## v0.4.6 - 2023-12-09

### Fixed
- Remove `rescript-nodejs` from dependencies to fix the polyfill issue

## v0.4.5 - 2023-12-09

### Changed
- #126: Update language-server-mule to 0.2.4 (Fixes LSP) by [@jul1u5](https://github.com/jul1u5)
- Replaced [@glennsl/bs-json](https://github.com/glennsl/bs-json) with [@glennsl/rescript-json-combinators](rescript-json-combinators)

### Fixed
- #173: `C-c C-r` results in wrong character when applied to character outside of BMP
- #175: Refining a goal having `\` (instead of `λ`) results in an Internal Parse Error
- #125: Modal bindings are not shown in the goal context
- #171: Update `asset/keymap.js` to the latest
- #159: Holes spanning multiple lines are not handled
- Restore highlighting after tokens have been moved around

## v0.4.3 - 2023-12-03

### Changed
- Some adjustments to the UI
- Update ReScript to v10.1.4
- Update language-server-mule to v0.3.0

### Fixed
- Remove unnecessary escape characters from regular expressions & string literal
- Better parsing of display info from Agda EmacsTop

## v0.4.2 - 2023-11-20

### Changed

- #167: Make the font size of Agda buffer the same as editors
- #166: Improve debug buffer: Not printing modules checked and verbosity now

## v0.4.1 - 2023-09-04

### Changed

- #161: Compact UI by [@fredrik-bakke](https://github.com/fredrik-bakke)

### Added

- #163: Define auto indentation rules by [@fredrik-bakke](https://github.com/fredrik-bakke)
- #151: Update language configuration by [@fredrik-bakke](https://github.com/fredrik-bakke)

### Fixed

- #155: Re #79: Disable activating input method inside the search box by [@vic0103520](https://github.com/vic0103520)
- #154: Fix issue #76: Input method is reactivated after entering a backslash… by [@vic0103520](https://github.com/vic0103520)
- #153: Fix issue #117: Allow numeric input to complete ambiguous key bindings by [@vic0103520](https://github.com/vic0103520)

## v0.4.0 - 2023-08-02

The version number v0.4.0 was bumped by accident.
This version is identical to v0.3.13 (except the CHANGELOG and the metadata).

## v0.3.13 - 2023-08-02

### Fixed

- #148: Fix issue #124 by [@lawcho](https://github.com/lawcho)

## v0.3.12 - 2023-05-23

### Added

- #123: Added logo by [@Trebor-Huang](https://github.com/Trebor-Huang)

### Fixed

- #140: Refactor conditions to enable shortcuts [@pimotte](https://github.com/pimotte)
- #121: add lagda.md highlight support by [@choukh](https://github.com/choukh)
- #118: Syntax highlighting for COMPILE and FOREIGN pragmas by [@KislyjKisel](https://github.com/KislyjKisel)

## v0.3.11 - 2022-08-11

### Fixed

- #112: Don't store the agda path in the config by [@ncfavier](https://github.com/ncfavier).
- #114: Fix typos of 'Shortcuts' in documentation by [@pragma-](https://github.com/pragma-).
- #115: [ fix ] "go to definition" on Windows by [@mz71](https://github.com/mz71).

## v0.3.10 - 2022-08-06

### Fixed

- #105: Case Split not working by [@stepchowfun](https://github.com/stepchowfun).
- #109: Remove "machine-overridable" scope from some settings by [@kzvi](https://github.com/kzvi).

## v0.3.9 - 2022-05-05 

### Fixed

- #88: Connection error when requesting the list of goals

## v0.3.8 - 2022-05-02 

### Fixed

- #94: Error: AbstractContextKeyService has been disposed

### Added

- #100: Jump to the middle of goals by [@ncfavier](https://github.com/ncfavier)
- #101: Use user-specified font family by [@plt-amy](https://github.com/plt-amy)

## v0.3.7 - 2021-12-21

### Fixed

- #75: Connection Error: Internal Parse Error
- #81: Command '..' not found
- #82: Panel reloading on multiple commands
- #84: Can't type into the input prompts

## v0.3.6 - 2021-10-29

### Fixed

- #74: Case split not working

## v0.3.5 - 2021-10-25

### Changed

- Save after triggering editor change event for applying highlighting

### Fixed

- Include environment variables when using cached ALS binary

## v0.3.4 - 2021-10-22

### Added

- Allow user to suuply command-line options to both Agda & ALS 
- #72: Feature request: Toggle display of irrelevant arguments

### Fixed

- #73: Prevent Linux distro other than Ubuntu from downloading prebuilt ALS
- #71: Prefer locally installed language server binary over bundled als
- #70: syntax highlighting not working for block comment {- -}

## v0.3.2 - 2021-09-27

### Added

- Option for disabling the Unicode input method 

### Change

- Make Semantic Highlighting (theme colors) the default

### Fixed

- Weird CSS spacing problem when rendering ALS stuff

## v0.3.0 - 2021-09-26

### Added

- Syntax highlighting with theme colors!

### Fixed

- #67: Version changing doesn't seem to work
- #34: Links don't work in the error messages
- #23: Allow to change highlighting colors?
- #19: Highlight stuff using theme colors

## v0.2.18 - 2021-08-30

### Added

- Check and download prebuilt Agda Language Server from GitHub when available

## v0.2.17 - 2021-08-17

### Fixed

- #63: Agda debug does not show up

## v0.2.16 - 2021-08-13

### Added

- #61: `C-u C-x =` command not working

### Changed

- Append instead of flush when displaying RunningInfo

## v0.2.15 - 2021-08-08

### Changed

- Remove dev mode and allow LSP connection via TCP in prod. 

### Fixed

- #60: do not use ctrl+u with terminal focus by [@cspollard](https://github.com/cspollard).

## v0.2.14 - 2021-05-28

### Changed

- Better error message when Agda gets mad

### Fixed

- Reset connection after Agda went mad

## v0.2.13 - 2021-05-27

### Fixed

- #59: After upgraded to 0.2.12, Agda-mode is refuse to load Agda files by C-c C-l
- #57: Option to add command-line flags to agda executable 

## v0.2.12 - 2021-05-26

### Fixed

- #58: Unicode input not triggered on backslash with modifiers 
- #57: Option to add command-line flags to agda executable 
- #56: No "hole" created when theorem contains `--`
- #55: `\asterisk` results in '⁎' but no further options

## v0.2.11 - 2021-03-26

### Added

- #52: Enhancement: Move cursor to first new hole after case split/refine 

### Fixed

- #53: Stuck when the Agda path is wrong 
- #50: Cannot auto focus on the input box 
- View not refreshed when switching between loaded files

## v0.2.10 - 2021-03-25

### Added

- Bracket matching and folding (LSP)
- Lets expressions indent when wrapped (LSP)

## v0.2.9 - 2021-03-14

### Added

- Display connection status on the top right of the panel.

### Fixed

- Goal index prefix "?" went missing.

## v0.2.8 - 2021-03-03

### Added

- Preliminarily support for [Agda Language Server](https://github.com/banacorn/agda-language-server).

### Fixed

- #49: Case split ignores variables when hole has too few spaces
- #47: Ctrl-X doesn't work as cut with agda-mode 
- #45: Cannot copy text from the Agda window
- #44: Goto definition won't work on Windows
- #42: ^C ^{space} chord not working

## v0.2.7 - 2021-01-17

### Fixed

- #43: Load not working after upgrading to v0.2.4

## v0.2.4 - 2021-01-13

### Added

- #39: Switch to different versions of Agda

### Fixed

- #7: Syntax highlighting not working after "wide" symbols in UTF-16
- #41: Split cases without type the variable name, namely just hit the enter key cannot work at the first hit
- #38: can one move the compilation tabs to the right? 

## v0.2.3 - 2020-12-23

### Fixed

- #30: Some input method related issue

### Changed

- Refactor and fortify the unicode symbol input method
- Refactor and remove task queues  

## v0.2.2 - 2020-11-23

### Fixed

- Broken VS Code binding

## v0.2.1 - 2020-11-23

### Fixed

- #33: Syntax highlighting broken on vscode
- #31: Prompt input box too small
- #26: need to reload agda files when navigating back
- #24: single line comment will cause other line turns to grey

## v0.2.0 - 2020-10-08

### Added

- #22: Go to definition! 

### Changed

- QoL UI updates

### Removed

- Prank for [FLOLAC](https://flolac.iis.sinica.edu.tw/)

## v0.1.16 - 2020-09-25

### Change

- Nailed the performance problem of syntax highlighting

## v0.1.15 - 2020-08-31

### Change

- Drastically improve the performance of syntax highlighting

## v0.1.14 - 2020-08-28

### Change

- Improve the performance of highlighting

## v0.1.13 - 2020-08-20

### Change

- Prevent cursor from moving when inside in a goal

## v0.1.12 - 2020-08-18

### Change

- Improve the performance of highlighting

## v0.1.11 - 2020-08-18

### Change

- Highlight stuff only after displaying goals 

## v0.1.10 - 2020-08-17

### Fixed

- Typo when parsing annotations regarding unsolvedmetas

## v0.1.9 - 2020-08-16

### Fixed

- #21: Cut, copy, and paste not working on Windows and Linux

## v0.1.8 - 2020-08-16

### Added

- Prank for FLOLAC

### Fixed

- #20: Failed to display computed normal forms

## v0.1.7 - 2020-08-11

### Change

- Panel view overhaul

### Fixed

- #18: Spaces are not allowed in the path of Agda

## v0.1.6 - 2020-07-27

### Added

- Unicode input method in the input prompt!

### Fixed

- #2: Unicode input not working in the input prompt

## v0.1.5 - 2020-07-27

### Fixed

- #17: Panel cannot display anything

## v0.1.4 - 2020-07-27

### Fixed

- #16: Case split fails in a pattern lambda

### Change

- Input method can be activated by hitting "\" without having to load the Agda file first
- Input method can be deactivated by hitting "escape"

## v0.1.3 - 2020-07-22

### Change

- Restore the cursor position after messing with the holes 

## v0.1.2 - 2020-07-20

### Fixed

- #15: No interaction in lagda.rst files

## v0.1.1 - 2020-07-17

### Fixed

- #10: Casing on variable in lambda produces invalid program text
- #13: Arrow keys don't work after typing backslash

## v0.1.0 - 2020-07-14

### Added

- Command for `agda-mode:restart`.

### Changed

- Improved command titles by [@jonaprieto](https://github.com/jonaprieto).
- Allow more types of files to be loaded by [@jonaprieto](https://github.com/jonaprieto).

### Fixed

- Weird behaviour after switching between tabs.

## v0.0.11 - 2020-07-10

Can't really remember what happened before this, but thanks for the pull requests from [@EdNutting](https://github.com/EdNutting).

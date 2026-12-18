# PLAN — LatticeWM (work top to bottom, one issue per worker session)

Worker loop: take the top unchecked item only, fix it with its resolving test, commit,
check the box, stop.

Phases run **foundations → safety → correctness → quality → features** (see
`AI_ISSUE_ROUTING.md`).  Inside a phase, items are clustered by the subsystem a fix
touches; inside a cluster, what unblocks others or does the most damage while it waits
comes first.  `triage.csv` carries the per-issue D/R scores and risk note.

## Clusters at a glance, top to bottom

1. **Foundations** (Phase 1) — what makes `make check` red, flaky, or write where it should not.
2. **Runtime and protocol** (Phase 2, safety) — dropped requests, refused sessions, tree invariants, display.
3. **Extension lifecycle** (Phase 3, correctness) — the enable/disable contract and `lattice` enable/disable.
4. **Lattice layout and keymap** (Phase 3, correctness) — nested splits, focus semantics, stolen core keys.
5. **Quality** (Phase 4) — missing fences, replay coverage, and the gesture check matrix.
6. **Features** (Phase 5) — the one open user-visible enhancement.

## Phase 1 — Foundations (build, gates, harness)

Order: the red `main` first; then the gate that fails only on a cold cache; then the
suite writing to the developer's real state and the intermittently red integration check.

### Build and gates
- [x] #166 `main` is red: `doc/BARE-METAL-TESTING.org` is in no gate 12 document list, and every CI job dies at that gate.  The fix is `ebaeddf` on `fences/computed-populations`; finish by merging that branch (or cherry-picking the classification and its triage rows) so gate 12 passes on `main`.
- [x] #173 gate 1 is red on a cold FASL cache and green on the next run: six `ON-PACKAGE-VARIANCE` warnings from compile-then-load are treated as fatal only when the cache is cold.  Decide between extending gate 1's benign set with a written reason and loading each package once per image; resolving test is a unit check over gate 1's classifier (variance message benign, genuine undefined reference fatal) or a cache-cold build target.  (Gate 1's classifier is now a function in `tools/warnings.lisp`: redefinition and package variance are benign with the compile-then-load reason written down, everything else stays fatal; `tests/test-warnings.lisp` hands it one of each.)

### Suite hygiene
- [x] #174 `make test` writes into the real `~/.local/state/latticewm`: the log grows by 25 889 bytes with the suite's output and `scratchpad-claims.lisp` is rewritten.  Redirect `XDG_STATE_HOME` and the log path at the top of `tools/test.lisp`, as `tools/integration.lisp` already does; resolving test compares the ambient state directory's mtimes before and after the suite.  (`tools/test.lisp` redirects `XDG_STATE_HOME` to `/tmp/latticewm-test-<pid>/` before loading any system, snapshots the ambient state directory before the redirect, and fails the run if any file there appeared, changed size/mtime or was deleted.)
- [x] #175 the integration deck check `one look captured 1 picture` fails intermittently, counting 2 in about a quarter of runs.  Diagnose whether the capture cache key or the shared frame is wrong; resolving test repeats the same look N times in one session and requires exactly N captures.  (Cause: `R:CAPTURE-WINDOW` round-trips, and a deck paint dispatched inside that round trip asked for the same window before the first capture stored it, so the ask missed the cache and captured again.  `*pictures*` now carries a `:pending` marker for the window being captured; the unit test drives a re-entrant ask and the integration check repeats a look 5 times.)

## Phase 2 — Safety (runtime and protocol)

Order: dropped requests and a managed-nothing session first, then silent tree
corruption, then stranded display states, then the bare-metal umbrella whose symptoms
overlap them.

- [x] #155 two requests are sent outside their river sequence — overlay `set_position` and `inform_unmaximized` — so `best-effort` drops them.  Defer both through `defer-to-manage`; integration test fails if either warning is logged.  (Likely the cause of the stuck overlay lines and missing empty-pane hint in #158.)  (Overlay node position and render order now go through `defer-to-render`, drained inside render sequences; maximize/unmaximize answers go through `defer-to-manage`.  The integration harness records every :WARN/:ERROR and a new section fails if any request was refused for sequence order; the drag path drives both.)
- [x] #171 `river_window_manager_v1::unavailable` is never handled: a second LatticeWM on one display runs on and says nothing while managing nothing.  Handle `:unavailable`, log a `:WARN` naming it and end the session with a distinct cause; integration test binds the manager twice and requires the warning or an exit.  (`handle-manager-event` is factored out of the proxy hook; `:unavailable` logs a warning and ends the session with cause `:unavailable`, and `START` returns before startup hooks when it arrives during the first round trip.  Gate 8's ignore-reason entry is gone; `tests/test-session.lisp` drives it.)
- [x] #163 dragging a window onto another cell left the same river window in two leaves.  Add the tree invariant (a window appears in at most one leaf) and run it in tests and at `:debug` after mutations; fix the float/dock path so the source leaf is removed before the target insert; integration drag test asserts it appears once.  (`start-pointer-op` now floats through `float-away-from-tree`, which takes the leaf out; `unfloat-window` re-creates a vacant sparse-container cell for its home.  `c:duplicate-windows` and `r:check-window-uniqueness` are the invariant, run in the unit tests and at `:debug` before each relayout; the integration drag test and the sequences expectation are updated.)
- [x] #162 zooming out while a window is fullscreen leaves it drawn under the plane and unreachable.  Decide the precedence (recommended: a viewport change exits fullscreen first) and test that after fullscreen + zoom-out no window is fullscreen and its rect is its cell's rect.  (The ruling is that a viewport change exits fullscreen first: `set-zoom`, `ensure-visible`, pan, zoom-to and zoom-fit call `leave-fullscreen-for-viewport-change`.  Unit and integration tests assert no window stays fullscreen and its rect is its cell's.)
- [x] #178 `default-seat` signals `NO-APPLICABLE-METHOD` when `*server*` is `NIL` because the fallback calls `(server-seats *server*)` unguarded.  Decide the answer — `NIL` (matching the guard on the line above) or a named condition — and add the unit check on `default-seat`/`seat-key` with `*server*` bound to `NIL`.  (The chosen answer is `NIL`: `default-seat` guards the whole body on `*server*`, so a headless world answers `NIL` from `default-seat`, `primary-seat` and `seat-key`.)
- [x] #159 input devices are announced with empty names on bare metal, so the log and per-device rules cannot identify them.  Fix the name-event handling/order (or fall back to the identifier/type); test that a device's name is set once its name event is processed.  (Devices now announce on river's `:done`, after name and type have arrived; a pre-v2 manager falls back to announcing at attach.  The gate 8 ignore reason for `:done` is gone; `tests/test-devices.lisp` drives name, type and done.)
- [ ] #158 the bare-metal display umbrella: a pane draws black, fullscreen leaves other panes as lines that take focus, stuck lines remain where an empty pane was, the empty-pane hint is missing, click-to-focus is intermittent.  Reproduce each nested with `--log-level debug` and river's view of the rects; file every reproduction as its own issue with a test, and close this one when each is fixed or filed.  (After #155 and #162, whose fixes overlap these symptoms.)

## Phase 3 — Correctness (extension lifecycle and lattice layout)

Order: the extension contract first, because #168's gate and `lattice:disable` depend on
it; then the layout and keymap cluster, where #154 decides the layout #153 restores into.

### Extension lifecycle and composition
- [ ] #165 seven extensions can only be loaded, never enabled or disabled (buffers, declared-sessions, grid, kbd-overview, scrolling-columns, session-dump, transient-rules).  Give each `enable`/`disable`/`enabled-p`, make loading invisible until `enable`, and test the enable/disable round trip and double enable; this clears their gate 25 expected-failure entries.
- [ ] #156 `floating-only` replaces the policy's class instead of composing, so disabling out of order brings master-stack back; restore must remove only the mixin.  Make it a mixin like the others and add a regression test covering both disable orders.
- [ ] #170 `launcher` does not export `enable`/`disable`, has no `enabled-p`, and its `disable` discards `*extra-sources*` for good; the lattice also has no `enabled-p`.  Fix the exports, keep the sources across disable/enable, add `enabled-p` to both; gate 25 must pass for both and their entries leave `*contract-expected*`.
- [ ] #169 after `lattice:disable`, directional `focus` signals because the grid stays in the tree and the conventional policy has no `step-address` for it.  Make the disabled plane inert rather than broken (default method or wrapper) so focus is a no-op with no backtrace; resolving test is enable, disable, motion in four directions with no signal.
- [ ] #157 `lattice:enable`'s `:cols` and `:rows` are silently ignored when a saved layout restores the grids (an 8x6 viewport wins over `1x1`).  Decide whether the arguments win or apply only to new planes, document it, and test restoring an 8x6 plane then enabling with 1x1 against the documented answer.

### Lattice layout and keymap
- [ ] #164 `master-stack` applies itself to every nested split, turning a cell with an old split into a spiral rather than one master and one stack.  Decide flattening the cell's leaves in order for drawing and/or sending new windows to the cell's top-level split; test that exactly one rect is the master and all others share one stack column, and that disabling gives the original tree back.
- [ ] #154 focus within a cell and focus between cells are one gesture that walks into empty space.  Adopt the chosen key layout (Super+HJKL within the cell stopping at its edge; Alt+Super+HJKL next occupied cell skipping empty ones; Ctrl+Super resize; Shift+Ctrl+Super pan; Alt+Shift+Super swap), record the DESIGN ruling, and test that an in-cell step at the edge changes nothing and a next-occupied step skips empty cells.  (Before #153 — this decides the layout #153 restores.)
- [ ] #153 `lattice:enable` installs keys over core bindings, taking Ctrl+Super resize (no resize key while the lattice is on), Shift+Ctrl+Super send-to-output, Shift+Super+t jump-to-tag and Super+minus scratchpad-toggle.  After #154's layout, restore every displaced core command to a key and test that every core-bound command is still reachable after `lattice:enable`.

## Phase 4 — Quality (fences and coverage)

Order: gate cleanup that depends on the extension fixes, then the missing session fence,
then the two gesture-coverage records.

- [ ] #168 gate 25 exists (`1d2f71d`) but passes only by carrying known failures keyed to #165 and #170.  Finish by emptying `*contract-expected*` once those land, and extend the same shape to commands: every command has a keybinding or a deliberate `:no-key` and appears in the log.  (Depends on #165 and #170.)
- [ ] #172 replaying a real recorded session (`wm-*.log` plus the layout snapshot written beside it) is not checked against the state it ended in.  Add an `--expect` mode comparing window set, cursor path and per-window rectangles; decide the snapshot format, the checked-in fixture (or documented path), and what happens when the snapshot's policy class is absent; lives in the integration tier and skips with a reason when river is absent.
- [ ] #176 the pointer glue's proxy half and the touch-gesture arrival have no standalone fence.  The pointer half is covered by `tools/integration.lisp:2083` but that fact is only a comment — record it in `tests/test-pointer.lisp`'s header; the gesture arrival is covered by nothing here and is resolved with #177.
- [ ] #177 the pinned river (0.4.6) cannot serve `river_touch_gestures_v1`, so the gesture path is planned, reported and untested end to end.  Add a compositor >= 0.5.0 to the check matrix (CI job or documented shell) and turn the six integration gesture skips into checks asserting the configured command ran.

## Phase 5 — Features

- [ ] #161 the zoomed-out lattice, map and preview show only program names, so a cell's contents are invisible.  Draw each window's thumbnail when the thumbnails and capture modules are loaded and fall back to name-only boxes when it is off; decide whether the lattice takes a soft dependency or the module hooks into lattice drawing.

## Done (record, kept short)

All issues below #153 are closed.  That work — modules #1–#41/#96/#97 and their
extensions, the 0.3.0 release mirrors (#42–#83, with #42–#62 the duplicate mirror side),
the Phase 0 debt (#116–#124), runtime safety fixes, and the lattice/undo/overlay
correctness fixes — is recorded in `CHANGELOG.md`, the commit log, and `git log -- PLAN.md`.
No duplicate-mirror batch is open.

The 2026-12-07 bare-metal session produced #153–#166 and #168; its method and remaining
manual checklist live in `doc/BARE-METAL-TESTING.org`.

## Routing rule for new issues

Any AI opening an issue here MUST place safety/runtime items in Phase 2, correctness
items in Phase 3, quality/test items in Phase 4 and modules or features in Phase 5, in
dependency position within the right cluster — never a feature above an unfixed safety
or correctness item.  Mirror-duplicates go in a SKIP note with the evidence, not one line
per mirror.  Every open checklist line's issue number must be in `triage.csv` (gate 12).
See `AI_ISSUE_ROUTING.md`.

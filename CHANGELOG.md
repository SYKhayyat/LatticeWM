# Changelog

All notable changes to LatticeWM.

The version lives in one file, [`VERSION`](VERSION). Both `.asd` files read it
with ASDF's `:read-file-line`, `flake.nix` reads it with `builtins.match`, and
gate 19 holds the man pages and this file to the same number — this file since
0.2.0, when it turned out that the sentence you are reading had been describing
a check nobody had written. Nothing else may hold a copy: that is what four
disagreeing copies and a git tag matching none of them bought the last time.

## Releasing

There is a procedure now, because "the one act it has no machinery for is
handing a version to somebody else" was true and is the thing a project has to
be able to do before anyone else can depend on it.

1. Edit `VERSION`. That is the whole of the version bump.
2. Move the entries below out of *Unreleased* into a new heading.
3. `make check` — all of it, including the install.
4. `make dist` — writes `dist/latticewm-<version>.tar.gz` from the git index,
   and refuses if the tree is dirty or if a tag for this version already
   exists and does not point at HEAD.
5. `git tag -a v<version>` — the `v` and the *whole* version, so `v0.1.0` and
   not `v0.1`. `make dist` checks this.

## Unreleased

The launcher extension now meets the rest of its issue. `launcher:enable`
binds `Super+r` (or `launcher:*key*`) to the launcher when that key is free in
the global keymap, so one key opens the prompt with no configuration, and
`disable` removes exactly the binding it added without touching a key the user
already owns. `fuzzy-score` and `rank-records` are documented generic functions
that can be replaced with methods. Optional frecency is available behind
`launcher:*frecency*`: successful runs are counted in
`$XDG_STATE_HOME/latticewm/launcher-frecency.sexp` (falling back to
`~/.local/state/`) and add `*frecency-weight*` points per use when ranking; it
is off by default.
DESIGN D14's two plane spawn placements now exist, on the existing
`spawn-target` seam.  `*spawn-mode*` accepts `(:next-to :direction)` — the
cell adjacent to the focused one — and `(:outer-edge :direction)` — the cell
just outside the occupied region, aligned with the cursor's row or column;
a bare keyword means `:right`.  The lattice extension answers both with a
`spawn-target` method specialised on `lattice-mixin`, so the conventional
`:split`, `:fill-first` and `:stack` answers, the `target-here` latch and the
empty-pane rule all keep working; the two modes also ship as the one-shot
commands `spawn-next-to` and `spawn-outer-edge`.  `lattice/cell-step` moved
from `lattice/commands.lisp` to `lattice/grid.lisp` so the placement and the
motion commands share it.
Hold-to-peek and hold-to-show coordinates, wired through river's
`modifiers_watch` request. Holding the modifier (`Super` by default, held
through `*modifier*`) opens a glance over the session: the whole-plane map when
there is more than one cell to see, or the coordinate overlay when the plane is
a single cell (D5's hold-to-show key at 1x1). Releasing restores exactly what
was there before — the viewport is never touched. A bound key pressed during
the hold dismisses the glance first and still runs its own command, so Super
chords are not swallowed. The runtime gains two policy generics,
`watched-modifiers` and `modifiers-changed`, and sends
`river_xkb_bindings_seat_v1.modifiers_watch` inside the manage sequence; the
shipped policy watches nothing, so a session without the lattice sees no
change.

Documentation-versus-code fixes, with three small code changes that make the
documented behaviour true.  The auto-respawn package now answers to
the nickname `ar` the README promises (#248), and declared-sessions registers
its load command under `load-session` rather than the internal
`load-session-command` name the README does not mention (#249).  `idle-lock`
sorts `*idle-steps*` by threshold in `tick`, so the ascending firing order its
README and docstring promise holds for an unsorted list too (#250).  The
keyboard-macros README, package docstring and system description show valid
`Super+x` submap bindings and targets with the command name at the right
level (#251).  The README now names `raise-float` (#253), `with` and `close`
(#254) for its M-x examples, and transient-rules' README names the registered
`clear-transient-rules` command (#255).  The `*window-rules*` reference and
the documents generated from it list `:snap` and `:pin` alongside the other
already-implemented override keys (#257).  The transient-rules README now
says that `disable` disarms waiting rules rather than claiming they survive
across disable/enable (#256).

Setting `*modifier*` in `init.lisp` now moves the default keymap: the generated
defaults are regenerated after the configuration file is loaded, on
`reload-config`, and for `--list-keys`, and the old generated bindings are
taken off the previous modifier.  Bindings the user or an extension made are
never removed or overridden by the defaults (#252).

Five core-tree and layout fixes.  Inserting a workspace with `new-workspace`
in the middle of the stack now shifts every output's `:workspace` prop and
every `*workspace-pins*` entry that pointed past the insertion, so the other
screen keeps displaying the same workspace instead of jumping to the new one
(or trading its old workspace away) and a pin still names its workspace
(#243).  `remove-pane` on the only pane of a workspace empties that workspace
in place rather than deleting it from the workspace stack and renumbering
later ones (#244), and on an occupied pane it closes the window through the
ordinary close path before removing the leaf instead of leaving the window
unplaced and unreachable (#245).  Restoring a minimized window now shows its
home workspace on the output through `show-workspace-on`, so `restore-last`,
`restore-all` and `restore-app` no longer leave the restored window and the
keyboard focus on a workspace no output displays (#246).  Sending the only pane
of a workspace to another workspace (including batches) works instead of being
a silent no-op: the source workspace survives as an empty pane and the window
arrives on the target (#247).

Four IPC, completion and configuration fixes.  Argument prompts whose
`:candidates` form returned a function (`:output`, `:app-id`,
`:scratchpad-with-claim`, launcher's `:launcher-entry` and tabs' `:live-app-id`)
offered no completions at all: `read-arguments` stored the function and
`completion-list` called it with one argument where the thunk was
zero-argument, and the resulting error was swallowed into an empty list.  All
of those candidate forms now evaluate to candidate lists, and
`define-argument-type` documents that contract.  `latticewm --eval` refuses a
form containing a newline or return before writing anything, because
`write-line` split it into several protocol lines and the server evaluated the
inner complete lines while the client reported the form as failed and
desynchronised later replies.  `--log-level NONE` (and the other accepted
spellings) now maps case-insensitively, so it really silences logging instead
of interning `:NONE` and falling back to the info threshold.
`with-window` rebinds its focus override around the command run inside the
argument-prompt callback, so a command that takes an argument acts on the
named window after the prompt's dynamic binding has unwound.

Four window-runtime fixes.  Closing a focused floating window now clears every
seat's focused-float slot for a float that is no longer on the world's float
list (#207), so the real tiled focus is no longer drawn as a cursor pane and
empty-pane spawn works again.  A fullscreen request made while there is no
output to send it to is no longer recorded in the diff table as sent (#208), so
it is retried when an output returns.  A policy error in `on-window-open` puts
the window back in the arrival list and asks for another manage sequence (#209)
instead of stranding it forever.  Restoring a minimized floating window clears
only its minimized/scratchpad facts and does not add a second tree leaf (#213),
so the emitter no longer places the same window as both a tile and a float.

Three output-registration bugs (#210, #211, #212).  An output whose facts did
not all arrive is re-queued for another manage sequence by
`announce-new-outputs` itself instead of waiting for an unrelated keystroke,
so a monitor whose name never arrives reaches the attempt cap and its warning
(#210).  `:output-added` no longer accepts the default 1920x1080 placeholder
rectangle as a reported size: the `:dimensions` and `:position` handlers record
that river actually sent them, and knowability requires both (#211).  And
`detach-output` removes an unplugged monitor from its shared-workspace group
and re-leads or dissolves the survivors, so the remaining screen keeps a live
leader and its layout rectangle is recomputed without the dead output (#212).

Floating (or minimizing, closing or tidying away) the last window on a plane
no longer moves the viewport home to (0,0) under a fullscreen window.  The
plane's `simplify-node` used to put the fresh empty pane at (0,0) *and reset
the viewport origin there*, so a plane the user had panned to (-1,-1) jumped
back to the origin when its last cell emptied; the nightly sequences run
(seed 2609243618, seq-174) caught a fullscreen window left fullscreen across
that jump, breaking the fullscreen-through-zoom rule (#162).  The fresh pane
now goes at the viewport's own origin and the camera stays where the user put
it, which also keeps D18's ruling that nothing moves the viewport except the
user; floating a fullscreen window still keeps it fullscreen, since fullscreen
is a second axis.  `tests/test-lattice.lisp` reproduces the sequence as a
regression test.

`make sequences` no longer waits on a client to obey a close request.  Its
`reset-session` asked every window to close and then waited fifteen seconds
for `foot` to go; river's own description of `close` says a window may ignore
the request or answer it late, so on a loaded runner one did and the nightly
stopped with `1 window would not close`.  The reset now goes through
`close-all-windows` (tools/integration.lisp), which sends the same request and
then terminates by pid (river's `unreliable_pid`, exact for the harness's own
clients) any client still there, TERM first and KILL for a process that will
not read it; what is waited on after that is only the window manager
forgetting the window.  The integration suite gained a section that stops a
client with SIGSTOP, so the late client is deterministic, and requires the
reset to end it.

That reset's termination step was itself a no-op, and the nightly still
stopped with `1 window would not close' (seed 2163284872, sequence 28):
`close-all-windows` called `sb-posix:kill` with the keywords `:sigterm` and
`:sigkill`, which takes the integer signals `sb-posix:sigterm` /
`sb-posix:sigkill`.  Every call signalled a type error that `ignore-errors`
swallowed (the compiler warned about it: `(MEMBER :SIGKILL)` against
`(SIGNED-BYTE 32)`), so no client was ever terminated and the reset sat out
its whole grace and patience before failing.  The call now passes the real
signals, and the same correction is made to the SIGSTOP the new integration
section uses to make the late client deterministic.  `close-all-windows`
also no longer calls the session tool's `window-total`, which does not exist
in the integration suite that shares the fixture; it counts `all-windows`
itself, and `wm` is declared before the earlier caller.

An `:overlay` journal entry's `:MS` now measures the whole frame: from when
`ensure-overlay` hands out the canvas, through the drawer's work, to the commit.
It used to start inside `overlay-commit`, so a help screen that spent 136 ms
laying out and drawing its text was recorded as 0.0 ms while the render
sequence around it showed the real cost (#203).

Two integration flakes fixed at the root, and one real race behind them.
`mark-dirty` called from a thread other than the window manager's (the harness's
`settle` does) read `*sequence*` and set `SERVER-DIRTY` in place; caught between
sequences it skipped the manage request and left a dirty flag nobody would ask
about, so the caller waited for a relayout that never came.  It now queues
itself onto the window manager thread the way `request-manage` does.  The echo
test asserted buffer parity across a `settle` that may itself cause another
relayout (two draws starting at A correctly end at A); it now records every
committed buffer and asserts no commit reuses the one on screen.  The
fullscreen check compared a rect captured before a toggle with one after --
two moments either side of the client's asynchronous answer to
`propose_dimensions`; it now asks the layout where the window belongs and
compares with the model.  The overlay close check polls for disarming like the
arm checks beside it.

`(screen-probe)` checks the pixels of our own surfaces against their op logs:
replay the log onto a blank buffer and compare checksums (T, NIL, or
`:UNSUPPORTED` for a blit).  `(screen-diff before after)` names what changed
between two `screen-state` snapshots.  `tools/session-check.py` runs the
Session 1 key steps through the virtual keyboard with `screen-state`,
`screen-text`, `screen-probe` and `journal` assertions between them (its first
chord is a focus gate that stops before any other key can land in the host
desktop; `--no-keys` runs the model-only checks);
`tools/sequences.lisp` gained a `:damage-fault` rule so random command sequences
check damage coverage too.  `tools/uinput-drive.py` passes the legacy
`UI_SET_EVBIT`/`UI_SET_KEYBIT` ints by value through libc's ioctl (a python
fcntl buffer pointer was refused with EINVAL); `session-check` has
`--avoid-host-shortcuts` for a session nested in a desktop that reserves some
of the same Meta chords, and its first chord is a focus gate.  `lattice-nested`
gives each nested run its own `XDG_STATE_HOME` beside its logs, so a nested
test can no longer save its trial layout over the real session's state.

A flight recorder for the live session.  `(journal)` returns a bounded ring of
what happened, newest first: one entry per command (source, cursor before and
after, milliseconds), one per manage and render sequence, one per overlay
commit (damage size and painted ops), and an `:invariant` entry written only
when one of the core rules breaks after an action — the same rules
`tools/sequences.lisp` checks after every step in CI (one leaf per window,
every window placed/floating/minimized, the cursor names a leaf) plus any new
damage fault.  `(journal-clear)` starts from empty before one step.  All of it
is readable over the control socket; no screenshot and no polling by hand.

Two runners for bare-metal testing that leave KDE where it is:
`tools/lattice-go` (the repo copy of the TTY runner, plus a watchdog that
terminates river if the control socket stops answering, and the KDE VT to
return to) and `tools/lattice-nested` (river with `WLR_BACKENDS=wayland` as a
window inside KDE — no DRM, no VT switch — for the sessions that do not need
real hardware).  `doc/BARE-METAL-TESTING.org` documents both and warns what
nested cannot show.  `tools/uinput-drive.py` creates a virtual keyboard on
`/dev/uinput` so key taps can be scripted through the real libinput path
(needs group `uinput`; says so and exits 2 without it).

Measurement without a screenshot.  Every pixel the window manager paints on
its own surfaces goes through `canvas-fill`, `canvas-blit` or `canvas-text`,
and each canvas now keeps the list of what it painted (clipped per character
cell when a fill or erase covers it).  `(screen-state)` returns the whole
visible session as one plist -- outputs, cursor, every managed window's
rectangle and disposition, and every shell surface with the text lines its
committed buffer holds -- and `(screen-text)` prints an output as coarse ASCII
with windows as labelled boxes and overlays over them.  Both are readable over
the control socket, comparable in tests, and need neither a compositor
readback nor a person describing pixels.  `doc/BARE-METAL-TESTING.org` now
leads the bare-metal method with them.

`overlay-commit` now checks its own damage against that log: what it declares
to the compositor must cover every rectangle the new and shown buffers hold,
and a shortfall is logged once per overlay kind and listed in
`(screen-state)`'s `:paint-faults`.  The first real run found one: the empty
pane's key hint was centred inside its box without being narrowed to fit, so a
long key list overflowed both sides past the rectangle `overlay-drew`
recorded, and the next frame's erase left the overflow pixels on screen.  The
hint is now truncated to the box.

`--no-restore` no longer saves its empty trial layout over the saved one at
exit: it implies the new `--no-save`, which stops the debounced, shutdown and
emergency saves for that session.  A session started with `--no-save` alone
still restores the saved layout and never writes it.  To replace the saved
layout, start without `--no-restore` (or remove `state.lisp` yourself).

Crossing to another monitor with plain motion, and `focus-output`, now move the
workspace stack's selection with the cursor.  They moved the cursor into the
other screen's workspace but left the selection on the workspace they came
from, so the echo line reported the old number and `next-workspace`,
`new-workspace` and `send-next-workspace` stepped from the wrong one.

`equalize` now walks up from the focused pane's parent to the nearest enclosing
container that can be equalized.  When the pane sat inside a tab stack its
immediate parent was the stack, which has no weights, so the command was a
silent no-op instead of evening out the split above the tabs.

`resize` now grows the focused pane in the direction asked for.  `:left` and
`:up` used to shrink the focused pane (and give the space to its right-hand or
lower neighbour), and `:right`/`:down` shrank it at the far edge of the split;
the weight is now transferred from the correct adjacent sibling into the pane
you are resizing, and growing into an edge with no sibling on that side is a
no-op.

A float anchored to the root node is saved with the `:ROOT` sentinel and now
restores as root-anchored again.  The restore path used to hand that keyword to
`resolve-path` as though it were a path list, which signalled and was swallowed
at that entry, leaving the float unanchored, its offset rectangle read as
screen coordinates, and every later anchored float in the file unanchored too.

`send-to-workspace`, `send-next-workspace` and `send-to-output` with `:follow`
now show the target workspace on the current output (through the same
`show-workspace` path as a workspace switch, including any trade with another
monitor and the `:workspace-changed` hook).  They moved the pane and the cursor
into the target workspace but left the output displaying the source one, so on
one monitor the moved window simply vanished from view.

`tab-next` / `tab-previous` at the root workspace stack now switch through
`show-workspace`: the output's displayed workspace, any trade with another
monitor and the `:workspace-changed` hook move too.  They used to change only
the stack selection and the cursor, leaving the screen on the old workspace
while the echo line reported the new one.  Nested tab stacks keep their
selection-only behaviour.

`tree-transplant` now captures the source parent by identity and re-derives its
path after reinsertion, the way `tree-move` already did.  When the insertion
landed before the source parent, the old literal path named a different node,
so the emptied one-child split was never simplified out of the tree.

`untab` now refuses to dissolve the root workspace stack and says "no tabs
here".  With no nested tab stack it used to collect the workspaces and replace
the world root with a horizontal split, removing the workspace layer from the
session: every workspace verb silently no-opped and every workspace was laid
out side by side.  A nested tab stack still dissolves as before.

Seven extension fixes (#227-#233).  auto-respawn's debounced save is now a
trailing debounce: a layout change made inside the throttle window schedules
a timer for the rest of the window instead of being dropped (#227), and its
restore walk now covers the scrolling-columns strip's `:columns`, the grid
extension's child-form `:cells`, and lattice cells addressed by the cons
`(x . y)` the grid actually stores (#228, #232).  command-journal's replay
no longer reads a command's return value as its success flag, so a command
like `spawn` that returns NIL after succeeding is replayed rather than
counted failed (#229).  declared-sessions builds multi-child workspace
shorthand as `(split :horizontal ...)`, spawns `:app` entries nested inside
passthrough containers, and addresses lattice grid cells by the cell cons
(#230, #231, #232).  kbd-overview passes float components to `r:argb` for
its badges, so the letter is a dark glyph on a light box instead of white
on white (#233).

`eval-expression` keeps its last three answers: each form's value becomes
`$`, the answer before it moves to `$$` and the one before that to `$$$`.
A form that signals leaves the ring untouched.  The `cell` column of the
session recorder in `tools/hardware-check.lisp` now asks
`lattice:cursor-cell` for the cell the cursor is in instead of reading the
`:lattice/address` property off the node.  That property is written by the
layout pass, and `:focus-changed` fires from the cursor move before the
pass, so during a move the column reported the cell the pane came from —
cell (0 . 0) while the cursor was at (-4 . 0).

The layer-shell exclusive-zone path is exercised against a real compositor
now.  `src/runtime/layer.lisp` — river's `non_exclusive_area`, the edges
derived from it, and the hook the layout insets the tree by — had never been
asked about a layer surface: the integration suite ended that section in a
structural skip, and the unit suite had no test of it at all.  A headless
layer-shell client (`tools/layer-shell-client/`, its own small system under
`tools/`) connects on a second display connection, makes one top-edge
surface with a 40px exclusive zone and maps it with a `wl_shm` buffer, and
the integration section asserts that the output reserves the strip, that
river's area is the output less its top 40px, that the rectangle the tree is
laid out in moves down by 40px and is 40px shorter, and that hanging the
panel up gives the strip back.  `tests/test-layer.lisp` covers the
arithmetic: every edge, an output away from the origin, the clamp against an
overshooting area, `*honour-exclusive-zones*` off, the `:reserve-space` hook,
and which of the three seat focus states holds the keyboard.

## 0.3.0

The release where the pieces that were built separately were wired to each
other, and the wiring was tested by using them rather than by reading them.

The headline is that the undo ring, the float list and the state file now
describe the same world.  Floats were the last thing that lived beside the
tree -- outside the snapshot, outside the settle point, outside the file in
every way that mattered -- so undoing a layout change hid a picture-in-picture
for good, dragging one was not an undo step at all, and an anchored float came
back from a restart pinned to the wrong thing.  All three are fixed together
because they are one fact: the layout is the tree *and* the floats, and every
door that reads a layout now reads both.  Writing the tests for that turned up
a fourth: a saved layout containing a float could not be read at all, because
`:float-rect` was written as a `#S(...)` structure and `c:rect` has an explicit
constructor, which makes `#S` unreadable.  Any session with a floating window
open at save time had been losing its entire layout on the next start, silently,
for as long as floats have been written down.

The integration suite is the other half.  It had a fault that made it fail in
whichever section happened to be running -- the harness captured pixels from its
own thread while the window manager thread was marshalling, and one circular
output buffer with two writers loses a connection rather than raising an error.
A probe that decoded message headers found it in one run, and the suite now
refuses the off-thread capture at the protocol boundary instead of trusting
every caller to remember.

Around that: `grid` and `restyle` made containers something you can change and
compose rather than something you pick at startup; the workspace and monitor
verbs, profiles, gestures, the hidden set and the batch selection turned the
model's existing vocabulary into commands; the surface and option machinery got
the checks that make the generated documents trustworthy (`make check` compares
them to the tree); and the test suite went from "does the command exist" to
"has anybody run it".

And the harness itself: its thumbnails section handed the deck a *window*
where a node was expected, so the explicit draw captured nothing and the check
that counted captures was being satisfied by whichever frame happened to paint
next.  That is the shape #148 taught, one section over — a real fault hidden
behind an interleaving that usually goes the other way.

New since 0.2.0: 68 entries below, closing #10 through #151.

- **A saved layout can be read back, and a float remembers the pane it hangs on
  (#151).**  Two bugs, and the second is the one that hurt.  A `:float-rect` was
  written as a `#S(...)` structure, and `c:rect` has an explicit constructor —
  which suppresses the default one — and `#S` is only read through a default
  constructor, so `read-state-form` answered `:unreadable` for *the whole file*
  whenever a float was saved: any session with a floating window open at save
  time lost its entire layout on the next start, and had been doing so for as
  long as floats have been written down.  The rectangle is a plist now and
  `read-rect` reads it.  And an anchored float's rectangle is an offset from its
  anchor's, so the file carries the anchor as a path (`#149`'s answer: a node
  object does not survive being written down) and `restore-float-anchors`
  resolves it once the restored tree is installed — a path that no longer
  resolves is not a place, so that float comes back floating and unpinned at the
  default size rather than at a corner nobody chose.
- **A caller during startup queues instead of writing the protocol buffer
  (#150).**  `in-wm-thread-p` reads a nil `*wm-thread*` as "nobody owns the
  socket, so run it here", which is right for a unit test and for a session that
  has ended, and wrong for the milliseconds in which `START` is connecting and
  the loop has not taken the socket: a caller there marshalled underneath the
  thread that was about to own it.  `*session-starting*` separates "no session"
  from "not at its loop yet".
- **`make integration` no longer fails in a section the diff never reached
  (#148).**  The harness captured window pixels from its own thread while the
  window manager thread was marshalling; wayflan keeps one circular output
  buffer per socket, so two writers interleaved two requests into one message
  and the compositor answered `invalid object N` and closed the connection.
  Found with a probe that decoded message headers and recorded the sending
  thread: thirteen off-thread messages, exactly the thirteen requests
  `capture-report` sends.  `capture-toplevel` now refuses an off-thread caller
  (`capture-off-thread`), the harness queues through `wm`, and `*session-end*`
  (`:quit`, `:disconnected`, `:stopped`) lets a run that dies say so once
  instead of reporting thirty-five separate failures with one cause.
- **An anchored float still hangs on its pane after an undo (#149).**  A
  snapshot copies the tree, so the anchor a float record pointed at named a node
  in no tree — and an anchored float whose anchor is not placed is hidden, which
  made undo of any layout change hide a picture-in-picture for good.  A
  snapshot records each anchor's *path* (the trick the cursor already uses) and
  `reconcile-floats` re-points it, and an entry that is absent means "say
  nothing about this float", not "unanchor it".
- **A float that moves is a layout change (#147).**  The signature that decides
  whether the layout settled covered the tree and not the floats beside it, so
  dragging a window left no undo step and the drag itself could be coalesced
  away.  The layout is the tree plus the floats now; a move is one step, taken
  at the end of the pointer gesture rather than per motion event.
- **A build that has moved is a build worth rebuilding (#146).**  Fasls cached
  on the shape of a path, and the protocol stubs wayflan generates for a package
  that name it — so a checkout moved, or a `package.lisp` edited, could leave a
  fasl that still loaded and no longer matched its package.  `tools/stamp.lisp`
  fingerprints every first-party `package.lisp` by content and drops the
  project's cache when one moves, leaving `.deps/` alone; gate 24 runs it.
- **The coordinate overlay can see a float (#145).**  It asked the tree whether
  a cell was occupied, and floats live beside the tree, so a workspace showing a
  dialog over an empty cell labelled nothing on the one cell the reader was
  looking at.  `cell-holds-something-p` asks the question it meant, and
  `float-placed-rect` is the one place that knows where a float is.
- **A window that already has a place is not placed again (#144).** `*unplaced*`
  is the arrival list and `place-unplaced-windows` drains it by asking the policy
  to open each window, without asking whether the window already has somewhere to
  be. A restore can put a window the compositor announced but the program has not
  yet placed into the tree from a snapshot — and the manage pass then placed it a
  second time: measured, a world of two tiled windows ended up with three and one
  of them twice. `window-placed-p` asks the world (tiled, floating, put away) and
  the manage pass places only what has no place.
- **A seat gives up the keyboard of a float a restore has put back in the tree
  (#143).** Clicking a float hands that seat the keyboard; `unfloat-window` clears
  it for the seat that asked, but a restore reconciles the float list wholesale
  and asks nobody — leaving a seat holding a focus that has nowhere to be. The
  emitter reads a focused float as "the keyboard is elsewhere", so the tiled
  window under the cursor is drawn unfocused. The restore now sweeps the seats,
  including the seatless entry a unit test or a replay writes to.
- **Undo of a minimize no longer leaves a window tiled and put away at once
  (#142).** Minimizing removes a window from the tree and into the scratchpad, so
  it is an undo step — and undo put the window back while it was still minimized
  and still in the scratchpad. The emitter skips minimized windows, so nothing
  looked broken; then `restore-window` found the window's remembered slot
  occupied by the window itself, split the cursor's pane instead, and the window
  ended up twice in the tree. `reconcile-tiled-windows` clears the flag and the
  scratchpad entry for every window a restored tree mentions, and `restore-window`
  now acts only on a window that is actually put away — a minimized float still
  comes back a float, which is the state machine's existing decision.
- **Undo puts a window back in one place (#141).** A `layout-snapshot` recorded
  the tree and the cursor and nothing about which windows were floating, and
  floats live beside the tree in `world-floats`. `toggle-float` removes a window
  from the tree, so it *is* an undo step — and undoing it put the window back
  while its float record stayed, leaving it tiled and floating at once. The
  reverse lost the float too. Snapshots now carry their floats, and
  `reconcile-floats` applies one rule: a window is in one place. A window that is
  already floating keeps its *current* rectangle, so undoing an unrelated tiling
  change does not snap a float the user has since dragged; a window that stopped
  floating gets the snapshot's back; a window the restored tree mentions stops
  floating; a dead window's record is dropped. `undo-history`'s per-step caption
  counts floats as well as tiled windows.
- **A printed world counts every window it holds (#140).** `print-object` counted
  `node-windows` of the root, so a world of two tiled windows, a floating dialog
  and a scratchpad window printed "2 windows" — the same under-report the deck
  (#138) and the map (#139) had, in the place most likely to be read.
  `world-window-count` counts the tree, the scratchpad and the floats, each
  window once.
- **The drawn map shows floating windows too (#139).** `draw-map-on` drew cells,
  and a float is not in the tree, so the full-screen map under-reported what is
  on the plane. Both drawings now call one `draw-cell-floats`, so they cannot
  disagree about which floats belong to a cell or where inside it they go.
  Output-pinned floats stay out of the map: it has no per-workspace panel to
  name them in, and a position invented for a screen-coordinate float would lie
  about where it is.
- **The deck draws floating windows (#138).** Floats are not in the tree, so the
  preview and the drawn map drew cells and nothing else: a workspace whose cell
  held a terminal and had a dialog floating over it was drawn as one cell, and
  the overview said one window while the screen showed two. An anchored float is
  now outlined inside the cell of the node it hangs on, at its fraction of that
  cell — derived from the render index, so the miniature occupies the same
  fraction the real one does, rather than a position the drawing invented. An
  output-pinned float has no cell and no plane coordinates, so it is *named* at
  the bottom of the panel you are standing on. One colour for every float,
  `*float-box-color*`, because the policy's border answer needs a live node and a
  focus state.
- **A tab group in the deck shows the tab you are on (#137).** #130 gave a
  picture only to a cell holding *exactly one* window, which is right for a
  four-way split and wrong for a stack: a tab group has a selected child, so one
  of its windows is the one on screen and is what a cell is a picture of. The
  question is now asked of `c:visible-node` — a leaf answers itself, a stack
  answers its selection, peeled as far as the selections go, and a stack whose
  visible child is itself a split keeps its box and its count. The drawn map's
  caption asks the same question, so a tab group is no longer captioned with
  whichever child happened to be first, which was the one thing on that cell a
  reader could be sure they were not looking at.
- **The lattice's vocabulary verb has a name of its own: `install-lattice-vocabulary`.**
  It was `install-vocabulary`, which is exactly what `r:install-vocabulary` is
  called, so the two collided in `latticewm/user` and the runtime's meaning was
  the one kept — correctly, by the rule that the name already there wins. The
  result was a documented function nobody could reach: a configuration file
  following the docstring and writing `(install-vocabulary)` with no argument
  got the runtime's function with no source, which warns and installs nothing.
  Two functions with one name and different arguments is a collision to avoid,
  not a conflict to resolve, and the new name matches this file's sibling verb,
  `install-lattice-keys` (#136).
- **Thumbnails in the deck: `M-x thumbnails on`.** The deck showed every
  workspace as boxes and names, because a window is somebody else's surface and
  this program draws only what it draws. #135 removed that reason; this is the
  deck using it. Each cell holding a single window draws a scaled, letterboxed
  copy of it with the name over it, and stops drawing that the moment you turn
  it off. Off by default, because a picture is a copy out of the compositor.
  One picture per window per look, the cache emptied at both edges of a look,
  and no refresh timer: a picture is as old as the look it belongs to. A cell
  holding several windows keeps its box and its count, and a compositor that
  cannot copy a window draws the deck it always drew. `M-x thumbnails` with no
  argument toggles, `M-x thumbnails-forget` drops the cache mid-look, and the
  module is one method on `p:cell-picture` plus a hook, so nothing else in the
  program knows it exists.
- **The wait for a captured frame is bounded by a clock, not only by a count.**
  The first version of the capture path waited for a fixed number of *events*,
  which bounds how much traffic a wait can consume and says nothing about a
  compositor that sends none: the harness hung inside a blocking read, twice,
  for minutes. The wait is now a poll on the display's socket with a deadline,
  so a compositor that stops answering costs a dropped thumbnail rather than a
  frozen session.
- **Window pixels: `M-x capture-probe`.** The program draws only what it draws,
  so there has never been a way to show a picture of somebody else's window.
  It now speaks `ext-foreign-toplevel-list-v1`,
  `ext-foreign-toplevel-image-capture-source-v1` and
  `ext-image-copy-capture-v1`, which chain as *the compositor names its
  toplevels* → *this handle is a capture source* → *copy it into a buffer I
  supply*. One copy per request, never a stream, and every entry point answers
  NIL on a compositor without them — a thumbnail is decoration and decoration
  must not be able to take a session down. `M-x capture-probe` reports what the
  compositor offers and, when it can, captures one frame and reports its size
  and a checksum. The deck that draws with it is #130.
- **`M-x restyle` — a container can change what it is, keeping its windows.**
  `M-x restyle split`, `M-x restyle stack`, `M-x restyle grid 3`: the container
  the cursor is in becomes a container of another kind, holding the same children
  in the same order, with the cursor repaired. Because it works on the container
  *the cursor is in* rather than on the workspace, paradigms combine — a grid in
  one half of a split and a strip in the other — and switching between them is
  one command rather than a rearrangement by hand. Container kinds are a
  registry (`define-container-kind`), so a module that defines one registers it;
  `M-x container-kinds` lists what the session can make, and `M-x my-container`
  says what you are standing in. `M-x grid` and `scrolling-columns:scrolling` now
  go through the same seam.
- **There is no `mirror`, and the docs now say why.** `river_output_v1` has no
  clone request and does not accept a position for an output from the window
  manager (`position` and `dimensions` are *events*), so one picture on two
  monitors is upstream. `M-x share-workspace` is the achievable half: two screens
  become one plane with more pixels than either.
- **`grid`: a grid arrangement, as a container kind.** `M-x grid N` turns the
  current workspace into a rectangle of `N` columns filled in reading order;
  `M-x grid-columns N` changes the width afterwards (the grid's zoom), and
  `*grid-columns*` supplies the default for a new grid. The last row keeps the
  columns lined up rather than stretching, motion runs along a row and crosses
  into the next one, and the width survives undo and a session save because the
  module answers the state half of the container protocol. It is a container
  rather than a policy because an arrangement belongs to one workspace.
- **The examples are loaders.** `examples/01`–`04` no longer carry inline copies
  of code that lives in `extensions/`; each is now what a user actually writes —
  `load-extension` plus the table or the knob — so the teaching file cannot teach
  the version from before the last three fixes. `examples/05-status-line.lisp`
  stays an example on purpose: its content is taste, and the seam it teaches is
  `echo-content`.
- **`window-rules` docstrings** no longer name a `*rules*` knob the program does
  not have; the extension's table is the table the configuration file fills in.
- **`*view-commands*`: what a recorder must not replay.** The distinction
  between a *look* (zoom, pan, undo, redo, repeat) and a *move* (focus, split,
  workspace, send) was a private list inside `extensions/command-journal`; it is
  policy now, read through `view-command-p`, so any extension that replays,
  batches or audits commands gets the same answer and can add its own view verb
  in one line. There is still **no third recorder**: keyboard-macros and
  command-journal already ship
- **Infinite workspaces, taken literally.** `*workspace-nav*` decides what the
  far end of the workspace stack is: `:wrap` (the default, and what every
  version before this did — the next workspace after the last one is the first)
  or `:grow` (the next workspace after the last one is a new one). Stepping
  *back* from the first workspace always wraps, whatever the option says.
  `M-x send-next-workspace` / `M-x send-previous-workspace` move the focused
  pane relatively and read the same answer, so `next` and `send next` cannot
  disagree about where the next workspace is.
- **A workspace can be pinned to a screen.** `M-x pin-workspace 3 HDMI-A-1`
  (or `*workspace-pins*` in a config file, `((3 . "HDMI-A-1"))`), `M-x
  unpin-workspace` to let it go, `M-x pins` to see the table and whether each
  screen is plugged in. **The pin wins over #8's trade**: asking another screen
  for a pinned workspace takes you to the screen that owns it, because you asked
  to see the workspace — the alternative, a pin that any switch may override, is
  not a pin. Enforced in one place (`show-workspace-on`, the one writer of the
  workspace property), so restore and hotplug get the rule for free; a pin to a
  screen that is unplugged is not a pin, and returns when the screen does.
- **`M-x suspend-keys` hands the keyboard to the application.** Every binding
  is disabled at the compositor — not merely ignored, because river delivers a
  registered key to the window manager and never to the window — except
  `Super+Escape`, which resumes. For a game that wants Super, a multiplexer
  whose prefix is a chord, a remote desktop. `M-x resume-keys` (or
  `Super+Escape`), `M-x keys-suspended` to ask, `M-x global-shortcuts` for the
  list of every key the window manager takes, and `*start-suspended*` to start
  that way. **Every chord was already global** — registration with river is
  what makes a key global — so this is the missing half, not a new protocol:
  river has no `wlroots-global-shortcuts`, and does not need one
  (`doc/FINDINGS.org`).
- **Overlays fade in.** `show-help-page` — which every page in the program is
  drawn through — fades in over `*animation-duration*` (0.18 s, `:ease-out`;
  set it to 0 for instant). `M-x animation open ease-in 0.4` gives one
  transition its own curve and duration, `M-x forget-animation` puts it back,
  `M-x animations` lists what has been configured. **This is not window
  animation, and cannot be**: a Wayland client cannot move or fade another
  client's surface and river has no animation request, so a window's animation
  is the compositor's call (`doc/FINDINGS.org`). What fades is what this program
  draws — its own buffer on its own layer surface. The model (curves, table,
  progress as a pure function of elapsed seconds) is policy; the frame clock is
  one timer in the runtime that runs only while something is fading.
- **Monitors: move a workspace to another screen, and see what each one shows.**
  `M-x move-workspace-to-output` sends the workspace you are on — windows and
  all — to the screen in a direction, and this screen trades for what that one
  was showing rather than going blank. Without `:follow` the keyboard stays
  where you are; with it, it crosses the seam with the work. `M-x list-outputs`
  reports every screen: name, size, position, the workspace it is showing,
  whether it holds the cursor, and whether it is sharing a plane with another.
  Workspace *numbers* already meant the same thing on every screen, because
  there is one stack of workspaces and one viewport per output — the number
  picks the workspace and each screen keeps its own viewport. Mirroring in the
  sense of one picture on two monitors is not a client's to do (#96, #125);
  `M-x share-workspace` is the useful half of it.
- **A group is a tag, and now it has verbs.** `M-x act-on-group` runs *any*
  command on every window carrying a tag (`minimize`, `close-window`, a verb an
  extension added — the wrapper knows nothing about the command beyond its
  name), `M-x focus-group` goes to the member you worked in most recently,
  `M-x show-group` brings back the ones you put away, and `M-x list-tags`
  already listed the members. No new object: a tag travels with the window, is
  saved with the session, and one window may carry several, so groups compose
  and persist without a second file format. The command's own arguments are
  asked for once and applied to every member, and the members are the *subject*
  rather than the focus — the same distinction `with-window` makes.
- **The hidden set, as a list and a picker.** `M-x list-hidden` shows what is
  alive and on no screen — the window, the program, and where `restore` will put
  it — `M-x hidden` brings one back through a picker that offers *only* the
  hidden windows, `M-x restore-app` brings back every window of one program at
  once, and `M-x restore-all` empties the set. No new state: a window on the
  scratchpad was already out of the layout and remembering its place, and this
  is the report and the picker the set never had. Nothing here is a taskbar,
  because there isn't one — "invisible" and "hidden but listed" are the same
  thing in a program that lists nothing until asked.
- **Profiles: switch configurations without restarting.** `M-x profile-load
  work` applies a profile to the running session, `profile-save work` writes the
  current one, `profiles` lists them, `profile-delete` removes one, and
  `profile-current` says which is loaded. A profile is an ordinary
  configuration file in `~/.config/latticewm/profiles/` — the same trust
  `init.lisp` has, and the reason it can hold a keymap, a window rule table or a
  lambda, which a JSON document could not. What `profile-save` writes is what
  *differs* from what shipped: options you changed, the gesture table and your
  key bindings. A profile that froze every value would pin you to the defaults
  of the release that wrote it and silently lose every improvement after. The
  declarative half is `*startup-profile*`, which names one to load at startup.
- **Touch gestures, as a table.** `M-x gesture` binds a gesture to any command
  (`3 left`, `2 pinch in`, `1 edge top`), `forget-gesture` unbinds one, and
  `p:*gestures*` is the same thing in a config file; three-finger swipes are the
  pager and the focus moves by default.  This speaks
  `river-touch-gestures-v1`, which is new in river 0.5.0 and is **optional**:
  absent, the table is planned and reported and nothing fires, and a session on
  0.4.6 is exactly what it was.  It is a *touchscreen* protocol — river consumes
  trackpad swipes itself and does not forward them (`doc/FINDINGS.org`) — so the
  table is protocol-agnostic on purpose: a spec is fingers, a trigger and a
  command, and `p:gesture-plans` fills in the numbers, so the day trackpad
  gestures arrive the table does not change.  New hooks `:gesture-start`,
  `:gesture-end`, `:gesture-motion`, `:gesture-scale` and `:gesture-fingers` for
  whoever wants a continuous gesture (a pan, a zoom) rather than a command.
  (#16)
- **A session with no extension loaded saves its layout again.**  `node-extra-facts`
  and `restore-node-extra-facts` were documented as having a default and did not
  have one — only the tabs extension defined a method — so a core-only session
  reached `serialize-node` on a leaf, found no applicable method, and never wrote
  the layout at all.  The two defaults the docstrings describe now exist. (#131)
- **Focus stealing, as a decision rather than a rule.** `M-x focus-steal` picks
  `always` (the default and the old behaviour), `smart` or `never`.  `smart`
  gives a new window the keyboard when it continues the application you are
  using, or when river reports a parent for it (a dialog is an answer to a
  click), or when nothing has been typed or clicked for `*focus-quiet-seconds*`
  — the last being what "I just launched this" looks like, as opposed to the
  chat popup that lands mid-sentence.  Window rules are the per-application
  exception and win over the mode in both directions.  The decision is taken
  once in `on-window-open` and recorded on the window, so a window that floats
  gets the same answer: `float-window-now` gained `:focus` for exactly that
  case, because a popup is the window that floats and the window that must not
  take the cursor.  `p:note-user-activity` records the timestamp the "quiet"
  test reads, in the one place the `:user-activity` hook was already being
  fired. (#19)
- **One echo message, and now one name for it.** `notify` wrote a variable in the
  runtime package's namespace and `current-message` read the policy's — so
  `r::*echo-message*` and `p:*echo-message*` were two different variables with
  one name, and a test binding one of them read nothing. There is one variable
  now (the policy's, the one `current-message` reads), `notify` names it
  explicitly, and the duplicate export that made it look like two is gone. Every
  suite that read the message reads the same symbol. (#129)
- **`M-x preview` — the whole session, in miniature.** One panel per workspace,
  each showing that workspace's plane with its windows named, laid out as square
  a wall as the count allows; the workspace you are on is outlined in another
  colour. Click a panel and you are taken there; press anything and it is gone,
  the same "a glance, not a mode" ruling the peek made. It moves no window and
  resizes nothing, because it is drawn from the model — which is also why it can
  show workspaces that are on no screen at all. Real thumbnails need
  screencopy, which this program does not speak; that half is #130. (#23)
- **Drag a window into another cell.** Super+click a tiled window and let go
  over a different cell and it lands there; let go where you picked it up and
  nothing moves; let go over empty space and it stays floating, which is what a
  drag has always meant. Works at any zoom, including over the map, so a window
  can be dragged into a cell that is not currently on screen. (#28)
- **Take hold of the plane and pull it.** Super+click on empty space — a gap
  between cells, or the margin around the map — is a handle: drag and the plane
  moves with your hand, a whole cell at a time. `M-x zoom-at-pointer in|out`
  zooms anchored on the cell under the pointer instead of the one you are
  standing in. Two new hooks make this expressible by anyone: `:pointer-moved`
  (x, y) on every motion and `:pointer-released` (kind) on the end of a bound
  drag. **Wheel scrolling is not implemented, and cannot be:** river's seat
  protocol has no axis event at all, so there is nothing for a window manager to
  read. (#29)
- **The map is clickable.** While the lattice map is showing — deep zoom, or a
  peek — Super+click puts the cursor in the cell under the pointer and
  Super+right-click moves the focused window there. Both chords mean move and
  resize everywhere else in the program, so a user who has dragged a window has
  already found them; over the map there is nothing to drag and everything to
  aim at. An empty cell is created rather than clicked through. New in the
  policy surface: `pointer-press`, which lets anything drawn on screen claim a
  bound press before it starts a drag. (#30)
- **Peek at the whole plane without touching a window.** `M-x peek-on` (or
  `peek-toggle`) draws the lattice map over your session; nothing is resized,
  nothing is re-laid-out, and the next key you press takes it down and then does
  its own job. Zooming out to look costs two relayouts of every window on
  screen — terminals rewrap — so the peek is the map drawn over what you have
  instead of a zoom. (#38)
- **A launcher, built from the pieces already here.** The `launcher` extension
  adds `M-x launcher`: type three letters, press Return. Candidates come from
  XDG desktop entries, `$PATH` executables, the `projects` registry, arithmetic
  (`2+2` offers 4, and copies it) and any action you define with
  `launcher:define-action`. Ranking is one replaceable function; a source is a
  function returning records, so adding one is a call rather than an edit. No
  second daemon, no second window, no second configuration language — and no
  shell and no `eval` of what you type. (#97)
- **A saved layout is a library, not one name.** The `layout-persistence`
  extension grows `list-layouts` (each name with its panes and applications),
  `forget-layout`, `rename-layout`, `use-layout` (opens an arrangement in a new
  workspace, leaving the current one alone) and `spawn-layout` (the same, plus
  starting the applications the arrangement names and the session is missing).
  (#10)
- **A scratchpad can outlive its window.** Membership already survived a
  restart, but a scratchpad whose *window* did not come back — a reboot, a
  crash, a closed terminal — came back empty. `scratchpad-claim music spotify`
  says that windows from that application belong on the `music` scratchpad, and
  from then on they arrive hidden and ready for the one key that summons them.
  `scratchpad-unclaim` forgets a claim, `list-scratchpad-claims` shows them, and
  the file is `~/.local/state/latticewm/scratchpad-claims.lisp` — plain Lisp,
  readable and editable. (#15)
- **Tabs now have a lifecycle, not just a switch.** `tab-move forward` /
  `tab-move backward` reorder the tab you are looking at (it stays visible —
  you are arranging, not choosing), `tab-move-to 1` puts it at an absolute
  place, `tab-rename "mail"` names it (the name follows the window between
  panes), and `tab-send "firefox"` pushes it into the group that holds that
  window — the other half of `tab-add`, which only pulls in. (#36)
- **Stack your floating windows: raise, lower, pin.** `raise-window` /
  `lower-float` move the focused float to the top or bottom of the pile;
  `pin-window` keeps it above the others no matter what you raise afterwards —
  the reference you pinned stays put while you go and work. Tiled windows do
  not overlap, so this is a float question and the commands say so; pinning a
  tiled window floats it. `unpin-window` and `toggle-pin` complete the set, a
  rule can open a window pinned (`((:app-id "gimp") :pin t)`), and pinned
  survives a save and restore. (#13)
- **Snap a window to any region of the screen.** `M-x snap` takes a place —
  `left`, `right`, `top`, `bottom`, the four corners, `maximize` or `center` —
  and puts the focused window there, floating. The regions are cut from the
  same rectangle the tiled layout uses, so gaps, reserved panels and a shared
  group's union all apply; `maximize` fills that space without being river's
  fullscreen. A window rule can say where instead: `((:app-id "mpv") :snap
  :right)` opens it there, no command and no key. (#14)
- **One switch for how focus follows the pointer.** `focus-mode` chooses
  `follows`, `click`, `both` or `none`, and `toggle-focus-follows-mouse` flips
  between the two ordinary ones — live, with no config file and no restart.
  The four names are the four combinations of the two options, and reading the
  mode back gives the one you set. (#27)
- **Go back to the window you were in.** `focus-back` and `focus-forward` walk
  the focus history (most recent first, 50 deep, `*focus-history-size*`),
  stepping over windows that have closed or been put away since; `focus-history`
  lists the walk and `clear-focus-history` forgets it. Back-back-back walks
  rather than oscillating, because a jump the history asked for does not reset
  it — only an unexpected focus change does. (#17)
- **Any command can be aimed at a window you name.** `with-window` runs a verb
  with the window you choose as the one it acts on — `M-x with-window` then
  `close-window`, say — which works for verbs an extension adds, because every
  one of them already asks "who am I acting on". The window is not focused:
  nothing is told it has the keyboard, and focus is exactly where it was
  afterwards. (#128)
- **"What state is this window in?" has one answer.** It used to be five facts
  read from three places — three booleans on the window, tree membership in the
  world, and the scratchpad — and the five verbs that changed them each knew
  part of the story. `window-state` now derives one answer from those facts, and
  `transition-window` is the one way to change them, so the four keys that do
  (`toggle-float`, `toggle-fullscreen`, `minimize`, `restore-last`) are one call
  each and every transition is idempotent. Two rulings came out of writing it
  down: **fullscreen is a second axis**, not a fourth state (river renders a
  fullscreen window alone, so it is still a tile or a float underneath and
  leaving fullscreen lands it back where it was), and **minimized is exclusive
  of the tree but not of floating** (a float put away comes back a float). The
  state a window should never be in — alive, in no tree, not floating — is now
  named `:unplaced` rather than being indistinguishable from a bug. New
  `describe-window` is the page that says which applies. Floats and fullscreen
  now survive a save and a restart, with the rectangle they had. (#25)
- **One workspace across two screens.** `share-workspace` takes the workspace
  you are on and spreads it across the next screen in the direction you name:
  the layout spans the union of the two rectangles, so a cell, a split or a
  window can straddle the seam, and the gaps go round the arrangement rather
  than round each monitor in it. Switching workspace moves the whole group —
  one plane cannot be on two — and trades with whichever screen was showing the
  one you asked for; asking a screen that draws nothing is asking the group.
  Give it again to reach a third screen;
  `unshare-workspace` gives this screen a workspace back and `list-shared` says
  who is showing what. This is the honest form of "sharing" a Wayland
  compositor allows — a surface has one geometry, so two outputs cannot display
  the *same* window twice — and the second reading, one screen mirroring
  another, is a different feature (still #96). It complicates one invariant and
  no more: two outputs may share a workspace only while they are one group, and
  the invariant still moves a screen off a shared workspace it never joined.
  (#96)
- **The build now asks whether a command is tested.** There are twenty-three
  gates and gate 23 is new: every command a session ships must be named by a
  test, or be on a written-down list of the ones that cannot be, with the
  reason.  It found thirty-eight commands named by nothing; twenty-five of them
  now have suites (the lattice's camera, address book and broom; the
  scratchpad, tag, screen and input verbs; the master-stack and
  scrolling-columns widths), and thirteen are allowlisted — the session's own
  life support (`restart-wm`, `reload-config`, `reload-input`), the minibuffer
  prompts, the seats and the filesystem.  The list only shrinks: a command that
  gains a test must be deleted from it.  (#119)
- **Focus any window by name.** `focus-window-by-name` completes over every
  window the session has — on any workspace, in a lattice cell, put away on the
  scratchpad, or floating — and focuses the one you pick where it is, with
  nothing rearranged.  The other by-name doors all need something established
  first (a buffer name, a tag), and this one needs only what is written on the
  window.  A put-away window is restored first, because a window on the
  scratchpad is on no screen.  Two windows sharing a name — two terminals is
  ordinary — are offered with their place beside the name rather than as the
  same string twice, since a picker's Return key must not be a coin flip; a
  bare name or a unique prefix is still enough to reach a window.  (#34)

- **A batch selection, and verbs that consume it.** `select-window` marks or
  unmarks the focused window, `clear-selection` forgets the lot, and
  `list-selected` names them — then `batch-close`, `batch-minimize`,
  `batch-send-to-workspace` and (lattice) `batch-move-to-cell` act on every
  marked window at once.  Selection is container-agnostic: a window marked on
  another workspace or in another cell is still marked.  The batch verbs leave
  the cursor on the pane you were standing in rather than touring the panes
  they moved.  Stale marks fall out of the selection when the window dies, the
  same staleness rule as the spawn latch.
- **Bulk workspace verbs.** `close-others`, `close-workspace`, `minimize-others`
  and `minimize-workspace` do what their names say to the workspace the cursor
  is in, keeping the focused window where the verb is "others" and leaving an
  empty pane (D17/D19) when the workspace is emptied.  Floats are deliberately
  untouched: a float belongs to the output, not to a workspace.  Each returns
  how many windows it moved.
- **An emptied workspace survives, in place.** Closing or minimizing the last
  window of a workspace whose contents were a split used to remove the
  workspace from the stack — the split simplified to nothing, the workspace
  went with it, and every later workspace shifted an index.  The workspace
  node is now kept: its pane is emptied in place, exactly as the single-pane
  case always did, and RESTORE still finds the slot a minimized window came
  from.  (See issue #115.)
- **"Put the next window here" is a command now.** Spawn placement reads the
  cursor, which is right most of the time and left one intention unsayable:
  aiming the next window at a place you are not standing in. `target-here
  [count]` latches the focused pane as the destination and `clear-target`
  drops it; `target-here-cell [count]` (lattice) latches the whole cell, so the
  arrival joins the cell's own split rather than subdividing the pane you
  happen to be on. The latch is consulted by `spawn-target` — so every policy
  answer goes through it — spent where the window actually lands, and
  re-anchored on that window when a count remains, so two arrivals appear in
  the order they opened rather than reversed. A latch whose place has gone
  (the pane was closed) is dropped and ordinary placement used.

- **A window can be sent straight into a named cell on another workspace.**
  `send-to-workspace` lands at that workspace's entry address, and `goto-name`
  reads only the current plane's name table, so "put this in `mail` on
  workspace 3" took three steps and could not name the destination.
  `send-to-cell (workspace cell-or-name)` resolves the name in the *target*
  plane (or takes an `x,y` coordinate), creates the cell if nobody has stood
  there yet, and moves the pane into it with the same join rule every other
  send uses. `:follow` selects the workspace and lands the cursor with the
  window. M-x asks for it with a new `:cell` argument type that completes the
  current plane's names and parses a coordinate.

- **A lattice cell is a thing you can move, copy and delete as a unit.** Every
  cell verb until now addressed the *pane* the cursor was standing in, so
  dragging a three-pane cell to another coordinate took one pane with it and
  left the other two behind. `move-cell-contents (x y)` moves the cell's whole
  split/stack subtree, joining an occupied destination as a split exactly as
  `move-to-cell` does; `copy-cell (x y)` gives an empty cell the same
  arrangement, with empty panes (a window can only be in one place, so copying
  the windows would be a promise the emitter cannot keep) and the same per-cell
  scale; `delete-cell` closes every window in the cell and takes the cell
  itself away rather than emptying it pane by pane. Each is one tree step, so
  one undo puts it back.

- **The rest of the cell manipulation vocabulary is a command.** From
  `issues/004-cell-manipulation.md`, and one rule holds across all of them: no
  command closes or loses a window. `split-cell-at (x y axis)` splits the cell
  at a coordinate rather than the one the cursor is in, and
  `split-cell-into (count axis)` makes COUNT cells of the current one in a
  line, refusing whole when a cell is in the way. `combine-all [x0 y0 x1 y1]`
  folds every occupied cell in the region (the whole plane by default) into the
  current cell as splits, in reading order, leaving the coordinates it took
  them from as holes for TIDY; `flatten-cell` turns a cell's split tree into
  one tab group, which is the only honest way to remove the splits without
  closing the windows the cell holds. `swap-cell-with (name)` swaps with a cell
  by its durable name and `swap-cell-pair (x1 y1 x2 y2)` swaps any two cells
  while the cursor stays on its own pane; both share the exchange SWAP-CELL and
  SWAP-CELLS already used. `clone-cell [x y]` is the name the issue asked for
  and `copy-cell` with the destination chosen for you — the nearest free cell
  to the right — since a clone of a window's contents cannot be made, only its
  shape. `clear-cell [direction]` empties a cell by moving its windows into the
  neighbour in DIRECTION (right by default) and leaves the cell standing as one
  empty pane, which is the distinction from `delete-cell`, the one verb here
  that closes what it removes. `rotate-cells [quarter-turns]`,
  `flip-cells (axis)` and `transpose-cells` move every cell's subtree to a new
  coordinate about the bounding box of the plane, carrying scales, names and
  the column and row tracks with it; the region is the bounding box because
  `select-region` does not exist yet. Unit tests in `tests/test-lattice.lisp`
  cover each command and assert that the set of windows is unchanged.

- **Resizing works over a range, not just one boundary (DESIGN D12).**
  `resize-columns [amount from to]` widens every column from FROM through TO
  by AMOUNT, whichever way round the bounds are given, and `resize-rows` does
  the same for rows; with the range omitted both cover every column or row
  that holds a cell or has already been resized. `resize-all [amount]`
  RESIZE-COLUMNS and RESIZE-ROWS across the whole plane, the "resize all
  cells" half of D12. Unit tests in `tests/test-lattice.lisp` check that the
  columns or rows inside the range change and the ones outside do not.

- **`compact` is the explicit command that closes gaps (DESIGN D13).**
  Closing a window still leaves a hole and nothing shifts on its own; `compact
  (direction &optional scope x0 y0 x1 y1)` is how gaps are deliberately closed.
  It packs cells toward left, right, up or down, or a diagonal corner, within
  the whole plane, the cursor's row or column, or a region. Cells keep their
  relative order in each line, scales and names travel with them, and the
  cursor follows the pane it was standing on. Unit tests cover every scope and
  a diagonal, and assert that no window is lost.

- **Insert-and-shift has both of DESIGN D15's forms.** `insert-cells
  (direction &optional count)` is the row-local default: cells at and beyond
  the cursor in its row (or column, for up and down) slide by COUNT through
  fixed column widths, and the inserted coordinates become empty panes.
  `insert-column [count direction]` is the explicit plane-wide form: every
  cell in the plane's columns at or to the side of the cursor moves, and each
  column's width travels with it; `insert-row` is the vertical twin. Cells,
  their scales and their names move together and the cursor follows its own
  pane. Unit tests cover the row-local and plane-wide shifts and the tracks.

- **Glued cell groups travel together (DESIGN D16).** Cells can be glued with
  `glue-cells (x1 y1 x2 y2)`, `glue-cell (direction)` or `glue-cell-with (name)`,
  and taken out with `unglue-cell` or `unglue-all-cells`. Glued cells keep their
  own coordinates, split trees and borders — a bond is not a merge — and the
  group displaces as a unit under INSERT-CELLS, INSERT-COLUMN and INSERT-ROW:
  a member outside the shifted row or column moves with its partner. Bonds are
  part of a cell's arrangement, so they are saved in the state file, copied with
  the tree and restored by undo; transforms carry a bond with the cells it
  joins. Removing a cell or sweeping a hole leaves a glued cell alone, so a
  bond is never broken behind the user's back. Unit tests cover gluing,
  ungluing, shift-as-a-unit, serialisation, undo and the flip transform.

- **The per-relayout costs the lattice paid on every keystroke are smaller.**
  A grid sorted every offscreen cell on every relayout to answer
  `container-addresses`, and the answer only changes when a cell appears,
  disappears, or the camera moves — so it is memoised on the cell epoch and the
  viewport rectangle now. Measured: a relayout that changes neither costs
  12.5 µs of sorting at 100 cells and 145 µs at 1024 before, and 0.4 µs and
  0.7 µs after; a pan or a cell edit still rebuilds the order, at the same
  ~10 µs it cost before. The
  emitter's hide step also compared every window against the unplaced list,
  which is quadratic in the one state where it matters — startup, with every
  announced window still undecided — and now builds that side as a set; and the
  render-order signature no longer copies the list it just built.

- **`make check` compares the generated documents to the tree.** The six
  `doc/*.txt` files are printed by the program, and the comparison that holds
  them to it was in one CI job and nowhere else — so a contributor who ran
  what CONTRIBUTING.md tells them to run got a green build over a stale
  document, and found out after pushing. `main` itself carried the drift once.
  The new `surface-check` target regenerates into a scratch directory and
  diffs, which is the only shape that works: `make surface` would overwrite
  the drift, and a check that refused to run on a dirty tree would refuse
  exactly when it was needed. It is part of `check` now, and CI additionally
  edits a document and asserts the target fails, because a comparison that
  compares nothing is the failure this was written for.

- **The extensions now replace their files instead of truncating them.** #88
  taught the core's own state file to write a sibling and rename it; four
  extensions that hold user data were still opening their files with
  `:if-exists :supersede`, which truncates before the first byte. A save that
  failed halfway therefore destroyed the previous file: auto-respawn's session
  (written automatically on every layout change and again at shutdown),
  recorded macros, saved journals, and named layouts. They all write through
  `call-with-replacement-file` now, so the file on disk is always either the
  old complete one or the new complete one — and auto-respawn still swallows a
  failed save, which must stay a log line rather than a second failure on the
  way out.

- **The control socket has a connection limit, and it stops by being shut down
  rather than killed.** Every accepted connection was a thread and two file
  descriptors with no bound — a shell loop around `latticewm --eval`, or a
  client that died holding its socket open, grew both until the session could
  not place a window. Sixteen may be connected at once now; the seventeenth is
  answered with a refusal and closed, deliberately as an answer rather than as
  an EOF, which a client cannot tell from the window manager being gone.
  `stop-ipc-server` also shuts the listener down before closing it: closing a
  listening socket does not wake a thread already blocked in `accept`, so the
  old shutdown could only kill the accept thread where it stood.

- **Two forms on one line are refused instead of half-run.** `READ-FROM-STRING`
  reads exactly one form and says nothing about the rest, so
  `--eval '(setf *gaps* 8) (relayout :force t)'` evaluated the `setf`, printed
  `(:ok 8)` and exited 0 — a script told a command succeeded that had done half
  the work. The control socket now reads what is left after the form and, if
  anything but whitespace or a comment remains, answers `one form per line`
  without running either. A batch would need one answer and one deadline per
  form, which is a second protocol; repeating `--eval` and wrapping in `progn`
  already work.

- **A form that times out is no longer run later.** `call-in-wm-thread-sync`
  answers `the window manager did not answer` when the thread never reached the
  queued form, and that sentence is about the form as much as the thread — but
  the form stayed on the queue, so a thread wedged by something else that came
  free a minute later ran it with nobody listening. For `kill-window`,
  `save-state` or any `run-command`, the terminal had been told it did not
  happen and then it did. The queue entry now asks a cancellation flag before
  it runs, the waiter sets that flag when its patience expires, and the answer
  says the form was not run.

- **Flipping a split's axis is an undo step now.** `node-signature` is what
  layout undo compares to decide whether anything changed, and it left out a
  split's axis: a split with the same children and weights on the other axis
  signed identically, so `note-layout-settled` saw no change and undo skipped
  the flip. The weights had the same bug once and were fixed the same way; the
  axis survived because nothing in the core flips one, so the callers were
  extensions and the REPL — which is also why the repro is a line of Lisp.

- **A coordinate past 32 bits no longer stops a window being placed.** Wayland's
  `int` is signed 32-bit and the lattice is unbounded, so a pane far enough out —
  or a 2x output doubling every coordinate — produced a bignum that signalled
  inside the marshaller; at the emit boundary `best-effort` turned that into one
  log line per frame and a window the desktop had silently stopped placing.
  Positions, proposed sizes and clip boxes now saturate at the protocol's range
  (`clamp-int32`), and the emitter's diff uses the saturated value so a window
  out there is not resent every frame. The model keeps the real coordinate:
  layout arithmetic is correct past the edge, and it is only the request that
  cannot carry it.

- **A canvas that cannot be created no longer leaks a descriptor and its
  mapping.** `make-canvas` acquires an anonymous file, maps it, then makes two
  compositor requests; a failure in the second half left the first half behind,
  and the overlay asks again on the next frame — so a session merely near a
  file-descriptor limit walked into it. The partial canvas is destroyed on the
  way out, and the descriptor is closed as soon as the `wl_shm` pool exists,
  because after that request the client's copy is held for nothing. Measured in
  `/proc/self/fd` and `/proc/self/maps`: three failed creations went from three
  leaked descriptors and three mappings to none.

- **Tags are names, not keywords.** `normalize-tag` interned every name it was
  handed into the `:keyword` package, and a tag arrives from a prompt, so every
  misspelling stayed in that package for the life of the process — a decision
  with no undo, in the package every protocol key lives in. It now answers one
  canonical symbol per name from a table that is pruned when nothing carries the
  tag any more, and every comparison (`window-tagged-p`, `windows-tagged`,
  untagging, scratchpad lookup) is by name, so a rule's `:mail`, a typed "mail"
  and a tag read back from the state file are one tag. No command changed shape.

- **A failed save no longer destroys the saved layout, and an unreadable one is
  kept.** `save-state` wrote `state.lisp` with `:if-exists :supersede`, which
  truncates the file before the first byte is written, so a full disk or a crash
  halfway through replaced the last good layout with a fragment; `load-state`
  then answered "no layout" to a file it could not read and left it where the
  next save overwrote it. The write now goes to a pid-suffixed sibling, is
  `fsync`ed and renamed into place, so the path always names a complete file; a
  file the reader cannot parse is moved to `state.lisp.corrupt` first (a version
  this build does not know still goes to `state.lisp.v<n>`), and the file is
  read with `*read-eval*` off.

- `extensions/auto-respawn/` — pick up where you left off. `enable` wraps every
  launcher command so the recorder learns what launched each window (the spawn's
  argv matched to the window's app-id, with the `*window-command-guesses*` alist
  as the fallback for launchers whose first word is not the app-id), debounces a
  save on every layout change, and writes a final one at shutdown. The session
  file names windows by app-id rather than the river identifier, so it outlives
  the compositor, and `respawn-session` runs the recorded launchers again into
  the arrangement they left, holding an empty pane for a command whose window
  never comes back. `*respawn-on-startup*` respawns automatically on restore.

- `src/policy` window rules engine — the declarative `*window-rules*` table
  grows pattern matching and ordering: `:app-id-glob` / `:title-glob` match a
  `?`/`*` pattern with `^` and `$` pinning the ends (`^firefox-` means starts
  with, `*YouTube*` means contains), `:parent-app-id` matches by the parent
  window's app id, and a `:priority` number orders the rules higher-first with
  the list order breaking ties. The exact, contains, `:parent` and hook/method
  surfaces are untouched, and a rule with no `:priority` reads exactly as it
  always has.
- `lattice/` per-cell sizing — `resize-cell` scales one cell about its track
  centre while its column and row keep their sizes; `reset-cell-size` puts it
  back, and `equalize-cells` clears cell scales with the tracks. D8's escape
  hatch, exactly scoped: size may deviate from the grid, position never does.
  The scale survives copy, undo (via the plane ring) and the state file, and
  composes with both `:fit` and `:fixed` zoom.
- `lattice/` lattice-aware undo — the plane and the tree have their own undo
  rings now. `undo-plane` / `redo-plane` walk back what zoom, pan, resize and
  `name-cell` did, independently of `undo`/`redo`; the grid's node signature no
  longer carries the plane state, so a zoom is not a tree step and undoing a
  tree change does not drag the camera along with it. The camera is captured
  and put back around every tree restore.
- `lattice/` cell verbs — coordinate-space analogues of the pane verbs: split
  a cell to make an empty neighbour beside it, combine (absorb an empty
  neighbour or join an occupied one as a split), and swap to exchange the
  focused cell with a neighbour or a named coordinate.  The whole subtree
  trades places; each verb is a tree undo step.
- `extensions/tabs/` — tab groups inside a pane: TAB-HERE, TAB-ADD (pull a
  live window in), TAB-NEXT/TAB-PREV with wraparound, UNTAB to pop the
  visible window back beside the group. Hidden members are simply unplaced;
  switching is not an undo step by default.
- `extensions/declared-sessions/` — sessions from a Lisp manifest:
  `(workspace 1 (split :horizontal (app "foot") ...))` builds the skeleton
  as empty panes, spawns each application, and places arrivals by pending
  `:path` rules. Occupied workspaces are left alone; unreadable manifests
  decline rather than half-load. Any serialized node form is also
  declarable verbatim — lattice grids with cells, labels, kinds from
  extensions — with `:app` sugar composing at every depth.
- `extensions/kbd-overview/` — zoom out to a keyboard of windows: the
  session rearranges into QWERTY rows under letter badges; plain letters
  go to their window, shift+letters pull-mark, RET gathers the marked ones
  where you started. Letters dealt home-row-first; snap-back restores the
  exact prior trees.
- `extensions/session-dump/` — the session as a dumped image: dump-session
  saves the layout, writes the whole running image (extensions, options,
  defined rules and macros) and exits; resuming that core re-runs startup
  against the fresh river without re-reading init.lisp.
- `extensions/nested-cells/` — named, supervised child compositors: open a
  cell running any nested-capable compositor (river proven daily), close it
  to stop the child, re-open to replace without orphaning. Placement of the
  cell's window composes with the rule modules.
- `extensions/floating-only/` — "no layout" as a policy: one class overriding
  `should-float-p` to an unconditional yes, so placement never enters the
  tree. Enable rides change-class over whatever policy is installed and
  disable restores exactly that class.
- `extensions/rules-as-methods/` — window rules as eql-specialized methods
  on a `rule-overrides` generic: listable, removable, live-redefinable,
  ordered by CLOS. Bridges into placement through the new `:window-rule`
  hook, so no `:around` methods compete for identical specializers.
- `src/policy/hooks.lisp` — the `:window-rule` hook: consulted after the
  declarative rule table, first non-NIL answer wins.
- `extensions/keyboard-macros/` — record command sequences between
  `start-macro` and `stop-macro`, play them back with an optional count,
  and save them under names. Recording is a single wrapper on the command
  path; prompts are included because their answers arrive as arguments.
- `extensions/command-journal/` — record every command run while recording
  is on, as plain `(command . arguments)` forms; save journals to files,
  load them into any session, and replay through the ordinary command path
  with per-entry failure tolerance. Undo/redo/repeat and the journal's own
  verbs are excluded.
- `extensions/window-restarts/` — when a window exits unexpectedly (a close
  you did not just ask for), a `broken-window` condition is signalled and
  the echo area offers the menu: retry respawns the application, undo walks
  back the retile, dismiss carries on. Bind the exported `*menu*` keymap
  behind any chord.
- `extensions/layout-persistence/` — named workspace layouts saved as files
  and keyed by application id, so an arrangement means the same thing after
  a reboot. Restore is `:best-effort` (empty panes for absent applications)
  or `:exact` (refuses whole rather than half-honour); windows on the
  workspace that the arrangement does not name come back as extra panes.
  With `*save-on-change*`, every layout change asks the core for a save,
  coalesced as always.
- `extensions/idle-lock/` — idle timers on the new `:user-activity` hook:
  `(seconds . command)` steps fire once per quiet period (dim, lock, DPMS
  off), resume commands undo them when presence returns, and a locked
  session stands down. `lock-now` on demand.
- `src/policy/hooks.lisp` — the `:user-activity` hook: fired on every bound
  key, every key that reaches the window manager at all, and every pointer
  move; no arguments, cheap by contract.
- `extensions/projects/` — workspaces bound to directories: define a project,
  switch to it, and everything spawned on its workspace starts in its
  directory. The binding is the workspace label, so nothing owns a workspace
  and rearranging cannot go stale. Backed by one new runtime seam:
  `r:*spawn-directory*`, consulted by the single `spawn` command every spawn
  path funnels through.
- `extensions/transient-rules/` — one-shot window rules: arm
  "the next window matching X" with `add-rule` or the `float-next` /
  `workspace-next` commands; the entry is consumed by the placement it
  causes and never fires twice. The consultation is a primary method on
  `window-rule-for`, because a second `:around` on identical specializers
  replaces rather than composes — see the module README.
- `extensions/buffers/` — named windows and pane-as-view switching:
  `name-buffer`, `switch-to-buffer` with completion, and `buffers`. Focus
  after a recall is configurable (`*focus-follows-recall*`, default follow);
  whether a switch records an undo step is configurable
  (`*undo-includes-swaps*`, default no); a buffer already on screen is jumped
  to rather than cloned, because a live Wayland window has one rectangle.
- `extensions/master-stack/`, `extensions/scrolling-columns/`,
  `extensions/window-rules/` — the remaining promoted examples, each with its
  own tests in the build. master-stack composes as a policy mixin over
  whatever is installed instead of replacing it; scrolling-columns answers
  the persistence half of the container protocol for its scroll state;
  window-rules matches predicates and honours `:workspace`.
- `extensions/` — promoted extension modules beside the lattice, starting with
  `focus-follows-mouse`: focus follows the pointer except over a floating
  window, and keyboard motion warps the pointer along. Loaded with
  `(load-extension "focus-follows-mouse")` and enabled live with
  `(focus-follows-mouse:enable)`. Gate 1 compiles every directory under
  `extensions/`, `make test` runs their suites through a registry the suites
  join at load time, and the runtime searches an `extensions/` subdirectory of
  the build tree and of `~/.config/latticewm/`.

### Fixed

- **A form that never returned answered the control socket and then kept
  running in the window manager thread.** The deadline guarded the *wait*, not
  the form, so `latticewm --eval '(loop)'` printed "the window manager did not
  answer within 10 seconds" and left that form in the event loop: every later
  form queued behind it and the only recovery was a restart. The deadline now
  wraps the form (`run-with-deadline`), an interrupted form is answered as
  `abandoned` rather than as a stuck thread, and the caller waits one second
  past the form's budget so the two answers cannot race. `tests/test-ipc.lisp`
  covers the fake-thread half and the integration suite's control-socket
  section now covers the real event loop.

- The option-surface machinery read SBCL method references assuming every
  method was primary; the first `:around` method on an option-reading generic
  (the new module's) crashed five surface tests with `(length :around)`.
  Qualifiers are now parsed as part of the reference and printed with it.

## 0.2.0

The release the grade said was three edits away, plus the three edits.

Everything below was already here; what changed is that the things this project
says about itself are now attached to something that runs. The declared minimum
compiler has been run rather than inferred, the generated documents are
byte-identical on every compiler the project supports, the integration suite
drives both ends of the supported river range instead of one, and the first
sentence a new user reads is true.

### Added

- **`doc/ONBOARDING.org`**, the contributor guide for the second week:
  the map of the tree, the five instruments and what each one structurally
  cannot see, and what each kind of change — an option, a command, a generic, a
  hook, a container kind, a protocol call — obliges you to do. `CONTRIBUTING.md`
  stays the short version. It is a *current* document, so its sentences are
  checked, and it is on gate 19's list so the gate count in it cannot rot.
- **A "shipping it as a module" section in `doc/EXTENDING.org`.** The guide
  covered tiers 0 through 3 and stopped at the edge of the user's own
  configuration file; this is the step after, for somebody packaging an
  extension other people install. The `.asd`, why to depend on `latticewm` and
  nothing narrower, the enable/disable contract, not taking a key without
  saying so, offering an option rather than a constant, testing, and what to do
  about versions.
- **The integration suite drives both ends of the supported river range.**
  Against 0.4.5 (interface version 4, the floor) and 0.4.6 (version 5, which
  the vendored XML was generated from). The two runs assert different things:
  the floor run says every request this program sends is one an older river
  understands, and the ceiling run says every event it binds for is one it can
  actually decode. Only the first was ever in doubt out loud; the second is the
  one that fails silently. `src/protocol/PINNED` said both `capture_sessions`
  handlers were "covered by the unit suite and by nothing live", which was
  honest and is no longer true.
- **Motion crosses the screen boundary.** Walking off the edge of one monitor
  arrives on the next one, at the place you last stood there. Motion in this
  program is continuous across every other boundary — out of a split when the
  direction crosses its axis, into the lattice cell next door through the edge
  you left by — and the screen was the last one it was not crossing, which made
  two monitors feel like two window managers. It costs no key, and with one
  monitor there is nothing in any direction so nothing changes.
  `*motion-crosses-outputs*` turns it off.
- **`focus-output` and `send-to-output`.** Eighty commands and not one of them
  named an output: per-output workspaces have worked for a while — each screen
  shows its own, they trade rather than collide, the arrangement survives an
  undock — and the only way to reach the other one was `workspace N`, which
  puts N on the screen you are already looking at. Both new verbs are
  compositions rather than algorithms, because the cursor is one place in one
  model: focusing another screen is a jump into the workspace it displays, and
  sending is `send-to-workspace` with the number looked up instead of typed.
  `Ctrl+Shift+Super+`(direction) sends; focusing is deliberately unbound,
  because the arrow keys already do it.
- **Per-workspace focus memory** (`*remember-place*`). Switching to a workspace
  put the cursor at its first leaf, always. On one monitor that is a small
  annoyance you stop noticing; with two it is what made crossing between
  screens not worth doing. Recorded on the workspace rather than the output —
  a workspace moved to the other screen takes its place with it — and a
  remembered path that no longer leads anywhere goes through `repair-path`
  like every other stale path here.
- **Timers** (`add-timer`, `remove-timer`). Nothing in this program happened
  because time passed: every redraw was caused by a key, a window, a monitor or
  a client. `wait-for-work` has always taken a timeout and had always been
  handed the same constant; a timer is that number becoming a question. Timers
  are registered by name, so loading a configuration file twice leaves one
  clock rather than two — the mistake `add-hook`'s docstring records this
  project losing an afternoon to.
- **`wl_surface.frame`.** There was no frame callback anywhere in `src/`, so
  drawing was opportunistic: a drawer decided it had something new and
  committed, whether or not the surface was on a screen anybody could see.
  `draw-when-ready` paces a drawer to the compositor and keeps only the newest
  redraw, and the empty-pane outlines — which redraw on every relayout,
  including the ones a pointer drag produces — now use it. The wait is bounded
  by `+frame-patience+`, because a surface that is occluded is never told to
  draw again and a redraw deferred behind that callback would wait forever.

### Changed

- **The river version check is a floor and a ceiling instead of an equality,
  so a newer river works.** LatticeWM refused to start against any river whose
  `river_window_manager_v1` was not the exact version its vendored XML
  declared, in either direction. Since river changes that interface inside a
  patch release, and since distributions upgrade river without asking, that
  meant a login screen that refused over a protocol change which was purely
  additive. It now refuses only *below* its floor — the oldest version carrying
  every request it sends — and binds at `min(offered, ceiling)` above it.
  Wayland obliges the compositor to speak the version a client bound, so a
  river released after this build answers in the dialect this build was
  compiled for, losing the features added since and nothing else. In practice
  one build now serves river 0.4.5 through anything newer;
  `latticewm --version` prints the range.

  The equality was written against a real hazard — a pre-release protocol can
  change what a request *means* without bumping its number — but it never
  addressed that hazard, because a river that does so still advertises the same
  number and still passes an equality. What it caught was the announced, polite
  case, which is the one Wayland already makes safe, and it caught it by
  refusing to start.

- **Every protocol global is now bound at a version this build can decode.**
  `river_layer_shell_v1` and the three input protocols bound at whatever river
  advertised, which is a client promising to understand events its generated
  bindings have never seen; the broken promise arrived as `dispatch-one-event`
  logging "undecodable event ignored" at `:debug`. All six protocols now have a
  ceiling constant, all six are clamped to it, and gate 5 checks all six
  against the vendored XML rather than two. The one function that decides any
  of this is out of `bind-one-global` and under test — it needed a live
  `wl_registry` to reach, so nothing had ever asked it a question.

### Fixed

- **"Any key closes this" was false, and it is the first sentence a new user
  reads.** The welcome overlay, the keymap overlay, an apropos listing and the
  undo history all print it; `*help-visible*`'s own docstring calls the rule
  "any key puts it away". The branch implementing it lived in `handle-key`,
  which river only ever reaches for a key that is *bound* — a compositor
  delivers to the focused window everything the window manager did not ask for
  — so the rule meant "any Super chord closes this". On a genuine first run,
  Escape, space, Return, `q` and `x` each left the overlay exactly where it
  was, in the sixty seconds that decide whether somebody keeps the program.

  The dismissal was not merely unwritten, it was *unreachable*: with an overlay
  up and nothing else pending, `capture-armed-now-p` answered NIL, so the
  capture bindings were disabled and river was never going to hand over the
  keystroke at all. An overlay now arms them, `handle-captured-key` takes the
  overlay down without consuming the key — so the keystroke still does its job,
  which is the lesson "the first super return did not open term" already
  bought once — and the shipped `capture-keys` gained the function keys, Page
  Up, Page Down, Insert and Menu, so the sentence is true of every key a person
  presses rather than of the ones that happened to be readable. Bare modifiers
  are deliberately still excluded. Asserted in the unit suite, and against a
  real compositor in `make integration`, which is the only place that can ask
  whether river was actually told to enable the bindings.

- **The declared minimum SBCL was not a version the project had ever been run
  on.** `latticewm.asd` said 2.2.6 and its docstring said "the oldest SBCL this
  project is known to work on". The `plain` CI job was built for the express
  purpose of asking whether that was true, on Ubuntu's 2.2.9, under a comment
  calling itself "this project's only empirical answer" — and it had answered
  *no* on thirty consecutive runs, which nobody read.

  The defect was in a test helper, not in the program: `with-captured-log` bound
  its variable only *after* running its body, and every call site ended its body
  with that variable. SBCL 2.6 deletes the reference because its value is
  discarded; 2.2.9 does not, so four tests in the suite covering `guarded`,
  `best-effort` and `with-abandon` — the error-handling substrate the whole
  program rests on — died on an unbound variable without reaching an assertion.
  The variable is a symbol macro now and reads the same inside the body and
  after it. The floor turns out to be true: the whole build is green on 2.2.6,
  2.2.9 and 2.6.6.

  A new `floor` CI job runs the declared minimum rather than something above
  it, reading the number out of `latticewm.asd` with the same `sed`
  `bootstrap.sh` uses, so there is no second copy to go stale. A claim about a
  version nothing runs is the shape this whole workflow exists to abolish.

- **The generated documents were not reproducible across supported compilers,
  so the `surface` gate could not go green on its own runner.** `make surface`
  produced a byte-identical tree on 2.6.x and a different `EXTENSION-SURFACE.txt`
  on 2.2.9. The difference was anonymous functions in the `read by:`
  cross-reference lists — entries like `(lambda (condition17) in
  emit-window-management-state)`, where `condition17` is a *gensym counter*:
  a fact about how many times `gensym` had been called during compilation, not
  a fact about the program. Newer SBCL records those inner lambdas and 2.2.9
  does not record them at all.

  `option-readers` now folds an anonymous reader to the named function
  containing it, and drops it when there is none, so the list contains only
  things a person can go and look at. The six documents are byte-identical on
  2.2.6, 2.2.9 and 2.6.6. This is the third instance of the same class the
  changelog already records twice — a generated document whose content depends
  on the machine that generated it — and the first one where the dependency was
  on the *compiler* rather than on the filesystem.

- **`install-check` failed on CI because its own stated precondition was false
  there, and the run wrote into the home directory it was written to protect.**
  Every scratch prefix came from `mktemp -d "${TMPDIR:-/tmp}/..."` under a
  comment asserting the result is not inside `$HOME`. GitHub Actions sets
  `TMPDIR=/home/runner/work/_temp`, so it was, and `install.sh` reads exactly
  that to choose between a system install and a home install — so the check
  took the home branch, wrote a `wayland-sessions` entry outside the scratch
  prefix and into the real home, and then correctly reported that the session
  entry was missing from the prefix. The prefixes are rooted at `/tmp`, and the
  precondition is asserted rather than assumed: a check whose premise is false
  on the only machine that runs it is not a failing check, it is a check that is
  not running.

- **`make image` failed with eighteen frames of SBCL backtrace on an SBCL that
  cannot compress a core, and the declared floor did not know that was
  possible.** `latticewm.asd` reasons the 2.2.6 floor entirely from the release
  at which core compression became zstd and its levels became 0..22 — correct,
  and silently assuming an SBCL of that version can compress at all. It is a
  *build-time option* of SBCL, so the version is necessary and was never
  sufficient. Found by running the new `floor` CI job locally before trusting
  it: the official x86-64 binary tarballs for 2.2.6 and 2.2.9 have no
  compression support, which is unlucky in the exact place it matters, because
  they are what a person installs by hand when they want an old SBCL to check
  this floor with. Distribution packages generally do have it.

  What arrived was an unhandled `SIMPLE-ERROR` — *"Unable to save compressed
  core: this runtime was not built with zstd support"* — at the end of a build
  that had otherwise passed every gate and every check, naming neither this
  project, nor the variable that turns compression off, nor the fact that
  everything except the dump had succeeded. `tools/image.lisp` asks before it
  dumps now and says all of that in a sentence. It refuses rather than falling
  back to an uncompressed image, because `make install` installs what `make
  image` produced and `install-check` has a size ceiling for precisely that
  accident. Nothing about the floor changes: the program builds and passes on
  an SBCL with no compression at all.

- **`install-check`'s size ceiling had stopped catching the one bug it exists
  for.** It refuses an installed binary over 60 MB, on the reasoning that the
  compressed image is 13 MB and the uncompressed one is 190 — a fourteen-fold
  gap with the ceiling in the middle. Measured today, on the same command, they
  are 12 MiB and 52 MiB: the compressed image barely moved and the uncompressed
  one lost two thirds of its weight. So an uncompressed image had quietly slid
  *under* the ceiling, and the check written for exactly one bug — "somebody
  installed the output of `make image-fast`" — would have passed it silently.
  The ceiling is 30 MB now, which restores the property rather than the number:
  two and a half times the compressed image, and well under the uncompressed
  one. Found by measuring rather than by reading, which is the only way this
  class of staleness is ever found.

- **This file's own header described a check nobody had written.** It said
  "gate 19 holds the man pages and this file to the same number". It held the
  man pages; nothing in `tools/gates.lisp` had ever opened `CHANGELOG.md`. That
  is gate 12's disease — a sentence about the program that nothing can see —
  occurring inside gate 19's documentation. Gate 19 now checks that the version
  in `VERSION` has a heading of its own here, which fires exactly when a version
  has been bumped without being written down.

- **Gate 1 said "zero compiler warnings" and did not compile `examples/`**, so
  the build printed `The variable COLUMNS is defined but never used` from
  `examples/05-status-line.lisp` on every run, underneath a gate saying there
  were none. The parameter is declared ignored, and gate 1 now compiles the
  worked examples — globbed, so one added tomorrow is covered on the day it
  lands. This is the fourth file the "compiled by nothing" hole has been found
  in, and the one with the largest audience: `examples/` is what
  `doc/EXTENDING.org` sends a stranger to read first.

- **The shipped status-line example's clock showed the time of the last layout
  change.** `clock-segment`'s docstring said the time was "asked fresh every
  frame", which was true, and there were no frames. Sit still for twenty
  minutes and it read twenty minutes ago — worse than no clock, because a wrong
  clock is believed. It ticks now, and turning the segments off takes the
  wakeup off with them.
- `with-example` restored methods and option values and not timers, so the
  clock above would have outlived the test that loaded it and fired on a world
  that had been thrown away. The list of globals an example can touch is the
  list of things that macro has to put back, and it is three long now.
- `output-showing-workspace` was answered in the runtime and motion needed the
  same question answered in policy, which may not call the runtime. It moved to
  `p:output-showing` rather than being copied.
- `CONTRIBUTING.md` still said `examples/` was load-bearing for gate 6. It was,
  and stopped being when the floors moved to `lattice/` alone.
- **`make integration` failed against a river inside the range it now
  supports.** Three checks asserted that river had reported a
  `capture_sessions` count, which is a `since="5"` event; against river 0.4.5,
  which offers interface version 4, the suite bound at 4, was correctly never
  sent the event, and reported the protocol working as three failures. The
  suite had outlived the equality it was written under — it still assumed the
  running river's version was the vendored one. Not having been told and having
  been told zero are different states, the model already keeps them apart, and
  the harness now reads which one it is: a version gap is reported as its own
  category, never fatal, naming both numbers, and separately from the things a
  headless backend cannot have. The half of the section that holds at any
  version — that nothing claims to be recording — still runs.
- **`make integration` started Xwayland on every run, having tried not to.** It
  set `XWAYLAND=0` in river's environment, a variable neither river nor wlroots
  reads, with a comment explaining that nothing there needs Xwayland. True, and
  it started anyway, costing the second the comment said it saved. It becomes
  fatal wherever `/tmp/.X11-unix` is not a real directory — WSL makes it a
  symlink, and wlroots refuses one — where river exits before creating its
  Wayland socket and the suite reports that river would not start. river's own
  `-no-xwayland` flag does what was meant.
- **One integration check raced the redraw it was checking.** The echo area's
  double-buffer assertion read the committed canvas the instant a roundtrip
  returned, which assumes the notification was painted inside it; the redraw
  can land in the next render sequence. A run that lost the race claimed the
  echo area had overwritten the buffer river was reading, which is an alarming
  thing to be told and was not true. It polls now, like the buffer-release
  check beneath it that was already written that way.
- **A fresh clone printed a backtrace instead of "run ./bootstrap.sh".**
  `tools/prelude.lisp` checks the SBCL floor by loading `latticewm.asd` before
  it checks for missing dependencies, and that file declares
  `:defsystem-depends-on ("wayflan-client")` — so on any machine without the
  dependencies, which is every fresh clone and the entire situation
  `missing-systems` exists for, the load signalled `MISSING-DEPENDENCY` and the
  useful message forty lines below was unreachable. The comment beside it had
  reasoned about a *missing* `.asd` and not about a present one that cannot be
  read. Found by running the build on a second distribution with no Quicklisp
  in it — the same way the Fedora bootstrap failure was found, and for the same
  reason: the author's machine has had the dependencies since before that file
  existed.
- `tools/integration.lisp` now asks river whether it answers a frame callback,
  beside the check that it releases a buffer. Both are inbound obligations,
  both were invisible to gate 8 because it faces outward from our code toward
  the protocol, and neither is answerable by a suite with no compositor.

- `flake.nix` declared `licenses.bsd3` beside 674 lines of GPLv3. Both `.asd`
  files had already been corrected from `BSD-3-Clause`; the packaging metadata,
  which is what `nix search` prints and what a distribution packager reads, had
  not been.
- The version was written out in four places and the sole git tag matched none
  of them. It is now read from `VERSION` everywhere.
- Line endings are pinned to LF by `.gitattributes`. A checkout that gave
  `install.sh` CRLF failed with `/bin/sh^M: bad interpreter`, which names
  neither the file that is wrong nor what is wrong with it.
- `make install` shipped the 190 MB uncompressed image. `image` forced
  `LATTICEWM_COMPRESS=0` and `release` — named by no document, no CI job and
  no gate — produced the 13 MB one, so the nix path shipped 13 MB and every
  other Linux shipped 190.
- No `DESTDIR`, so no distribution could package this. `install.sh --destdir`
  and `make DESTDIR=… install` now stage correctly, with `--no-config`
  implied; `install-check` runs the staged path and asserts the launcher and
  the session entry name the *prefix* rather than the staging root.
- The SBCL floor is declared (2.2.6, for zstd core compression at level 22)
  and checked in `latticewm.asd`, `tools/prelude.lisp` and `bootstrap.sh`.
  `bootstrap.sh` used to print the version and check nothing.
- **The Quicklisp dist is pinned.** `bootstrap.sh`'s header claimed the nix
  and non-nix paths "compile the same source"; `quicklisp-quickstart:install`
  was called with no dist pin and took whatever was newest on the day it ran,
  so the claim described an intention rather than a mechanism and CI's `plain`
  job compiled a different wayflan from the `check` job on a schedule nobody
  controlled. `QUICKLISP_DIST=2026-01-01` is the same tree the nixpkgs wayflan
  package pins, which is what makes the sentence true.
- **The checksum moved onto the file that moves.** `QUICKLISP_SHA256` pinned
  `quicklisp.lisp`, the bootstrapper, which the comment beside it correctly
  described as byte-identical for years — a checksum on the one thing that
  cannot move and none at all on the thing republished monthly.
  `QUICKLISP_DIST_SHA256` verifies the installed `distinfo.txt`; the fetch
  itself is `http` because Quicklisp's own client speaks nothing else, which
  is exactly why the verification exists.
- `install.sh --help` ended mid-clause: it was `sed -n '2,40p'` over a header
  that runs to 41. `make help` had the same bug in the other direction and
  printed `LISP ?= sbcl` as though it were help.
- `make -j check` raced three SBCLs onto one fasl cache with no locking.
  `.NOTPARALLEL:`.
- **The generated documents were not reproducible**, so "generated, so it
  cannot drift" could never have been checked: `doc/OPTIONS.txt` line 1 held
  the author's home directory, `doc/EXTENSION-SURFACE.txt` held his build tree
  on four lines, and `read by:` came out of an unordered cross-reference table.
  `make surface && git diff --exit-code doc/` runs in CI now.
- `doc/HOOKS.txt` said every hook below is attached and watched firing, above a
  body in which sixteen of eighteen printed `attached: 0`. Both were true —
  `attached` counts the generating image, which loads no tests.
- **`restart-wm` did not restart.** Bound to `Shift+Super+r`, it cleared the
  running flag and exited; `install.sh` writes `exec river -c latticewm`, which
  runs the client once and does not respawn it, so the user was left with their
  windows, no keymap, and recovery by way of a TTY.
- **The state file's version gate destroyed the file it refused.** Roll back
  after testing a build and the newer layout was gone before you could return
  to the build that wrote it. It is renamed to `state.lisp.v<n>` first.
- **`--eval` exited 0 on evaluation failure.** The wire protocol is
  `(:ok …)`/`(:error …)`; the client printed the distinction and discarded it.
- **Every closed window leaked a compositor object and a proxy** for the life
  of the session. `window-destroy` and `node-destroy` were wrapped, exported,
  documented and called by nothing.
- **Fullscreen used the cursor's output, not the window's**, so fullscreening a
  window on the second monitor from the first put it on the first.
  `output-of-window` existed, was exported, and was called by nothing.
- **Every overlay was drawn into the buffer the compositor was reading.** One
  canvas per overlay, no `wl_buffer.release` listener anywhere in `src/`, no
  `wl_surface.frame` callback, and the `canvas` docstring stated the
  consequence as though it were a feature: "the compositor is looking at the
  same bytes we are, so a write is visible as soon as the surface is
  committed." The vendored `src/protocol/wayland.xml` says the opposite in as
  many words. Overlays now own a small pool, the release event is handled, and
  a frame is drawn into a buffer river is not reading.
- **The damage tracking computed the damage and threw it away.** Two drawers
  record every rectangle they touch so the next frame clears exactly those —
  "a full-screen clear is two million writes for a few outlines" — and then
  `overlay-commit` told the compositor the whole surface had changed, forcing
  the full texture upload the bookkeeping existed to avoid. The record moved
  onto the canvas, where it is also what the damage is computed from.
- **`*overlay-buffer-idle*`'s arithmetic was wrong by 8×** in its own favour:
  `make-canvas` multiplies by the output scale before computing the stride, so
  the "about four megabytes" full-screen canvas is 33 MB on the 2× panel the
  sentence was written on. It is a list of overlay kinds now, defaulting to
  `(:help)` — large and rare — rather than `t`, which had the drawn map doing
  `mkstemp` + `ftruncate(33MB)` + `mmap` twice per wobble of a continuous zoom.
- **Undo was bolted to `run-command`**, which is one of four doors into the
  layout. `Super+;`, the control socket and a SLIME connection — the three the
  program exists for — changed the tree with no undo recorded at all, while
  every inert arrow key deep-copied every workspace to record nothing and a
  nineteen-name `*undo-exempt-commands*` deny-list papered over the arithmetic.
  Undo is now taken at settle points: `note-layout-settled` compares the tree's
  signature against a baseline and copies only on a real change, and it is
  called after commands, after the control socket, and after the REPL queue
  drains. `load-state` re-baselines against the layout it restored.

- **The flagship extension discarded whatever policy was already installed.**
  `lattice:enable` was `(setf p:*policy* (make-instance 'lattice-policy))` and
  `lattice:disable` was a fresh `conventional-policy`, so loading
  `examples/03-master-stack.lisp`, running `(master-stack)` and then enabling
  the lattice threw the master-stack policy away without a word — and disabling
  did not give it back. The teaching material and the flagship demonstrated two
  idioms that could not be used together, in a project whose central open
  question is whether a *second* party can extend it. The lattice's methods now
  specialise on `lattice-mixin`, which `enable` composes over the class of the
  policy in force with `change-class`, so slots survive and `call-next-method`
  reaches the policy underneath; `disable` restores the class it saved.
  `doc/EXTENDING.org` says which idiom to write and why.
- **`install-vocabulary` could leave the extension half installed.** It was
  `(ignore-errors (use-package '#:lattice package))` under a `handler-bind`
  hunting for `cl:continue` or `sb-impl::take-new`; with neither restart
  present the error escaped, the `use-package` was abandoned partway, and how
  many names had been imported first was unspecified — behind one `:warn` line.
  Names already spoken for are `shadowing-import`ed first, so a collision costs
  one name rather than an unknown prefix of the vocabulary.

- **`border-color` was a closed `cond` forty lines from `font-for`, which had
  solved the same problem correctly.** `font-for` takes a role keyword in
  dispatch position and its docstring celebrates that "an extension can invent
  one"; `border-color` encoded the three focus states in a five-branch `cond`,
  so a policy wanting a fourth border state — urgent, tagged, recording — forked
  the branch, on the decision that runs per window per frame. It is now the
  composition of `border-state`, which says which state a border is in, and
  `border-color-for`, which says what that state looks like, with the state in
  dispatch position for both. Each shipped state is one method reading one
  option, so it is exactly as replaceable as an invented one, and a state
  nobody gave a colour draws a plain border rather than stopping the frame.
- `*lattice-border-parity*` is gone. Its own docstring said it was superseded
  by `*coordinate-tint*`, and the branch in the lattice's `border-color` was
  kept alive to satisfy it — a superseded knob surviving the build that exists
  to find dead knobs. The `:lattice/parity` property and `tag-cell-parity`,
  which existed to feed it, went with it.

- **A modal layer could declare its keys readable and never be handed one.**
  `capture-keys` became a policy generic because the set of keys the window
  manager may ever read was a `defparameter`; *when* it reads them stayed an
  `or` of three terms in `seats.lisp` that no method could reach — so the
  fix looked complete and the feature it was for was still impossible.
  `capture-wanted-p` is the other half. The prompt term stays in the runtime,
  because the minibuffer cannot read a line if the bindings are disabled and a
  policy answering NIL would break the mechanism it would have to use to say
  so. The answer is also normalised to T or NIL now: it could return the
  pending submap itself, and the caller compares it with `eq`, so two chords in
  a row disabled and re-enabled two hundred bindings to arrive back where they
  started.

- **The lattice grew for as long as the session ran.** Arriving at a cell
  creates it, because focus has to rest on something, and nothing ever took
  one away — `tidy-grid` is deliberately manual. So crossing the plane left a
  cell behind per step, `container-addresses` sorted the accumulated pile on
  every relayout, `layout-node` walked it, and `serialize-node` wrote it to the
  state file forever. `*tidy-on-leave*` (default T) drops the cell you leave
  when arriving there is all that ever happened to it; it refuses a cell with
  anything in it, a cell somebody named, and the last cell standing. Turning
  it off restores the old behaviour, for anyone who wants the drawn map to
  show where they have been.

- **The per-frame paths allocated in seven places that had no need to.**
  `emitted` keyed one hash table on a freshly consed `(window . property)`,
  so every property of every window cost a cons and an `equal` hash on every
  frame, and forgetting a window meant walking the whole table; it is two
  levels of `eq` table now. `compute-layout` and `solo-windows` each asked
  `output-content` for every output, so a relayout asked the policy twice —
  `output-contents` asks once and both take the answer. `render-order`
  `copy-list`ed and `stable-sort`ed to do what a two-bucket partition does,
  `layout-node` built a list of what it had already placed and `member`ed it
  with a function test, `default-address` on a sequential container built the
  whole address list to take its first element, and the empty-pane hint
  `length`ed three consed lists to count windows (`node-window-count`). The
  three remaining `(dolist (window (all-windows)))` loops — two in `relayout`,
  one in the pointer hit test, which runs per motion event — consed a list of
  every window to walk it; `do-windows` walks the table.

- **One layout change asked river for N+1 manage sequences.** `request-manage`
  sent `manage_dirty` every time it was called, and every caller calls it
  unconditionally — correctly, since none of them can know what the others just
  did. River answers all of them with one sequence. It sends one `dimensions`
  event per resized window and `windows.lisp` calls `mark-dirty` for each, so
  resizing a workspace of six windows asked for seven round trips of a protocol
  whose own docstring says it is not a frame clock. A `manage-requested` flag,
  set inside the `best-effort` and after the request, cleared at
  `:manage-start` before the body of the sequence runs — so an ask made inside
  a sequence is a real ask for the next one, and a send that fails leaves the
  flag alone rather than leaving the window manager quietly deaf.

- **A plane inside a plane was two places at once.** `cursor-grid` searched the
  cursor's ancestor chain backwards and returned the *innermost* grid;
  `cursor-cell` ten lines below it and `grid-path` in `commands.lisp` searched
  forwards and answered about the *outermost*. Every caller pairs them, so
  `goto-cell` called `ensure-cell` on the inner plane and jumped the cursor to
  a path resolved against the outer one, and `cell-path` — whose whole
  docstring is about not making exactly this mistake — named a top-level cell
  of the root. `cursor-plane` is one walk returning the grid, the cell address
  and the path to the grid together, and the other three are one line each on
  top of it. `on-focus-change` was already right, by looping over every grid in
  the chain rather than picking one.

- **Turning an input setting off did nothing.** `apply-device-settings`
  filtered the policy's answer on `(null value)`, so every pair whose value was
  false was dropped on the floor: `(setf *tap-to-click* nil)` sent nothing and
  the touchpad went on tapping, and so did the rule
  `("Logitech" :natural-scroll nil)` — the shape of the example in
  `*natural-scroll*`'s own docstring. Everything above that line was correct
  and said so: `option-settings` sends the six meaningful booleans either way
  and explains why in a comment, `*input-rules*` documents that a rule which
  does not mention a key does not set it, and two tests assert that the plist
  carries `:natural-scroll nil` when a rule asks for it. The plist was right
  all the way down and its last reader threw those pairs away. `settings-to-send`
  is that decision with a name and a test: absent means leave it alone, present
  means a value, whatever the value is.
- `map.lisp` argued for its own existence in the present tense from a feature
  the program does not have — "nothing resizes to enter or leave it, so
  hold-to-peek is instant". There is no hold-to-peek: it needs `modifiers_watch`
  on `river_xkb_bindings_seat_v1`, nothing sends it, and `seats.lisp` records
  deleting the handler that waited for `modifiers_update` rather than wiring it
  up. The half of the argument that survives is the half that matters and is
  enough on its own. The `modifiers_watch` wrapper's docstring and DESIGN's
  open-question block say the same thing now.

- **Gate 6's floors were defending the tutorial's line count.** They were set at
  exactly the number the tree produces — 15 generics and 22 methods, the union
  of `lattice/` and `examples/`, with zero slack on either — so deleting any one
  worked example failed the build. An example you cannot delete is not an
  example. The floors are now sourced from `lattice/` alone (12 and 13); gate 6
  still *loads* `examples/`, which is the check that has actually caught
  something. And the number is printed twice, because 15 is measuring n = 1: the
  lattice supplies 12 of those 15 generics, and everything else outside `src/`
  supplies 7. The second figure is the uncomfortable one and is the one to argue
  with.
- **Gate 3's line budget counted comments.** `*lattice-line-budget*` was 2,600
  *raw* lines against a tree of 2,142, of which 293 were blank and 265 were
  comment — so a quarter of what it measured was how much the author explains
  himself, and the cheapest way to buy headroom was to delete an explanation.
  That is old gate 6's disease, sitting four lines under a comment congratulating
  the file for having cured it. It counts code lines now, through the same
  `code-of` that already makes the rest of gate 3 immune to being told it passes.

- **Four gates whose failing half was unreachable.**
  - Gate 15 decided whether a total override composes by looking for the
    *symbol* `call-next-method` anywhere in the method's form — no package
    check, no evaluation-position check. `'(call-next-method)` quoted satisfied
    it. It now requires a written call: operator position or after `#'`, and
    quoted subtrees are not walked. What it still cannot see —
    `(when nil (call-next-method))` — is said out loud rather than left to be
    found.
  - Gate 16's document search treats a space as a name boundary, and
    `src/package.lisp` exports thirty-two ordinary English words. Any sentence
    containing "window" kept the export `window` alive, so roughly thirty
    published names could not be reported dead however dead they were. `.org`
    files are now searched for names that are marked up as names — `~name~`,
    `=name=`, a source block, a `#+` line — which is the distinction org
    already draws and this tree already writes.
  - Gate 17's remedy is a way out of gate 17: its population is options whose
    bare name matches a generic's, and the failure message ends "rename one of
    them". Rename the option and the gate enumerates nothing and passes, with
    the user in the state the preamble calls the failure. The population has a
    floor now.
  - Gate 18 is the same shape: its population is files literally named
    `defaults-*.lisp`, there is one left, and deleting the prefix from it would
    make the gate govern the empty set forever. Also floored.
- `examples/01-focus-follows-mouse.lisp` read `:rect-index` as though it were
  part of the world. It is an artifact `emit` writes after a layout, so before
  the first frame there is no table and `(gethash node nil)` is a type error,
  not a miss — and the method is installed on `conventional-policy`, so every
  focus change before the first frame died, in extensions that had never heard
  of the example. `motion.lisp` and `server.lisp` both already asked for the
  index as a thing that might not be there; this was the one place that
  assumed.
- `PLAN.org` §generics disagreed with itself in three numbers and with the
  program in a fourth: the prose said sixty-six, the quoted ceiling said 65,
  the next-one-to-argue-about said sixty-seven, and the `#+CLAIM:` said 66
  while the surface was at 69. Gate 12 caught the claim, which is what it is
  for; the other three were sitting in the same paragraph.
- Gate 12 read one kind of prose out of the three it claimed jurisdiction over,
  and evaluated claims into an image seven later gates go on to question.
  - **The man pages were on the current list and were being read by nothing.**
    `marked-tokens` wants a *pair* of `~` or `=` on a line, which roff never
    writes, and `earmuffed-p` refused the `\-` roff spells every hyphen as. So
    `doc/latticewm-config.5` named forty earmuffed options — `*smart-gaps*`
    twice — and the check that exists because of `*smart-gaps*` validated none
    of them. Roff has no asterisk markup, so those lines are now read whole,
    escapes undone, as a source block is. 42 names checked.
  - **Docstrings are read now**, which is where most of this project's
    load-bearing prose actually is: gate 2 asks whether a docstring exists and
    nothing asked what it said. The discriminator is case — code is written in
    capitals here and emphasis in lowercase — which is org's `~...~`
    distinction spelled in a convention docstrings already follow. 86 names
    across 1420 docstrings; it found three shouted emphases, which were
    rewritten rather than exempted.
  - **A claim can change the image, and gates 14, 15 and 17 all read the image
    afterwards.** The paragraph in gate 12 asserting that it ran after every
    gate that asks the image a question was describing an intention. The image
    is now fingerprinted before and after each claim — every option and its
    value, every hook and its attachments, the command count, the method count
    of every generic on both surfaces — and a claim that moved it fails naming
    itself.
  - `*generated-documents*` was a `defparameter` with a five-line docstring and
    exactly one reader in the tree: its own definition. It also named five
    files where `make surface` writes six, so `doc/HOOKS.txt` was generated,
    installed, advertised in README and listed nowhere. `doc/*.txt` is
    enumerated against it now, with a second list for the one file in there
    that is somebody else's licence text.
- The mixin recipe in `doc/EXTENDING.org` set a `*previous*` that the program
  does not have and the example never defined, and its `disable` half — the
  whole reason for saving the class — was described but not shown. The saved
  class now rides on the mixin, which is the argument for writing a mixin.

- `src/policy/protocol.lisp` opened by citing a build gate that did not exist:
  "it contains no methods, and that rule is enforced by a build gate."
  `grep -rn protocol.lisp tools/ tests/ Makefile .github/` returned nothing —
  `*SMART-GAPS*` in the one file the project hands to strangers, and invisible
  to gate 12 because a file header is neither prose nor a docstring. The gate
  is written (gate 20) and the header now names what is in the file instead of
  under-describing it.
- `flake.nix`'s `buildPhase` was five hand-typed `sbcl --load` lines under a
  comment reading "the same steps `make check` runs", three lines above the
  `installPhase` that gate 9 exists to keep delegating. Six references to
  `installPhase` in `gates.lisp`; zero to `buildPhase`. It runs `make check
  image` now, and gate 21 holds it there on gate 9's terms.
- `tools/gates.lisp` was twenty-one bare top-level forms with no error
  containment between them, so a gate that signalled rather than failing took
  every gate behind it with it. `tools/integration.lisp` wrote that lesson
  down, and gates 13 and 16 wrap their own file reads in the same words; the
  reasoning had reached two gates and not the file. `tools/run-gates.lisp` puts
  a handler between the forms, and a contained error is a failure and not a
  skip.
- Gate 19 read `"twenty"` inside `"twenty-one"` and reported eight documents as
  stale for saying the true number.
- `tests/test-examples.lisp`'s `with-example` promised to clean up after an
  example and did not: no `remove-method`, no option restore, no
  `unwind-protect`. The examples define methods on the shipped policy class,
  and the examples suite runs before the lattice suite in the same image, so
  the whole plane suite ran with `*focus-follows-mouse*` on and example 02's
  `on-window-open` installed. It was correct by string coincidence.
- `adding-a-slot-to-a-live-class-migrates-existing-instances` redefined the
  shipped `c:leaf` from a `defclass` hand-copied into the test file and
  restored it from the same copy, silently dropping the class and slot
  docstrings for the rest of the image on every run. The property is CLOS's,
  not `leaf`'s; it is asserted on a class the test file owns.
- `motion-is-involutive` asserted a general guarantee at the one arrangement
  where it holds — a split with no weights — and `defaults-motion.lisp` stated
  it as general prose. Entry across an axis aligns on the centre of the rect
  you left, which cannot be involutive when the two sides are divided
  differently. Both halves are asserted now, the counterexample included.
- 21 tests were lint rules whose loops made checks that could not fail: an `is`
  per option, per hook, per generic, over universes defined as the fixed point
  of the predicate being tested. Collapsed to one assertion over the collected
  failures, the way `every-symbol-the-core-exports-names-something` already did
  it. The suite went from 1904 checks to 1294 with no loss of coverage, which
  is the honest number.
- `tools/bench.lisp` was compiled by nothing — the third instance of that bug,
  found while the commit fixing the second was still the tip. It is in
  `*loose-files*` now. `tools/test-lattice.lisp` was dead and is deleted.
- `swank.lisp` said "nothing is lost by having SWANK off", which is airtight
  about scripting and wrong about the audience the file names two paragraphs
  earlier. The starter configuration told every new user to `M-x slime-connect`
  to a port nothing is listening on; it now names the three ways in that work
  and the one line that turns on the fourth.
- 17 org links carrying an Emacs `::#anchor` search target, in the current documents, were
  search-target syntax, which GitHub resolves as a path and 404s — the front
  door, broken for everybody who is not reading it in Emacs. The 67 in the
  frozen records are left alone.
- `ASSESSMENT.org` told a visitor the program is "not ready to be somebody's
  daily driver" against `README`'s "working, and used on bare metal". Both were
  true when written; the record is frozen, so it now says at the top what it is
  and where the current status lives.

- **Thirteen protocol requests were called without going through the wire
  layer**, and every one of them was a teardown — three in `layer.lisp`, two in
  `outputs.lisp`, five in `seats.lisp`, three in `surface.lisp`. `wrappers.lisp`
  generates a checked wrapper for all 123 requests and gate 5 counts them, so
  the discipline looked total and was applied to the requests somebody
  remembered to route. The circle closed inside one file: `wm-manage-finish`'s
  docstring reads "Prefer `WITH-MANAGE-SEQUENCE`", and `with-manage-sequence`
  sent `manage_finish` raw. Eleven aliases added, every call site moved, and
  gate 22 now refuses a request named outside `src/wire/` — while still
  allowing the protocol package to name an *interface*, which is how a global
  is bound.
- **`policy/appearance.lisp` was three libraries in one file** because an early
  gate 6 measured a line-count ratio and the file was shaped to keep it honest.
  That gate was replaced three commits later and the shape outlived it. Split
  into `policy/font.lisp` (fonts as data, and the metrics every widget is made
  of), `policy/text.lisp` (pure functions of a string) and what is actually
  appearance policy.
- **The keymap was in `runtime/config.lisp`**, beside the code that finds
  `$XDG_CONFIG_HOME` — ninety-seven lines of `define-key`, the most customised
  object in any window manager, in the file about configuration *files*. The
  five values a person changes first had been moved into `policy/` on exactly
  that argument. It is `policy/keymap.lisp` now.
- **The runtime module was `:serial t` over twenty-nine files**, so editing one
  recompiled most of what followed, and two of the ordering comments disclaimed
  being dependencies in as many words — a narrative encoded as a build
  constraint. Replaced with the reference graph: 117 edges where a total order
  has 406. The load order is unchanged, so a clean build is byte-identical.
- **`src/runtime/font.lisp` held four of the program's functions inside a
  Python string literal** in `tools/psf-to-lisp.py`, a script run by hand when
  somebody changes fonts. The generated table is `runtime/font-table.lisp` now
  and the functions are ordinary source.
- **The re-vendor recipe was the install path for most users and nothing tested
  it.** The pin is exact and the program refuses rather than misbehaves, so on
  most distributions the packaged river will not match and `INSTALL.org`'s four
  steps are what people actually do. `make revendor-check` asserts that a river
  we cannot speak to is refused by name with both version numbers, needing no
  second river; `make revendor-check RIVER_SRC=…` runs the recipe for real. CI
  runs the first.
- **The repository root was seven `.org` files and half a megabyte**, and
  `ASSESSMENT.org` — reachable by no documented path — told a visitor the
  program was not usable. Everything but `README` and `INSTALL` is under
  `doc/` now; nothing is deleted, every one of the 140 org links still
  resolves, and the frozen documents are still frozen. `install.sh` flattens
  them into one `doc/` at the destination — an installed copy has no reason to
  reproduce the repository's layout, and `make install-check` is what caught
  the first attempt putting `FINDINGS.org` in `doc/doc/`.

- **Undo went back to the beginning of time through three of the four doors.**
  `*undo-coalesce-seconds*` merges consecutive steps that share a label, so
  that holding the resize key is one step back rather than forty — and it
  decides by comparing labels. That is right for `resize left`, which repeats
  because the gesture repeats. It is wrong for `from a REPL`, which *every*
  change through SWANK, the control socket and `Super+;` carries: an entire
  session of unrelated changes coalesced into one entry holding the oldest
  tree, and undo jumped all the way back to it. A step is coalescible now only
  when its label came from a command, which is what defaulting the new
  parameter to `(eq label *undo-label*)` says — no call site changed, and a
  door that invents a new constant is covered by construction rather than by
  being added to a list. Found the first time `make integration` was ever run
  on this machine; 1302 unit checks could not see it, because it needs four
  doors, a real compositor and a clock.
- **Two integration checks raced an asynchronous removal and failed about half
  the time.** `window-live-p` goes false the moment river says `closed`; taking
  the leaf out of the tree and running `:window-closed` happen just after, on
  our side. Asserted flat, they were a coin toss — which is worse than always
  failing, because a check that is usually green is one nobody believes when it
  goes red. They poll now, which is what the file already does one screen up.
- **`bootstrap.sh` failed on a stock Fedora and pointed at a backtrace.** One
  of the Lisp dependencies grovels a C header, Fedora's gcc is configured to
  read RPM's hardening specs, and those live in `redhat-rpm-config`, which a
  stock install does not have. The failure was `gcc: fatal error: cannot read
  spec file '/usr/lib/rpm/redhat/redhat-hardened-cc1'`, forty frames of SBCL
  backtrace above the end of `.deps/bootstrap.log`, and all the script said was
  "see .deps/bootstrap.log". It now pulls the first line that looks like a
  cause out of the log, says what it means where it knows, and names the
  package through the per-distro table it already had. Found by running the
  non-nix path on Fedora 44 rather than by predicting it.
- `INSTALL.org` said a C compiler was not needed and named no river build
  constraints beyond the tag. River pins Zig and wlroots hard — `v0.4.6` wants
  Zig **0.16** and wlroots **0.20**, and the failures name neither: a 0.14 Zig
  dies at `build.zig:10` with "'@import' of ZON must have a known result type"
  and a 0.19 wlroots with "unable to find dynamic system library
  'wlroots-0.20'". Ubuntu 26.04 packages neither version; Fedora 44 packages
  both. Both checks are one line and both are written down now.
- **`README.org` and `INSTALL.org` both advertised "1600+ checks"** in the first
  code block a reader meets. True when the suite was 1,904; the collapse of the
  21 lint tests took it to 1,302 and the two headline numbers were left behind.
  Both say 1300+ now. The deflation was deliberate and the headline was not
  updated with it, which is the same shape as every other number this project
  has had in two places.
- **`doc/latticewm-config.5` rendered its own thesis statement with literal
  asterisks** — `*This page is a map, not a reference.*`, org bold syntax in a
  roff file, where every other emphasis on the page is a `.B` line. Gate 12
  reads the man pages now, but it reads them for *names*, and org markup that
  roff prints verbatim is not a name.
- **The working vocabulary was still in no document.** The six generated
  surfaces answer "where do I hang a method" exhaustively and cannot answer
  "what do I write in the body", because the answer is ordinary functions and a
  document generated from a registry holds what a registry holds. `divide-rect`
  is exported, is the load-bearing call in both tier-3 examples, and appeared in
  no file under `doc/`. "The calls, once" in `doc/EXTENDING.org` is the
  eighteen names — geometry, paths, the world, the pointer, the hooks — with
  what each is for and which of them must not be reimplemented.

### Added

- Gate 20 — no methods in `src/policy/protocol.lisp`, which its own header had
  claimed a gate enforced.
- Gate 21 — `flake.nix`'s `buildPhase` delegates to the Makefile, on gate 9's
  terms.
- Gate 22 — every protocol request goes through `src/wire/`.
- `examples/05-status-line.lisp`, the thing people ask for first: the time, the
  load average, and how many windows are in a workspace you are not looking at.
  Twenty lines, no new class, no second process, and `call-next-method` so that
  the shipped line survives and a second extension doing the same thing appears
  as well as yours. The third segment is the argument for the whole approach —
  it is a fact about the layout, which nothing outside the window manager can
  produce.
- A vocabulary section in `doc/EXTENDING.org`. Nine words the whole corpus uses
  as though you already had them, defined once.
- `doc/EXTENSION-SURFACE.txt` is grouped by protocol. Every paragraph of its
  preamble explains that the shipped defaults sit on six protocol classes, and
  then the list gave no sign of which generic belonged to which.
- `CONTRIBUTING.md`, an issue template, an extension-point issue template and a
  pull request template. Twenty-one gates are a superb instrument for one
  author and a wall to the second, and `.github/` held `workflows` and nothing
  else — no warning anywhere about what a first branch has to survive.
  `CONTRIBUTING.md` is on gate 19's document list from the day it was written,
  because the number it tells a newcomer is how many ways their branch can
  fail.
- Dist metadata in both `.asd` files: `:long-description`, `:homepage`,
  `:source-control`, `:bug-tracker`, `:mailto`. Quicklisp, ocicl and qlot read
  a system definition and none of them read a README.

- Gate 19 — the project says the same thing about itself everywhere it says
  one: licence, version and the number of gates that run.
- `make dist`, and this file.

## 0.1.0

The first version. A window manager for the river Wayland compositor, written
in Common Lisp, extensible from a live image over a Unix socket. `README.org`
is the tour and `doc/EXTENDING.org` is the guide; `PLAN.org` and `FINDINGS.org`
are the record of how it got here and are append-only on purpose.

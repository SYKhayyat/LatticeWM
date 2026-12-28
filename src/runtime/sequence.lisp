;;;; runtime/sequence.lisp --- The manage/render loop, and the watchdog.
;;;;
;;;; THE MOST DELICATE CODE IN THE PROGRAM, and it used to sit in the middle of
;;;; a 690-line file it shared with a REPL server, a keyboard capture table and
;;;; the output registry.  It is here on its own because it deserves to be read
;;;; without scrolling past any of those.
;;;;
;;;; THE LOOP, from river's own specification:
;;;;
;;;;   1. Server sends all state changes since the last manage sequence, then
;;;;      manage_start.
;;;;   2. Client modifies window-management state and rendering state, then
;;;;      manage_finish.
;;;;   3. Server sends the new state to the windows and waits for responses.
;;;;   4. Server sends new window dimensions to the client, then render_start.
;;;;   5. Client modifies rendering state, then render_finish.
;;;;   6. If dimensions changed, go to 4.  If manage-requiring state changed,
;;;;      or the client sends manage_dirty, go to 1.
;;;;
;;;; A manage sequence is *always* followed by at least one render sequence.
;;;; Several render sequences may happen consecutively — a window changing its
;;;; own size causes one — so a render handler must be cheap and idempotent.

(in-package #:latticewm/runtime)

;; A SEAM, NOT A STUB.  #16 needs the manage sequence to rebuild gesture
;; objects, and gestures are a later file because a recognised gesture runs a
;; command through AFTER-COMMAND, which is here.  Declaring the function's type
;; lets this compile a correct call without teaching it that the answer is
;; always NIL -- the mistake that turned a return value into a TYPE-ERROR in
;; #23.  A stub here would be compiled *while this file is compiled*, everywhere.
(declaim (ftype (function () t) sync-gestures))
(declaim (ftype (function () t) sync-modifier-watch process-modifier-changes))
;;; ------------------------------------------------------------- the loop

(defun mark-dirty ()
  "Note that the layout needs recomputing, and make sure it happens.

Inside a protocol sequence this only sets the flag — the sequence we are
already in will do the work, and asking for another would be a wasted round
trip.  *Outside* one it also asks river for a manage sequence, because
otherwise nothing would ever collect the flag.

That second half is not an optimisation, it is the difference between a
command working and not.  Commands invoked from a key binding run inside a
manage sequence and were fine; the identical command invoked from a REPL or a
script set the flag and stopped, so the model changed and the screen did not.
Zoom looked completely broken while being completely correct — the viewport
said 3x2 and the display showed one cell — and no unit test could have seen it,
because the model was right."
  ;; THE SERVER STATE AND *SEQUENCE* BELONG TO THE WINDOW MANAGER THREAD.
  ;; An off-thread caller (the integration harness's SETTLE asks for a relayout
  ;; this way, and any extension timer or thread may) used to read
  ;; W:*SEQUENCE* on its own thread and set SERVER-DIRTY in place.  Caught
  ;; mid-sequence that did neither of the two things it meant: *SEQUENCE* was
  ;; non-NIL so REQUEST-MANAGE was skipped, and the sequence was already past
  ;; its relayout check, so SERVER-DIRTY was left true with nobody asking for
  ;; a manage sequence — the caller waited for a relayout that never came and
  ;; read a model that had not moved.  That was the fullscreen rectangle flake
  ;; (the harness's SETTLE raced the manage sequence it was waiting for).
  ;; Queue the whole thing instead, the way REQUEST-MANAGE does.
  (unless (in-wm-thread-p)
    (call-in-wm-thread #'mark-dirty)
    (return-from mark-dirty nil))
  (when *server*
    (setf (server-dirty *server*) t)
    ;; A changed layout is a layout worth writing down.  Debounced by
    ;; SAVE-STATE-IF-NEEDED, which the event loop calls at idle, so this costs a
    ;; SETF here and at most one file write every few seconds there.
    (save-state-soon)
    (when (null w:*sequence*) (request-manage))))

(defvar *session-starting* nil
  "True from the moment START begins until the event loop takes the socket.

WHY THIS IS A VARIABLE AND NOT A SECOND USE OF *WM-THREAD* (#150).
IN-WM-THREAD-P has to answer `yes' when there is no window manager thread,
because queueing work for a thread that will never come is a deadlock with a
long name — that is what lets the integration harness drive the model after a
session has ended, and three of its sections depend on it.  But there is a
window in which *WM-THREAD* is nil and a session is very much on its way: START
connects, binds the registry and does a round trip before RUN-EVENT-LOOP sets
the thread, and in that window every thread looked like the owner.  A caller
there marshalled into the output buffer the session thread was about to write,
which is exactly the fault of #148 — two writers, one buffer, a connection lost
with `invalid object N'.

Set by START and cleared by the loop, so `no session' and `not at its loop yet'
stop being the same answer.")

(defun in-wm-thread-p ()
  "True when we are running on the thread that owns the compositor socket.

Three cases, and the third is the one that used to be answered wrongly.  On the
thread: yes.  No thread and no session on its way — a unit test, or a session
that has ended: yes, and the caller runs the thunk where it stands, because
there is nobody to queue for.  No thread but START is still connecting: no, so
the caller queues and the loop runs it a moment later, rather than writing the
protocol buffer underneath the thread that is about to own it.  See
*SESSION-STARTING*."
  (or (eq sb-thread:*current-thread* *wm-thread*)
      (and (null *wm-thread*) (not *session-starting*))))

(defun manage-request-wanted-p ()
  "Whether asking river for a manage sequence would buy anything.

Named, rather than left as two terms of REQUEST-MANAGE's COND, because it is
the debounce rule and a rule with a name is a rule that can be stated in one
place and read in another.  See SERVER-MANAGE-REQUESTED."
  (and *server*
       (server-manager *server*)
       (not (server-manage-requested *server*))
       t))

(defun request-manage ()
  "Ask river to start a manage sequence, because we want to change something
only a manage sequence may change.

There is no frame or timer event in this protocol, so this is the only way to
drive anything of our own.  It costs a full manage round trip — it is not a
frame clock.

*Safe from any thread*, and that is not a nicety.  This writes to the
compositor socket, and the wayflan client is single-threaded, so calling it
from a SWANK REPL raced with whatever the window manager thread was
marshalling — which does not error, it *hangs*, holding the desktop.  Every
command that changes window-management state calls this, so without the guard
below almost the entire command set was a REPL hazard.  Off-thread callers
queue and wake the loop instead.

*ASKED AT MOST ONCE PER SEQUENCE*, which is the whole of the debounce and the
reason the docstring above can say `full round trip' without it being a
warning nobody can act on.  Every caller sends unconditionally and is right to
— none of them can know what the others did — but river answers N asks with
one manage sequence, so the surplus is pure latency.  It is not hypothetical:
river sends one `dimensions' event per resized window and windows.lisp calls
MARK-DIRTY for each, so one real layout change asked for N+1 sequences.  The
flag is cleared at :MANAGE-START, so an ask made *inside* a sequence is a
genuine ask for the next one and still gets through.

FAILING TOWARDS ASKING AGAIN.  The SETF is inside the BEST-EFFORT and after
the request, so a send that signals leaves the flag alone and the next caller
tries again.  The other direction — a flag stuck true — is a window manager
that has gone deaf, and no log line would say so."
  (if (in-wm-thread-p)
      (when (manage-request-wanted-p)
        (best-effort "manage_dirty"
          (w:wm-manage-dirty (server-manager *server*))
          (setf (server-manage-requested *server*) t)))
      ;; An off-thread caller must not even read the debounce flag here: the
      ;; decision belongs on the thread that owns the server state, so queue
      ;; the whole check (#38).
      (call-in-wm-thread #'request-manage)))

(defun defer-to-manage (thunk)
  "Run THUNK inside a manage sequence: now if we are in one, at the next if not.

TWENTY-NINE REQUESTS ARE MANAGE-SEQUENCE-ONLY AND ALMOST NOTHING RUNS INSIDE A
MANAGE SEQUENCE.  Commands run from key bindings, from a REPL and from the
control socket; event handlers run from the dispatch loop.  None of those is a
sequence, so a manage-only request sent from one is refused — logged by
GUARDED, and otherwise completely silent.

CLOSE-WINDOW-LATER is that problem solved once, for one request, after Super+q
had been refused on every machine from the first day.  This is the same
solution named, so the next one costs a LAMBDA instead of a slot.

The caller keeps whatever bookkeeping is its own and hands over only the part
that has to wait, so nothing downstream has to know that the wait happened."
  (cond
    ((eq w:*sequence* :manage) (funcall thunk) t)
    ((null *server*) nil)
    (t (push thunk (server-pending-manage-work *server*))
       (request-manage)
       t)))

(defun defer-to-render (thunk)
  "Run THUNK inside a sequence that may carry rendering state: now if we are in
one, at the next one if not.

Rendering state -- a node's position and render order, which is what an overlay
commit sets -- may only be modified during a manage or render sequence.  An
overlay commits whenever it redraws, which is usually inside a frame callback
and therefore outside both; the request was refused and dropped, leaving the
overlay wherever river last had it (#155).

A manage sequence is always followed by a render sequence, so asking for a
manage sequence with REQUEST-MANAGE is enough to get a render sequence too."
  (cond
    ((member w:*sequence* '(:manage :render)) (funcall thunk) t)
    ((null *server*) nil)
    (t (push thunk (server-pending-render-work *server*))
       (request-manage)
       t)))

(defun drain-render-work ()
  "Run everything DEFER-TO-RENDER queued, oldest first.  Render or manage only.

Taken off the server before any of it runs, for the reason DRAIN-MANAGE-WORK
gives: a thunk that queues more work gets the next sequence."
  (let ((work (nreverse (server-pending-render-work *server*))))
    (setf (server-pending-render-work *server*) '())
    (dolist (thunk work)
      (guarded "deferred render work" (funcall thunk)))))

(defun drain-manage-work ()
  "Run everything DEFER-TO-MANAGE queued, oldest first.  Manage only.

Taken off the server before any of it runs, so a thunk that queues more work
gets the *next* sequence rather than looping inside this one."
  (let ((work (nreverse (server-pending-manage-work *server*))))
    (setf (server-pending-manage-work *server*) '())
    ;; A POLICY BOUNDARY IN DISGUISE, WHICH IS WHY THIS IS GUARDED.  These
    ;; thunks are whatever DEFER-TO-MANAGE was handed, and DEFER-TO-MANAGE is
    ;; on the extension surface -- so half of what runs here is user code, and
    ;; the half that is ours is per-item work that must not take the other
    ;; items with it.  Both halves want exactly what GUARDED gives.
    (dolist (thunk work)
      (guarded "deferred manage work" (funcall thunk)))))

(defun after-command ()
  "Called after a key binding runs.  Push the consequences out.

Kept as a named step because it is the obvious place to hang anything that
should happen once per user action rather than once per relayout — and undo is
now the second such thing, which is what that sentence was waiting for.

THIS IS WHERE UNDO IS TAKEN, AND THAT IS THE POINT.  It used to be taken
inside a wrapper on RUN-COMMAND, whose reach is exactly RUN-COMMAND — so
`Super+;', the control socket and SWANK, the three doors this project exists
for, had no undo at all.  EVAL-EXPRESSION and EVALUATE-FOR-IPC both end here,
so hooking this covers all three, and runtime/swank.lisp does the same after
draining its queue.  See runtime/history.lisp for the rest of the argument."
  (note-layout-settled)
  (mark-dirty)
  ;; The live half of tools/sequences.lisp's rules: asked after every user
  ;; action, recorded in the journal only when something actually broke.
  (journal-after-command))

(p:define-option *manage-warn-seconds* 0.25
  "Log a warning when a manage sequence takes longer than this.  NIL to stop.

A number rather than a failure, in the shape of gate 6: the point is that a
slow relayout is *visible* rather than that it is fatal.  A quarter second is
about four frames, which is where a person starts to feel it.")

(p:define-option *manage-timeout-seconds* 5
  "Abandon a manage sequence that has run this long.  NIL to never abandon.

THE FAILURE THIS EXISTS FOR IS THE WORST ONE THIS PROGRAM HAS.  River waits
for manage_finish before processing any further input, so a policy method that
loops forever does not hang the window manager -- it hangs *the desktop*, with
no keyboard, no mouse and no way back except a tty.  GUARDED catches a method
that signals and WITH-ABANDON catches an event that breaks; neither catches a
method that simply never returns.

The cost is real and worth stating.  Abandoning unwinds through whatever was
mid-flight, and if that was a request being marshalled the connection can end
up out of step, which river answers by closing it.  So this trades `frozen
until you reboot' for `probably fine, possibly the session ends' -- a bad
trade in general and a good one here, because the first outcome has no
recovery and the second drops you back at a login screen.

WITH-MANAGE-SEQUENCE's UNWIND-PROTECT still sends manage_finish on the way
out, so the sequence itself is closed properly however the body ends.

Five seconds is deliberately far beyond any legitimate relayout.  Nothing that
finishes should ever meet it; it is a backstop, not a budget.")

(defun call-with-watchdog (label thunk)
  "Run THUNK, complaining if it is slow and abandoning it if it never ends."
  (let ((start (get-internal-real-time))
        (timed-out nil))
    (flet ((elapsed ()
             (/ (float (- (get-internal-real-time) start))
                internal-time-units-per-second)))
      (prog1
          (if *manage-timeout-seconds*
              (handler-case
                  (sb-ext:with-timeout *manage-timeout-seconds* (funcall thunk))
                (sb-ext:timeout ()
                  (setf timed-out t)
                  (p:logmsg :error
                            "~a ran for ~,1f seconds and was abandoned. ~
                             Something in the policy is not returning -- the ~
                             desktop would have frozen here."
                            label *manage-timeout-seconds*)
                  nil))
              (funcall thunk))
        (let ((seconds (elapsed)))
          (journal-record :sequence label
                          :seconds seconds
                          :detail (list :timeout timed-out))
          (when (and *manage-warn-seconds* (> seconds *manage-warn-seconds*))
            (p:logmsg :warn "~a took ~,3f seconds" label seconds)))))))

(defmacro with-watchdog ((label) &body body)
  `(call-with-watchdog ,label (lambda () ,@body)))

(defvar *shutdown-run* nil
  "True once the shutdown sequence has been done.  See RUN-SHUTDOWN-ONCE.")

(defvar *session-restored* t
  "True once START has reached the startup restore and become a session.

START sets it to NIL before it connects, and back to T just after LOAD-STATE
(or where the restore would have run).  A session that was refused by river
or failed on its protocol version returns from START without ever getting
there, and its UNWIND-PROTECT cleanup must not save the fresh empty world over
the layout the previous session left (#287).  T by default so a direct call
from a test or an extension is not treated as a failed start.")

(defun run-shutdown-once ()
  "Run the :SHUTDOWN hooks and save the layout, at most once per session.

QUIT and RESTART-WM each did both directly, and START's UNWIND-PROTECT does
them again on the way out -- so every exit ran every shutdown hook twice and
saved the layout twice.  Harmless for the shipped hooks, which is why nobody
noticed; not harmless for a hook that flushes a file, posts a notification or
closes a connection, which is exactly what a shutdown hook is for.

Found by a session recorder writing its ending block twice."
  (unless *shutdown-run*
    (setf *shutdown-run* t)
    ;; A START THAT NEVER REACHED THE RESTORE IS NOT A SESSION (#337).  It
    ;; never ran :STARTUP, so running :SHUTDOWN would announce the end of
    ;; something that never began -- a second instance refused by river ran
    ;; auto-respawn's save over the running session's state -- and the replay
    ;; snapshot of its fresh empty world would replace the diagnostics file
    ;; beside the shared default log (#287 for the diagnostics as well as the
    ;; layout).
    (when *session-restored*
      (run-hooks :shutdown)
      ;; Not when the session was started with --no-save, or with --no-restore,
      ;; which implies it (#202).  The hooks still run: refusing to write the
      ;; saved layout is not refusing to shut down.  And not when the start
      ;; never reached the restore (#287): the world is still the fresh empty
      ;; one START built, and writing it would destroy the saved layout of the
      ;; session this failed instance never became.
      (when *layout-saving-enabled*
        (save-state)
        (save-replay-snapshot)))))

(defun run-manage-sequence ()
  "Everything that is only legal in a manage sequence.

Placement happens here rather than when a window appears, because at the
moment `window' arrives we know nothing about the window — its app_id, title
and parent are all still in flight — and SHOULD-FLOAT-P would be answering a
question about a blank.

THE FIRST THING IT DOES IS FORGET THAT IT ASKED.  This is the :MANAGE-START
handler, so arriving here is the answer to whatever manage_dirty was
outstanding; everything below may ask for another one and mean it.  Cleared
before the body rather than after, because the body is exactly where the next
ask comes from."
  (setf (server-manage-requested *server*) nil)
  (w:with-manage-sequence ((server-manager *server*))
   (with-watchdog ("manage sequence")
    ;; #16.  Declared rather than defined here: gestures are a file later than
    ;; this one (they run commands through AFTER-COMMAND), and a call to a
    ;; function that does not exist yet is what gate 1 is for.  DECLAIM says the
    ;; function will exist and what it takes, which is the seam #23 established.
    (when (server-gestures-dirty *server*)
      (setf (server-gestures-dirty *server*) nil)
      (sync-gestures))
    (when (server-bindings-dirty *server*)
      (setf (server-bindings-dirty *server*) nil)
      (dolist (seat (server-seats *server*))
        (register-bindings seat)
        (attach-pointer-bindings seat)))
    ;; New layer surfaces with no opinion belong on the output the cursor is
    ;; on.  Without this the default output is undefined, so a panel that does
    ;; not name one lands wherever the compositor last decided.  It belongs to
    ;; the manage sequence itself, not to the key-binding rebuild: a session
    ;; with no seat never rebuilds bindings, and a default sent once goes stale
    ;; as soon as the cursor changes output or a new monitor arrives (#269).
    ;; Re-sending is safe because set_default overrides any earlier request.
    (set-default-layer-output (current-output))
    ;; Outputs before windows: a hook that makes a surface or starts a process
    ;; per screen wants to have been told about the screen before it is told
    ;; about the first window on it.
    (announce-new-outputs)
    (place-unplaced-windows)
    (drain-manage-work)
    ;; Hold-to-peek and any other policy that watches a modifier key: opt in,
    ;; then deliver the transitions the compositor sent before this sequence.
    (sync-modifier-watch)
    (process-modifier-changes)
    ;; RECONCILE WINDOW MANAGEMENT BEFORE THE LAYOUT.  exit_fullscreen leaves
    ;; the window's position and dimensions undefined until the manager sends
    ;; propose_dimensions and set_position; emitting management state first
    ;; lets the relayout below send the position (and clear its diff) and the
    ;; dimension drain send the size in the same manage sequence (#27).
    (emit-window-management-state)
    (when (server-dirty *server*)
      (setf (server-dirty *server*) nil)
      (relayout))
    (emit-pending-closes)
    (emit-dimension-work)
    (apply-keyboard-focus)
    (arm-capture))))

(defun run-render-sequence ()
  "Everything that a render sequence may change.

Called after every manage sequence, and again whenever a window changes its
own size.  Cheap because the emitter diffs: in the common case where nothing
moved, this sends nothing at all."
  (w:with-render-sequence ((server-manager *server*))
    (with-watchdog ("render sequence")
      (drain-render-work)
      (when (server-dirty *server*)
        (setf (server-dirty *server*) nil)
        (relayout)))))

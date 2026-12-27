;;;; runtime/seats.lisp --- Seats: keyboards, bindings, and reading a key.
;;;;
;;;; A seat is a keyboard, a pointer and a keyboard focus.  On every ordinary
;;;; machine there is exactly one, and the code is written for several anyway
;;;; because the protocol is and the cost is a LOOP.
;;;;
;;;; RIVER DOES THE XKB WORK AND WE DO NOT.  river_seat_v1 has no keyboard
;;;; binding mechanism at all; the separate river-xkb-bindings-v1 protocol
;;;; takes a keysym and a modifier bitfield and sends `pressed'.  So there is
;;;; no libxkbcommon here, no keymap file descriptor, no xkb state machine and
;;;; no wl_keyboard plumbing — an entire subsystem every other window manager
;;;; has to carry, deleted by a protocol decision somebody else made well.
;;;;
;;;; WHAT REMAINS IS HARDER THAN IT LOOKS: *reading text*.  River delivers keys
;;;; to the focused window and gives the window manager only what it asked for,
;;;; so reading a line means binding every key you might read and enabling
;;;; those bindings for exactly as long as you are reading.  Three things ever
;;;; want that — a prompt, an empty pane, and a half-entered chord — and they
;;;; share one mechanism because they are one question: *should the next
;;;; keypress belong to the window manager rather than to a window?*  Having
;;;; three answers to one question is how they come to disagree.

(in-package #:latticewm/runtime)

;; Seams for #16, for the same reason SEQUENCE declares SYNC-GESTURES: the
;; gesture file is compiled after this one (it runs commands through
;; AFTER-COMMAND) and ATTACH-SEAT has to tell it a seat exists.
(declaim (ftype (function (t t) t) attach-gesture-seat))
(declaim (ftype (function (t) t) detach-gesture-seat))

(defun modifier-keywords (state)
  "STATE as the canonical keyword list wayflan's modifier bitfield uses.

Accepts either the keyword list an event already carries or a raw integer, so
a caller cannot be wrong about which one it has."
  (cond
    ((listp state)
     (loop for entry in w:+protocol-modifier-bits+
           for keyword = (car entry)
           when (member keyword state) collect keyword))
    ((integerp state)
     (loop for entry in w:+protocol-modifier-bits+
           for keyword = (car entry)
           for bit = (cdr entry)
           when (not (zerop (logand state bit))) collect keyword))
    (t '())))

(defun note-modifiers-update (seat old new)
  "Record a modifiers_update transition for SEAT until the manage sequence."
  (let ((old (modifier-keywords old))
        (new (modifier-keywords new)))
    (setf (seat-modifiers seat) new)
    (push (cons old new) (seat-modifier-changes seat))
    new))

(defun watched-modifiers-now ()
  "The modifier keys the current policy asks to be told about."
  (or (guarded "watched-modifiers"
        (p:modifier-mask (or (p:watched-modifiers (p:current-policy)) '())))
      '()))

(defun sync-modifier-watch ()
  "Tell each seat's bindings object which modifiers the policy watches.

Manage sequence only.  Sent only when the answer differs from what was last
sent for that seat, with the empty list when nothing is watched any more."
  (let ((wanted (watched-modifiers-now)))
    (dolist (seat (server-seats *server*))
      (let ((bindings-seat (seat-bindings-seat seat)))
        (when (and bindings-seat
                   (not (equal wanted (seat-watched-modifiers seat))))
          (best-effort "modifiers_watch"
            (w:bindings-seat-modifiers-watch bindings-seat wanted))
          (setf (seat-watched-modifiers seat) wanted))))))

(defun process-modifier-changes ()
  "Deliver every pending modifiers_update transition to the policy.

Runs inside the manage sequence the protocol promises after the event and
before the relayout, so a policy that opens or closes something does it in the
same sequence the compositor is waiting for."
  (let ((policy (p:current-policy)))
    (dolist (seat (server-seats *server*))
      (let ((changes (nreverse (seat-modifier-changes seat))))
        (when changes
          (setf (seat-modifier-changes seat) '())
          (dolist (change changes)
            (let ((p:*seat* (seat-key seat)))
              (guarded "modifiers-changed"
                (p:modifiers-changed policy *world*
                                     (car change) (cdr change))))))))))

(defun attach-seat (proxy)
  "Register a seat, and give it its keyboard bindings."
  (let ((seat (make-instance 'seat :proxy proxy)))
    (push seat (server-seats *server*))
    ;; THE FIRST SEAT IS THE SESSION'S DEFAULT PLACE, recorded once and kept.
    ;; It used to be `(first server-seats)', which is this list's head -- so a
    ;; seat created later (a remote-desktop client, a second keyboard) became
    ;; the primary one and took the keyboard from the person at the machine.
    (unless (server-default-seat *server*)
      (setf (server-default-seat *server*) seat))
    (on-events (proxy "river_seat_v1")
                (:pointer-position
                 (setf (seat-pointer-x seat) (first arguments)
                       (seat-pointer-y seat) (second arguments))
                 ;; The spec is explicit that a pointer move alone must not
                 ;; start a manage sequence, so focus-follows-mouse cannot be
                 ;; driven from here without asking for one.
                 ;;
                 ;; A pointer move is also the plainest evidence of a user
                 ;; being present, and :user-activity exists so that idle
                 ;; timers do not have to guess.  It runs before the focus
                 ;; work because it must run even when focus does not change.
                 (p:note-user-activity)
                 ;; The motion itself, for whatever is being dragged.  A hook
                 ;; rather than a method because a drag is a *gesture* -- it
                 ;; begins, runs and ends -- and the generic for the middle of
                 ;; one would be a knob per gesture.
                 (run-hooks :pointer-moved (seat-pointer-x seat)
                            (seat-pointer-y seat))
                 (when p:*focus-follows-mouse* (pointer-moved seat)))
                ;; River tells us which window the pointer is over, including
                ;; the borders it draws and the input regions of decoration
                ;; surfaces -- none of which a hit test against our own layout
                ;; rectangles knows about.  So this is both cheaper and more
                ;; correct than the geometry we were doing ourselves.
                (:pointer-enter
                 (on-pointer-enter seat (window-of-proxy (first arguments))))
                (:pointer-leave (on-pointer-leave seat))
                ;; Not a button event: river's own rationale is that a window
                ;; manager needs to know when to focus and when to raise, and
                ;; that exposing every pointer event to answer it would be
                ;; mechanism where policy belongs.  So this one clause is
                ;; click-to-focus for the mouse, for touch and for a stylus.
                (:window-interaction
                 (on-window-interaction seat (window-of-proxy (first arguments))))
                ;; Cumulative motion since the drag began -- see POINTER-OP.
                (:op-delta
                 (apply-pointer-delta seat (first arguments) (second arguments)))
                (:op-release (end-pointer-op seat))
                ;; river_seat_v1 has no modifiers event; the real one is
                ;; modifiers_update on river_xkb_bindings_seat_v1 and it needs
                ;; a modifiers_watch request to opt in.  SYNC-MODIFIER-WATCH
                ;; sends that request during the manage sequence, and the
                ;; :MODIFIERS-UPDATE clause on the bindings seat records the
                ;; answer for PROCESS-MODIFIER-CHANGES to hand to the policy.
                ;;
                ;; A SEAT CAN GO AWAY, and until this clause existed nothing
                ;; noticed.  The dead SEAT stayed on SERVER-SEATS, PRIMARY-SEAT
                ;; kept returning it, and every focus request, pointer warp and
                ;; keybinding enable after that went to a destroyed object --
                ;; which is not a silent failure but a *protocol error*, and a
                ;; protocol error is the connection closing.  One seat is the
                ;; normal case; several is what a multi-seat machine and every
                ;; remote-desktop client create and destroy at will.
                (:removed (detach-seat seat proxy))
                (t nil))
    (attach-layer-shell-seat seat)
    (attach-gesture-seat seat proxy)
    (when (server-bindings *server*)
      (setf (seat-bindings-seat seat)
            (w:bindings-get-seat (server-bindings *server*) proxy))
      (on-events ((seat-bindings-seat seat) "river_xkb_bindings_seat_v1")
        (:ate-unbound-key (let ((p:*seat* (seat-key seat)))
                            (handle-unbound-key (first arguments))))
        (:modifiers-update
         (note-modifiers-update seat (first arguments) (second arguments)))
        (t nil))
      ;; Registration itself is fine here, but ENABLE is window-management
      ;; state and is therefore manage-sequence-only.  A seat arrives during
      ;; the initial roundtrip, when no sequence is in progress, so the work is
      ;; deferred to the first manage sequence.
      ;;
      ;; This is the sequence discipline doing exactly what it was built for:
      ;; it caught the violation at the point of use, before any bytes reached
      ;; the wire, instead of letting river kill the connection with
      ;; sequence_order and leaving a hang to debug.
      (setf (server-bindings-dirty *server*) t))
    ;; Pointer bindings are on river_seat_v1 itself rather than on the xkb
    ;; bindings protocol, so they exist even where keybindings do not.
    (setf (server-bindings-dirty *server*) t)
    (logmsg :info "seat appeared")
    seat))

(defun detach-seat (seat proxy)
  "A seat went away.  Take it out of everything and release what it held.

The bindings are the part worth naming: every key in the keymap and every one
of the two-hundred-odd capture keys is a river_xkb_binding_v1 belonging to this
seat, and a seat that comes and goes without them being destroyed leaks a few
hundred objects per cycle on the compositor's side as well as ours.

The protocol asks us to destroy the object after `removed', which is what frees
its half."
  (loop for binding being the hash-values of (seat-bound-keys seat)
        do (best-effort "binding destroy" (w:binding-destroy binding)))
  (clrhash (seat-bound-keys seat))
  (loop for (nil . binding) in (c:prop seat :capture-bindings)
        do (best-effort "capture binding destroy"
             (w:binding-destroy binding)))
  (setf (c:prop seat :capture-bindings) nil
        (c:prop seat :capture-armed) nil
        ;; The remembered answer goes with the bindings it produced.  Leaving
        ;; it behind would mean ENSURE-CAPTURE-BINDINGS saw `the policy says
        ;; what it said last time' on a seat that now has no bindings at all,
        ;; and skipped making any -- a seat that came back with a dead prompt.
        (c:prop seat :capture-wanted) nil)
  (detach-gesture-seat seat)
  (let ((layer (c:prop seat :layer-shell)))
    (when layer
      (best-effort "layer shell seat destroy"
        (w:layer-seat-destroy layer))
      (setf (c:prop seat :layer-shell) nil)))
  (let ((bindings-seat (seat-bindings-seat seat)))
    (when bindings-seat
      (best-effort "bindings seat destroy"
        (w:bindings-seat-destroy bindings-seat))
      (setf (seat-bindings-seat seat) nil)))
  ;; THE PLACE GOES WITH THE SEAT.  Two tables on the world are keyed by seat,
  ;; and a seat that has gone away would otherwise leave its cursor and its
  ;; focused float in both for ever.  The default seat is the exception: its
  ;; key is NIL, which is the world's own cursor, and that is what the next
  ;; default seat starts from.
  (when (and *world* (not (eq seat (default-seat))))
    (c:world-forget-seat *world* seat))
  (when (eq seat (server-default-seat *server*))
    (setf (server-default-seat *server*) nil))
  (setf (server-seats *server*) (remove seat (server-seats *server*)))
  (best-effort "seat destroy" (w:seat-destroy proxy))
  (setf (seat-proxy seat) nil)
  ;; Whatever is left needs its bindings re-established, because they were
  ;; per seat and this was not necessarily the only one.
  (setf (server-bindings-dirty *server*) t)
  (logmsg :info "seat removed")
  nil)

(defun pointer-moved (seat)
  "Focus follows SEAT's pointer, if that is turned on."
  (let ((p:*seat* (seat-key seat)))
    (let* ((policy (p:current-policy))
           (path (guarded "pointer-focus"
                   (p:pointer-focus policy *world*
                                    (seat-pointer-x seat) (seat-pointer-y seat)))))
      (when (and path (not (c:path-equal path (current-path))))
        (p:jump-cursor policy *world* path)
        (mark-dirty)))))

;;; --------------------------------------------------------- keybindings

(defun register-bindings (seat)
  "Ask river for every key the keymap binds, including chord prefixes.

Must be called inside a manage sequence: river_xkb_binding_v1.enable is
window-management state."
  (let ((bindings (server-bindings *server*))
        (wanted (p:bindable-keys)))
    (unless bindings (return-from register-bindings nil))
    ;; THE KEYS THE POLICY NO LONGER NAMES ARE *DISABLED*, NOT DESTROYED (#11).
    ;;
    ;; Registration used to be additive-only, which was right while the answer
    ;; to `what may we read' was constant.  It is not: suspending the keys asks
    ;; river for nothing but the way back, and a binding left enabled would keep
    ;; being taken from the application -- river hands a registered keypress to
    ;; the window manager by definition, so `ignore it' is not the same as
    ;; `stop taking it'.  Disabled rather than destroyed, because resuming is
    ;; the same set coming back and a destroyed object cannot be re-enabled.
    (dolist (entry wanted)
      (let* ((key (car entry))
             (binding (gethash key (seat-bound-keys seat))))
        (unless binding
          (setf binding
                (best-effort "get_xkb_binding"
                  (w:bindings-get-xkb-binding
                   bindings (seat-proxy seat) (car key) (cdr key))))
          (when binding
            (setf (gethash key (seat-bound-keys seat)) binding)
            (push (let ((key key))
                    (progn
                      (load-time-value
                       (declare-handled-events "river_xkb_binding_v1"
                                               '(:pressed))
                       t)
                      (lambda (event &rest arguments)
                        (declare (ignore arguments))
                        (with-abandon
                          (case event
                            ;; AS THIS SEAT.  Every command a key press
                            ;; runs is that person's command: it moves their
                            ;; cursor and focuses their window, which is the
                            ;; whole of what a second seat is for.
                            (:pressed (let ((p:*seat* (seat-key seat)))
                                        (p:note-user-activity)
                                        (when (handle-key key)
                                          (after-command))))
                            (t nil))))))
                  (wl:wl-proxy-hooks binding))))
        ;; #306: RE-ENABLE WHAT SUSPENDING DISABLED.  Disabling rather than
        ;; destroying is only useful if resuming enables the same objects
        ;; again; this call used to live inside the "create a new binding"
        ;; branch above, so every binding that survived a suspension stayed
        ;; disabled at the compositor for the rest of the session.
        (when binding
          (best-effort "enable binding" (w:binding-enable binding)))))
    (maphash (lambda (key binding)
               (unless (assoc key wanted :test #'equal)
                 (best-effort "disable binding" (w:binding-disable binding))))
             (seat-bound-keys seat))
    (logmsg :info "~d key~:p bound~@[, ~d held back~]"
            (hash-table-count (seat-bound-keys seat))
            (when (p:keys-suspended-p) (length wanted)))))

(defun rebind-keys ()
  "Re-register bindings after the keymap changed at a REPL.

This is what makes a keymap edit take effect without a restart, and it is why
DEFINE-KEY does not need to know about the compositor.  The work is deferred
to the next manage sequence, because that is the only place it is legal — so
this is safe to call from anywhere, including a SWANK thread."
  (when *server*
    (setf (server-bindings-dirty *server*) t)
    (request-manage)))

(defun cursor-on-empty-pane-p ()
  "True when the cursor rests on a deliberately empty pane and no float has
the keyboard."
  (let ((leaf (current-leaf)))
    (and leaf (c:leaf-empty-p leaf) (null (c:world-focused-float *world*)))))

;;; +CAPTURE-KEYS+ WAS HERE, AS A DEFPARAMETER, AND THAT WAS THE BUG.
;;;
;;; It listed every key the window manager may ever read directly, which — since
;;; river delivers keys to the focused *window* and hands us only what we asked
;;; for — is the whole of what a prompt, an empty pane or the second key of a
;;; chord can ever see.  Fixed at compile time, in the runtime, in a program
;;; whose premise is that this class of thing is a decision.  A modal editing
;;; layer could bind a function key in a keymap and simply never receive it.
;;;
;;; It is P:CAPTURE-KEYS now: a policy generic whose default method is the same
;;; list, in src/policy/input.lisp.  What is left here is the part that is
;;; genuinely the runtime's — turning an answer into river_xkb_binding_v1
;;; objects, once, in a manage sequence, without churning the ones that already
;;; exist.

(defun capture-key-list ()
  "What the policy says the window manager may read, as (KEYSYM . MODIFIERS).

An empty answer — which is what GUARDED yields when a method signals — adds
nothing and removes nothing, so a policy that breaks after startup leaves the
prompt exactly as readable as it was.  A policy that breaks *before* the first
manage sequence gets no capture keys and a logged error, which is the same
outcome the old DEFPARAMETER would have had if the file failed to load."
  (or (guarded "capture-keys" (p:capture-keys (p:current-policy))) '()))

(defun capture-armed-now-p ()
  "Is anything currently waiting to read a key directly?

Two things ever are: a prompt in the echo area, and DESIGN D19's empty pane.
*Three* things are, since a submap joined them.  They share the machinery
because they are the same question — should the next keypress belong to the
window manager rather than to a window? — and having three answers to one
question is how they end up disagreeing.

THE ANSWER WAS AN OR OF ALL THREE, HERE, AND THAT WAS THE OTHER HALF OF THE
+CAPTURE-KEYS+ FINDING.  P:CAPTURE-KEYS made the set of readable keys a
decision; *when* the window manager reads was still three terms of a boolean in
the runtime that no method could reach, so a modal editing layer could declare
its keys readable and never be handed one.  Two of the three are P:CAPTURE-
WANTED-P's shipped answer now.

The prompt stays here on purpose and the generic's docstring says so: the
minibuffer cannot read a line if the capture bindings are disabled, so a policy
that answered NIL would break the only mechanism it could have used to say so.
Normalised to T or NIL, because the caller compares this answer with EQ against
the last one — and it used to be able to return the pending submap itself, so
two chords in a row churned two hundred bindings to arrive back where they
were.

AN OVERLAY IS THE FOURTH, AND ITS ABSENCE MADE THE FIRST SENTENCE A NEW USER
READS FALSE.  The welcome screen, the keymap overlay, an apropos listing and
the undo history all print `any key closes this' across the top, and
*HELP-VISIBLE*'s own docstring says the rule is `any key puts it away'.  The
branch implementing it lives in HANDLE-KEY, which river only ever reaches for a
key that is *bound* — so the rule held for Super chords and for nothing else.
Escape, space, Return, q and x each left the overlay exactly where it was, on a
first run, in the sixty seconds that decide whether somebody keeps the program.

Worse than unhandled: while an overlay was up and nothing else was pending,
this answered NIL, so the capture bindings were disabled and the window manager
was not handed the keystroke at all.  The dismissal was unreachable rather than
merely unwritten, which is why the fix is here and not only in the handler.

Here in the runtime's OR rather than in P:CAPTURE-WANTED-P, for the same reason
the prompt is: a policy that answered NIL would make an overlay covering the
whole screen impossible to remove, and a help screen you cannot close is a
lock screen."
  (or (reading-p)
      (and *help-visible* t)
      (and (guarded "capture-wanted-p"
             (p:capture-wanted-p (p:current-policy) *world*))
           t)))

(defun ensure-capture-bindings (seat)
  "Make sure every key the policy asks for has a binding on SEAT.

INCREMENTAL, AND THAT IS THE WHOLE DIFFERENCE FROM WHAT THIS USED TO BE.  It
created the bindings once, from a constant, and never looked again — so a
CAPTURE-KEYS method evaluated at a REPL, or a policy installed by a
configuration file that loads after the first manage sequence, would have been
read and discarded.  Now it is the same rule REGISTER-BINDINGS uses for the
keymap: add what is missing, leave what is there.

Never removes.  A river_xkb_binding_v1 the compositor already knows about costs
one disabled object, and destroying bindings on every manage sequence to chase
a policy that might answer differently is churn in the one code path that runs
before the compositor can process input.

A binding created while capture is armed is enabled immediately.  Without that,
a key added at a REPL would not work until something else toggled the armed
state — which is the sort of `works on the second try' that costs an afternoon."
  (let* ((bindings (server-bindings *server*))
         (armed (c:prop seat :capture-armed))
         (wanted (capture-key-list)))
    ;; Diffed like everything else on this path.  ARM-CAPTURE runs on every
    ;; manage sequence and the answer is two hundred keys, so the common case —
    ;; the policy said the same thing it said last time — has to be one list
    ;; comparison rather than two hundred ASSOCs over a two-hundred-element
    ;; alist.  Comparing the answer is also what makes `never removes' safe to
    ;; state: nothing here can churn when nothing changed.
    (when (and bindings (not (equal wanted (c:prop seat :capture-wanted))))
      (setf (c:prop seat :capture-wanted) (copy-list wanted))
      (dolist (key wanted)
        (destructuring-bind (keysym . modifiers) key
          (unless (assoc key (c:prop seat :capture-bindings) :test #'equal)
            (let ((binding (best-effort "get_xkb_binding"
                             (w:bindings-get-xkb-binding
                              bindings (seat-proxy seat) keysym modifiers))))
              (when binding
                (push (let ((seat seat) (keysym keysym) (modifiers modifiers))
                        (lambda (event &rest arguments)
                          (declare (ignore arguments))
                          (with-abandon
                            (when (eq event :pressed)
                              ;; AS THIS SEAT (#307): the key belongs to the
                              ;; keyboard whose binding fired, so a prompt or
                              ;; submap reads it and runs on that person's
                              ;; cursor.
                              (let ((p:*seat* (seat-key seat)))
                                (handle-captured-key keysym modifiers))))))
                      (wl:wl-proxy-hooks binding))
                (push (cons (cons keysym modifiers) binding)
                      (c:prop seat :capture-bindings))
                (when armed
                  (best-effort "capture binding" (w:binding-enable binding))))))))))
  (c:prop seat :capture-bindings))

(defun handle-captured-key (keysym modifiers)
  "A key arrived because we had asked for it.  Decide what it meant."
  ;; A key the user typed is evidence of presence, bound or not.
  (p:note-user-activity)
  (let ((character (when (<= #x20 keysym #x7e)
                     (let ((base (code-char keysym)))
                       ;; River sends the *unshifted* keysym with Shift in the
                       ;; modifier set, so the shifted glyph is ours to work
                       ;; out.  See *SHIFT-MAP*.
                       (if (member :shift modifiers)
                           (p:shifted-character (p:current-policy) base)
                           base)))))
    ;; DISMISS FIRST, AND WITHOUT CONSUMING, which is the same shape HANDLE-KEY
    ;; arrived at the hard way.  Taking the overlay down and *also* swallowing
    ;; the keystroke is how "the first super return did not open term" got
    ;; reported: on a first run the overlay is the welcome screen, so the first
    ;; deliberate keypress of somebody's first session vanished into closing it.
    ;; A window manager that ignores your first instruction is broken at the
    ;; only moment first impressions are formed.
    ;;
    ;; Not while a prompt is reading.  A prompt drawn over an overlay is
    ;; something you are typing into, and Escape there means "leave the prompt".
    (unless (reading-p) (dismiss-overlay))
    (cond
      ((reading-p) (prompt-key keysym modifiers character))
      ;; A chord is waiting for its second key.  HANDLE-KEY already knows what
      ;; to do with one; it just needs to be given the key, which is the whole
      ;; of what ate_unbound_key cannot tell us.
      (*pending-keymap* (handle-key (cons keysym modifiers)))
      ;; A chord in an empty pane is not a request to open an editor.  The
      ;; empty pane's table is single printable keys, and letting Ctrl through
      ;; would make C-c there mean whatever `c' means.
      ((and (cursor-on-empty-pane-p) (null modifiers))
       (spawn-for-empty-pane character))
      (t nil))))

(defun arm-capture ()
  "Enable or disable the capture bindings to match what is being read.

Manage sequence only: enable and disable are window-management state.  Diffed,
because this runs on every manage sequence and there are ninety-eight of them."
  ;; #307: EVERY SEAT READS, NOT ONLY THE DEFAULT ONE.  A prompt, a submap
  ;; or an empty pane belongs to the window manager as a whole, so a second
  ;; keyboard must have its own capture bindings armed and must send
  ;; ensure_next_key_eaten on its own bindings seat.
  (dolist (seat (server-seats *server*))
    (let ((bindings-seat (seat-bindings-seat seat)))
      (when bindings-seat
        ;; #303: THE EATEN-KEY REQUEST MUST NOT OUTLIVE THE SUBMAP.  Asking
        ;; river to deliver the next unbound key is a standing request until
        ;; either a key arrives or it is cancelled; a chord whose pending
        ;; keymap went away with no key pressed (jump-label expiry, a second
        ;; press of the command) would otherwise leave that request armed and
        ;; eat the next ordinary keystroke.  Remember that we asked, and
        ;; cancel it on the first manage sequence with nothing pending.
        (if *pending-keymap*
            (progn
              (best-effort "ensure_next_key_eaten"
                (w:bindings-seat-ensure-next-key-eaten bindings-seat))
              (setf (c:prop seat :ensure-next-key-eaten) t))
            (when (c:prop seat :ensure-next-key-eaten)
              (best-effort "cancel_ensure_next_key_eaten"
                (w:bindings-seat-cancel-ensure-next-key-eaten bindings-seat))
              (setf (c:prop seat :ensure-next-key-eaten) nil)))
        (let ((wanted (capture-armed-now-p)))
          (ensure-capture-bindings seat)
          (unless (eq wanted (c:prop seat :capture-armed))
            (setf (c:prop seat :capture-armed) wanted)
            (loop for (nil . binding) in (c:prop seat :capture-bindings)
                  do (best-effort "capture binding"
                       (if wanted (w:binding-enable binding)
                           (w:binding-disable binding))))))))))

(defun spawn-for-empty-pane (character)
  "Run the command CHARACTER names, if the cursor is still on an empty pane.

DESIGN D19: while the cursor rests on an empty pane, an unbound printable key
is looked up in a table -- e opens an editor, t a terminal -- so the empty pane
is a spawn menu with no menu.

THE DESIGN GUESSED THE MECHANISM WRONG AND THE ANSWER IS BETTER THAN ITS
FALLBACK.  D19 rests on ate_unbound_key and asks whether it carries the keysym,
ruling that if it does not, only a single-default mode is possible and the table
dies.  Measured against the shipped protocol, ate_unbound_key has *no arguments
at all*.  But binding the keys ourselves and enabling them conditionally gets
the keysym, keeps the table, and never intercepts a key that would have gone to
an application -- because the binding is not enabled then."
  (when (and character (cursor-on-empty-pane-p))
    (let ((command (guarded "key-unbound"
                     (p:key-unbound (p:current-policy) *world* character))))
      (when command
        (let ((*command-source* (list :empty-pane character)))
          (run-command command))
        (after-command)))))

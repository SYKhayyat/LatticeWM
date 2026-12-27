;;;; runtime/history.lisp --- Layout undo.
;;;;
;;;; NEARLY FREE, AND ITS ABSENCE WAS SURPRISING GIVEN THE DESIGN THAT ENABLES
;;;; IT.  Every surgery function in model/ already returns a new root and
;;;; COPY-NODE already makes a structural copy, so keeping a bounded ring of
;;;; previous roots is a dozen lines and one macro.
;;;;
;;;; It could not have been written before COPY-NODE became a generic, though,
;;;; and that is worth saying plainly: the old TYPECASE version silently
;;;; returned an empty container for any kind it did not know, so an undo ring
;;;; built on it would have quietly destroyed a lattice every time you pressed
;;;; the key — which is a much worse feature than not having the feature.
;;;;
;;;; WHY A COPY AND NOT A LOG OF INVERSES.  Inverse operations are smaller in
;;;; memory and much larger in every other way: every verb needs an inverse,
;;;; every inverse needs to be right, and a verb somebody adds from outside has
;;;; no inverse at all.  A tree of a few dozen nodes is a few kilobytes, and
;;;; the ring is bounded — so the whole feature costs less than one screenshot
;;;; and works for verbs that did not exist when it was written.
;;;;
;;;; WINDOWS ARE SHARED, NOT COPIED.  There is only ever one of those, so an
;;;; undone tree points at the same live windows.  A window that has *closed*
;;;; since the snapshot is dropped on the way back in, because putting a dead
;;;; window back in the tree would leave a pane nothing can ever fill.

(in-package #:latticewm/runtime)

(p:define-option *undo-depth* 32
  "How many previous layouts to keep.  0 turns undo off entirely.

Thirty-two is far more than anybody walks back through and costs a few hundred
kilobytes at the very most, because a snapshot is a tree of a few dozen nodes
and the windows in it are shared rather than copied.")

(p:define-option *undo-coalesce-seconds* 0.6
  "Merge repeated changes made within this long into one undo step.

Holding the resize key produces forty tree changes a second, and forty undo
steps to get back across one drag is not undo, it is a rewind button.  NIL
records every change separately.")

(defstruct (layout-snapshot (:constructor %make-layout-snapshot))
  "A tree, where the cursor was in it, what produced it, and its floats.

THE FLOATS ARE PART OF THE LAYOUT, which is the thing a snapshot is of.  They
live beside the tree in WORLD-FLOATS, and TOGGLE-FLOAT removes a window from the
tree -- so it is recorded as an undo step, and an undo that put the window back
without taking its float record away left it tiled *and* floating, placed twice
by the emitter while WORLD-WINDOWS deduplicated it into invisibility (#141).

SIGNATURE is the tree AND the floats (#147): see LAYOUT-SIGNATURE for what is
in it and, at more length, what is deliberately not.

ANCHOR-PATHS is where each anchored float's anchor sits in the tree this
snapshot copied, because the record's anchor is a node OBJECT and a copy gives
every node a new identity -- so the anchor a restored float would otherwise
point at is in no tree at all (#149).  Only nodes that were in the tree are
listed; see FLOAT-ANCHOR-PATHS."
  (root nil)
  (cursor nil)
  (floats '())
  (anchor-paths '())
  (signature nil)
  (label "change")
  (time 0))

(defun undo-ring ()
  "The stack of previous layouts, most recent first."
  (and *world* (c:prop *world* :undo-ring)))

(defun redo-ring ()
  "The stack of layouts undone but not yet redone."
  (and *world* (c:prop *world* :redo-ring)))

;;; ------------------------------------------------ what counts as the layout
;;;
;;; A FLOAT IS NOT IN THE TREE, SO THE SIGNATURE WAS BLIND TO IT AND NOTHING
;;; COULD PUT ONE BACK (#147).
;;;
;;; The step is decided by "has the layout changed since the last settle", and
;;; A-LAYOUT was the tree — so a window that was placed by hand could be
;;; nudged, dragged or resized and the world said it was unchanged: no step, and
;;; the one class of window whose position is *entirely* the user's choice was
;;; the one undo could not walk back.  Moving a float is the whole reason to
;;; float something.
;;;
;;; WHAT IS *NOT* IN IT MATTERS AS MUCH.  The anchor is a node object and a
;;; snapshot holds a *copy* of the tree, so anchoring the signature on identity
;;; would report a change on every settle after every undo -- an undo ring that
;;; fills with steps nobody took.  The node an anchored float hangs on is in the
;;; tree, so the tree's half of the signature already covers it; the float's own
;;; half covers where the hand put it.
;;;
;;; The minimized flag is left out for the opposite reason: it lives on the
;;; WINDOW rather than on the record, so undoing a minimize would record a step
;;; that RESTORE-SNAPSHOT cannot walk back -- a step that does nothing is worse
;;; than a change that is not a step.
;;;
;;; Order IS in it, so raising and lowering a float are steps too.  That is a
;;; superset of "put my window back", and it is what "the layout" means here:
;;; which windows are on top of which is a thing a person arranged.

(defun float-signature (floats)
  "What FLOATS look like, as a value two worlds can be compared on.

The window and its rectangle, in stacking order.  The window is a live object
shared by every snapshot ever taken of it -- there is only one of those -- so
EQ is the right comparison and it is what EQUAL does to it inside this list."
  (loop for record in floats
        for rect = (c:float-rect record)
        collect (list (c:float-window record)
                      (c:rect-x rect) (c:rect-y rect)
                      (c:rect-w rect) (c:rect-h rect))))

(defun layout-signature ()
  "What undo compares: the tree and the floats, which together are the layout."
  (list (c:node-signature (c:world-root *world*))
        (float-signature (c:world-floats *world*))))

;;; ------------------------------------------------- where the step is taken
;;;
;;; UNDO USED TO BE BOLTED TO RUN-COMMAND AND THE THREE DOORS THIS PROJECT
;;; EXISTS FOR HAD NO UNDO AT ALL.
;;;
;;; UNDO-COMMAND-WRAPPER sat on P:*COMMAND-WRAPPERS*, and the argument for that
;;; was good as far as it went: one wrapper beats seventeen verbs each
;;; remembering to opt in.  But the wrapper's reach is exactly P:RUN-COMMAND,
;;; and none of the live-system doors go through it —
;;;
;;;   EVAL-EXPRESSION, bound to Super+;   (eval form), directly
;;;   EVALUATE-FOR-IPC, the control socket (eval form), directly
;;;   SWANK                                arbitrary
;;;
;;; — so `Super+; (setf (c:world-root *world*) (c:make-leaf))' destroyed your
;;; layout with no undo entry, while Super+h recorded a snapshot for a cursor
;;; move that changed nothing.  The mechanism that exists to make the tree
;;; recoverable was blind on precisely the surface the project is about.
;;;
;;; THE ALTITUDE WAS THE BUG AND THE COST OF IT SHOWED UP TWICE.
;;;
;;; First, *UNDO-EXEMPT-COMMANDS* was a nineteen-name literal deny-list — not
;;; exported, not an option, not printed by --list-options, not reachable from
;;; a configuration file — doing two unrelated jobs: undo/redo for correctness,
;;; and seventeen others for speed.  Forty lines away, policy/commands.lisp
;;; solves the identical problem correctly, with *NOT-REPEATABLE* backing a
;;; COMMAND-REPEATABLE-P generic whose docstring says outright that "a denylist
;;; of names cannot express `not repeatable under these circumstances'."
;;;
;;; Second, and this is why the deny-list had to exist: *the snapshot was taken
;;; before the test that decides whether to keep it*.  Every arrow-key press
;;; deep-copied every workspace — all forty, if you ever pressed `workspace 40'
;;; — hashed the result, ran a body that changed only WORLD-CURSOR, hashed it
;;; again, found them equal and threw both away.  Meanwhile tools/image.lisp
;;; shrinks BYTES-CONSED-BETWEEN-GCS to 8 MB specifically because "a GC pause
;;; during a keystroke is input latency, directly and visibly".  The one file
;;; that argues GC pressure matters was undermined by the one that generated it
;;; per keystroke, and the two never met.
;;;
;;; SO THE STEP IS TAKEN WHERE THE WORLD SETTLES, NOT WHERE A COMMAND RUNS.
;;;
;;; A *baseline* — one copy of the tree as of the last time anything settled —
;;; is kept on the world.  At a settle point the current signature is compared
;;; to the baseline's; if they differ, the baseline is what you get back, and a
;;; fresh baseline is taken.  If they match, nothing is copied at all.
;;;
;;; Three consequences, and all three are the point:
;;;
;;;   * every door is covered, because a settle point is "a human or a script
;;;     just did something arbitrary" rather than "RUN-COMMAND returned";
;;;   * the deny-list disappears, because the test is now what happened to the
;;;     layout rather than which function ran — which is what its own docstring
;;;     said it was aiming at;
;;;   * an arrow key costs one signature walk instead of two deep copies and
;;;     two signature walks, and a key that changes nothing costs no copy.
;;;
;;; The ruling this does *not* overturn is model/surgery.lisp:5 — the tree
;;; mutates, and a window manager is not a good place for persistent data
;;; structures.  Persistence would push copy-on-write into INSERT-CHILD,
;;; (SETF CHILD-AT) and REMOVE-CHILD, three members of an *open* protocol that
;;; third parties implement, and that obligation on extension authors is far
;;; heavier than one baseline.  It is also why the chokepoint is not (SETF
;;; WORLD-ROOT): RESIZE, EQUALIZE and TAB-NEXT change weights and selections in
;;; place and never replace the root, so a pointer-write hook would silently
;;; lose undo for three verbs.  The signature is the thing that knows.

(defvar *undo-label* "change"
  "What the next recorded step will be called.

Bound by the command wrapper to the command and its arguments, so that \"move
left\" and \"move right\" are different steps.  A plain binding and not a
snapshot, which is the whole of what the wrapper does now.")

(defun snapshot-layout (&optional (label "change") signature)
  "The current tree, copied, with the cursor, its floats and a signature.

SIGNATURE is accepted so a caller that has already computed one does not walk
the tree twice, which at a settle point is half the remaining cost.

ANCHOR-PATHS is read against the tree as it is NOW, before it is copied, and
that is what makes it work: it records where each anchor IS, and the copy that
comes back through RESTORE-SNAPSHOT has the same shape, so the same path leads
to the corresponding node in it."
  (%make-layout-snapshot
   :root (c:copy-node (c:world-root *world*))
   :cursor (copy-list (c:world-cursor *world*))
   :floats (c:copy-float-records (c:world-floats *world*))
   :anchor-paths (float-anchor-paths (c:world-root *world*)
                                     (c:world-floats *world*))
   :signature (or signature (layout-signature))
   :label label
   :time (get-internal-real-time)))

(defun undo-baseline ()
  "The copy of the tree as of the last settle, or NIL before the first."
  (and *world* (c:prop *world* :undo-baseline)))

(defun (setf undo-baseline) (snapshot)
  (setf (c:prop *world* :undo-baseline) snapshot))

(defun reset-undo-baseline (&optional (label "change"))
  "Make the current tree the thing undo would consider unchanged.

Called after a restore and after loading a saved layout: both install a tree
deliberately, and neither is a change the user asked to be able to walk back
past.  Doing it here rather than with a dynamic `inhibit' flag means there is
no state to leave set if something signals in between."
  (when (and *world* (plusp *undo-depth*))
    (setf (undo-baseline) (snapshot-layout label))))

(defun push-undo (snapshot &optional coalescible)
  "Put SNAPSHOT on the ring and abandon the redo branch.

COALESCIBLE says whether this step may merge with the one before it, and it is
a parameter rather than a property of the label because *THE LABEL IS NOT
ALWAYS A VERB*.  See NOTE-LAYOUT-SETTLED: three of the four doors into the
layout hand this a constant string, and merging on a constant merges
everything."
  (let ((ring (undo-ring))
        (coalesce (and coalescible
                       *undo-coalesce-seconds*
                       (* *undo-coalesce-seconds*
                          internal-time-units-per-second))))
    ;; Coalesce a run of the same verb: holding a resize key is one gesture and
    ;; should be one step back.  This compares the labels of two *recorded*
    ;; steps now; it used to compare them after both copies had been made,
    ;; which is why it could never save the copy it was written to save.
    (if (and ring coalesce
             (string= (layout-snapshot-label (first ring))
                      (layout-snapshot-label snapshot))
             (< (- (layout-snapshot-time snapshot)
                   (layout-snapshot-time (first ring)))
                coalesce))
        (setf (layout-snapshot-time (first ring))
              (layout-snapshot-time snapshot))
        (setf (c:prop *world* :undo-ring)
              (subseq (cons snapshot ring)
                      0 (min (1+ (length ring)) *undo-depth*))))
    ;; A fresh change abandons the redo branch, which is what every editor does
    ;; and what everybody expects.
    (setf (c:prop *world* :redo-ring) '())
    snapshot))

(defun note-layout-settled (&optional (label *undo-label*)
                                      (coalescible (eq label *undo-label*)))
  "Record an undo step if the tree has changed since the last settle.

COALESCING MERGES ON THE LABEL, AND THREE OF THE FOUR DOORS HAND IT A CONSTANT.
This is the bug the integration suite found the first time it was ever run
against a real compositor, and no unit check could have: *UNDO-COALESCE-SECONDS*
exists so that holding the resize key is one step back rather than forty, and it
decides by comparing the label of this step with the label of the last one.
That is right for `resize left', which repeats because the gesture repeats.  It
is wrong for `from a REPL', which every change through SWANK, the control
socket and `Super+;' carries -- so an entire session's worth of unrelated
changes coalesced into a single entry holding the *oldest* tree, and undo
jumped all the way back to it.  Three of the four doors this program exists for
had an undo that went to the beginning of time.

So a step is coalescible only when its label came from a command, which is what
defaulting COALESCIBLE to (EQ LABEL *UNDO-LABEL*) says: called with no label it
is a verb and may merge, called with one it is a door and may not.  No call
site had to change, and a door that invents a new constant is covered by
construction rather than by being added to a list.

THE SETTLE POINTS ARE THE DOORS, and there are five: a key binding running to
completion, `Super+;', the control socket, and a thunk queued from another
thread — which is SWANK.  AFTER-COMMAND is the first three, because
EVAL-EXPRESSION and EVALUATE-FOR-IPC both already end with it.  The fifth is the
pointer coming up, because a drag is a gesture rather than a command and it is
the only door a mouse has (#147).

Cheap when nothing happened, which is the common case: one signature walk over
the tree and the floats, and no copy.  It used to be two COPY-NODEs of every
workspace and two walks, per keystroke, whether or not anything changed."
  (when (and *world* (plusp *undo-depth*))
    (let ((baseline (undo-baseline)))
      (cond
        ;; First settle of the session: there is nothing to get back to yet.
        ((null baseline) (setf (undo-baseline) (snapshot-layout label)))
        (t
         (let ((signature (layout-signature)))
           (unless (equal signature (layout-snapshot-signature baseline))
             (setf (layout-snapshot-label baseline) label
                   (layout-snapshot-time baseline) (get-internal-real-time))
             (push-undo baseline coalescible)
             (setf (undo-baseline) (snapshot-layout label signature)))))))))

(defun undo-command-wrapper (command arguments thunk)
  "Name the step this command would produce, and run it.

Installed on P:*COMMAND-WRAPPERS*, so it covers every command in the system
including ones written from outside.

IT NO LONGER SNAPSHOTS, and that is the whole change.  It used to copy the
tree before the body ran and throw the copy away afterwards if nothing had
happened -- which is every arrow key, and which is why a nineteen-name
deny-list had to exist to keep the cost down.  NOTE-LAYOUT-SETTLED does the
recording, after the fact, where the answer is known."
  (let ((*undo-label* (undo-label command arguments)))
    (funcall thunk)))

(defun undo-label (command arguments)
  "What UNDO says out loud when it walks back past this command.

The command's name with its arguments after it, so \"move left\" and \"move
right\" are different steps in the history rather than two entries both reading
\"move\".  Keywords lose their colon, because :LEFT on a help screen reads as
punctuation somebody forgot to remove."
  (if (null arguments)
      (p:command-name command)
      (format nil "~a~{ ~(~a~)~}" (p:command-name command)
              (mapcar (lambda (argument)
                        (if (keywordp argument)
                            (symbol-name argument)
                            argument))
                      arguments))))

(p:add-command-wrapper 'undo-command-wrapper)

(defun prune-dead-windows (root)
  "Empty every leaf holding a window that has since closed.

An undone tree points at the same live windows — there is only ever one of
those — but a window that closed while it was on the ring is gone, and putting
a dead window back would leave a pane nothing can ever fill and nothing can
focus."
  (c:map-nodes (lambda (node)
                 (when (and (typep node 'c:leaf) (c:leaf-window node)
                            (not (c:window-live-p (c:leaf-window node))))
                   (setf (c:leaf-window node) nil)))
               root)
  root)

(defun restore-snapshot (snapshot)
  "Make SNAPSHOT the live layout, and return the one it replaced.

The returned snapshot is the *baseline* where there is one, rather than a fresh
copy: the baseline already is the tree as of the last settle, which is exactly
the state being replaced.  One copy saved on every undo, and it is the copy
that would have been made while the user was waiting.

RESET-UNDO-BASELINE at the end is what stops undo from recording itself.  The
old code needed UNDO and REDO in a deny-list for this; the baseline says the
same thing without a list, because after it the next settle finds nothing
changed."
  (let ((current (or (undo-baseline)
                     (snapshot-layout (layout-snapshot-label snapshot)))))
    (setf (layout-snapshot-label current) (layout-snapshot-label snapshot))
    (setf (c:world-root *world*) (prune-dead-windows (layout-snapshot-root snapshot))
          (c:world-cursor *world*)
          (c:repair-path (c:world-root *world*) (layout-snapshot-cursor snapshot))
          ;; AND THE FLOATS COME BACK WITH IT, or a window that was floated goes
          ;; back into the tree still floating (#141).  The scratchpad is
          ;; reconciled the other way, from the tree: a window the tree mentions
          ;; is tiled, so it is not minimized, or it is in two places (#142).
          ;; The anchor paths are the same problem one level down: the record's
          ;; anchor is a node of the tree this snapshot was taken from, and that
          ;; tree is the one being replaced (#149).
          (c:world-floats *world*)
          (reconcile-floats *world* (layout-snapshot-floats snapshot)
                            (layout-snapshot-anchor-paths snapshot)))
    (reconcile-tiled-windows *world*)
    ;; A seat whose keyboard was on a float that is no longer floating is
    ;; holding a focus that has nowhere to be (#143).
    (forget-unplaced-float-focus *world*)
    ;; Anything we are managing that this tree does not mention has to go
    ;; somewhere, or it would be invisible and unreachable — the same rule
    ;; LOAD-STATE follows, and for the same reason.
    (let ((restored (c:node-windows (c:world-root *world*))))
      (dolist (window (all-windows))
        (unless (or (member window restored)
                    ;; A LIVE FLOAT THE SNAPSHOT STILL HOLDS IS ALREADY PLACED;
                    ;; one whose record RECONCILE-FLOATS dropped (#299) is not,
                    ;; and skipping it on the stale flag hid it for ever.
                    (and (c:window-floating-p window)
                         (c:float-of-window *world* window))
                    (c:window-minimized-p window)
                    (not (c:window-live-p window)))
          (place-unlisted-window (p:current-policy) *world* window))))
    (mark-dirty)
    (request-manage)
    ;; And the tree we just installed is the new baseline, so the settle that
    ;; follows this command finds nothing changed.  This is what UNDO and REDO
    ;; were in a deny-list for.
    (reset-undo-baseline (layout-snapshot-label snapshot))
    current))

(defcommand undo ()
  "Put the layout back the way it was before the last thing that changed it.

Windows are not closed or opened by this — only their arrangement is restored,
because a window manager cannot un-quit an application and pretending otherwise
would be worse than not offering it.  A window that has closed since is simply
absent from the tree that comes back.

REDO takes you forward again, and anything you do after an undo abandons the
forward branch, which is what every editor does."
  (let ((ring (undo-ring)))
    (cond
      ((null ring) (notify "nothing to undo"))
      (t
       (let ((snapshot (first ring)))
         (setf (c:prop *world* :undo-ring) (rest ring))
         (push (restore-snapshot snapshot) (c:prop *world* :redo-ring))
         (notify "undo: ~a" (layout-snapshot-label snapshot))
         t)))))

(defcommand redo ()
  "Undo an undo."
  (let ((ring (redo-ring)))
    (cond
      ((null ring) (notify "nothing to redo"))
      (t
       (let ((snapshot (first ring)))
         (setf (c:prop *world* :redo-ring) (rest ring))
         (push (restore-snapshot snapshot) (c:prop *world* :undo-ring))
         (notify "redo: ~a" (layout-snapshot-label snapshot))
         t)))))

(defcommand undo-history ()
  "Show what UNDO would walk back through."
  (let ((ring (undo-ring)))
    (if (null ring)
        (notify "nothing to undo")
        (show-help-page
         (format nil "undo -- ~d step~:p" (length ring))
         (loop for snapshot in ring
               for index from 1
               collect (cons (format nil "~d" index)
                             (format nil "~a  (~d window~:p)"
                                     (layout-snapshot-label snapshot)
                                     ;; THE FLOATS COUNT TOO: a step that was a
                                     ;; float is a step where fewer windows are
                                     ;; tiled, and a caption reading 1 window for
                                     ;; a step that held two describes a world it
                                     ;; is not about (#141).
                                     (+ (length (c:node-windows
                                                 (layout-snapshot-root snapshot)))
                                        (length (layout-snapshot-floats snapshot))))))))))

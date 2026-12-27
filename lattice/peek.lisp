;;;; lattice/peek.lisp --- The whole plane, over what you have, for as long as
;;;; you look at it.
;;;;
;;;; THE ISSUE, AND WHAT IT COSTS TO ANSWER IT.  #38 asks for hold-to-peek: see
;;;; the plane, get out, in one gesture.  The compositor half of its proposal is
;;;; `modifiers_watch', which river has since version 3.  It is wired now:
;;;; holding Super opens a glance through P:MODIFIERS-CHANGED, and letting go
;;;; restores what was there before.  A key pressed while it is held still
;;;; takes it down first and then does its own job, so Super chords are not
;;;; swallowed by the glance.
;;;;
;;;; The picture is the map drawn over what you already have, and it ends the
;;;; moment you press anything else.  Two consequences, both wanted:
;;;;
;;;;   1. NOTHING IS RESIZED, EVER.  Zoom in this window manager is a relayout
;;;;      (there is no scaling primitive in the protocol), so peeking by zooming
;;;;      costs two relayouts of every window on screen -- terminals rewrap,
;;;;      browsers reflow -- twice per glance.  Drawing the map instead costs
;;;;      none: the windows keep their rectangles, the overlay is simply on top
;;;;      of them.
;;;;
;;;;   2. RELEASE NEEDS NO PROTOCOL.  A held modifier is one way to say "for as
;;;;      long as I hold this"; the *next key you press* is another, and it is
;;;;      the stronger promise -- nobody has ever wanted a peek to survive the
;;;;      keystroke that was the reason for it.  It is also testable with no
;;;;      compositor at all, which is the difference between a feature that
;;;;      ships and a feature that is described.
;;;;
;;;; A peek is not a mode because you cannot be in it: the next key takes it
;;;; down and does what that key says.  That is the whole difference from
;;;; GNOME's overview, and it is why this is a verb rather than a state the
;;;; status line has to report.

(in-package #:lattice)

(defvar *peek* nil
  "True while a peek is up.  One flag, because the picture is derived: what to
draw is a function of the grid, not of anything remembered here.")

(defun peek-active-p ()
  "True while the plane is being shown over the session."
  (and *peek* t))

(defun peek-begin ()
  "Show the whole plane over everything.  Changes no window and no viewport."
  (prog1 (setf *peek* t)
    (r:mark-dirty)))

(defun peek-end ()
  "Take the peek down.  Answers T when there was one to take down."
  (when *peek*
    (setf *peek* nil)
    (r:mark-dirty)
    t))

(defun map-shown-p (grid rect)
  "Should the plane be *drawn* over the session rather than rendered?

The ordinary answer is MAP-MODE-P: cells too small to be worth rendering.  A
peek forces the answer regardless of size, which is the point -- the map is what
a glance at the whole plane wants, and it is the only thing on offer that costs
no relayout."
  (or (peek-active-p) (map-mode-p grid rect)))

(defun peek-viewport (grid)
  "The viewport to draw GRID's cells in: the whole plane while peeking.

Deliberately the *grid's own* viewport when nothing is peeking, so the map at
deep zoom keeps drawing exactly the cells on screen -- the peek is a different
picture, not a change to the ordinary one."
  (if (peek-active-p) (plane-viewport grid) (grid-viewport grid)))

(defun plane-viewport (grid)
  "A viewport showing every occupied cell of GRID, or its own when none is.

The peek draws the whole plane even while you are zoomed into one cell, so it
cannot ask the grid where it is looking -- it has to ask where the windows are.
An empty plane keeps the current viewport, because `the whole of nothing' has no
bounding box and the map of an empty plane is the map you were already looking
at."
  (let ((cells (occupied-cells grid)))
    (if (null cells)
        (grid-viewport grid)
        (make-instance
         'viewport
         :origin (cell (reduce #'min cells :key #'cell-x)
                       (reduce #'min cells :key #'cell-y))
         :cols (1+ (- (reduce #'max cells :key #'cell-x)
                      (reduce #'min cells :key #'cell-x)))
         :rows (1+ (- (reduce #'max cells :key #'cell-y)
                      (reduce #'min cells :key #'cell-y)))))))

;;; ====================================================== holding a glance
;;;
;;; *HOLD-VIEW* is NIL, or (SAVED-PEEK SHOWING) while the modifier is down.
;;; SHOWING is :PEEK when the whole plane map goes up, or :OVERLAY when the
;;; plane has only the one cell in front of you and D5's coordinate overlay is
;;; the useful light to show instead.  Saving whether a peek was already up is
;;; what makes RELEASE restore exactly what was there before.

(defvar *hold-view* nil
  "What the held modifier opened, and what was there before it, or NIL.")

(defun hold-view-active-p ()
  "True while the hold gesture is showing something."
  (and *hold-view* t))

(defun hold-overlay-active-p ()
  "True while the hold gesture is showing the coordinate overlay at 1x1."
  (and *hold-view* (eq (second *hold-view*) :overlay)))

(defun hold-view-begin ()
  "Open the hold gesture without moving the viewport.

A one-cell plane gets the coordinate overlay; anything larger gets the whole
plane map, which already labels its cells.  Nothing is resized or moved, so
releasing the modifier restores this state exactly."
  (unless *hold-view*
    (let* ((peek (and *peek* t))
           (grid (current-grid))
           (span (and grid (plane-viewport grid)))
           (single (and grid span
                        (= 1 (viewport-cols span) (viewport-rows span))
                        (cell-equal (viewport-origin span)
                                    (viewport-origin (grid-viewport grid))))))
      (setf *hold-view* (list peek (if (or peek (and grid (not single)))
                                       :peek :overlay)))
      (when (eq (second *hold-view*) :peek) (setf *peek* t))
      (r:mark-dirty)
      t)))

(defun hold-view-end ()
  "Close the hold gesture and restore exactly what was there before."
  (let ((view *hold-view*))
    (when view
      (setf *hold-view* nil
            *peek* (first view))
      (r:mark-dirty)
      t)))

(defun hold-view-dismiss ()
  "Take down what the hold opened because a real key was pressed.

Forgets the saved state too: releasing the modifier afterwards must not put a
glance back that the keystroke already ended."
  (when *hold-view*
    (setf *hold-view* nil
          *peek* nil)
    (r:mark-dirty)
    t))

;;; ============================================================= commands

(r:defcommand peek-on ()
  "Show the whole plane over your windows, without moving or resizing one.

The next key you press takes it down and then does its own job, so this is a
glance rather than a mode: bind it to a comfortable key and use it the way you
would look out of a window."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  ()
  (peek-begin))

(r:defcommand peek-off ()
  "Take the plane back down."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  ()
  (peek-end))

(r:defcommand peek-toggle ()
  "Show the plane, or take it down -- for a key that has only one chord."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  ()
  (if (peek-active-p) (peek-end) (peek-begin)))

;;; =========================================================== the wiring

(declaim (ftype (function () (or t null)) preview-end))

(defmethod p:on-key :before ((policy lattice-mixin) world key)
  "A glance is over the moment you press anything else -- a peek or a preview.

:BEFORE, so the key that ends it still runs: the point of a glance is that you
take it and act, and swallowing the keystroke that was the reason for the look
would be the one way to make this feel like a mode after all.

BOTH PICTURES HERE, not one method each: two :BEFORE methods on the same
specializers are one method and one silent deletion, the same trap the pointer
claims have.  PREVIEW-END is called through an FTYPE declaration because the
preview is loaded after this file."
  (declare (ignore world key))
  (when (hold-view-active-p) (hold-view-dismiss))
  (when (peek-active-p) (peek-end))
  (preview-end))

(defmethod p:watched-modifiers ((policy lattice-mixin))
  "The configured *MODIFIER*: the modifier the default bindings use, and the
one hold-to-peek holds."
  (declare (ignore policy))
  (p:modifier-mask (list p:*modifier*)))

(defmethod p:modifiers-changed ((policy lattice-mixin) world old new)
  "Hold the configured modifier to peek; a key pressed while it is down
dismisses the glance first.

OLD and NEW carry the complete modifier state, so the test is membership:
another modifier changing while the configured one stays held must not
disturb the glance."
  (declare (ignore policy world))
  (let* ((modifier (first (p:modifier-mask (list p:*modifier*))))
         (was (and (member modifier old) t))
         (now (and (member modifier new) t)))
    (cond ((and (not was) now) (hold-view-begin))
          ((and was (not now)) (hold-view-end))
          (t nil))))

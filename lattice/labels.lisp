;;;; lattice/labels.lisp --- Ephemeral jump labels.  DESIGN D1, layer 2.
;;;;
;;;; D1's four layers of addressing, in the order they are used: relative
;;;; motion, *ephemeral labels*, durable names, typed coordinates.  This is the
;;;; second one, avy / ace-window style: press the command, every occupied cell
;;;; on screen gets a one- or two-letter badge, press a badge's letter, and you
;;;; are there.  The labels exist only until the next key -- they are
;;;; *ephemeral* -- and they carry no state anybody could name a cell by
;;;; later.
;;;;
;;;; THE GRAB IS THE WHOLE RISK.  While the labels are up, every printable key
;;;; belongs to the window manager: that is what makes `press a, then s' mean
;;;; `jump to the cell marked s' rather than `type as' into whatever window
;;;; happened to be focused.  A grab that could get stuck -- a timer that did
;;;; not fire, a key that was consumed without ending it, a chord interrupted
;;;; half-way -- would be a keyboard that types nothing into anything.
;;;;
;;;; So the grab is built around ONE exit, JUMP-LABELS-END, which puts the
;;;; labels down, releases the pending keymap if (and only if) it is still the
;;;; one this grab installed, and removes the watchdog timer.  Everything that
;;;; can end the grab calls it, and a repeating watchdog checks for the two
;;;; ways out that have no caller of their own: a key the runtime's submap
;;;; handler ate without running a label, and *JUMP-LABEL-TIMEOUT* simply
;;;; passing.  A key that is pressed with no label matched is therefore never
;;;; able to leave the labels up for good.
;;;;
;;;; THE BADGES ARE THIS PROGRAM'S OWN SURFACE, like the coordinate overlay
;;;; and the map: one overlay per output, drawn from the same CELL-RECTS the
;;;; map is, and hidden the moment the labels end.

(in-package #:lattice)

(p:define-option *jump-label-alphabet* "asdfghjklqwertyuiopzxcvbnm"
  "The letters jump labels are made from, in the order they are handed out.

Home row first, the way avy hands them out: the labels most likely to be
wanted are under the fingers that are already resting.  Each letter is used
once while there are few enough cells; past that, two-letter labels are built
from the shortest prefix of this alphabet whose square covers the cell count,
so no label is ever a prefix of another and every key press means one thing.")

(p:define-option *jump-label-timeout* 5.0
  "Seconds the jump labels stay up before the grab lets go of the keyboard.

The grab must not be able to stick, and this is the backstop for everything
else failing: a timer ends the labels at this many seconds whether or not a
key ever arrived.  A duration of zero ends the grab at the first watchdog
tick, which is how a test drives expiry without waiting.")

(p:define-option *jump-label-background* '(0.96 0.78 0.22 0.96)
  "Background of a jump-label badge, as (R G B A).")

(p:define-option *jump-label-foreground* '(0.06 0.06 0.09 1.0)
  "Text colour of a jump-label badge.")

(p:define-option *jump-label-scale* 3
  "Integer text scale of a jump-label badge.

Three: a label the eye has to read across the room is the whole point, and at
scale one a label on a 300-pixel cell is a caption, not a badge.")

(defparameter *jump-label-timer-name* :lattice/jump-labels
  "The watchdog timer a jump-label grab owns.")

(defparameter *jump-label-watch-interval* 0.25
  "Seconds between the grab's watchdog ticks.

A quarter of a second: fast enough that an abandoned grab is gone before
anybody could grow worried, cheap enough that a ticking watchdog is one
timer wake-up and two comparisons while the labels are up and nothing at all
afterwards (the timer is removed the moment they end).")

(defvar *jump-labels* nil
  "The labels on screen, as an alist of (LABEL . ADDRESS), or NIL.

NIL is the whole of `is a grab in progress': every entry point and every exit
tests this one variable, so there is no way for the labels to be `half up'.")

(defvar *jump-label-keymaps* nil
  "The keymaps the current grab installed, root first.

Kept so that JUMP-LABELS-END can release the grab only when the pending keymap
is still one of *ours*: a keystroke that already ended a two-letter submap has
set it to NIL, and something else may have set it to a keymap of its own.")

(defvar *jump-label-started* nil
  "The internal-real-time the current grab began, or NIL.")

(defun jump-labels-active-p ()
  "True while jump labels are on screen and grabbing the keyboard."
  (and *jump-labels* t))

;;; ------------------------------------------------------------- the labels

(defun jump-label-cells (grid)
  "The cells a label press can land on, in reading order.

Occupied cells inside the current viewport, in the viewport's own reading
order -- left to right, top to bottom -- so the letters are handed out the way
the eye reads the screen.  An empty cell is not a place to jump to: there is
nothing there, and naming it would make the labels a coordinate display."
  (let ((occupied (occupied-cells grid)))
    (loop for address in (viewport-cells (grid-viewport grid))
          when (member address occupied :test #'cell-equal)
            collect address)))

(defun jump-label-strings (count)
  "COUNT distinct jump labels, in assignment order.

One letter each while the alphabet can name them all.  Past that, two letters
each from the shortest prefix of the alphabet whose square covers COUNT --
never a mixture, because a single letter would then be a prefix of a two-letter
label and the first key press would be ambiguous."
  (let ((alphabet *jump-label-alphabet*))
    (cond
      ((<= count (length alphabet))
       (loop for index from 0 below count
             collect (string (char alphabet index))))
      (t
       (let ((side (ceiling (sqrt count))))
         (loop for index from 0 below count
               collect (coerce (list (char alphabet (floor index side))
                                     (char alphabet (mod index side)))
                               'string)))))))

(defun jump-label-keymap (labels)
  "A keymap for LABELS, an alist of (LABEL . ADDRESS).

The keys are the labels' letters, lower case and bare -- the same keys a
prompt reads -- with a one-letter label bound straight to its jump and a
two-letter label bound to a submap whose second letter completes it.  Answers
two values: the root keymap and a list of every keymap it owns (the root and
its submaps), which is what JUMP-LABELS-END uses to tell its own grab from
somebody else's pending keymap."
  (let ((root (p:make-keymap :name "jump label"))
        (submaps (make-hash-table :test #'equal)))
    (dolist (entry labels)
      (let* ((label (car entry))
             (address (cdr entry))
             (first (subseq label 0 1))
             (key (p:kbd first)))
        ;; Into the keymaps' own tables rather than through P:DEFINE-KEY: this
        ;; is a throwaway grab, not a binding, and DEFINE-KEY records the
        ;; keymap it is called on as somebody's custom binding table, which
        ;; would keep every grab this session ever made alive for good.
        (if (= 1 (length label))
            (setf (gethash key (p:keymap-entries root))
                  (lambda () (jump-label-go address)))
            (let ((sub (or (gethash key submaps)
                           (let ((sub (p:make-keymap
                                       :name (format nil "jump label ~a" first))))
                             (setf (gethash key (p:keymap-entries root)) sub)
                             (setf (gethash key submaps) sub)
                             sub))))
              (setf (gethash (p:kbd (subseq label 1))
                             (p:keymap-entries sub))
                    (lambda () (jump-label-go address)))))))
    (values root (cons root (loop for sub being the hash-values of submaps
                                  collect sub)))))

;;; --------------------------------------------------------------- the grab

(defun jump-labels-grabbed-p ()
  "Is the keyboard still ours?  True while the pending keymap is one we made."
  (and (member p:*pending-keymap* *jump-label-keymaps* :test #'eq) t))

(defun jump-labels-end ()
  "Take the labels down and release the grab, whatever state it is in.

THE one exit, and it is idempotent on purpose: every way a grab can end -- the
label pressed, the command run again, the watchdog expiring -- calls this and
nothing else.  It releases the pending keymap only when that is still one of
this grab's own, so it can never eat a chord somebody else started in the
meantime.  Answers T when there was a grab to end."
  (when *jump-labels*
    (setf *jump-labels* nil
          *jump-label-started* nil)
    (when (jump-labels-grabbed-p)
      (setf p:*pending-keymap* nil))
    (setf *jump-label-keymaps* nil)
    (r:remove-timer *jump-label-timer-name*)
    (r:mark-dirty)
    t))

(defun jump-labels-expire ()
  "The watchdog: end the grab when the grab is gone, a prompt opened, or the
 time is up.

Run every *JUMP-LABEL-WATCH-INTERVAL* seconds while labels are up.  Three
conditions, each an exit with no caller of its own: the runtime's submap
handler consumes a key it has no binding for and leaves no pending keymap
behind (the labels would otherwise stay on screen with nobody listening); a
prompt opens and owns the keyboard (the prompt wins over the pending keymap,
so the grab is gone); and time simply passes with no key pressed at all."
  (when (jump-labels-active-p)
    (let ((elapsed (/ (float (- (get-internal-real-time) *jump-label-started*) 1.0)
                      (float internal-time-units-per-second 1.0))))
      (when (or (not (jump-labels-grabbed-p))
                (r:reading-p)
                (>= elapsed *jump-label-timeout*))
        (jump-labels-end)
        t))))

(defun jump-labels-begin ()
  "Put a letter badge on every occupied visible cell and grab the next key.

Answers the label alist, or NIL when there is no grid, nothing to label, or a
prompt is reading: a prompt already owns the keyboard, and arming a grab the
prompt would take every key from is a grab that could never receive one.  A
grab already up is ended first: one grab at a time, always through the one
exit."
  (let ((grid (current-grid)))
    (when (and grid (not (r:reading-p)))
      (jump-labels-end)
      (let* ((cells (jump-label-cells grid))
             (strings (jump-label-strings (length cells))))
        (when strings
          (setf *jump-labels* (loop for label in strings
                                    for address in cells
                                    collect (cons label address))
                *jump-label-started* (get-internal-real-time))
          (multiple-value-bind (root keymaps) (jump-label-keymap *jump-labels*)
            (setf *jump-label-keymaps* keymaps
                  p:*pending-keymap* root))
          (r:add-timer *jump-label-timer-name* *jump-label-watch-interval*
                       #'jump-labels-expire)
          (r:mark-dirty)
          *jump-labels*)))))

(defun jump-label-go (address)
  "A label was keyed: end the grab first, then jump to ADDRESS.

Ending first is not tidiness: GOTO-CELL moves the cursor and may pan, and a
grab held across the move would be a keystroke taken after the reason for it
was gone.  The jump is D20's -- a non-directional jump lands on the cell's
first leaf -- because GOTO-CELL is the same verb a typed coordinate runs."
  (jump-labels-end)
  (goto-cell address))

(defmethod p:capture-wanted-p ((policy lattice-mixin) world)
  "The labels are a grab: while they are up, the keyboard is the window
manager's, even if the pending keymap somehow went away first.

CAPTURE-WANTED-P's shipped answer already includes a pending keymap; saying it
here as well is what makes the grab a fact the policy states rather than a side
effect of one variable being non-NIL."
  (declare (ignore policy world))
  (or (jump-labels-active-p) (call-next-method)))

(r:defcommand jump-labels ()
  "Put a letter on every occupied cell; press the letter to jump there.

DESIGN D1's second addressing layer, avy style.  While the labels are up every
printable key belongs to the window manager: a label's letter jumps to its cell
and takes the labels down, and any other key takes them down without moving
you.  The grab ends by itself after *JUMP-LABEL-TIMEOUT* seconds, and running
this command again ends it at once.

Labels are ephemeral -- they name nothing, are remembered nowhere, and are
gone at the next key."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  ()
  (if (jump-labels-active-p) (jump-labels-end) (jump-labels-begin)))

;;; --------------------------------------------------------------- drawing

(defun draw-jump-labels ()
  "Draw the jump-label badges on every output.

Called from the runtime's :DRAW-OVERLAYS hook; does nothing at all unless a
grab is up."
  (when (jump-labels-active-p)
    (dolist (output (r:all-outputs))
      (p:guarded "jump labels" (draw-jump-labels-on output)))))

(defun draw-jump-labels-on (output)
  "Draw the badges of OUTPUT's share of the visible cells."
  (let ((grid (current-grid))
        (policy (p:current-policy))
        (overlay (r:overlay-for :lattice/labels output)))
    (unless (and output grid (typep policy 'lattice-mixin) (jump-labels-active-p))
      (r:overlay-hide overlay)
      (return-from draw-jump-labels-on nil))
    (let* ((area (p:outer-rect policy output))
           (canvas (r:ensure-overlay overlay (c:rect-w area) (c:rect-h area))))
      (when canvas
        (let ((background (apply #'r:argb *jump-label-background*))
              (foreground (apply #'r:argb *jump-label-foreground*))
              (scale *jump-label-scale*)
              (origin-x (c:rect-x area))
              (origin-y (c:rect-y area))
              (drawn '()))
          (loop for (address . rect) in (cell-rects policy grid area)
                for label = (car (rassoc address *jump-labels* :test #'cell-equal))
                when label
                  do (let* ((width (+ 12 (r:text-width label :scale scale)))
                            (height (+ 8 (r:text-height :scale scale)))
                            (box (c:make-rect
                                  (+ (- (c:rect-x rect) origin-x)
                                     (max 0 (floor (- (c:rect-w rect) width) 2)))
                                  (+ (- (c:rect-y rect) origin-y)
                                     (max 0 (floor (- (c:rect-h rect) height) 2)))
                                  width height)))
                       (r:canvas-fill canvas background box)
                       (r:canvas-text canvas (+ (c:rect-x box) 6)
                                      (+ (c:rect-y box) 4) label foreground
                                      :scale scale)
                       (push box drawn)))
          (r:overlay-drew overlay drawn))
        (r:overlay-commit overlay :rect area)))))

;;; Installed by LATTICE:ENABLE via INSTALL-LATTICE-FEATURE-HOOKS, not at load time.

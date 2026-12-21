;;;; runtime/journal.lisp --- A flight recorder for the live session.
;;;;
;;;; WHAT WAS MISSING.  tools/bench.lisp measures functions in isolation, and
;;;; tools/sequences.lisp checks invariants after every command in CI.  Neither
;;;; answers `what just happened, and why did it feel slow' about a session
;;;; running on bare metal: the log's debug lines carry commands but no
;;;; timings, an overlay costs whatever it costs and nobody counts it, and an
;;;; invariant violation is only found if a test happens to reproduce it.
;;;;
;;;; So this keeps a bounded ring of the last *JOURNAL-LIMIT* things that
;;;; happened, each with an elapsed time and a little detail:
;;;;
;;;;   :COMMAND   one entry per command from RUN-COMMAND -- its source, the
;;;;              cursor before and after, how long it took
;;;;   :SEQUENCE  every manage and render sequence -- CALL-WITH-WATCHDOG
;;;;              already measures this to warn past *MANAGE-WARN-SECONDS*
;;;;   :OVERLAY   every overlay commit -- damage size (or :ALL), painted ops
;;;;   :INVARIANT a core invariant broken after some action, with the rule
;;;;              name and what the rule says
;;;;
;;;; Two accessors over the control socket or from Lisp:
;;;;
;;;;   (journal)         the entries, newest first
;;;;   (journal-clear)   start from empty, e.g. before one step in a session
;;;;
;;;; THE INVARIANTS RUN LIVE, AFTER EVERY ACTION, NOT ONLY IN CI.  The four
;;;; core ones are the ones tools/sequences.lisp checks after every step (one
;;;; leaf per window, every window placed or floating or minimized, the cursor
;;;; names a leaf) plus the damage faults the commit check accumulates.  An
;;;; entry is written only when one breaks -- a clean session has none -- and
;;;; the entry carries the rule name and the text so "it looked wrong for a
;;;; second" has a record even when nobody was looking.
;;;;
;;;; Every write is O(1) apart from trimming the ring, and every observer
;;;; boundary is guarded: the recorder must never be able to break a command or
;;;; a redraw.

(in-package #:latticewm/runtime)

;;; --------------------------------------------------------------- the ring

(defparameter *journal-limit* 256
  "How many journal entries are kept.  Oldest fall off the end.")

(defvar *journal* '()
  "The kept entries, newest first.  Each is a plist: :SEQ, :KIND, :LABEL, :MS
and :DETAIL.")

(defvar *journal-seq* 0
  "The next entry number, monotonic for the life of the image.")

(defun journal-record (kind label &key started seconds detail)
  "Append one entry for KIND about LABEL and return it.

STARTED is an internal-real-time value; SECONDS may be given instead when the
caller already measured.  Either way the entry carries milliseconds.  Never
signals: a recorder that could break what it records is worse than no
recorder."
  (ignore-errors
   (let* ((now (get-internal-real-time))
          (ms (* 1000.0
                 (float (or seconds
                            (if started
                                (/ (float (- now started) 1.0)
                                   (float internal-time-units-per-second 1.0))
                                0.0))
                        1.0)))
          (entry (list :seq (incf *journal-seq*)
                       :kind kind
                       :label label
                       :ms ms
                       :detail detail)))
     (setf *journal* (cons entry *journal*))
     (when (> (length *journal*) *journal-limit*)
       (setf *journal* (subseq *journal* 0 *journal-limit*)))
     entry)))

(defun journal (&optional (count *journal-limit*))
  "The last COUNT journal entries, newest first, as plists.

Each entry: (:SEQ N :KIND :COMMAND|:SEQUENCE|:OVERLAY|:INVARIANT :LABEL \"...\"
:MS 0.42 :DETAIL (...)).  Over the control socket the printer clamps length, so
ask for the whole answer:
  ./latticewm --eval '(let ((*print-length* nil) (*print-level* nil)) (journal 20))'"
  (subseq *journal* 0 (min count (length *journal*))))

(defun journal-clear ()
  "Forget every journal entry.  The sequence numbers keep counting."
  (setf *journal* '())
  nil)

;;; ----------------------------------------------------------- paint faults

(defvar *paint-faults* '()
  "The last few damage faults, newest first, as (OVERLAY . RECTS).

A fault is a commit whose damage did not cover something the canvas op log
says the buffer painted.  Bounded to sixteen so a bug that fires every frame
cannot grow the list without bound; *PAINT-FAULT-COUNT* is the unbounded
count the live invariant compares.")

(defvar *paint-fault-count* 0
  "Every damage fault recorded this session, never trimmed.
A monotonic count so the live invariant can notice a new one without scanning
a bounded list that may have rolled over.")

(defun note-paint-fault (overlay-name overlay-kind fault-rects)
  "Record a damage fault on OVERLAY-NAME of OVERLAY-KIND covering FAULT-RECTS."
  (incf *paint-fault-count*)
  (setf *paint-faults*
        (subseq (cons (cons overlay-name fault-rects) *paint-faults*)
                0 (min 16 (1+ (length *paint-faults*)))))
  (note-once (cons :damage-fault overlay-kind)
             "overlay ~a: damage leaves ~d painted rect~:p undamaged: ~s"
             overlay-name (length fault-rects) fault-rects))

;;; ---------------------------------------------------------- live invariants

(defun live-invariant-violations ()
  "Core invariants that must hold after every action, as ((RULE . WHAT) ...).

The same three the sequence fuzzer checks after every step (one leaf per
window, every window in the tree or floating or minimized, the cursor names a
leaf), asked of the live world.  NIL when there is no world, which is every
unit test that never installed one and every moment before START."
  (when *world*
    (let ((root (c:world-root *world*))
          (found '()))
      (flet ((note (rule control &rest arguments)
               (push (cons rule (apply #'format nil control arguments)) found)))
        (let ((leaves (make-hash-table :test #'eq)))
          (dolist (path (c:leaf-paths root))
            (let ((node (c:resolve-path root path)))
              (when (and (typep node 'c:leaf) (c:leaf-window node))
                (push path (gethash (c:leaf-window node) leaves)))))
          (maphash (lambda (window paths)
                     (when (rest paths)
                       (note :one-leaf "~a is in ~d leaves: ~{~s~^ ~}"
                             (or (c:window-app-id window) "?")
                             (length paths) (reverse paths))))
                   leaves)
          (dolist (window (all-windows))
            (unless (or (gethash window leaves)
                        (c:float-of-window *world* window)
                        (member window (c:world-scratchpad *world*)))
              (note :window-placed "~a is not in the tree, not floating and ~
                                    not minimized"
                    (or (c:window-app-id window) "?")))))
        (let ((node (c:resolve-path root (current-path))))
          (unless (typep node 'c:leaf)
            (note :cursor-on-leaf "the cursor ~s names ~a"
                  (current-path) (and node (type-of node))))))
      (nreverse found))))

(defvar *journal-seen-fault-count* 0
  "The *PAINT-FAULT-COUNT* at the last live check, so only new faults report.")

(defun journal-after-command ()
  "Check the live invariants and record anything broken.

Called from AFTER-COMMAND, which runs after every key binding, evaluation and
control-socket form.  Nothing is recorded when everything holds, so a clean
session's journal is commands, sequences and overlay frames only."
  (ignore-errors
   (let ((violations (live-invariant-violations)))
     (when (> *paint-fault-count* *journal-seen-fault-count*)
       (push (cons :damage
                   (format nil "~d new damage fault~:p: ~s"
                           (- *paint-fault-count* *journal-seen-fault-count*)
                           (mapcar #'car *paint-faults*)))
             violations))
     (setf *journal-seen-fault-count* *paint-fault-count*)
     (when violations
       (setf violations (nreverse violations))
       (journal-record :invariant
                       (format nil "~{~a~^, ~}" (mapcar #'car violations))
                       :detail (list :violations violations))
       (logmsg :warn "live invariant broken: ~{~a: ~a~^; ~}" violations))))
  nil)

(defun journal-note-command (observed)
  "One journal entry per command, from P:*COMMAND-OBSERVED-FUNCTION*."
  (when *world*
    (journal-record :command (getf observed :name)
                    :seconds (getf observed :elapsed)
                    :detail (list :source (getf observed :source)
                                  :depth (getf observed :depth)
                                  :before (getf observed :before)
                                  :after (getf observed :after)))))
(ignore-errors (setf p:*command-observed-function* 'journal-note-command))

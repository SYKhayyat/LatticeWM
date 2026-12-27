;;;; tests/test-cursor.lisp --- The empty pane, which is where focus is when
;;;; there is no window to hold it (DESIGN D18).
;;;;
;;;; The drawing needs a compositor and an overlay, but the two questions it
;;;; answers first do not: which placed leaves are empty and visible on an
;;;; output, and what the hint inside the focused one says.  Those are the
;;;; answers that can be wrong silently.

(in-package #:latticewm:tests)
(in-suite cursor)

(test empty-pane-placements-lists-visible-empty-panes-on-one-output
  (let* ((world (c:make-world))
         (r:*world* world)
         (empty (c:make-leaf))
         (occupied (c:make-leaf (win "firefox")))
         (left (make-instance 'c:output :name "left"
                                         :rect (c:make-rect 0 0 1000 800)))
         (right (make-instance 'c:output :name "right"
                                          :rect (c:make-rect 1000 0 1000 800))))
    (setf (c:prop world :last-placements)
          (list (list empty '(0 0) (c:make-rect 0 0 500 400) t)
                (list occupied '(1 0) (c:make-rect 500 0 500 400) t)
                (list (c:make-leaf) '(0 1) (c:make-rect 0 400 500 400) nil)
                (list (c:make-leaf) '(1 1) (c:make-rect 1200 0 400 400) t)
                (list (c:make-leaf) '(0 2) (c:make-rect 0 0 0 0) t)))
    (let ((all (r::empty-pane-placements))
          (on-left (r::empty-pane-placements left))
          (on-right (r::empty-pane-placements right)))
      (is (= 2 (length all))
          "only the visible, non-empty, zero-sized and occupied leaves are out")
      (is (equal '(0 0) (car (first all))) "each entry keeps its path")
      (is (= 1 (length on-left)))
      (is (equal '(0 0) (car (first on-left))))
      (is (= 1 (length on-right)))
      (is (equal '(1 1) (car (first on-right)))
          "a pane is only listed on the output it is actually on"))))

(test the-empty-pane-hint-names-the-keys-that-fill-it
  (let ((lines (r::hint-lines)))
    (is (equal "empty pane" (first lines)))
    (is (stringp (second lines)))
    (dolist (entry p:*empty-pane-keys*)
      (is-true (search (string (car entry)) (second lines))
               "the hint names ~s" (car entry))
      (is-true (search (cdr entry) (second lines))
               "and says what it opens"))))

(test drawing-empty-panes-without-a-compositor-does-nothing
  "DRAW-EMPTY-PANES is a hook on :draw-overlays, which runs in a session with
no compositor in those tests that construct a world.  It must be a no-op
rather than reaching for an overlay that does not exist."
  (let ((p:*show-empty-panes* t)
        (r::*server* nil)
        (r::*overlays* (make-hash-table :test #'equal))
        (r:*world* (c:make-world)))
    (is (null (r::draw-empty-panes)))))

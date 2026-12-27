;;;; tests/test-layer.lisp --- The layer shell's arithmetic, without a panel.
;;;;
;;;; src/runtime/layer.lisp had no unit test at all, and until the headless
;;;; layer-shell client in tools/integration.lisp nothing anywhere made a layer
;;;; surface either.  The two halves are complementary and neither is
;;;; redundant:
;;;;
;;;;   * the integration suite drives a real panel and asks whether river
;;;;     said what the window manager read, and whether the layout moved by
;;;;     the strip the panel reserved;
;;;;   * this file asks the arithmetic that turns river's non_exclusive_area
;;;;     into (TOP RIGHT BOTTOM LEFT) -- every edge, the clamp, the option
;;;;     that turns it off, and the seat question `who has the keyboard'.
;;;;
;;;; A rectangle and a subtraction is exactly the kind of thing that is wrong
;;;; on the one edge nobody tried, and it is cheaper to try all four here.

(in-package #:latticewm/tests)
(in-suite layer)

(defun layer-output (whole &optional area)
  "An output occupying WHOLE, with river's non-exclusive AREA or none."
  (let ((output (make-instance 'c:output :rect whole)))
    (when area
      (setf (c:prop output :non-exclusive-area) area))
    output))

(test no-panel-reserves-nothing
  "No non_exclusive_area from the compositor means no reservation: the honest
answer for a compositor that never spoke, which is also the answer before the
first manage sequence has arrived."
  (let ((output (layer-output (c:make-rect 0 0 1920 1080))))
    (is (equal '(0 0 0 0) (r:layer-reserved-edges output)))))

(test a-top-panel-reserves-the-top
  "The whole point of a status bar: the top 40 pixels are its, and the layout
gets the rest.  river's area is in the output's global coordinates, so the
reservation is the difference between the two rectangles."
  (let ((output (layer-output (c:make-rect 0 0 1920 1080)
                              (c:make-rect 0 40 1920 1040))))
    (is (equal '(40 0 0 0) (r:layer-reserved-edges output)))))

(test every-edge-is-the-right-number
  "One edge at a time, so a transposed pair -- top read from the left, right
read from the bottom -- cannot pass by symmetry."
  (let ((whole (c:make-rect 0 0 1000 800)))
    (flet ((edges (area) (r:layer-reserved-edges (layer-output whole area))))
      (is (equal '(0 0 0 24)
                 (edges (c:make-rect 24 0 976 800)))
          "a panel on the left")
      (is (equal '(0 24 0 0)
                 (edges (c:make-rect 0 0 976 800)))
          "a panel on the right")
      (is (equal '(0 0 24 0)
                 (edges (c:make-rect 0 0 1000 776)))
          "a panel along the bottom")
      (is (equal '(10 20 30 40)
                 (edges (c:make-rect 40 10 940 760)))
          "two panels on opposite sides, and the corners add up"))))

(test an-output-away-from-the-origin-is-still-only-its-own
  "The area is in the global coordinate space and the output has a position
of its own.  Subtracting one from the other is what keeps a second monitor to
the right from reserving its neighbour's strip."
  (let ((output (layer-output (c:make-rect 1920 0 1280 1024)
                              (c:make-rect 1920 36 1280 988))))
    (is (equal '(36 0 0 0) (r:layer-reserved-edges output)))
    (let ((other (layer-output (c:make-rect 0 0 1920 1080))))
      (is (equal '(0 0 0 0) (r:layer-reserved-edges other))
          "an output with no panel of its own reserves nothing"))))

(test a-compositor-that-overshoots-cannot-make-a-negative-reservation
  "An area larger than the output -- which a compositor with a bug, or a
different notion of the output's edges, could send -- is clamped at zero rather
than handed to the layout as a negative inset, which would make the tree wider
than the screen."
  (let ((output (layer-output (c:make-rect 0 0 800 600)
                              (c:make-rect -10 -20 900 700))))
    (is (equal '(0 0 0 0) (r:layer-reserved-edges output)))))

(test turning-the-option-off-ignores-the-panel
  "*HONOUR-EXCLUSIVE-ZONES* NIL is the documented way to let a panel float over
the windows; the compositor still sends its area, and the layout is told to
ignore it."
  (let ((output (layer-output (c:make-rect 0 0 1920 1080)
                              (c:make-rect 0 40 1920 1040)))
        (r:*honour-exclusive-zones* nil))
    (is (equal '(0 0 0 0) (r:layer-reserved-edges output)))))

(test the-reservation-reaches-the-layout-through-the-hook
  "LAYER-RESERVED-EDGES is registered on :RESERVE-SPACE, which is the seam the
layout reads -- not called from it.  So the question is what RESERVED-SPACE
answers with a panel on screen, with the echo area switched off so that what is
measured is the layer shell's contribution alone."
  (let ((output (layer-output (c:make-rect 0 0 1920 1080)
                              (c:make-rect 0 40 1920 1040)))
        (pol (policy))
        (p:*echo-area* nil))
    (is (equal '(40 0 0 0) (p:reserved-space pol output)))
    (let ((r:*honour-exclusive-zones* nil))
      (is (equal '(0 0 0 0) (p:reserved-space pol output))
          "and the option is read through the hook too"))))

(test only-an-exclusive-layer-surface-holds-the-keyboard
  "A screen locker holds the keyboard and a window manager must stop asking for
it; a launcher or a reply field takes focus but does not take the keyboard
away, and treating it as a locker would mean focus commands stopped working
whenever a notification was on screen.  Two of those three states are not
exclusive, and the difference is the whole of the predicate."
  (let ((seat (make-instance 'r:seat :proxy nil)))
    (is (null (r:layer-shell-holds-keyboard-p seat))
        "nothing has focus to begin with")
    (setf (r:seat-layer-focus seat) :non-exclusive)
    (is (null (r:layer-shell-holds-keyboard-p seat))
        "a launcher with a text field is not a locker")
    (setf (r:seat-layer-focus seat) :exclusive)
    (is (eq t (r:layer-shell-holds-keyboard-p seat))
        "an exclusive layer surface is")
    (setf (r:seat-layer-focus seat) nil)
    (is (null (r:layer-shell-holds-keyboard-p seat))
        "and releasing it hands the keyboard back")
    (is (null (r:layer-shell-holds-keyboard-p nil))
        "no seat, nothing holding it")))

;;;; --- Covered without a compositor as well: the session with no layer-shell global.


(defun an-output (&optional (rect (c:make-rect 0 0 1920 1080)))
  (make-instance 'c:output :name "DP-1" :rect rect))

(test a-panel-strip-is-the-difference-between-the-output-and-what-is-left
  (let ((output (an-output (c:make-rect 100 100 1000 800))))
    (setf (c:prop output :non-exclusive-area)
          (c:make-rect 140 120 920 760))
    (let ((r:*honour-exclusive-zones* t))
      (is (equal '(20 40 20 40) (r:layer-reserved-edges output))
          "top, right, bottom and left are each the gap to that edge"))))

(test each-edge-is-computed-on-its-own
  (let ((output (an-output)))
    (let ((r:*honour-exclusive-zones* t))
      ;; A bar along the top.
      (setf (c:prop output :non-exclusive-area) (c:make-rect 0 32 1920 1048))
      (is (equal '(32 0 0 0) (r:layer-reserved-edges output)))
      ;; A dock on the left.
      (setf (c:prop output :non-exclusive-area) (c:make-rect 40 0 1880 1080))
      (is (equal '(0 0 0 40) (r:layer-reserved-edges output)))
      ;; A bar on the right.
      (setf (c:prop output :non-exclusive-area) (c:make-rect 0 0 1900 1080))
      (is (equal '(0 20 0 0) (r:layer-reserved-edges output)))
      ;; And one along the bottom.
      (setf (c:prop output :non-exclusive-area) (c:make-rect 0 0 1920 1050))
      (is (equal '(0 0 30 0) (r:layer-reserved-edges output))))))

(test no-panels-or-the-option-off-reserves-nothing
  (let ((output (an-output)))
    (setf (c:prop output :non-exclusive-area) (c:make-rect 0 32 1920 1048))
    (let ((r:*honour-exclusive-zones* nil))
      (is (equal '(0 0 0 0) (r:layer-reserved-edges output))
          "the option off gives the full output to the layout"))
    (let ((r:*honour-exclusive-zones* t))
      (setf (c:prop output :non-exclusive-area) nil)
      (is (equal '(0 0 0 0) (r:layer-reserved-edges output))
          "no layer-shell event is the same as no reservation"))
    (let ((r:*honour-exclusive-zones* t))
      ;; A compositor must not be able to make the layout grow: a malformed
      ;; rectangle is clamped to zero, not subtracted as a negative strip.
      (setf (c:prop output :non-exclusive-area) (c:make-rect -20 -10 2000 1200))
      (is (equal '(0 0 0 0) (r:layer-reserved-edges output))))))

(test only-exclusive-focus-takes-the-keyboard-from-the-window-manager
  (let ((seat (make-instance 'r::seat :proxy nil)))
    (is (null (r:layer-shell-holds-keyboard-p seat))
        "nothing has taken it yet")
    (setf (r:seat-layer-focus seat) :non-exclusive)
    (is (null (r:layer-shell-holds-keyboard-p seat))
        "a launcher or notification is not a reason to stop managing focus")
    (setf (r:seat-layer-focus seat) :exclusive)
    (is (eq t (r:layer-shell-holds-keyboard-p seat))
        "a screen locker is")
    (setf (r:seat-layer-focus seat) nil)
    (is (null (r:layer-shell-holds-keyboard-p seat)))
    (is (null (r:layer-shell-holds-keyboard-p nil)))))

(test attaching-without-a-compositor-does-nothing
  "A session with no layer-shell global is a valid session: the layout gets
the whole output, and attaching is a no-op rather than an error."
  (let ((output (an-output))
        (seat (make-instance 'r::seat :proxy nil))
        (r::*server* nil))
    (is (null (r::attach-layer-shell-output output)))
    (is (null (c:prop output :layer-shell)))
    (is (null (r::attach-layer-shell-seat seat)))
    (is (null (c:prop seat :layer-shell)))
    (is (null (r:set-default-layer-output output)))))

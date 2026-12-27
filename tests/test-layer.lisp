;;;; tests/test-layer.lisp --- Panels, bars and lockers, without a compositor.
;;;;
;;;; river_layer_shell_v1 gives the window manager two facts: how much of an
;;;; output panels have left, and whether a layer surface has taken the
;;;; keyboard.  Both are decisions made from state on the model, so both can be
;;;; asked here.  The half that cannot -- whether river sends the events -- is
;;;; the integration suite's, and this file only checks that a session with no
;;;; layer-shell object degrades to the whole output instead of failing.

(in-package #:latticewm:tests)
(in-suite layer)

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
  (let ((seat (make-instance 'r::seat)))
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
        (seat (make-instance 'r::seat))
        (r::*server* nil))
    (is (null (r::attach-layer-shell-output output)))
    (is (null (c:prop output :layer-shell)))
    (is (null (r::attach-layer-shell-seat seat)))
    (is (null (c:prop seat :layer-shell)))
    (is (null (r:set-default-layer-output output)))))

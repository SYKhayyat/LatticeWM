;;;; tests/test-echo.lisp --- What the echo area says, and how much screen it
;;;; takes to say it.
;;;;
;;;; The drawing itself is in test-overlay's territory; this asks the two
;;;; questions beneath it: which source owns the line when more than one has
;;;; something to say, and which edge the strip is reserved from.  Both were
;;;; wrong in ways a user notices before a compositor does.

(in-package #:latticewm/tests)
(in-suite echo-area)

(test the-echo-area-reserves-a-strip-only-while-it-is-shown
  (let ((p:*echo-area* t)
        (r::*server* :a-server)
        (p:*echo-scale* 1)
        (p:*echo-height* 10)
        (p:*echo-position* :bottom))
    (let ((height (+ 6 (r:text-height :scale 1))))
      (is (= height (r::echo-reserved-height nil)))
      (is (equal (list 0 0 height 0) (r::echo-reserved-edges nil))
          "the bottom strip is reserved from the bottom edge")
      (let ((p:*echo-position* :top))
        (is (equal (list height 0 0 0) (r::echo-reserved-edges nil))
            "and the top position from the top edge"))
      (let ((p:*echo-area* nil))
        (is (zerop (r::echo-reserved-height nil)))
        (is (equal '(0 0 0 0) (r::echo-reserved-edges nil))
            "with the echo area off nothing is reserved"))
      (let ((r::*server* nil))
        (is (zerop (r::echo-reserved-height nil))
            "and without a compositor there is no strip to reserve")))))

(test the-prompt-owns-the-line-while-it-is-up
  "A prompt is the only thing that matters while you are being asked
something, so it must not share the line with an armed chord or the status
line."
  (let* ((world (c:make-world))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*pending-keymap* (p:make-keymap :name "armed"))
         (r::*prompt* "M-x ")
         (r::*input* "clo")
         (r::*point* 3)
         (r::*completions* '())
         (r::*prompt-callback* nil))
    (is (equal (r::prompt-segments) (r:echo-segments world 80))
        "the prompt segments are the whole answer")))

(test an-armed-chord-lists-its-choices-when-no-prompt-is-up
  (let* ((world (c:make-world))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*pending-keymap* (p:make-keymap :name "armed"))
         (r::*prompt* nil))
    (is (equal (p:pending-keymap-segments p:*policy* 80)
               (r:echo-segments world 80)))))

(test the-status-line-is-what-is-left-when-nothing-is-more-urgent
  (let* ((world (c:make-world))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*pending-keymap* nil)
         (r::*prompt* nil))
    (is (equal (p:echo-content p:*policy* world 80)
               (r:echo-segments world 80)))))

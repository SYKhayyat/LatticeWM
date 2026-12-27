;;;; tests/test-pointer.lisp --- the drag, from button down to button up.
;;;;
;;;; THE ONE OPERATION A PERSON REACHES EXCLUSIVELY WITH A MOUSE.  Every other
;;;; route into this program -- a key, an empty pane's character, a touch
;;;; gesture, M-x, the control socket -- ends in RUN-COMMAND, which is where
;;;; logging, repeat, undo and the command wrappers live, and every one of them
;;;; is fenced somewhere.  A drag ends in END-POINTER-OP instead, and it is the
;;;; fifth door into the layout (the undo comment in HISTORY.LISP counts them,
;;;; and this is the only one a mouse has).
;;;;
;;;; THREE THINGS IT IS EASY TO GET WRONG HERE, and each has a test below.
;;;;
;;;;   The deltas are CUMULATIVE.  River's op_delta is motion since the
;;;;   operation began, not since the last event, so a second event that repeats
;;;;   the first must not move anything twice.  pointer-drag-rect's arithmetic
;;;;   had a test; the *remembering* did not -- APPLY-POINTER-DELTA could have
;;;;   handed the dragged rectangle to the policy instead of the one the drag
;;;;   started from, and every arithmetic test would still pass.
;;;;
;;;;   A drag is ONE undo step, recorded when the button comes up.  Nothing
;;;;   settles per motion event (that would be a step per pixel), and the label
;;;;   is not coalescible (two drags are two steps back).
;;;;
;;;;   A press can be CLAIMED by the policy, and then no drag starts at all --
;;;;   which is what keeps a drawing that wants the same button from leaving a
;;;;   window glued to the pointer.
;;;;
;;;; WHAT IS NOT HERE, because it needs a compositor: the proxy half.  START and
;;;; END queue op_start_pointer / op_end through DEFER-TO-MANAGE, and a deferred
;;;; thunk is only run inside a manage sequence.  With *SERVER* NIL -- which is
;;;; what every test here runs with -- DEFER-TO-MANAGE records and drops, which
;;;; is exactly the seam this file sits on: the bookkeeping is fenced, the
;;;; request is fenced by tools/integration.lisp.  The pointer-glue section of
;;;; tools/integration.lisp (around the pointer-binding press/release checks) is
;;;; the half that drives river's real pointer_binding events -- Super+drag on a
;;;; tiled pane and a float, resize edges, and pointer-focus from a seat
;;;; (#176).  The touch-gesture arrival half is not covered here or there on a
;;;; river below 0.5.0; see #177 and doc/TROUBLESHOOTING.org's river version
;;;; notes for the compositor that speaks river_touch_gestures_v1.

(in-package #:latticewm/tests)
(in-suite pointer)

;;; ------------------------------------------------------------------ fixtures

(defun a-float-in-a-world (&key (x 100) (y 100) (w 300) (h 200))
  "A world with one floating window on a 1280x720 screen.

Returns (values world window float)."
  (let* ((window (make-instance 'c:window :app-id "dragme" :identifier "d"))
         (float (make-instance 'c:floating-window
                               :window window
                               :rect (c:make-rect x y w h)))
         (world (c:make-world)))
    (setf (c:window-rect window) (c:copy-rect (c:float-rect float))
          (c:window-live-p window) t
          (c:window-floating-p window) t
          (c:world-outputs world)
          (list (make-instance 'c:output :name "screen"
                               :rect (c:make-rect 0 0 1280 720))))
    (p:ensure-workspaces-for-outputs world)
    (setf (c:world-floats world) (list float))
    (values world window float)))

(defun a-fake-seat (&key (x 0) (y 0))
  "A seat with no proxy, which is enough for everything but the protocol half.

River is never told about it, so nothing here can send a request: SEAT-PROXY is
NIL and DEFER-TO-MANAGE drops what it is given while *SERVER* is NIL."
  (let ((seat (make-instance 'r::seat :proxy nil)))
    (setf (r:seat-pointer-x seat) x
          (r:seat-pointer-y seat) y)
    seat))

(defmacro with-a-dragable-float ((world window float seat) &body body)
  "Bind the world, a seat that can drag WINDOW, and the policy that decides.

*SERVER* is a server with no seats rather than NIL: most of what is exercised
here needs something to register the seat on.  A NIL server is now a supported
state -- DEFAULT-SEAT answers NIL and SEAT-KEY follows (#178) -- and the test
below asks exactly that."
  `(multiple-value-bind (,world ,window ,float) (a-float-in-a-world)
     (let* ((r:*world* ,world)
            (p:*policy* (policy))
            (p:*seat* nil)
            (r:*server* (make-instance 'r:server :display nil))
            (,seat (a-fake-seat)))
       (declare (ignorable ,float))
       ;; SEAT is the session's seat, and that is a fact about it rather than
       ;; tidying: SEAT-KEY answers NIL for the *default* seat, and NIL is the
       ;; key the world keeps its own cursor under.  A seat that is not
       ;; registered as the default gets its own cursor, which is a different
       ;; test below.
       (setf (r:server-seats r:*server*) (list ,seat)
             (r::server-default-seat r:*server*) ,seat
             (r:seat-pointer-window ,seat) ,window)
       ,@body)))

;;; ---------------------------------------------------- the operation's record

(test a-drag-recomputes-from-where-it-started-and-never-accumulates
  "River's op_delta is cumulative, so the second event must not move the window twice.

The mutation this is for: APPLY-POINTER-DELTA handing the policy the CURRENT
rectangle instead of the one the drag started from.  Every arithmetic check in
test-registry still passes under that mutation -- pointer-drag-rect is correct
either way -- and every real drag drifts by one delta per motion event."
  (with-a-dragable-float (world window float seat)
    (let* ((start (c:copy-rect (c:float-rect float)))
           (op (r::start-pointer-op seat :move window)))
      (is-true op "a float on a live window is draggable")
      (is (c:rect-equal start (r::pointer-op-rect op))
          "the operation remembers the rectangle it started from")
      ;; Two events with the same cumulative delta: a person holding the button
      ;; still.  Nothing may move.
      (r::apply-pointer-delta seat 40 10)
      (let ((once (c:copy-rect (c:float-rect float))))
        (r::apply-pointer-delta seat 40 10)
        (is (c:rect-equal once (c:float-rect float))
            "the same cumulative delta twice moves the window once")
        (is (c:rect-equal (c:make-rect 140 110 300 200) (c:float-rect float))
            "and it moved by exactly the delta, from the start"))
      ;; A larger cumulative delta is the *total*, not a step: (40 10) then
      ;; (90 30) lands at start + (90 30), not start + (130 40).
      (r::apply-pointer-delta seat 90 30)
      (is (c:rect-equal (c:make-rect 190 130 300 200) (c:float-rect float))
          "a later delta replaces the earlier one rather than adding to it")
      ;; And the answer agrees with the policy asked the same question, so this
      ;; is a test of the wiring rather than a second copy of the arithmetic.
      (is (c:rect-equal (p:pointer-drag-rect (policy) world :move start 90 30 nil)
                   (c:float-rect float))
          "the float is where the policy says the drag puts it")
      (r::end-pointer-op seat))))

(test a-second-press-mid-drag-returns-the-first-operation
  "One drag, one record -- river ignores a second op_start, so we must not make a
second one and lose the first."
  (with-a-dragable-float (world window float seat)
    (let ((first (r::start-pointer-op seat :move window)))
      (r::apply-pointer-delta seat 10 10)
      (let ((second (r::start-pointer-op seat :move window)))
        (is (eq first second) "the operation in progress is the answer")
        (is (c:rect-equal (c:make-rect 110 110 300 200) (c:float-rect float))
            "and its start is still the first press, not the second"))
      (r::end-pointer-op seat))))

(test a-resize-remembers-the-edges-the-policy-chose
  "A resize drag carries the edges the pointer was near, taken from the policy.

The edges decide which side of the rectangle moves, so losing them turns a
corner drag into a bottom-right drag -- which still resizes, which is why
nothing noticed."
  (with-a-dragable-float (world window float seat)
    ;; The pointer sits near the TOP-LEFT corner of the float.
    (setf (r:seat-pointer-x seat) 105
          (r:seat-pointer-y seat) 105)
    (r::pointer-binding-pressed seat :resize)
    (let ((op (r:seat-pointer-op seat)))
      (is-true op "the press started an operation")
      (is (eq :resize (r::pointer-op-kind op)) "of the kind the binding asked for")
      (is (equal (p:pointer-resize-edges (policy) window 105 105)
                 (r::pointer-op-edges op))
          "with the edges the policy answered for where the pointer was")
      (is (equal '(:left :top) (r::pointer-op-edges op))
          "and the shipped rule makes the top-left corner the one that moves")
      (r::end-pointer-op seat))))

(test dragging-a-tiled-window-floats-it-and-the-option-can-refuse
  "A tiled window has no rectangle of its own, so a drag floats it first.

*FLOAT-ON-DRAG* is what a person who wants the refusal sets, and it is read here
rather than assumed -- the same reason the resize floor is read from its option
in test-registry."
  (with-a-dragable-float (world window float seat)
    (let* ((tiled (make-instance 'c:window :app-id "tiled" :identifier "t"))
           (tree-world r:*world*))
      (setf (c:window-live-p tiled) t
            (c:window-proxy tiled) nil
            (c:window-rect tiled) (c:make-rect 0 0 640 720))
      (setf (c:world-root tree-world) (c:make-leaf tiled))
      (r::reset-undo-baseline "test")
      (is (null (c:float-of-window tree-world tiled)) "it starts tiled")
      ;; The option off: no drag, and the window stays in the tree.
      (let ((p:*float-on-drag* nil))
        (is (null (r::start-pointer-op seat :move tiled))
            "with *float-on-drag* NIL a tiled window cannot be dragged")
        (is (null (c:float-of-window tree-world tiled)) "and is not floated"))
      ;; The option on: the drag floats it and records the new float's rect.
      (let* ((p:*float-on-drag* t)
             (op (r::start-pointer-op seat :move tiled)))
        (is-true op "with *float-on-drag* T it is dragged")
        (is-true (c:float-of-window tree-world tiled) "by floating it first")
        (is (c:rect-equal (c:float-rect (c:float-of-window tree-world tiled))
                     (r::pointer-op-rect op))
            "and the drag starts from the rectangle the float was given")
        (r::end-pointer-op seat)))))

;;; ---------------------------------------------------------- the settle point

(test a-drag-is-one-undo-step-at-the-button-not-one-per-pixel
  "The whole drag is one step back, recorded when the hand lets go.

HISTORY.LISP's comment calls this the fifth door into the layout.  The failure it
is written against: settling per motion event, which turns one drag into
hundreds of undo steps."
  (with-a-dragable-float (world window float seat)
    (r::reset-undo-baseline "test")
    (is (zerop (length (r::undo-ring))) "nothing recorded before the drag")
    (r::start-pointer-op seat :move window)
    (loop for delta from 1 to 20
          do (r::apply-pointer-delta seat (* delta 5) (* delta 3)))
    (is (zerop (length (r::undo-ring)))
        "no step is recorded while the button is down")
    (let ((op (r::end-pointer-op seat)))
      (is-true op "the operation is the answer")
      (is (null (r:seat-pointer-op seat)) "and the seat is free again")
      (is (= 1 (length (r::undo-ring)))
          "the whole drag is one step")
      (is (string= "drag a window"
                   (r::layout-snapshot-label (first (r::undo-ring))))
          "labelled as the drag it was"))
    ;; A second end is a no-op: the button came up twice, or an event arrived
    ;; twice, and the second one must not record a step with nothing in it.
    (is (null (r::end-pointer-op seat)) "ending nothing answers nothing")
    (is (= 1 (length (r::undo-ring))) "and records no second step")))

;;; ------------------------------------------------------------ claiming it

(defclass a-claiming-policy (p:conventional-policy) ()
  (:documentation
   "The shipped policy, with the press claimed -- what the lattice's map does.

A SUBCLASS rather than a DEFMETHOD on CONVENTIONAL-POLICY: redefining a method
on the shipped class inside a test image replaces the program's own answer for
every suite that runs after this one, and the failure it causes reads as a bug
in the program rather than in the test."))

(defmethod p:pointer-press ((policy a-claiming-policy) world x y kind)
  (declare (ignore world x y kind))
  :claimed)

(test a-claimed-press-starts-no-drag-and-moves-no-focus
  "A drawing can take the button, and then the window under it is left alone.

WHAT IS BEING PREVENTED: a press that both claimed (jumped the map's cursor) and
began a drag, which leaves the window it grabbed stuck to the pointer for as long
as the button is held."
  (with-a-dragable-float (world window float seat)
    (let ((p:*policy* (make-instance 'a-claiming-policy))
          (p:*click-to-focus* t))
      (is (eq :claimed (r::pointer-binding-pressed seat :move))
          "the press is reported as claimed")
      (is (null (r:seat-pointer-op seat)) "and no operation was started")
      ;; The unclaiming counterpart, for the same press: the drag does start.
      (let ((p:*policy* (policy)))
        (r::pointer-binding-pressed seat :move)
        (is-true (r:seat-pointer-op seat) "the shipped policy lets it drag")
        (r::end-pointer-op seat)))))

(test a-press-with-no-window-under-it-starts-nothing
  "The pointer over the bare desktop is not a drag on whatever happens to be
underneath it in the list."
  (with-a-dragable-float (world window float seat)
    (setf (r:seat-pointer-window seat) nil
          ;; Off the float and off every window: the empty part of the screen.
          (r:seat-pointer-x seat) 900
          (r:seat-pointer-y seat) 600)
    (r::pointer-binding-pressed seat :move)
    (is (null (r:seat-pointer-op seat)) "nothing was grabbed")))

;;; --------------------------------------------------- what the pointer is over

(test the-pointer-is-over-the-top-most-float-before-any-tiled-window
  "Hit testing asks the floats first, because a float is drawn over the tree.

And a minimized window is not under the pointer even though it still has a
rectangle: it is not on any screen."
  (with-a-dragable-float (world window float seat)
    (let* ((tiled (make-instance 'c:window :app-id "under" :identifier "u"))
           (root (c:world-root world)))
      (setf (c:window-live-p tiled) t
            (c:window-rect tiled) (c:make-rect 0 0 1280 720))
      (setf (c:world-root world) (c:make-leaf tiled)
            (r:seat-pointer-x seat) 150
            (r:seat-pointer-y seat) 150)
      (is (eq window (r::window-under-pointer seat))
          "the overlapping float wins, because it is drawn on top of the tree")
      (setf (c:window-minimized-p tiled) t
            (r:seat-pointer-x seat) 900
            (r:seat-pointer-y seat) 600)
      (is (null (r::window-under-pointer seat))
          "a minimized window is nowhere, so the pointer is over nothing"))))

;;; ------------------------------------------------- focus, and whose focus it is

(test focus-follows-mouse-focuses-and-a-drag-suppresses-it
  "Crossing into a window focuses it -- unless a drag is in progress.

WHY THE DRAG MATTERS: a drag that is also following the mouse would move the
cursor out from under the window being dragged, every time the pointer crossed
another one."
  (with-a-dragable-float (world window float seat)
    (let ((p:*focus-follows-mouse* nil))
      (r::on-pointer-enter seat window)
      (is (eq window (r:seat-pointer-window seat)) "the seat knows what it is over")
      (is (null (c:world-focus-window world))
          "with *focus-follows-mouse* NIL crossing into it focuses nothing"))
    (let ((p:*focus-follows-mouse* t))
      (r::on-pointer-enter seat window)
      (is (eq window (c:world-focus-window world))
          "with the option on, crossing into a float focuses it")
      ;; Now with a drag in progress: the same crossing must leave focus alone.
      (let ((other (make-instance 'c:window :app-id "other" :identifier "o")))
        (setf (c:window-live-p other) t
              (c:window-rect other) (c:make-rect 600 400 200 100))
        (r::start-pointer-op seat :move window)
        (r::on-pointer-enter seat other)
        (is (eq window (c:world-focus-window world))
            "a drag in progress keeps the focus on the window being dragged")
        (r::end-pointer-op seat))
      ;; And leaving clears what the seat thinks it is over.
      (r::on-pointer-leave seat)
      (is (null (r:seat-pointer-window seat)) "leaving forgets the window"))))

(test a-click-focuses-through-the-seat-it-landed-on
  "Two seats are two people: one of them clicking must not take the other's cursor.

The bug this is written against was SEAT being ignored in the click handler: with
one seat it was invisible, and with two the second person's click moved the first
person's cursor."
  (with-a-dragable-float (world window float seat)
    (setf (r:seat-pointer-op seat) nil)
    (let ((p:*click-to-focus* nil))
      (r::on-window-interaction seat window)
      (is (null (c:world-focus-window world))
          "with *click-to-focus* NIL a click focuses nothing"))
    (let ((p:*click-to-focus* t))
      (r::on-window-interaction seat window)
      (is (eq window (c:world-focus-window world))
          "a click focuses the float it landed on")
      ;; Whose cursor moved: FOCUS-WINDOW-FROM-POINTER takes a seat, and the
      ;; key it stores under is the one the world keeps cursors by.
      (let ((second (a-fake-seat)))
        (is (null (r:seat-key seat))
            "the session's seat is keyed NIL, which is the world's own cursor")
        (is (eq second (r:seat-key second))
            "any other seat is keyed by itself")
        (r::focus-window-from-pointer window second)
        (is (eq float (c:world-focused-float world second))
            "focusing from the second seat sets the SECOND seat's float")
        (is (eq window (c:world-focus-window world))
            "and leaves the first seat's keyboard where it was")))))

;;; ------------------------------------------------------------- the seat lookup

(test with-no-server-the-default-seat-is-nil
  "A world with no compositor answers NIL from DEFAULT-SEAT and SEAT-KEY instead
of signalling NO-APPLICABLE-METHOD from SERVER-SEATS (#178)."
  (let ((r:*server* nil))
    (is (null (r::default-seat)) "default-seat answers NIL with no server")
    (is (null (r::primary-seat)) "primary-seat follows it")
    (is (null (r:seat-key nil))
        "and seat-key of the NIL seat is NIL rather than a signal")))

(test a-seat-is-found-by-its-proxy-and-falls-back-to-the-primary-one
  "The move and resize requests name a seat; on a two-seat machine the wrong one
would drag with the wrong pointer."
  (let* ((server (make-instance 'r:server :display nil))
         (one (make-instance 'r::seat :proxy :proxy-one))
         (two (make-instance 'r::seat :proxy :proxy-two))
         (r:*server* server))
    (setf (r:server-seats server) (list one two)
          (r::server-default-seat server) one)
    (is (eq two (r::seat-of-proxy :proxy-two)) "the named seat is the one found")
    (is (eq one (r::seat-of-proxy :proxy-nobody))
        "an unknown proxy falls back to the primary seat")
    (is (eq one (r::default-seat)) "and the default seat is the recorded one")
    (is (eq one (r::primary-seat)))))

(test a-pointer-binding-on-a-second-seat-focuses-that-seats-float
  "Issue #308: the pointer-binding handler never bound p:*seat*, so a Super+drag
on a second seat focused the default seat's cursor and float."
  (with-a-dragable-float (world window float seat)
    (let ((second (a-fake-seat)))
      (push second (r:server-seats r:*server*))
      (setf (r:seat-pointer-window second) window)
      (let ((p:*click-to-focus* t)
            (p:*seat* nil))
        (r::pointer-binding-pressed second :move)
        (is (eq float (c:world-focused-float world second))
            "the second seat's own float was focused")
        (is (null (c:world-focused-float world))
            "and the default seat's float was left alone")
        (is-true (r:seat-pointer-op second)))
      (r::end-pointer-op second))))

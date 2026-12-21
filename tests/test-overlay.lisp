;;;; tests/test-overlay.lisp --- The buffer the compositor is reading.
;;;;
;;;; For the whole life of the project there was one canvas per overlay, no
;;;; wl_buffer.release listener and no wl_surface.frame callback, and the CANVAS
;;;; docstring stated the consequence as though it were a feature: "the
;;;; compositor is looking at the same bytes we are, so a write is visible as
;;;; soon as the surface is committed."  The vendored wayland.xml, in this tree,
;;;; says the opposite in as many words.
;;;;
;;;; None of that is reachable from a suite with no compositor, and that is
;;;; exactly the shape of finding this project keeps making: the instrument
;;;; faces the part that can be constructed.  So what is asserted here is the
;;;; bookkeeping the fix rests on, which *is* constructible — which buffer is
;;;; safe to draw into, what a buffer still holds, and what changed between the
;;;; one on screen and the one about to replace it.  The half that needs a
;;;; compositor is in tools/integration.lisp and is honest about being weaker.

(in-package #:latticewm/tests)
(in-suite pixels)

;;; ------------------------------------------------------------- fixtures

(defmacro with-canvases ((&rest bindings) &body body)
  "Bind each of BINDINGS — (VAR WIDTH HEIGHT &optional SCALE) — to a canvas
backed by a pinned Lisp vector instead of an shm mapping.

Everything below the wl_shm requests is ordinary memory and ordinary
arithmetic, so the drawing and the erasing can be exercised for real and the
pixels read back.  What cannot be exercised is the protocol, which is the point
made at the top of this file."
  (let ((vectors (mapcar (lambda (binding) (gensym (string (first binding))))
                         bindings)))
    `(let ,(mapcar (lambda (vector binding)
                     (destructuring-bind (name w h &optional (scale 1)) binding
                       (declare (ignore name))
                       `(,vector (make-array (* 4 ,w ,h ,scale ,scale)
                                             :element-type '(unsigned-byte 8)
                                             :initial-element 0))))
                   vectors bindings)
       (sb-sys:with-pinned-objects ,vectors
         (let ,(mapcar (lambda (vector binding)
                         (destructuring-bind (name w h &optional (scale 1)) binding
                           `(,name (r::%make-canvas
                                    :width (* ,w ,scale) :height (* ,h ,scale)
                                    :scale ,scale :stride (* 4 ,w ,scale)
                                    :size (length ,vector)
                                    :data (sb-sys:vector-sap ,vector)))))
                       vectors bindings)
           ,@body)))))

(defun pixel-at (canvas x y)
  "The device pixel at (X, Y) of CANVAS, as a 32-bit word."
  (sb-sys:sap-ref-32 (r::canvas-data canvas)
                     (* 4 (+ (* y (r::canvas-width canvas)) x))))

;;; ------------------------------------------------ which buffer may be drawn

(test a-buffer-the-compositor-is-reading-is-never-drawn-into
  "The whole change in one assertion.

FREE-CANVAS is what stands between a redraw and the buffer the compositor is
reading, and it has two ways to say no: the buffer has not been released, or
the buffer is the one the surface currently references.  The second is not
redundant — a compositor may release a buffer it is still displaying, and
drawing into that is the single-buffered bug wearing a pool."
  (let ((a (r::%make-canvas)) (b (r::%make-canvas)))
    (let ((pool (list a b)))
      (is (eq a (r::free-canvas pool nil))
          "with nothing committed and nothing busy, the first will do")
      (setf (r::canvas-busy a) t)
      (is (eq b (r::free-canvas pool nil))
          "a busy buffer is skipped")
      (is (null (r::free-canvas pool b))
          "and so is the one on screen, released or not: ~a" (r::canvas-busy b))
      (setf (r::canvas-busy a) nil)
      (is (eq a (r::free-canvas pool b))
          "the release event is what puts a buffer back into circulation"))))

(test a-resize-retires-every-buffer-and-not-one-of-them
  "Two buffers of different sizes on one surface is a class of bug worth not
having, so the size check is asked of the pool rather than of the canvas that
happens to be current."
  (let ((canvas (r::%make-canvas :width 200 :height 100 :scale 1)))
    (is (r::canvas-fits-p canvas 200 100 1))
    (is (not (r::canvas-fits-p canvas 200 101 1)) "a size change retires it")
    (is (not (r::canvas-fits-p canvas 200 100 2))
        "and so does a scale change, which is the HiDPI half: the same logical
size on a 2x monitor is four times the pixels")
    (let ((doubled (r::%make-canvas :width 400 :height 200 :scale 2)))
      (is (r::canvas-fits-p doubled 200 100 2)
          "the question is asked in logical pixels, which is what a drawer has"))))

;;; ------------------------------------------------- what a buffer still holds

(test a-buffer-is-erased-of-what-it-holds-not-of-what-the-last-frame-drew
  "The bug that arrives with a second buffer, asserted directly.

The incremental drawers clear only the rectangles they drew, which was right
when there was one buffer and the last frame was the only thing on it.  With
two, the buffer handed back is holding the frame from *two* redraws ago, and
clearing last frame's rectangles leaves a stale label sitting under a fresh one
— visible, wrong, and impossible to see in a suite that only counts.

So the record moved off the overlay and onto the canvas.  This alternates two
buffers by hand and reads the pixels back."
  (with-canvases ((a 20 20) (b 20 20))
    (let ((overlay (make-instance 'r:overlay :kind :test)))
      (flet ((frame (canvas rect)
               (setf (r::overlay-canvas overlay) canvas)
               (r::canvas-erase canvas)
               (r:canvas-fill canvas #xffff0000 rect)
               (r:overlay-drew overlay (list rect))))
        ;; Frame 1 into A, frame 2 into B — different rectangles, so a wrong
        ;; erase has somewhere to show up.
        (frame a (c:make-rect 0 0 4 4))
        (frame b (c:make-rect 10 10 4 4))
        (is (= #xffff0000 (pixel-at a 0 0)) "A holds frame 1")
        (is (= #xffff0000 (pixel-at b 10 10)) "B holds frame 2")
        (is (zerop (pixel-at a 10 10)) "and neither holds the other's")
        ;; Frame 3 comes back round to A, whose content is now two frames old.
        (frame a (c:make-rect 10 10 4 4))
        (is (zerop (pixel-at a 0 0))
            "A was erased of what A was holding.  Erasing what the *last* frame
drew would have cleared (10,10) — which frame 3 is about to paint anyway — and
left frame 1's rectangle on the screen underneath it")
        (is (= #xffff0000 (pixel-at a 10 10)) "and frame 3 is on it")
        (is (= #xffff0000 (pixel-at b 10 10))
            "while B is untouched, because it is the compositor's until it is
released")))))

(test a-drawer-that-fills-its-canvas-pays-for-no-clearing-and-damages-all-of-it
  "Saying nothing is the truthful answer for three of the five drawers.

The echo area, the help screen and the drawn map each fill their canvas; the
coordinate overlay and the empty-pane outlines do not.  A drawer of the first
kind never calls OVERLAY-DREW, and what it gets for that is exactly right — no
clearing, because it is about to overwrite every pixel, and full damage, because
it cannot say which of them changed.

The one shape this does not serve is a drawer that alternates.  That is a stated
rule rather than a guarded case: the alternative is clearing 33 megabytes on
every frame of the drawn map to defend against something no drawer does."
  (with-canvases ((canvas 20 20))
    (r:canvas-fill canvas #xff00ff00)
    (is (eq t (r::canvas-drawn canvas))
        "a drawer that said nothing is recorded as having painted all of it")
    (is (eq t (r::canvas-erase canvas))
        "so the next frame skips the memset rather than zeroing pixels the
drawer is about to overwrite")
    (is (= #xff00ff00 (pixel-at canvas 19 19)) "and the frame is still there")
    (is (eq t (r::canvas-drawn canvas))
        "T is also what the erase leaves behind, so a drawer that keeps saying
nothing keeps getting full damage")
    (is (eq t (r:surface-damage (r::canvas-drawn canvas) '()))
        "which is what OVERLAY-COMMIT then reports")))

(test what-a-drawer-recorded-survives-into-the-damage
  "OVERLAY-DREW is one SETF and this is the whole of what it buys.

The record has two readers and they are the two halves of the fix: the next
frame into this buffer erases exactly these rectangles, and the compositor is
told exactly these changed."
  (with-canvases ((canvas 20 20))
    (let ((overlay (make-instance 'r:overlay :kind :test))
          (rects (list (c:make-rect 1 1 2 2) (c:make-rect 8 8 2 2))))
      (setf (r::overlay-canvas overlay) canvas)
      (r:overlay-drew overlay rects)
      (is (eq rects (r::canvas-drawn canvas)))
      (is (equalp rects (r:surface-damage (r::canvas-drawn canvas) '()))
          "and against a blank buffer on screen the damage is just what was drawn"))))

;;; ------------------------------------------------------ what changed on screen

(test the-damage-is-the-two-frames-and-not-the-whole-surface
  "SURFACE-DAMAGE is the ten lines the report asked for.

Both incremental drawers record every rectangle they touch, and both then had
OVERLAY-COMMIT tell the compositor that the entire surface had changed — so the
saved memset bought a full texture upload.  The damage is the union of the two
buffers' records, because everything outside both is transparent in both, so
nothing outside the union can have changed."
  (let ((old (list (c:make-rect 0 0 4 4)))
        (new (list (c:make-rect 10 10 4 4))))
    (is (equal (append new old) (r:surface-damage new old))
        "what appeared and what disappeared, and no more")
    (is (eq t (r:surface-damage t old))
        "a buffer painted whole cannot say where, so the answer is everywhere")
    (is (eq t (r:surface-damage new t))
        "and so is a buffer on screen that was painted whole — which is what a
freshly allocated one reports, so the first commit after a resize damages all
of it")
    (is (null (r:surface-damage '() '()))
        "two blank buffers changed nothing, which is a real answer and not a
reason to upload a screen")))

;;; ------------------------------------------------------ giving the buffer back

(test which-overlays-give-their-buffers-back-is-a-decision-per-kind
  "*OVERLAY-BUFFER-IDLE* was T, argued from arithmetic that was wrong by 8x.

\"A full-screen ARGB buffer is about four megabytes\" is 1920x1080x4 at scale 1.
MAKE-CANVAS multiplies by the output scale before computing the stride, so the
same panel at scale 2 — the machine the sentence was written on — is 33 MB, and
there are two of them now.  That makes releasing far more worthwhile for the
help screen and far less for anything a continuous gesture toggles, which is
why the answer is a list of kinds rather than a yes."
  (is (p:overlay-buffer-idle-p :help)
      "the shipped answer: large, and shown for seconds a week")
  (is (not (p:overlay-buffer-idle-p :lattice/map))
      "and not the one a zoom crossing a threshold toggles, where releasing
means mkstemp, ftruncate, mmap and create_pool per wobble")
  (is (not (p:overlay-buffer-idle-p :echo)))
  (let ((p:*overlay-buffer-idle* t))
    (is (p:overlay-buffer-idle-p :echo) "T is still every overlay, as before")
    (is (p:overlay-buffer-idle-p :something-nobody-has-defined)
        "including an extension's own"))
  (let ((p:*overlay-buffer-idle* nil))
    (is (not (p:overlay-buffer-idle-p :help)) "and NIL is still none of them")))

;;; --------------------------------------------------------- the frame clock
;;;
;;; Same shape as the rest of this file: the callback itself needs a
;;; compositor, and the decision it drives does not.  DRAW-WHEN-READY is a
;;; three-way choice -- draw now, defer, or give up waiting -- and all three
;;; are constructible by setting the overlay's frame slot by hand.

(test drawing-is-paced-by-the-frame-callback
  "Draw now when nothing is outstanding, defer when something is."
  (let ((overlay (make-instance 'r::overlay :name "test" :kind :cursor))
        (drawn 0))
    (is-true (r:draw-when-ready overlay (lambda () (incf drawn)))
             "with no frame outstanding the drawer runs immediately")
    (is (= 1 drawn))
    ;; A frame is outstanding: the compositor has been asked and has not
    ;; answered.  Any proxy object will do -- nothing reads it but us.
    (setf (r:overlay-frame overlay) :a-callback
          (r::overlay-frame-asked overlay) (get-internal-real-time))
    (is-false (r:draw-when-ready overlay (lambda () (incf drawn)))
              "and while it is outstanding the drawer is held")
    (is (= 1 drawn) "held, not run")
    (r::frame-arrived overlay)
    (is (= 2 drawn) "and it runs when the compositor says it is ready")
    (is-false (r:overlay-frame overlay) "the callback is spent")))

(test only-the-newest-deferred-redraw-survives
  "They are redraws of one surface, so the newest is the only one anybody
would see.  Queueing them would draw every intermediate frame of a gesture
that has already finished."
  (let ((overlay (make-instance 'r::overlay :name "test" :kind :cursor))
        (ran '()))
    (setf (r:overlay-frame overlay) :a-callback
          (r::overlay-frame-asked overlay) (get-internal-real-time))
    (r:draw-when-ready overlay (lambda () (push :first ran)))
    (r:draw-when-ready overlay (lambda () (push :second ran)))
    (r:draw-when-ready overlay (lambda () (push :third ran)))
    (r::frame-arrived overlay)
    (is (equal '(:third) ran) "three requests, one frame, the last picture")))

(test a-frame-callback-that-never-comes-does-not-strand-the-screen
  "The property that makes the mechanism safe.  A surface that is occluded or
on a sleeping monitor is never told to draw again — quite correctly, and it is
also how a deferred redraw waits forever.  Past +FRAME-PATIENCE+ the drawer
stops waiting."
  (let ((overlay (make-instance 'r::overlay :name "test" :kind :cursor))
        (drawn 0))
    (setf (r:overlay-frame overlay) :a-callback
          ;; Asked for longer ago than anybody is prepared to wait.
          (r::overlay-frame-asked overlay)
          (- (get-internal-real-time)
             (* 2 r::+frame-patience+ internal-time-units-per-second)))
    (is-true (r:draw-when-ready overlay (lambda () (incf drawn)))
             "the wait is bounded, so the drawer runs anyway")
    (is (= 1 drawn))))

(test hiding-an-overlay-drops-the-redraw-waiting-behind-it
  (let ((overlay (make-instance 'r::overlay :name "test" :kind :cursor))
        (drawn 0))
    (setf (r:overlay-frame overlay) :a-callback
          (r::overlay-frame-asked overlay) (get-internal-real-time))
    (r:draw-when-ready overlay (lambda () (incf drawn)))
    (r:forget-frame overlay)
    (r::frame-arrived overlay)
    (is (= 0 drawn)
        "a redraw of something no longer on screen is not worth running late")))

;;; ------------------------------------------ the canvas that cannot be made

(test a-canvas-that-cannot-be-made-leaves-no-descriptor-and-no-mapping
  "THE FAILURE PATH, WHICH IS THE ONE THAT REPEATS (#89).

MAKE-CANVAS acquires four things in order, and the two wire requests are the
ones that can fail.  Unwinding out of the middle used to leave the anonymous
file's descriptor open and its mapping in place; the overlay asks again on the
next frame, so a session merely near a limit walked into the limit.

Asserted from outside the process, because the leak is not a Lisp value: the
descriptor table and the map are the two things a leaking call changes.  Passing
NIL as the wl_shm object makes the pool request signal *after* the file and the
mapping exist, which is the shape of a compositor that has gone away."
  (labels ((fd-count () (length (directory "/proc/self/fd/*")))
           (mapped-canvas-count ()
             (with-open-file (in "/proc/self/maps")
               (loop for line = (read-line in nil nil)
                     while line count (search "latticewm-" line)))))
    (let ((fds (fd-count))
          (mappings (mapped-canvas-count)))
      (dotimes (i 3)
        (is (eq :refused
                (handler-case (progn (r:make-canvas nil 10 10) :made)
                  (error () :refused)))
            "the request fails without a compositor, which is the fixture"))
      (is (= fds (fd-count)) "no descriptor outlived the failed canvas")
      (is (= mappings (mapped-canvas-count)) "and no mapping did"))))

(test destroying-a-canvas-with-nothing-left-to-close-is-quiet
  "A finished canvas no longer owns a descriptor -- MAKE-CANVAS hands it to the
pool and closes it -- so DESTROY-CANVAS must treat -1 as ordinary rather than
closing it and swallowing an EBADF per overlay resize."
  (let ((canvas (r::%make-canvas :size 0 :data (sb-sys:int-sap 0) :fd -1)))
    (finishes (r:destroy-canvas canvas))))

;;; ------------------------------------------------- what a canvas says it holds

(test a-canvas-remembers-the-strings-it-was-drawn-from
  "The canvas op log is the text grid the pixels came from, readable without a
screenshot.  Two rows drawn at different Y come back as two lines, top first."
  (with-canvases ((canvas 160 48))
    (let ((p:*policy* (policy)))
      (r:canvas-fill canvas #xff000000)
      (r:canvas-text canvas 8 4 "one" #xffffffff)
      (r:canvas-text canvas 8 24 "two" #xffffffff)
      (is (equal '("one" "two") (r::canvas-text-lines canvas))))))

(test a-fill-takes-away-the-text-it-covers
  "What covers a character on the screen takes it out of the record too, so
the text snapshot agrees with the pixels about staleness."
  (with-canvases ((canvas 160 32))
    (let* ((p:*policy* (policy))
           (cell (r:text-width "m")))
      (r:canvas-fill canvas #xff000000)
      (r:canvas-text canvas 8 4 "abcde" #xffffffff)
      ;; an opaque fill over the middle two cells only
      (r:canvas-fill canvas #xff000000
                     (c:make-rect (+ 8 cell) 4 (* 2 cell) 16))
      (is (equal '("a  de") (r::canvas-text-lines canvas))
          "b and c are gone, and the survivors keep their columns"))))

(test erasing-a-partial-frame-clears-its-log-with-its-pixels
  "An incremental drawer's next frame into the same buffer erases what the
canvas held; the log must lose the same rectangles the pixels do."
  (with-canvases ((canvas 120 32))
    (let* ((p:*policy* (policy))
           (overlay (make-instance 'r:overlay :kind :test)))
      (setf (r::overlay-canvas overlay) canvas)
      (r:canvas-text canvas 8 4 "stale" #xffffffff)
      (r:overlay-drew overlay (list (c:make-rect 0 0 120 32)))
      (r::canvas-erase canvas)
      (is (null (r::canvas-text-lines canvas))
          "the text is gone from the log")
      (is (zerop (pixel-at canvas 8 4))
          "and the pixels are zeroed by the same erase"))))

;;; ------------------------------------------------------ the damage invariant

(test a-damage-union-covers-what-it-covers
  "RECT-SUBTRACT-LIST splits a rectangle into the slabs a cut leaves, without
overlap and without losing any area."
  (let* ((target (c:make-rect 0 0 10 10))
         (cut (c:make-rect 3 3 4 4))
         (pieces (r::rect-subtract-list target cut)))
    (is (= (- (* 10 10) (* 4 4))
           (reduce #'+ pieces :key (lambda (piece)
                                     (* (c:rect-w piece) (c:rect-h piece)))))
        "the pieces keep every pixel the cut did not take")
    (is (not (some (lambda (piece) (c:rect-intersect piece cut)) pieces))
        "and none of them overlaps the cut")
    (is (r::rects-cover-p (cons cut pieces) target))
    (is (not (r::rects-cover-p pieces target))
        "the cut itself stays uncovered")))

(test damage-that-leaves-painted-rects-out-is-reported
  "What OVERLAY-COMMIT sends the compositor is a declaration; this is the check
that it covers what the op log says the buffer and the shown buffer hold."
  (with-canvases ((canvas 80 40) (shown 80 40))
    (r:canvas-fill canvas #xff000000 (c:make-rect 0 0 20 20))
    (r:canvas-fill shown #xff000000 (c:make-rect 40 10 10 10))
    (is (null (r::surface-paint-fault canvas shown t))
        "whole-surface damage cannot leave anything out")
    (is (null (r::surface-paint-fault
               canvas shown
               (list (c:make-rect 0 0 20 20) (c:make-rect 40 10 10 10))))
        "both buffers' painted rects covered")
    (let ((fault (r::surface-paint-fault canvas shown
                                         (list (c:make-rect 0 0 10 20)))))
      (is (= 2 (length fault))
          "the uncovered part of the new buffer and the shown rect both report")
      (is (find-if (lambda (rect) (= 0 (c:rect-x rect))) fault))
      (is (find-if (lambda (rect) (= 40 (c:rect-x rect))) fault)))))

;;; ------------------------------------------------------------- screen state

(test screen-state-describes-outputs-surfaces-and-paint-faults
  "SCREEN-STATE is the whole visible session as one readable plist: outputs,
cursor, every shell surface with the lines its buffer holds, and the damage
faults the commit check has collected — no compositor, no image."
  (with-canvases ((canvas 320 24))
    (multiple-value-bind (world left right) (two-output-world :w 320 :h 200)
      (declare (ignore right))
      (let* ((p:*policy* (policy))
             (r:*world* world)
             (p:*seat* nil)
             (r:*server* nil)
             (r::*paint-faults* '())
             (overlay (r:overlay-for :echo left)))
        (setf (c:world-cursor world) '(0 (2 . 1)))
        (r:canvas-fill canvas #xff000000)
        (r:canvas-text canvas 8 4 "status here" #xffffffff)
        (setf (r::overlay-visible-p overlay) t
              (r::overlay-committed overlay) canvas
              (r::overlay-rect overlay) (c:make-rect 0 176 320 24))
        (unwind-protect
             (let* ((state (r:screen-state))
                    (outputs (getf state :outputs))
                    (surfaces (getf state :surfaces))
                    (echo (find :echo surfaces :key (lambda (row) (getf row :kind)))))
               (is (eql 1 (getf state :version)))
               (is (stringp (getf state :policy)))
               (is (equal '(0 (2 . 1)) (getf state :cursor)))
               (is (= 2 (length outputs)))
               (is (equal '("left" "right")
                          (mapcar (lambda (row) (getf row :name)) outputs)))
               (is (equal (list :x 0 :y 0 :w 320 :h 200)
                          (getf (first outputs) :rect)))
               (is-true echo "the echo overlay is reported")
               (is (eq t (getf echo :visible)))
               (is (equal '("status here") (getf echo :lines))
                   "its text is the string it was drawn from")
               (is (equal (list :x 0 :y 176 :w 320 :h 24) (getf echo :rect)))
               (is (null (getf state :paint-faults))))
          (setf (r::overlay-visible-p overlay) nil
                (r::overlay-committed overlay) nil)
          (remhash (cons :echo left) r::*overlays*))))))

(test a-window-row-says-its-geometry-disposition-and-output
  "The window half of SCREEN-STATE is the replay row plus focus and output, so
a layout bug is a diff rather than a description."
  (multiple-value-bind (world left right) (two-output-world :w 320 :h 200)
    (declare (ignore right))
    (let* ((p:*policy* (policy))
           (r:*world* world)
           (p:*seat* nil)
           (r:*server* nil)
           (window (win "foot")))
      (setf (c:window-title window) "a shell"
            (c:window-rect window) (c:make-rect 0 0 160 100))
      (let ((row (r::screen-window-row window)))
        (is (string= "foot" (getf row :app-id)))
        (is (string= "a shell" (getf row :title)))
        (is (equal (list :x 0 :y 0 :w 160 :h 100) (getf row :rect)))
        (is (equal "left" (getf row :output)))))))

(test screen-text-labels-a-window-box-with-its-app-id
  "A window is a box with its app-id in the top border, on its own output."
  (multiple-value-bind (world left right) (two-output-world :w 160 :h 80)
    (declare (ignore right))
    (let* ((p:*policy* (policy))
           (r:*world* world)
           (p:*seat* nil)
           (server (make-instance 'r:server))
           (r:*server* server)
           (window (win "foot")))
      (setf (gethash :proxy (r::server-windows server)) window)
      (setf (c:window-rect window) (c:make-rect 0 0 160 80))
      (let ((lines (r:screen-text left)))
        (is (some (lambda (line) (search "foot" line)) lines)
            "the box's top border carries the app-id: ~s" lines)))))

(test screen-text-draws-windows-and-overlay-text-at-their-positions
  "SCREEN-TEXT is the screen as coarse ASCII: a labelled box for each window,
and the overlay's own text cells where its buffer put them."
  (with-canvases ((canvas 320 16))
    (multiple-value-bind (world left right) (two-output-world :w 320 :h 200)
      (declare (ignore right))
      (let* ((p:*policy* (policy))
             (r:*world* world)
             (p:*seat* nil)
             (r:*server* nil)
             (overlay (r:overlay-for :echo left)))
        (setf (c:world-cursor world) '(0 (2 . 1)))
        (setf (r::overlay-visible-p overlay) t
              (r::overlay-committed overlay) canvas
              (r::overlay-rect overlay) (c:make-rect 0 184 320 16))
        (r:canvas-fill canvas #xff000000)
        (r:canvas-text canvas 8 0 "hi there" #xffffffff)
        (unwind-protect
             (let ((lines (r:screen-text left)))
               (is (search "output=left" (first lines)))
               (is (some (lambda (line) (search "hi there" line)) lines)
                   "the overlay text appears on some grid line")
               (is (> (length lines) 5)
                   "a header and a grid of rows"))
          (setf (r::overlay-visible-p overlay) nil
                (r::overlay-committed overlay) nil)
          (remhash (cons :echo left) r::*overlays*))))))

;;; --------------------------------------------------- the pixel probe and diff

(test a-canvas-log-reproduces-the-pixels-it-was-drawn-from
  "The probe proper: clear a buffer, replay the op log with the same drawing
calls, and compare the checksums.  A pixel the log cannot account for fails."
  (with-canvases ((canvas 160 32))
    (let ((p:*policy* (policy)))
      (r:canvas-fill canvas #xff000000)
      (r:canvas-text canvas 8 4 "ab" #xffffffff)
      (is (eq t (r::canvas-log-reproduces-pixels-p canvas))
          "a fill and two glyphs: replaying the log gives the same bytes")
      (setf (sb-sys:sap-ref-32 (r::canvas-data canvas)
                               (* 4 (+ (* 0 (r::canvas-width canvas)) 0)))
            #xff00ff00)
      (is (null (r::canvas-log-reproduces-pixels-p canvas))
          "a pixel the log cannot account for is caught"))))

(test a-partly-covered-glyph-stays-in-the-log-and-still-replays
  "An opaque fill over part of a glyph leaves part of the glyph visible, so
the text keeps the character and the fill replays over it."
  (with-canvases ((canvas 160 32))
    (let* ((p:*policy* (policy))
           (cell (r:text-width "m")))
      (r:canvas-fill canvas #xff000000)
      (r:canvas-text canvas 8 4 "ab" #xffffffff)
      (r:canvas-fill canvas #xff0000ff (c:make-rect 8 4 (floor cell 2) 16))
      (is (equal '("ab") (r::canvas-text-lines canvas))
          "a partly covered glyph is still visible, so the text keeps it")
      (is (eq t (r::canvas-log-reproduces-pixels-p canvas))
          "and replaying text then the fill over it matches the pixels"))))

(test an-erase-drops-whole-cells-and-replays
  "A transparent fill is an erase: the cells it covers leave the text log,
and what remains is still what the pixels hold."
  (with-canvases ((canvas 160 32))
    (let* ((p:*policy* (policy))
           (cell (r:text-width "m")))
      (r:canvas-fill canvas #xff000000)
      (r:canvas-text canvas 8 4 "abc" #xffffffff)
      (r:canvas-fill canvas 0 (c:make-rect 8 4 (* 2 cell) 16))
      (is (equal '("c") (r::canvas-text-lines canvas))
          "the erased cells are gone from the text")
      (is (eq t (r::canvas-log-reproduces-pixels-p canvas))
          "and the remaining buffer is what the log says"))))

(test screen-probe-reports-checksums-and-log-agreement
  (with-canvases ((canvas 160 16))
    (multiple-value-bind (world left right) (two-output-world :w 160 :h 100)
      (declare (ignore right))
      (let* ((p:*policy* (policy))
             (r:*world* world)
             (p:*seat* nil)
             (r:*server* nil)
             (overlay (r:overlay-for :echo left)))
        (setf (r::overlay-visible-p overlay) t
              (r::overlay-committed overlay) canvas
              (r::overlay-rect overlay) (c:make-rect 0 84 160 16))
        (unwind-protect
             (progn
               (r:canvas-fill canvas #xff000000)
               (r:canvas-text canvas 8 0 "probe" #xffffffff)
               (let* ((probe (r:screen-probe left))
                      (row (find :echo (getf probe :surfaces)
                                 :key (lambda (r) (getf r :kind)))))
                 (is (string= "left" (getf probe :output)))
                 (is (= 160 (getf row :width)))
                 (is (numberp (getf row :checksum)))
                 (is (plusp (getf row :non-zero)))
                 (is (eq t (getf row :log-matches-p)))
                 (is (eql 2 (getf row :ops)) "one fill and one text op")))
          (setf (r::overlay-visible-p overlay) nil
                (r::overlay-committed overlay) nil)
          (remhash (cons :echo left) r::*overlays*))))))

(test screen-diff-names-what-changed-and-nothing-else
  (let* ((before
          (list :version 1 :policy "P" :cursor '(0 (0 . 0))
                :outputs (list (list :name "left"
                                     :rect (list :x 0 :y 0 :w 100 :h 80)
                                     :scale 1 :workspace 0))
                :windows (list (list :app-id "foot" :title "one"
                                     :rect (list :x 0 :y 0 :w 50 :h 80)
                                     :floating nil :fullscreen nil :minimized nil
                                     :focused t :output "left"))
                :surfaces (list (list :kind :echo :name "echo" :output "left"
                                      :visible t
                                      :rect (list :x 0 :y 70 :w 100 :h 10)
                                      :ops 3 :lines '("old line")))))
         (same (copy-tree before))
         (after (copy-tree before)))
    (is (null (r:screen-diff before same)) "a snapshot agrees with itself")
    (setf (getf (first (getf after :windows)) :rect)
          (list :x 10 :y 0 :w 50 :h 80)
          (getf (first (getf after :windows)) :focused) nil
          (getf after :cursor) '(1 (2 . 3))
          (getf (first (getf after :outputs)) :workspace) 1
          (getf (first (getf after :surfaces)) :lines) '("new line"))
    (let ((changes (r:screen-diff before after)))
      (is (some (lambda (line) (search "0,0 50x80 -> 10,0 50x80" line))
                changes)
          "a moved window is reported as a move: ~s" changes)
      (is (some (lambda (line) (search "focused T -> NIL" line)) changes))
      (is (some (lambda (line) (search "cursor" line)) changes))
      (is (some (lambda (line) (search "workspace 0 -> 1" line)) changes))
      (is (some (lambda (line) (search "text gone" line)) changes))
      (is (some (lambda (line) (search "text appeared" line)) changes)))))

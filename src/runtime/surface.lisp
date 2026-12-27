;;;; runtime/surface.lisp --- Drawing our own pixels.
;;;;
;;;; The window manager needs surfaces of its own for the echo area, the
;;;; coordinate overlay and eventually the minimap.  River provides exactly the
;;;; mechanism: river_window_manager_v1.get_shell_surface wraps one of our
;;;; wl_surfaces so it can be positioned and ordered like a window, and gets
;;;; its own river_node_v1.
;;;;
;;;; This is the wl_shm path, which DESIGN calls "the least-proven part of
;;;; wayflan" and the cut list removed for that reason.  It is here because
;;;; both of the things it buys are, in PLAN.org's own words, the defence
;;;; against the design's biggest stated risk:
;;;;
;;;;   "DESIGN calls two-dimensional navigation 'the single biggest design
;;;;   risk' and names three mitigations: the minimap, named cells, and the
;;;;   coordinate overlay.  The cut list removes the first two.  *Removing all
;;;;   three would ship the ZUI get-lost failure mode with nothing standing
;;;;   against it.*"
;;;;
;;;; It turned out to be about ninety lines.  wayflan's fd passing is real
;;;; sendmsg with cmsg header walking, and it worked first time.

(in-package #:latticewm/runtime)

;;; ------------------------------------------------------------ shm buffers

(defstruct (canvas (:constructor %make-canvas))
  "A block of shared memory the compositor can read as pixels.

Pixels are ARGB8888, premultiplied, one 32-bit word each, row-major.  DATA is
a foreign pointer into an mmap the compositor has its own mapping of.

*A CANVAS IS NOT OURS TO WRITE WHILE BUSY IS SET.*  The docstring here used to
say the opposite — \"the compositor is looking at the same bytes we are, so a
write is visible as soon as the surface is committed\" — which is a statement
of the race rather than of a feature.  This tree vendors the sentence that
settles it, in src/protocol/wayland.xml under wl_buffer:

  The compositor may access the pixels at any time after the
  wl_surface.commit request.  When the compositor will not access the pixels
  anymore, it will send the wl_buffer.release event.  Only after receiving
  wl_buffer.release, the client may reuse the wl_buffer.

Nothing in the program listened for that event, and there was one canvas per
overlay, so every redraw wrote into the buffer the compositor was reading.
The failure mode is a torn or half-drawn status line under load, which a
project with no way to observe its own rendering will never reproduce — and
\"it worked on the compositor I tested\" is the one claim this project refuses
to accept anywhere else.  BUSY is set at commit and cleared by the release
event; OVERLAY keeps a small pool and draws into one that is not busy.

DRAWN is what the frame currently in this buffer painted: a list of *logical*
rectangles, or T for the whole canvas.  Two things read it.  The next frame to
be drawn into this buffer erases exactly those rectangles, which is what makes
the incremental drawers correct with more than one buffer in play — the
content underneath is two frames old, not one.  And OVERLAY-COMMIT reports
them as the surface damage, which is the other half: the coordinate overlay
and the empty-pane outlines went to real trouble to record what they touched
and then told the compositor the entire surface had changed, forcing the full
texture upload the bookkeeping existed to avoid.

WIDTH and HEIGHT are *device* pixels.  SCALE is how many of those there are per
logical pixel, and every drawing function below takes logical coordinates and
multiplies.  That is the whole of HiDPI support, and it is done here rather
than at each call site for the reason it always is: there are forty call sites
and one of them would be forgotten.

Before this, everything the window manager drew itself — the echo area, the
empty-pane hint, the help screen, the coordinate overlay, the drawn map — came
out at half size on a 2x display, in the one place the program writes text for
a human to read."
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  (scale 1 :type fixnum)
  (stride 0 :type fixnum)
  (size 0 :type fixnum)
  (fd -1 :type fixnum)
  (data (sb-sys:int-sap 0))
  (pool nil)
  (buffer nil)
  (busy nil)
  ;; T rather than NIL for a fresh buffer, which is not a lie about the zeroes
  ;; in it: T means "cannot say which part of this changed", the first commit of
  ;; a new buffer has to damage all of it, and the erase skips T anyway.
  (drawn t)
  ;; WHAT THIS BUFFER HOLDS, AS OPS RATHER THAN PIXELS.
  ;;
  ;; The pixels are the compositor's copy of the truth and nothing in Lisp can
  ;; read a screen.  Every pixel this program paints on its own surfaces goes
  ;; through one of four functions below, so a canvas can keep the list of
  ;; what it painted: a text grid readable without a screenshot (see
  ;; SCREEN-STATE in runtime/screen.lisp), and the painted rectangles the
  ;; damage check in OVERLAY-COMMIT compares against what it asked the
  ;; compositor to redraw.  Newest first, logical coordinates.
  (ops nil))

(defvar *record-canvas-log* t
  "Whether CANVAS-FILL/TEXT/BLIT append to the op log.
NIL while a probe replays a log onto a scratch buffer, so the replay does not
grow a log of its own.")

(defstruct (canvas-op (:constructor %make-canvas-op (kind x y w h)))
  "One painted rectangle in a canvas's record of what it holds.

KIND is :FILL, :BLIT or :TEXT.  X, Y, W and H are its bounding box in logical
pixels.  A :TEXT op also carries the string still visible in it, the
per-character advance CELL-W, the font SCALE and the FONT and TRACKING it was
drawn with — everything needed to replay it and compare the pixels."
  (kind :fill :type keyword)
  (x 0 :type fixnum)
  (y 0 :type fixnum)
  (w 0 :type fixnum)
  (h 0 :type fixnum)
  (color 0 :type (unsigned-byte 32))
  (text "" :type string)
  (cell-w 0 :type fixnum)
  (scale 1 :type fixnum)
  (font nil)
  (tracking 0 :type fixnum))

(defun canvas-logical-width (canvas)
  "The canvas's width in logical pixels."
  (floor (canvas-width canvas) (canvas-scale canvas)))

(defun canvas-logical-height (canvas)
  "The canvas's height in logical pixels."
  (floor (canvas-height canvas) (canvas-scale canvas)))

(defun canvas-bounds-rect (canvas)
  "The logical rectangle CANVAS covers."
  (c:make-rect 0 0 (canvas-logical-width canvas)
               (canvas-logical-height canvas)))

(defun canvas-op-rect (op)
  "OP's bounding box as a rectangle."
  (c:make-rect (canvas-op-x op) (canvas-op-y op)
               (canvas-op-w op) (canvas-op-h op)))

(defun rect-subtract-list (rect cut)
  "The parts of RECT that CUT does not cover, as a list of rectangles.

Up to four non-overlapping slabs: above, below, left and right of the
overlap.  RECT itself when they do not overlap; NIL when CUT covers it."
  (let ((overlap (c:rect-intersect rect cut)))
    (if (null overlap)
        (list rect)
        (let* ((x (c:rect-x rect)) (y (c:rect-y rect))
               (r (c:rect-right rect)) (b (c:rect-bottom rect))
               (ox (c:rect-x overlap)) (oy (c:rect-y overlap))
               (oR (c:rect-right overlap)) (oB (c:rect-bottom overlap))
               (pieces '()))
          (when (> oy y) (push (c:make-rect x y (- r x) (- oy y)) pieces))
          (when (< oB b) (push (c:make-rect x oB (- r x) (- b oB)) pieces))
          (when (> ox x)
            (push (c:make-rect x oy (- ox x) (- oB oy)) pieces))
          (when (< oR r)
            (push (c:make-rect oR oy (- r oR) (- oB oy)) pieces))
          (remove-if #'c:rect-empty-p pieces)))))

(defun rects-cover-p (covers target)
  "Whether the union of the rectangles COVERS contains all of TARGET."
  (let ((pieces (list target)))
    (dolist (cover covers)
      (when pieces
        (setf pieces (loop for piece in pieces
                           append (rect-subtract-list piece cover)))))
    (null pieces)))

(defun copy-canvas-op-with-rect (op rect)
  "OP's kind and attributes over RECT instead of its own bounding box."
  (let ((copy (%make-canvas-op (canvas-op-kind op)
                               (c:rect-x rect) (c:rect-y rect)
                               (c:rect-w rect) (c:rect-h rect))))
    (setf (canvas-op-color copy) (canvas-op-color op)
          (canvas-op-cell-w copy) (canvas-op-cell-w op)
          (canvas-op-scale copy) (canvas-op-scale op)
          (canvas-op-font copy) (canvas-op-font op)
          (canvas-op-tracking copy) (canvas-op-tracking op))
    copy))

(defun canvas-op-clip-text (op cut inside &optional erase-p)
  "The runs of OP's text whose cells survive CUT.

INSIDE T keeps the characters whose cell overlaps CUT (clipping to the
canvas).  NIL is a later paint over the text: ERASE-P (a transparent fill,
which is what OVERLAY-HIDE and CANVAS-ERASE use) drops every character the cut
touches, while an opaque fill drops only characters whose whole cell it
covers -- a partly covered glyph is still on the canvas, and the fill op that
partly covers it is replayed after it, so keeping the character makes the log
and the pixels agree exactly.  A run is a fresh :TEXT op with its own substring
and X."
  (let* ((text (canvas-op-text op))
         (n (length text))
         (x0 (canvas-op-x op))
         (y0 (canvas-op-y op))
         (cell-w (max 1 (canvas-op-cell-w op)))
         (height (canvas-op-h op))
         (runs '())
         (start nil))
    (flet ((emit (end)
             (when start
               (let ((run (%make-canvas-op :text (+ x0 (* start cell-w)) y0
                                           (* (- end start) cell-w) height)))
                 (setf (canvas-op-color run) (canvas-op-color op)
                       (canvas-op-text run) (subseq text start end)
                       (canvas-op-cell-w run) cell-w
                       (canvas-op-scale run) (canvas-op-scale op)
                       (canvas-op-font run) (canvas-op-font op)
                       (canvas-op-tracking run) (canvas-op-tracking op))
                 (push run runs))
               (setf start nil))))
      (loop for i from 0 below n
            for cell = (c:make-rect (+ x0 (* i cell-w)) y0 cell-w height)
            for hit = (and (c:rect-intersect cell cut) t)
            for covered = (null (rect-subtract-list cell cut))
            for keep = (cond (inside hit)
                             (erase-p (not hit))
                             (t (not covered)))
            do (if keep
                   (unless start (setf start i))
                   (emit i))
            finally (emit n)))
    (nreverse runs)))

(defun canvas-ops-remove (ops cut &optional erase-p)
  "OPS with whatever CUT covers taken out.

A text op is cut per character cell rather than dropped whole (see
CANVAS-OP-CLIP-TEXT for what an opaque fill does to a partly covered glyph),
and any other op is split into the slabs CUT leaves.  The order (newest
first) is kept."
  (let ((kept '()))
    (dolist (op ops)
      (if (eq (canvas-op-kind op) :text)
          (dolist (run (canvas-op-clip-text op cut nil erase-p))
            (push run kept))
          (dolist (piece (rect-subtract-list (canvas-op-rect op) cut))
            (push (copy-canvas-op-with-rect op piece) kept))))
    (nreverse kept)))

(defun canvas-note-paint (canvas kind rect color)
  "Record a paint of RECT as KIND over CANVAS.

An opaque color also takes out whatever the log said was under RECT; color 0
is premultiplied transparent, which is what an erase is, so it removes and
records nothing."
  (unless *record-canvas-log* (return-from canvas-note-paint nil))
  (let ((box (c:rect-intersect rect (canvas-bounds-rect canvas))))
    (when (and box (not (c:rect-empty-p box)))
      (let ((ops (canvas-ops-remove (canvas-ops canvas) box (zerop color))))
        (unless (zerop color)
          (let ((op (%make-canvas-op kind (c:rect-x box) (c:rect-y box)
                                     (c:rect-w box) (c:rect-h box))))
            (setf (canvas-op-color op) color)
            (push op ops)))
        (setf (canvas-ops canvas) ops))))
  nil)

(defun canvas-note-fill (canvas rect color)
  "Record a fill of RECT — or the whole canvas when NIL — in COLOR."
  (canvas-note-paint canvas :fill
                     (if rect
                         (c:make-rect (c:rect-x rect) (c:rect-y rect)
                                      (c:rect-w rect) (c:rect-h rect))
                         (canvas-bounds-rect canvas))
                     color))

(defun canvas-note-blit (canvas rect)
  "Record a picture painted inside RECT."
  (canvas-note-paint canvas :blit rect #xffffffff))

(defun canvas-note-text (canvas x y string color scale font tracking width)
  "Record STRING painted at (X, Y) in CANVAS's log, clipped to the canvas."
  (when (and *record-canvas-log* (plusp (length string)))
    (let* ((cell-w (max 1 (* scale (+ (p:font-width font) tracking))))
           (height (max 1 (* scale (p:font-height font))))
           (op (%make-canvas-op :text x y (max 1 width) height)))
      (setf (canvas-op-color op) color
            (canvas-op-text op) string
            (canvas-op-cell-w op) cell-w
            (canvas-op-scale op) scale
            (canvas-op-font op) font
            (canvas-op-tracking op) tracking)
      (dolist (run (canvas-op-clip-text op (canvas-bounds-rect canvas) t))
        (push run (canvas-ops canvas)))))
  nil)

(defun canvas-paint-rects (canvas)
  "Every rectangle CANVAS's log says it holds."
  (loop for op in (and canvas (canvas-ops canvas))
        collect (canvas-op-rect op)))

(defun surface-paint-fault (canvas shown damage)
  "The painted rectangles DAMAGE does not cover, or NIL.

DAMAGE is what OVERLAY-COMMIT is about to tell the compositor changed.
CANVAS and SHOWN are the buffer being attached and the one on screen; every
op either of them holds is a place where the pixels differ between the two or
are about to.  T as DAMAGE covers the whole surface and cannot fault."
  (when (listp damage)
    (loop for rect in (append (canvas-paint-rects canvas)
                              (canvas-paint-rects shown))
          unless (rects-cover-p damage rect)
            collect rect)))

(defun canvas-pixel-checksum (canvas)
  "A numeric summary of CANVAS's pixels: (values CHECKSUM NON-ZERO-WORDS).

The same idea as PIXELS-CHECKSUM for a captured frame, over a canvas's own
mapping: enough to say two surfaces agree or not without printing megabytes."
  (let ((sap (canvas-data canvas))
        (size (canvas-size canvas))
        (sum 0)
        (non-zero 0))
    (loop for offset of-type fixnum from 0 below size by 4
          for word of-type (unsigned-byte 32) = (sb-sys:sap-ref-32 sap offset)
          do (setf sum (logand #xffffffff (+ sum (ldb (byte 24 0) word))))
             (when (plusp (ldb (byte 24 0) word)) (incf non-zero)))
    (values sum non-zero)))

(defun make-scratch-canvas (canvas)
  "Anonymous memory shaped like CANVAS, for replaying a log without wl_shm."
  (let* ((size (canvas-size canvas))
         (data (sb-posix:mmap nil size
                              (logior sb-posix:prot-read sb-posix:prot-write)
                              (logior sb-posix:map-private sb-posix:map-anon)
                              -1 0)))
    (%make-canvas :width (canvas-width canvas)
                  :height (canvas-height canvas)
                  :scale (canvas-scale canvas)
                  :stride (canvas-stride canvas)
                  :size size :fd -1 :data data)))

(defun release-scratch-canvas (canvas)
  (ignore-errors (sb-posix:munmap (canvas-data canvas) (canvas-size canvas)))
  nil)

(defun canvas-log-reproduces-pixels-p (canvas)
  "Whether replaying CANVAS's op log onto a blank buffer gives its pixels.

T or NIL, or :UNSUPPORTED when the log contains a BLIT op: a picture's pixels
are not kept in the log (they can be a megabyte of thumbnail), so a rebuild
would put a blank where the picture was."
  (if (some (lambda (op) (eq (canvas-op-kind op) :blit)) (canvas-ops canvas))
      :unsupported
      (let ((scratch (make-scratch-canvas canvas))
            (*record-canvas-log* nil))
        (unwind-protect
             (progn
               (dolist (op (reverse (canvas-ops canvas)))
                 (ecase (canvas-op-kind op)
                   (:fill
                    (canvas-fill scratch (canvas-op-color op)
                                 (canvas-op-rect op)))
                   (:text
                    (canvas-text scratch (canvas-op-x op) (canvas-op-y op)
                                 (canvas-op-text op) (canvas-op-color op)
                                 :scale (canvas-op-scale op)
                                 :tracking (canvas-op-tracking op)
                                 :font (or (canvas-op-font op) (current-font))))))
               (multiple-value-bind (expected expected-nonzero)
                   (canvas-pixel-checksum canvas)
                 (multiple-value-bind (got got-nonzero)
                     (canvas-pixel-checksum scratch)
                   (and (= expected got) (= expected-nonzero got-nonzero)))))
          (release-scratch-canvas scratch)))))

(defun make-shm-file (size)
  "An anonymous file of SIZE bytes in the runtime directory.

Unlinked immediately, so it exists only as long as the descriptor does and
cannot be left behind by a crash.  memfd_create would be tidier and needs
CFFI; this needs nothing and works on every kernel."
  (let* ((directory (or (uiop:getenv "XDG_RUNTIME_DIR") "/tmp"))
         (template (format nil "~a/latticewm-XXXXXX" directory)))
    (multiple-value-bind (fd path) (sb-posix:mkstemp template)
      (ignore-errors (sb-posix:unlink path))
      ;; Close the descriptor if FTRUNCATE fails, the way KEYMAP-FROM-TEXT
      ;; guards its own mkstemp'd fd: near an fd or disk limit the truncate is
      ;; exactly what fails, and returning through the error leaked one fd per
      ;; failed overlay resize.
      (let ((ok nil))
        (unwind-protect
             (progn (sb-posix:ftruncate fd size) (setf ok t) fd)
          (unless ok (ignore-errors (sb-posix:close fd))))))))

(defun make-canvas (shm width height &optional (scale 1))
  "A canvas WIDTH by HEIGHT *logical* pixels, at SCALE device pixels each.

The buffer is allocated at the device size and the surface is told its scale at
commit time, which is how Wayland does HiDPI: the compositor is handed more
pixels for the same area rather than the same pixels stretched.

A CANVAS THAT CANNOT BE FINISHED LEAVES NOTHING BEHIND (#89).  Four things are
acquired in order -- an anonymous file, its mapping, a wl_shm pool and a
buffer -- and the two wire requests can fail on a compositor that has gone
away.  Unwinding out of the middle used to leak the descriptor and the mapping;
and that is the failure that repeats, because the overlay asks again on the
next frame, so a session that is merely near a limit walks into it.

The descriptor is closed as soon as the pool exists, because after that request
the client's copy is held for nothing: wayflan sends each message before the
request returns (its `%write-message' flushes), and the pool is what the
compositor keeps.  A canvas therefore costs no descriptor after creation, and
DESTROY-CANVAS knows that -1 means there is nothing to close."
  (let* ((scale (max 1 scale))
         (width (* scale (max 1 width)))
         (height (* scale (max 1 height)))
         (stride (* width 4))
         (size (* stride height))
         (fd (make-shm-file size))
         (data nil)
         (pool nil)
         (buffer nil)
         (finished nil))
    (unwind-protect
         (let ((canvas (%make-canvas :width width :height height :scale scale
                                     :stride stride :size size :fd fd)))
           (setf data (sb-posix:mmap nil size
                                     (logior sb-posix:prot-read
                                             sb-posix:prot-write)
                                     sb-posix:map-shared fd 0))
           (setf (canvas-data canvas) data)
           (setf pool (wl:wl-shm.create-pool shm fd size))
           (setf (canvas-pool canvas) pool)
           (ignore-errors (sb-posix:close fd))
           (setf fd -1 (canvas-fd canvas) -1)
           (setf buffer (wl:wl-shm-pool.create-buffer pool 0 width height stride
                                                     :argb8888))
           (setf (canvas-buffer canvas) buffer)
           ;; THE ONE EVENT THE PROTOCOL REQUIRES OF US, AND THE ONLY INBOUND
           ;; OBLIGATION IN THE PROGRAM THAT NOTHING ANSWERED.  Gate 8 checks
           ;; that every event we handle exists on the interface we handle it
           ;; for — it faces outward, from our code toward the protocol, and
           ;; the defect was on the other side.  There was no wl_buffer
           ;; listener anywhere in src/; the only wl_buffer reference at all
           ;; was .destroy.
           (on-events (buffer "wl_buffer")
             (:release (setf (canvas-busy canvas) nil)))
           (setf finished t)
           canvas)
      ;; The partial canvas, in the reverse of the order it was built.  A
      ;; compositor that refused the last request gets no handle on a buffer
      ;; whose memory nobody is going to draw into.
      (unless finished
        (when buffer (ignore-errors (wl:wl-buffer.destroy buffer)))
        (when pool (ignore-errors (wl:wl-shm-pool.destroy pool)))
        (when data (ignore-errors (sb-posix:munmap data size)))
        (when (>= fd 0) (ignore-errors (sb-posix:close fd)))))))

(defun destroy-canvas (canvas)
  "Release everything a canvas holds."
  (ignore-errors (wl:wl-buffer.destroy (canvas-buffer canvas)))
  (ignore-errors (wl:wl-shm-pool.destroy (canvas-pool canvas)))
  (ignore-errors (sb-posix:munmap (canvas-data canvas) (canvas-size canvas)))
  ;; -1 IS THE NORMAL CASE NOW, not an error case: MAKE-CANVAS closes the
  ;; descriptor when the pool has it, and only a canvas from before that did
  ;; (or one still being made) arrives here with one.  Closing -1 would be an
  ;; EBADF per overlay resize, logged nowhere and paid for anyway.
  (when (>= (canvas-fd canvas) 0)
    (ignore-errors (sb-posix:close (canvas-fd canvas)))
    (setf (canvas-fd canvas) -1))
  (setf (canvas-buffer canvas) nil (canvas-pool canvas) nil)
  nil)

;;; ------------------------------------------------------------- drawing

(declaim (inline argb))
(defun argb (r g b &optional (a 1.0))
  "Pack floats in [0,1] into a premultiplied ARGB8888 word.

Premultiplied because that is what wl_shm's argb8888 means, and getting it
wrong shows up as a halo around everything rather than as an error."
  (flet ((byte8 (x) (max 0 (min 255 (round (* 255 (max 0.0 (min 1.0 x))))))))
    (let ((alpha (byte8 a)))
      (logior (ash alpha 24)
              (ash (byte8 (* r a)) 16)
              (ash (byte8 (* g a)) 8)
              (byte8 (* b a))))))

;;; EVERY COORDINATE BELOW IS LOGICAL, and every one is multiplied by the
;;; canvas's scale before it touches a pixel.  Callers draw in the same units
;;; the layout uses and are correct on a HiDPI display without knowing one
;;; exists.

(defun canvas-fill (canvas color &optional rect)
  "Fill RECT — or the whole canvas — with COLOR.  RECT is in logical pixels.

FILL THE FIRST ROW, THEN COPY IT.  Every row of a filled rectangle is the same
bytes as every other row, so only one of them has to be computed a pixel at a
time; the rest are a `memcpy' the C library has spent decades making fast.  On
a 1920x1080 surface at 2x this is the difference between 40.7 ms and 2.7 ms,
and clearing the help overlay is a thing that happens on a keypress.

The declarations are the other half of it and they are not decoration.  This
is the innermost loop in the program — it runs once per pixel per redraw —
and without a declared SAP and declared fixnum bounds SBCL compiles the index
arithmetic as generic arithmetic, which cost 3x on its own before the row copy
was written.

SAFETY 1 RATHER THAN 0, DELIBERATELY.  This function writes into an mmap the
compositor is reading, where an off-by-one is a corrupt screen or a SIGSEGV
rather than a condition anybody can catch.  Safety 0 is a further 30% and it
buys a class of bug this project has no way to find; §honest's whole complaint
is that nothing here verifies what it cannot construct.  Not worth it.

Every product below is wrapped in `the fixnum'.  Two fixnums multiplied are a
bignum as far as the compiler is concerned, so without it SBCL emits generic
arithmetic and twenty-two compilation notes, and this project does not have a
build you scroll past."
  (declare (type (unsigned-byte 32) color))
  (canvas-note-fill canvas rect color)
  (let* ((data (canvas-data canvas))
         (scale (canvas-scale canvas))
         (width (canvas-width canvas))
         (height (canvas-height canvas))
         (x0 (if rect (max 0 (the fixnum (* scale (c:rect-x rect)))) 0))
         (y0 (if rect (max 0 (the fixnum (* scale (c:rect-y rect)))) 0))
         (x1 (if rect (min width (the fixnum (* scale (c:rect-right rect)))) width))
         (y1 (if rect (min height (the fixnum (* scale (c:rect-bottom rect)))) height)))
    (declare (type sb-sys:system-area-pointer data)
             (type fixnum width height x0 y0 x1 y1)
             (optimize (speed 3) (safety 1)))
    (when (and (< x0 x1) (< y0 y1))
      ;; The first row, one pixel at a time.
      (let ((row (the fixnum (* y0 width))))
        (declare (type fixnum row))
        (loop for x of-type fixnum from x0 below x1
              do (setf (sb-sys:sap-ref-32 data (the fixnum (* 4 (+ row x))))
                       color)))
      ;; Every other row is that row again.  Source and destination are
      ;; different rows of the same buffer, so they cannot overlap.
      (let ((source (the fixnum (* 4 (+ (the fixnum (* y0 width)) x0))))
            (bytes (the fixnum (* 4 (- x1 x0)))))
        (declare (type fixnum source bytes))
        (loop for y of-type fixnum from (1+ y0) below y1
              do (sb-kernel:system-area-ub8-copy
                  data source data
                  (the fixnum (* 4 (+ (the fixnum (* y width)) x0)))
                  bytes))))))

(defun picture-fit (rect width height)
  "Where a WIDTH x HEIGHT picture goes inside RECT: (LEFT TOP DRAW-W DRAW-H).

LETTERBOXED, NOT STRETCHED, and this function is the whole of that decision: the
larger dimension decides the scale, the other keeps its ratio and is centred.  A
picture stretched to fill a box lies about the shape of the window in it, which
is the one question a thumbnail exists to answer.

Split out of CANVAS-BLIT because it is arithmetic and CANVAS-BLIT is a pixel
loop: one of the two can be checked without a compositor, and it is the one that
can be wrong in a way that looks like nothing is wrong."
  (when (and width height (plusp width) (plusp height)
             (plusp (c:rect-w rect)) (plusp (c:rect-h rect)))
    (let* ((scale (min (/ (c:rect-w rect) width) (/ (c:rect-h rect) height)))
           (draw-w (max 1 (floor (* width scale))))
           (draw-h (max 1 (floor (* height scale)))))
      (values (+ (c:rect-x rect) (floor (- (c:rect-w rect) draw-w) 2))
              (+ (c:rect-y rect) (floor (- (c:rect-h rect) draw-h) 2))
              draw-w draw-h))))

(defun canvas-blit (canvas picture rect &key background)
  "Draw PICTURE inside RECT, scaled to fit and centred, or nothing if it cannot.

PICTURE is a plist (:WIDTH W :HEIGHT H :DATA V) as P:CELL-PICTURE answers it:
32-bit ARGB words, row-major, premultiplied.  The same words a canvas holds, so
this is a copy with a scale factor rather than a conversion.

LETTERBOXED, NOT STRETCHED.  A window is not the shape of the box it goes in,
and a picture stretched to fill one lies about what the window looks like --
which is the only question a thumbnail exists to answer.  So the larger
dimension decides the scale, the other is centred, and the margin is painted
BACKGROUND when the caller wants it painting.  A caller that passes nothing
leaves whatever was under it, which is what a deck coloured per cell wants.

NEAREST-NEIGHBOUR, DELIBERATELY.  A box average would look better on a
downscale and costs four samples a pixel; a thumbnail is 200 pixels wide and is
looked at for a second.  The one thing this must not do is read outside the
picture, and the mapping below cannot: every source coordinate is clamped.

The pixel loop has CANVAS-FILL's shape for CANVAS-FILL's reason -- it runs once
per pixel of the picture on every redraw -- with declarations that keep the
index arithmetic fixnum."
  (let ((width (getf picture :width))
        (height (getf picture :height))
        (data (getf picture :data)))
    (when (and width height data (plusp width) (plusp height)
               (plusp (c:rect-w rect)) (plusp (c:rect-h rect)))
      (let* ((left 0) (top 0) (draw-w 1) (draw-h 1)
             (canvas-width (canvas-width canvas))
             (canvas-height (canvas-height canvas))
             (sap (canvas-data canvas)))
        (declare (type fixnum width height draw-w draw-h left top
                       canvas-width canvas-height))
        (declare (type (simple-array (unsigned-byte 32) (*)) data))
        (multiple-value-setq (left top draw-w draw-h)
          (picture-fit rect width height))
        (canvas-note-blit canvas (c:make-rect left top draw-w draw-h))
        (when background
          (let ((color (the (unsigned-byte 32) background)))
            (loop for y of-type fixnum from (max 0 (c:rect-y rect))
                  below (min canvas-height (+ (c:rect-y rect) (c:rect-h rect)))
                  do (loop for x of-type fixnum from (max 0 (c:rect-x rect))
                           below (min canvas-width (+ (c:rect-x rect) (c:rect-w rect)))
                           do (setf (sb-sys:sap-ref-32
                                     sap (the fixnum (* 4 (+ (* y canvas-width) x))))
                                    color)))))
        ;; The visible part of the picture only: a 40-pixel panel showing a
        ;; 1920-pixel window must not walk off the edge of the canvas.
        (loop for y of-type fixnum from (max top 0)
              below (min canvas-height (+ top draw-h))
              do (let* ((src-y (min (1- height)
                                    (max 0 (floor (* (- y top) height) draw-h))))
                        (x-start (max left 0))
                        (x-end (min canvas-width (+ left draw-w))))
                   (declare (type fixnum src-y x-start x-end))
                   (loop for x of-type fixnum from x-start below x-end
                         do (let ((src-x (min (1- width)
                                              (max 0 (floor (* (- x left) width)
                                                           draw-w)))))
                              (setf (sb-sys:sap-ref-32
                                     sap (the fixnum (* 4 (+ (* y canvas-width) x))))
                                    (the (unsigned-byte 32)
                                         (aref data (the fixnum (+ (* src-y width)
                                                                   src-x)))))))))
        t))))

(defun canvas-rect (canvas rect color &key (width 1))
  "Draw RECT's outline, WIDTH logical pixels thick, in COLOR."
  (let ((x (c:rect-x rect)) (y (c:rect-y rect))
        (w (c:rect-w rect)) (h (c:rect-h rect)))
    (canvas-fill canvas color (c:make-rect x y w width))
    (canvas-fill canvas color (c:make-rect x (- (+ y h) width) w width))
    (canvas-fill canvas color (c:make-rect x y width h))
    (canvas-fill canvas color (c:make-rect (- (+ x w) width) y width h))))

(defun canvas-text (canvas x y string color
                    &key (scale 1) (tracking 0) (font (current-font)))
  "Draw STRING at (X, Y) — its top-left corner — and return the width used.

X, Y and the returned width are *logical* pixels; SCALE is the integer font
scale on top of the canvas's own device scale, so text on a 2x display at font
scale 1 is drawn with twice the pixels and comes out the same size, crisp.

Integer scaling only, so the result is sharp at any size instead of blurry at
most of them.  At scale 1 with the shipped font this is simply text.

FONT defaults to whatever the policy answers for :DEFAULT.  The cell size is
read from the font rather than from a constant, so a font of another size
draws correctly here without anything else in the runtime being told.

DECLARED FOR THE SAME REASON `canvas-fill' IS, and see its docstring for why
SAFETY stays at 1.  Four nested loops around a `sap-ref-32' is the shape that
punishes generic arithmetic hardest: 1.7x here, on a status line redrawn every
time anything at all changes.  There is no row-copy trick available — a glyph
is different on every row, which is what makes it a glyph."
  (declare (type (unsigned-byte 32) color) (type string string))
  (let* ((data (canvas-data canvas))
         (device (canvas-scale canvas))
         (total (the fixnum (* scale device)))
         (cw (canvas-width canvas))
         (ch (canvas-height canvas))
         (font-height (p:font-height font))
         (font-width (p:font-width font))
         (top-bit (the fixnum (1- (the fixnum (* 8 (p:font-stride font))))))
         (origin-x (the fixnum (* device x)))
         (origin-y (the fixnum (* device y)))
         (pen origin-x))
    (declare (type sb-sys:system-area-pointer data)
             (type fixnum device total cw ch font-height font-width
                   top-bit origin-x origin-y pen scale tracking)
             (optimize (speed 3) (safety 1)))
    (loop for character across string
          do (loop for row of-type fixnum from 0 below font-height
                   ;; A glyph row is (* 8 STRIDE) bits wide and STRIDE is 1 or
                   ;; 2 for every console font there is, so FIXNUM rather than
                   ;; UNSIGNED-BYTE: the latter is unbounded, and an unbounded
                   ;; integer makes the LOGBITP comparison below generic.
                   for bits of-type fixnum = (p:glyph-row font character row)
                   unless (zerop bits)
                     do (loop for column of-type fixnum from 0 below font-width
                              when (logbitp (- top-bit column) bits)
                                do (loop for dy of-type fixnum from 0 below total
                                         for py of-type fixnum
                                           = (+ origin-y (the fixnum (* row total)) dy)
                                         when (< -1 py ch)
                                           do (loop for dx of-type fixnum from 0 below total
                                                    for px of-type fixnum
                                                      = (+ pen
                                                           (the fixnum (* column total))
                                                           dx)
                                                    when (< -1 px cw)
                                                      do (setf (sb-sys:sap-ref-32
                                                                data
                                                                (the fixnum
                                                                     (* 4 (+ (the fixnum
                                                                                  (* py cw))
                                                                             px))))
                                                               color)))))
             (incf pen (the fixnum (* total (+ font-width tracking)))))
    ;; Logical, so a caller's pen arithmetic stays in the units it started in.
    ;; Exact: the advance is a whole multiple of the device scale.
    (let ((width (floor (- pen origin-x) device)))
      (canvas-note-text canvas x y string color scale font tracking width)
      width)))

;;; ------------------------------------------------------- shell surfaces

(defclass overlay ()
  ((surface :initform nil :accessor overlay-surface)
   (shell :initform nil :accessor overlay-shell
          :documentation "river_shell_surface_v1.")
   (node :initform nil :accessor overlay-node)
   (canvases :initform '() :accessor overlay-canvases
             :documentation
             "Every buffer this overlay owns.  Two, normally; see FREE-CANVAS.")
   (canvas :initform nil :accessor overlay-canvas
           :documentation
           "The one ENSURE-OVERLAY chose for this frame — the back buffer.")
   (draw-started :initform nil :accessor overlay-draw-started
                 :documentation
                 "When ENSURE-OVERLAY handed out the canvas for this frame.

The journal's :OVERLAY entry measures from here, not from the commit: the
drawing is the frame's cost, and a commit by itself is a few attach and
damage calls that read as 0.0 ms while the help screen spent 136 ms putting
text into the buffer.  NIL between frames; set by ENSURE-OVERLAY at the start
of a frame, consumed and cleared by OVERLAY-COMMIT, and cleared by
OVERLAY-HIDE.")
   (committed :initform nil :accessor overlay-committed
              :documentation
              "The buffer the compositor is showing, which is the one the
damage of the next frame is measured against.  NIL after a resize or a hide,
and then the next commit damages everything because there is nothing to
compare with.")
   (frame :initform nil :accessor overlay-frame
          :documentation
          "The outstanding wl_callback from wl_surface.frame, or NIL.

Non-NIL means the compositor has not yet said it is ready for another frame on
this surface.  See DRAW-WHEN-READY.")
   (frame-asked :initform 0 :accessor overlay-frame-asked
                :documentation
                "When the outstanding frame callback was requested.

A frame callback is a promise the compositor keeps only while the surface is
being *displayed*: an occluded surface, or one on a monitor that has gone to
sleep, is never told to draw again and quite correctly.  That is the whole
value of the mechanism and it is also the way to strand a redraw forever, so
the wait has a bound.  See +FRAME-PATIENCE+.")
   (redraw :initform nil :accessor overlay-redraw
           :documentation
           "What to draw when the compositor is ready, or NIL.

At most one, and a later request replaces an earlier one rather than queueing
behind it: these are redraws of the same surface, so the newest is the only
one whose result anybody would ever see.  Queueing them would mean drawing
every intermediate frame of a gesture that has already finished.")
   (rect :initform (c:make-rect 0 0 0 0) :accessor overlay-rect)
   (visible :initform nil :accessor overlay-visible-p)
   (name :initarg :name :initform "overlay" :reader overlay-name)
   (kind :initarg :kind :initform :overlay :reader overlay-kind
         :documentation
         "What this overlay is for: :ECHO, :CURSOR, :HELP, or an extension's own
keyword.  Half of the registry key.")
   (output :initarg :output :initform nil :reader overlay-output
           :documentation
           "The output this overlay belongs to.  The other half of the key.")
   (props :initform '() :accessor c:props
          :documentation "Extension state, as on a node.

What the incremental redraw cleared last time used to live here, under
:DIRTY.  It moved onto the canvas, where it belongs: with more than one buffer
the question is not what the last frame drew but what *this* buffer holds, and
those stopped being the same thing."))
  (:documentation
   "A surface of our own that river will position like a window.

Kept alive across redraws and resized only when it has to be, because a buffer
is an mmap and a file descriptor and churning them for every frame would be
both slow and a way to run out of descriptors.

*ONE PER OUTPUT, ALWAYS.*  Every shipped overlay used to be a single global —
one `*echo-overlay*', one `*cursor-overlay*', one `*help-overlay*' — which
meant the echo area existed on exactly one monitor and stayed there when the
cursor left, the empty-pane outlines were drawn on monitor 1 whichever monitor
the empty panes were on, and a user could not have two of anything.  A surface
is per output in Wayland for the same reason a window is; making the *object*
per output is what lets the drawing code stop pretending otherwise."))

(defvar *overlays* (make-hash-table :test #'equal)
  "(KIND . OUTPUT) -> OVERLAY.  Every overlay in the program, so that a
relayout can place them all and an unplugged monitor can take its own with it.")

(defun overlay-for (kind output)
  "The overlay of KIND belonging to OUTPUT, made on demand.

This is how a drawing routine gets a surface, and it is deliberately the only
way: an overlay held in a global of its own is an overlay that cannot follow
the cursor to the second monitor and cannot be torn down when that monitor is
unplugged.  An extension asks for its own KIND and inherits both behaviours."
  (let ((key (cons kind output)))
    (or (gethash key *overlays*)
        (setf (gethash key *overlays*)
              (make-instance 'overlay
                             :name (string-downcase (string kind))
                             :kind kind :output output)))))

(defun all-overlays (&optional kind)
  "Every overlay, or every overlay of KIND."
  (let ((out '()))
    (maphash (lambda (key overlay)
               (when (or (null kind) (eq kind (car key)))
                 (push overlay out)))
             *overlays*)
    out))

;;; ---------------------------------------------------------- the buffer pool
;;;
;;; An overlay owns more than one buffer because the protocol says the pixels
;;; are the compositor's between commit and release, and one buffer means
;;; drawing into them anyway.  Two is enough for every compositor that releases
;;; on the following commit, which is all of them in practice; the third exists
;;; because "in practice" is the reasoning this whole change is here to undo.

(defparameter +overlay-buffers+ 2
  "How many buffers an overlay is given up front.

Two: one on screen, one to draw the next frame into.  A third is allocated on
demand — see FREE-CANVAS — and only a compositor holding two buffers at once
will ever ask for it.")

(defparameter +overlay-buffer-limit+ 3
  "The most buffers one overlay may own.

Growth without a ceiling is how a client that mistakes a compositor's flow
control for a leak turns a slow frame into an out-of-memory.  At the ceiling
LATTICEWM draws into a busy buffer and says so in the log, which is what it did
unconditionally before any of this existed.")

(defun free-canvas (pool committed)
  "A canvas in POOL the compositor is not reading, or NIL if there is none.

COMMITTED — the buffer on screen — is excluded even when it has been released,
because the surface still references it: attaching the same buffer again after
drawing into it is the single-buffered bug wearing a pool."
  (find-if (lambda (canvas)
             (and (not (canvas-busy canvas)) (not (eq canvas committed))))
           pool))

(defun canvas-fits-p (canvas width height scale)
  "Whether CANVAS is already the size and resolution being asked for."
  (and (= (canvas-logical-width canvas) (max 1 width))
       (= (canvas-logical-height canvas) (max 1 height))
       (= (canvas-scale canvas) scale)))

(defun release-canvases (overlay)
  "Destroy every buffer OVERLAY owns and forget which one was on screen.

Destroying a buffer the compositor is still reading is legal — wl_buffer.destroy
may be sent at any time, and the compositor holds its own mapping of the file
descriptor, so our munmap does not pull the pixels out from under it.  What
becomes undefined is the surface's contents, which is why every caller of this
either hides the surface or redraws it immediately afterwards."
  (mapc #'destroy-canvas (overlay-canvases overlay))
  (setf (overlay-canvases overlay) '()
        (overlay-canvas overlay) nil
        (overlay-committed overlay) nil)
  nil)

(defun destroy-overlay (overlay)
  "Release everything OVERLAY holds and forget it.

Called when a monitor is unplugged.  Not doing this leaked a shell surface, a
river node, an mmap and a file descriptor per overlay per hotplug — which on a
laptop that is docked and undocked twice a day is a real leak with a slow fuse."
  (when overlay
    (forget-frame overlay)
    (release-canvases overlay)
    (let ((node (overlay-node overlay)))
      (when node (ignore-errors (w:node-destroy node))))
    (let ((shell (overlay-shell overlay)))
      (when shell (ignore-errors (w:shell-surface-destroy shell))))
    (let ((surface (overlay-surface overlay)))
      (when surface (ignore-errors (wl:wl-surface.destroy surface))))
    (setf (overlay-node overlay) nil
          (overlay-shell overlay) nil
          (overlay-surface overlay) nil
          (overlay-visible-p overlay) nil)
    (remhash (cons (overlay-kind overlay) (overlay-output overlay)) *overlays*))
  nil)

(defun forget-overlays-for-output (output)
  "Destroy every overlay that belonged to OUTPUT.  For hotplug."
  (dolist (overlay (all-overlays))
    (when (eq output (overlay-output overlay))
      (best-effort "destroy overlay" (destroy-overlay overlay))))
  nil)

(defun hide-overlays (kind &key except)
  "Hide every overlay of KIND except the one on the EXCEPT output.

What a *single*-output decoration does on a multi-output desktop: the help
screen and the drawn map belong where you are looking, not on every monitor at
once, and the one they were on last has to be told to go away."
  (dolist (overlay (all-overlays kind))
    (unless (eq (overlay-output overlay) except)
      (best-effort "hide overlay" (overlay-hide overlay))))
  nil)

(defun overlay-scale (overlay)
  "How many device pixels per logical pixel OVERLAY should be drawn at.

The scale of the output it belongs to, clamped to at least 1.  An overlay with
no output — nothing ships one, but an extension might — draws at 1, which is
correct on every display and merely soft on a scaled one."
  (let ((output (overlay-output overlay)))
    (max 1 (if output (or (c:output-scale output) 1) 1))))

(defun canvas-erase (canvas)
  "Erase what CANVAS still holds, and return what that was.

The buffer a drawer is handed is not the one it drew into last time — it is the
one before that, or older. Erasing what *this* buffer holds rather than what the
last frame drew is the whole of what more than one buffer costs the incremental
drawers, and getting it wrong leaves a two-frame-old label on the screen under a
fresh one.

A canvas holding T was painted whole — by a drawer that is about to paint it
whole again — so there is nothing to erase and the memset is skipped.  A fresh
buffer says T as well, and skipping is right there too: an mmap arrives zeroed.

T IS ALSO WHAT THIS LEAVES BEHIND, which is the frame's default and the reason
OVERLAY-DREW can be a single SETF.  A drawer that says nothing about what it
touched has said the truthful thing for the three that fill their canvas, and
the whole surface is what they need damaged.

The one shape this does not serve is a drawer that alternates — whole canvas one
frame, part of it the next — which would leave the whole-canvas frame showing
through the gaps.  Nothing shipped does that and the rule is stated in
OVERLAY-DREW; the alternative is a full clear on every frame of the drawn map,
which is 33 megabytes on a 2x monitor to guard against a thing no drawer does."
  (let ((drawn (canvas-drawn canvas)))
    (unless (eq drawn t)
      (dolist (rect drawn) (canvas-fill canvas 0 rect)))
    ;; A whole-canvas buffer erases nothing and is about to be repainted whole;
    ;; its log would otherwise describe the frame two redraws back until the
    ;; first fill lands.
    (when (eq drawn t) (setf (canvas-ops canvas) nil))
    (setf (canvas-drawn canvas) t)
    drawn))

(defun surface-damage (drawn shown)
  "The logical rectangles that changed on screen, or T for the whole surface.

DRAWN is what the buffer about to be attached holds; SHOWN is what the buffer
the compositor is displaying holds.  Each list is the whole of what its buffer
painted — everything else in both is transparent — so whatever differs between
them lies inside the union, and the union is the damage.

T for either means a buffer was painted whole and cannot say where, so the
answer is the whole surface.  That is the honest answer for the echo area, the
help screen and the drawn map, all three of which fill their canvas.  It was
also, unconditionally, the answer for the two that do not: the coordinate
overlay and the empty-pane outlines record every rectangle they touch so the
next frame can clear exactly those — and then told the compositor the entire
surface had changed, forcing the full texture upload that bookkeeping was
written to avoid."
  (if (or (eq drawn t) (eq shown t))
      t
      (append drawn shown)))

(defun overlay-drew (overlay rects)
  "Record RECTS as everything this frame painted into OVERLAY's buffer.

The rectangles are logical and canvas-relative — the same coordinates the
drawing functions take.  A drawer that paints only part of its canvas calls this
once per frame, before OVERLAY-COMMIT, and gets two things for it: the next
frame into this buffer erases exactly these rectangles, and the compositor is
told exactly these changed instead of being handed the whole surface.

A drawer that fills its whole canvas never calls this, which is not an omission
— what ENSURE-OVERLAY leaves behind says \"all of it\", which is true for such a
drawer and is what it needs damaged.

*AN OVERLAY'S DRAWER PICKS ONE AND STAYS WITH IT.*  Calling this on some frames
and not others means the buffer is holding a whole-canvas frame that nothing
will erase, and it shows through the gaps of every incremental frame after.  The
five shipped drawers each pick one and none of them has a reason to change; the
alternative to the rule is clearing the whole canvas on every frame, which is 33
megabytes on a 2x monitor spent guarding against a thing nobody does."
  (let ((canvas (overlay-canvas overlay)))
    (when canvas (setf (canvas-drawn canvas) rects)))
  rects)

(defun ensure-overlay (overlay width height)
  "Make OVERLAY exist, be WIDTH by HEIGHT *logical* pixels, and be safe to draw
into.  Returns the canvas to draw into, or NIL.

NIL when the compositor has not given us the globals we need, which is not an
error: the overlays are decoration, and a window manager that refused to start
because it could not draw a label would be a bad trade.

The buffers are reallocated when the logical size changes *or* when the output's
scale does, so moving a window between a 1x and a 2x monitor redraws at the
right resolution rather than at the last one's.

THE CANVAS COMES BACK ERASED OF WHATEVER FRAME IT WAS STILL HOLDING, and it is
not the one this overlay drew into last time — see the CANVAS docstring for why
there is more than one."
  (let ((compositor (server-compositor *server*))
        (shm (server-shm *server*))
        (manager (server-manager *server*))
        (scale (overlay-scale overlay)))
    (unless (and compositor shm manager) (return-from ensure-overlay nil))
    ;; The frame starts here, before any buffer is resized or erased and before
    ;; the drawer reads the keymap or lays out a line of text.  OVERLAY-COMMIT
    ;; reads this stamp for the journal's :OVERLAY entry, so its :MS covers the
    ;; drawing and not only the commit at the end of it.
    (setf (overlay-draw-started overlay) (get-internal-real-time))
    (unless (overlay-surface overlay)
      (let ((surface (wl:wl-compositor.create-surface compositor)))
        (setf (overlay-surface overlay) surface
              (overlay-shell overlay) (w:wm-get-shell-surface
                                       manager surface)
              (overlay-node overlay) (w:shell-surface-get-node
                                      (overlay-shell overlay)))
        ;; An overlay is decoration, never a click target.  Wayland's default
        ;; input region is the whole surface, so the full-output canvases this
        ;; program draws (coordinates, empty-pane outlines, echo, help, map,
        ;; preview) swallowed pointer enter/click events over whatever window
        ;; happened to be underneath -- and whether an overlay was up at that
        ;; moment is exactly the "click-to-focus is intermittent" symptom
        ;; (#158).  Pointer bindings (Super+click on the map or preview) are
        ;; delivered by river's binding interface rather than surface focus,
        ;; so they still reach the policy with the region empty.
        (let ((region (wl:wl-compositor.create-region compositor)))
          (wl:wl-surface.set-input-region surface region)
          (wl:wl-region.destroy region))))
    ;; A resize retires the whole pool rather than one buffer of it: buffers of
    ;; two different sizes on one surface is a class of bug worth not having.
    (let ((pool (overlay-canvases overlay)))
      (when (and pool (notevery (lambda (canvas)
                                  (canvas-fits-p canvas width height scale))
                                pool))
        (release-canvases overlay)
        (setf pool '()))
      (loop while (< (length pool) +overlay-buffers+)
            do (push (make-canvas shm width height scale) pool))
      (setf (overlay-canvases overlay) pool)
      (let ((canvas (or (free-canvas pool (overlay-committed overlay))
                        ;; Every buffer is still with the compositor.  Grow
                        ;; once — a third is enough for anything that releases
                        ;; on the following commit — and past that draw into a
                        ;; busy one and say so, which is what this did on every
                        ;; frame before there was a pool at all.
                        (when (< (length pool) +overlay-buffer-limit+)
                          (let ((new (make-canvas shm width height scale)))
                            (push new (overlay-canvases overlay))
                            new))
                        (progn
                          (logmsg :debug
                                  "overlay ~a: ~d buffers, all still held by ~
                                   the compositor; drawing into one anyway"
                                  (overlay-name overlay) (length pool))
                          (or (find-if-not (lambda (canvas)
                                             (eq canvas (overlay-committed overlay)))
                                           pool)
                              (first pool))))))
        (canvas-erase canvas)
        (setf (overlay-canvas overlay) canvas)))))

;;; ------------------------------------------------------------ frame clock
;;;
;;; THE COMPOSITOR KNOWS WHEN DRAWING IS WORTH ANYTHING AND WE WERE NOT ASKING.
;;; Every redraw in this program was opportunistic: a drawer decided it had
;;; something new and committed, whatever the compositor was doing and whether
;;; or not the surface was on a screen anybody could see.  That is fine at the
;;; rate a status line changes and wrong the moment anything is continuous --
;;; a zoom, a drag, an animation -- because the frames nobody sees cost exactly
;;; as much to draw as the frames they do.
;;;
;;; wl_surface.frame is the compositor answering "tell me when another frame is
;;; worth drawing".  It fires once per commit, only while the surface is being
;;; displayed, and never for a surface that is occluded or on a sleeping
;;; monitor.  That last property is the point and is also the trap, which
;;; +FRAME-PATIENCE+ is the answer to.
;;;
;;; What this is NOT is a timer.  A frame callback only ever arrives in
;;; response to a commit, so it cannot make a clock tick -- see ADD-TIMER in
;;; runtime/main.lisp, which is the other half and was the missing one.

(defparameter +frame-patience+ 1
  "Seconds to wait for a frame callback before drawing anyway.

A surface that is not being displayed never gets one, and a deferred redraw
behind a callback that will never arrive is a screen that is silently wrong.
One second is far longer than any real frame -- sixty times longer at 60Hz --
so nothing that is actually being displayed ever reaches it, and anything that
is not gets its redraw a beat late instead of never.")

(defun overlay-request-frame (overlay)
  "Ask the compositor to say when this surface is worth drawing again.

Called from OVERLAY-COMMIT, because a frame callback is only ever a question
about the commit that carries it: requesting one without committing asks about
a frame that is not going to happen."
  (let ((surface (overlay-surface overlay)))
    (when surface
      (best-effort "wl_surface.frame"
        (let ((callback (wl:wl-surface.frame surface)))
          (setf (overlay-frame overlay) callback
                (overlay-frame-asked overlay) (get-internal-real-time))
          (on-events (callback "wl_callback")
            ;; Only the newest frame callback is authoritative.  A direct
            ;; OVERLAY-COMMIT (one that bypasses DRAW-WHEN-READY) can request a
            ;; second callback while the first is still outstanding; without
            ;; this guard the stale one's :done nulled OVERLAY-FRAME early, and
            ;; DRAW-WHEN-READY then drew into a surface the compositor was not
            ;; yet ready for.
            (:done (when (eq callback (overlay-frame overlay))
                     (frame-arrived overlay))))))))) 

(defun frame-arrived (overlay)
  "The compositor is ready for another frame on OVERLAY."
  (setf (overlay-frame overlay) nil)
  (let ((thunk (overlay-redraw overlay)))
    (when thunk
      (setf (overlay-redraw overlay) nil)
      (guarded "deferred redraw" (funcall thunk)))))

(defun frame-overdue-p (overlay)
  "Has the outstanding frame callback been outstanding too long?"
  (let ((asked (overlay-frame-asked overlay)))
    (> (- (get-internal-real-time) asked)
       (* +frame-patience+ internal-time-units-per-second))))

(defun draw-when-ready (overlay function)
  "Run FUNCTION now, or at the next frame if the compositor is still busy.

For drawers that fire faster than a screen refreshes -- a pointer drag, a
continuous zoom -- where the intermediate frames are work nobody sees.  A
drawer that fires when something a person did changed the picture, which is
most of them, should just draw: this is a throttle rather than a queue and
holding one redraw back to coalesce with another one that may not come is a
worse trade than drawing twice.

Returns T when FUNCTION ran and NIL when it was deferred."
  (cond ((or (null (overlay-frame overlay)) (frame-overdue-p overlay))
         (setf (overlay-redraw overlay) nil)
         (funcall function)
         t)
        (t (setf (overlay-redraw overlay) function)
           nil)))

(defun forget-frame (overlay)
  "Drop any outstanding frame callback and any redraw waiting behind it.

Called when the surface goes away or stops being shown.  The deferred redraw
goes with it deliberately: it was a redraw of something that is no longer on
screen, and running it on the way out would be drawing into a buffer nobody is
going to look at.

THE CALLBACK ITSELF IS DROPPED RATHER THAN DESTROYED, and that is the protocol
rather than laziness.  wl_callback has no requests at all -- the vendored
wayland.xml says of it that \"the object returned by this request will be
destroyed by the compositor after the callback is fired and as such the client
must not attempt to use it after that point\" -- so there is nothing to send.
Forgetting our reference is the whole of what a client does here."
  (setf (overlay-frame overlay) nil
        (overlay-redraw overlay) nil))

(defun overlay-timing-start (overlay)
  "The internal-real-time at which OVERLAY's frame began drawing.

That is the stamp ENSURE-OVERLAY leaves when it hands out the canvas, so the
:OVERLAY journal entry's :MS covers the drawer's work and not only the attach,
damage and commit at the end of it.  Falls back to now for a commit that did
not draw through ENSURE-OVERLAY."
  (or (overlay-draw-started overlay)
      (get-internal-real-time)))

(defun overlay-commit (overlay &key (rect (overlay-rect overlay)))
  "Attach the canvas, damage what changed, commit, and position the surface."
  (let ((surface (overlay-surface overlay))
        (canvas (overlay-canvas overlay))
        ;; From when ENSURE-OVERLAY handed out the canvas, so the drawer's work
        ;; is part of the frame's cost; an overlay committed without going
        ;; through ENSURE-OVERLAY has no draw stamp and starts its clock here.
        (started (overlay-timing-start overlay))
        (damage-summary nil))
    (setf (overlay-draw-started overlay) nil)
    (when (and surface canvas)
      (setf (overlay-rect overlay) rect)
      ;; Tell the compositor how many device pixels per logical one this buffer
      ;; carries, *before* attaching it.  Without this a 2x buffer is drawn at
      ;; twice the size rather than at twice the resolution.  Diffed against the
      ;; scale of the buffer currently shown, like every other emission around
      ;; it: buffer_scale is surface state that persists, so re-sending the same
      ;; value on every frame was pure churn.  A NIL committed buffer (fresh,
      ;; resized or hidden) re-establishes it, which is correct.
      (let ((shown (overlay-committed overlay)))
        (when (and (> (canvas-scale canvas) 1)
                   (or (null shown)
                       (/= (canvas-scale canvas) (canvas-scale shown))))
          (best-effort "set_buffer_scale"
            (wl:wl-surface.set-buffer-scale surface (canvas-scale canvas)))))
      (wl:wl-surface.attach surface (canvas-buffer canvas) 0 0)
      ;; Damage in *buffer* coordinates, which are device pixels — so the
      ;; logical rectangles the drawers work in are scaled here, in the one
      ;; place that knows both units, and clipped because a rectangle may sit
      ;; partly off the canvas and a negative width is a protocol error.
      (let* ((shown (overlay-committed overlay))
             (damage (surface-damage (canvas-drawn canvas)
                                     (if shown (canvas-drawn shown) t)))
             (scale (canvas-scale canvas)))
        (if (eq damage t)
            (wl:wl-surface.damage-buffer surface 0 0
                                         (canvas-width canvas)
                                         (canvas-height canvas))
            (dolist (r damage)
              (let ((x (max 0 (* scale (c:rect-x r))))
                    (y (max 0 (* scale (c:rect-y r))))
                    (right (min (canvas-width canvas)
                                (* scale (c:rect-right r))))
                    (bottom (min (canvas-height canvas)
                                 (* scale (c:rect-bottom r)))))
                (when (and (< x right) (< y bottom))
                  (wl:wl-surface.damage-buffer surface x y
                                               (- right x) (- bottom y))))))
        ;; Damage is a declaration, and this is the check that it matches what
        ;; was actually painted: a drawer that under-records leaves stale pixels
        ;; on screen, and nothing else in the program can see that without
        ;; reading the pixels back.
        (setf damage-summary (if (eq damage t) :all (length damage)))
        (let ((fault (surface-paint-fault canvas shown damage)))
          (when fault
            (note-paint-fault (overlay-name overlay) (overlay-kind overlay)
                              fault))))
      ;; Before the commit, because the callback is a question about *this*
      ;; frame: wl_surface.frame is a request on the pending surface state and
      ;; asking after the commit asks about the next one.
      (overlay-request-frame overlay)
      (wl:wl-surface.commit surface)
      ;; From here until the release event the pixels are the compositor's.
      (setf (canvas-busy canvas) t
            (overlay-committed overlay) canvas)
      ;; AN OVERLAY COMMITS FROM A FRAME CALLBACK, WHICH IS OUTSIDE ANY
      ;; PROTOCOL SEQUENCE (#155).  Position and render order are rendering
      ;; state and may only be modified during a manage or render sequence; sent
      ;; here they were refused, logged and dropped, leaving the overlay
      ;; wherever river last had it.  DEFER-TO-RENDER queues them for the next
      ;; sequence, or runs them at once when this commit is already inside one.
      (when (overlay-node overlay)
        (let ((node (overlay-node overlay))
              (x (c:rect-x rect))
              (y (c:rect-y rect)))
          (defer-to-render
            (lambda ()
              (best-effort "overlay position"
                (w:node-set-position node x y)
                ;; Overlays are always on top of everything else.  River leaves
                ;; the initial render position undefined, so this is not
                ;; optional.
                (w:node-place-top node))))))
      (journal-record :overlay (overlay-name overlay)
                      :started started
                      :detail (list :damage damage-summary
                                    :ops (length (canvas-ops canvas))))
      (setf (overlay-visible-p overlay) t))))

(defun overlay-hide (overlay)
  "Stop showing OVERLAY, and release its buffers unless told otherwise."
  (when (and (overlay-surface overlay) (overlay-visible-p overlay))
    (setf (overlay-visible-p overlay) nil)
    (best-effort "overlay hide"
      (wl:wl-surface.attach (overlay-surface overlay) nil 0 0)
      (wl:wl-surface.commit (overlay-surface overlay))))
  ;; Nothing is on screen now, so nothing is being compared against.  Without
  ;; this the next commit would measure its damage against a buffer the surface
  ;; no longer references and report only the difference between two frames
  ;; separated by a blank one.
  (setf (overlay-committed overlay) nil)
  ;; And nothing is going to be told to draw again, because a surface with no
  ;; buffer attached is not being displayed.  A redraw deferred behind that
  ;; callback would wait out +FRAME-PATIENCE+ and then draw into a hidden
  ;; overlay, which is a second of latency to produce nothing.
  (forget-frame overlay)
  ;; A draw that ended in a hide rather than a commit must not leave its start
  ;; time behind to be charged to whatever frame comes next.
  (setf (overlay-draw-started overlay) nil)
  (when (and (overlay-canvases overlay)
             (p:overlay-buffer-idle-p (overlay-kind overlay)))
    (release-canvases overlay))
  nil)

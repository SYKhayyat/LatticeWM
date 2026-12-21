;;;; runtime/screen.lisp --- What the screen is showing, as data rather than pixels.
;;;;
;;;; THE PROBLEM THIS FILE ANSWERS.  The nested suite proves the model is right
;;;; and cannot prove what a person sees at a console: overlays left on screen,
;;;; focus landing somewhere invisible, a label in the wrong place.  The
;;;; bare-metal method in doc/BARE-METAL-TESTING.org worked by asking a person
;;;; to describe the screen, because a screenshot is an image nobody can assert
;;;; on and nothing in Lisp can read a compositor's output.
;;;;
;;;; THE ANSWER IS THAT THE WINDOW MANAGER DOES NOT NEED TO READ THE SCREEN TO
;;;; SAY WHAT IT PAINTED.  Every pixel this program draws on its own surfaces
;;;; goes through CANVAS-FILL, CANVAS-BLIT or CANVAS-TEXT, and surface.lisp
;;;; now records each call as an op on the canvas (CANVAS-OPS).  That log is
;;;; the text grid the screen was drawn from, before it was rasterised: strings
;;;; and rectangles in logical pixels.  So:
;;;;
;;;;   SCREEN-STATE  the whole visible session as one plist: outputs, the
;;;;                 cursor, every managed window with its rectangle and
;;;;                 disposition, and every shell surface with the text lines
;;;;                 its buffer currently holds.  Comparable in a test, diffable
;;;;                 between two steps of a session, readable over the control
;;;;                 socket with --eval, and free of any image.
;;;;
;;;;   SCREEN-TEXT   the same picture as a coarse ASCII grid: windows as
;;;;                 labelled boxes, overlays' fills and text at their own
;;;;                 positions, focused window marked.  What a person would see
;;;;                 at the cell level, in lines a terminal can print and a
;;;;                 diff can compare.
;;;;
;;;; WHAT NEITHER CAN SEE.  What a client draws inside its own buffer, and
;;;; whether the compositor put our pixels where we said (that needs the
;;;; compositor's readback, a probe reported as numbers rather than a picture).
;;;; The two halves this file owns are the ones every bug found on bare metal so
;;;; far lived in: our own chrome and the model's geometry.

(in-package #:latticewm/runtime)

;;; ------------------------------------------------------------ text reading

(defun %text-row-string (ops)
  "OPS — text ops sharing one Y — as one string, spaced by their X positions.

Cell-accurate for the shipped fixed-width font: X is mapped to a column at the
op's own cell width, and any pixel gap between two runs becomes at least one
space so a divider drawn a few pixels past the previous segment stays separate
in the text."
  (let ((row "")
        (origin-x nil)
        (pen-end 0))
    (dolist (op (sort (copy-list ops)
                      (lambda (a b) (< (canvas-op-x a) (canvas-op-x b)))))
      (let* ((x (canvas-op-x op))
             (w (max 1 (canvas-op-w op)))
             (cell (max 1 (canvas-op-cell-w op)))
             (text (canvas-op-text op))
             (col (if origin-x (round (- x origin-x) cell) 0)))
        (unless origin-x (setf origin-x x))
        (when (and (plusp (length row)) (> x pen-end))
          (setf col (max col (1+ (length row)))))
        (when (> col (length row))
          (setf row (concatenate 'string row
                                 (make-string (- col (length row))
                                              :initial-element #\Space))))
        (setf row (concatenate 'string row text)
              pen-end (max pen-end (+ x w)))))
    (string-right-trim " " row)))

(defun canvas-text-lines (canvas)
  "Every text line CANVAS currently holds, top to bottom.

Reads the canvas op log rather than pixels, so the answer is the exact strings
that were drawn, in the order they appear on the surface.  A fill or erase that
covered part of a text op has already clipped it in the log, which is why this
agrees with the pixels about staleness."
  (let ((rows (make-hash-table :test #'eql))
        (ys '()))
    (dolist (op (reverse (canvas-ops canvas)))
      (when (eq (canvas-op-kind op) :text)
        (let ((y (canvas-op-y op)))
          (unless (gethash y rows) (push y ys))
          (push op (gethash y rows)))))
    (loop for y in (sort ys #'<)
          collect (%text-row-string (gethash y rows)))))

;;; --------------------------------------------------------------- the state

(defun screen-window-row (window)
  "WINDOW as SCREEN-STATE reports it: geometry and disposition, plus focus."
  (append (replay-window-row window)
          (list :focused (and (eq window (focused-window)) t)
                :output (let ((output (output-of-window window)))
                          (and output (c:output-name output))))))

(defun screen-surface-row (overlay)
  "OVERLAY as SCREEN-STATE reports it: rectangle and the text it shows."
  (let* ((shown (and (overlay-visible-p overlay)
                     (or (overlay-committed overlay) (overlay-canvas overlay))))
         (rect (overlay-rect overlay))
         (output (overlay-output overlay)))
    (list :kind (overlay-kind overlay)
          :name (overlay-name overlay)
          :output (and output (c:output-name output))
          :visible (and (overlay-visible-p overlay) t)
          :rect (serialize-rect rect)
          :ops (if shown (length (canvas-ops shown)) 0)
          :lines (if shown (canvas-text-lines shown) '()))))

(defun screen-surface-rank (kind)
  "Where KIND sits in a stable report order; the echo area always last."
  (let ((position (position kind '(:cursor :map :preview :peek :help))))
    (cond (position position)
          ((eq kind :echo) 90)
          (t 50))))

(defun screen-surface-less-p (a b)
  "Report order: by kind, then output name, so two states compare as text."
  (let ((ra (screen-surface-rank (overlay-kind a)))
        (rb (screen-surface-rank (overlay-kind b))))
    (if (/= ra rb)
        (< ra rb)
        (let ((na (string-downcase (symbol-name (overlay-kind a))))
              (nb (string-downcase (symbol-name (overlay-kind b)))))
          (if (string/= na nb)
              (string< na nb)
              (string< (or (c:output-name (overlay-output a)) "")
                       (or (c:output-name (overlay-output b)) "")))))))

(defun screen-state ()
  "What the window manager can say about the visible session, as one plist.

A TEXT SNAPSHOT, NOT A SCREENSHOT.  Everything here is the program's own
knowledge: the model's outputs, cursor and windows, and (from the canvas op
log) the text and paint its own surfaces hold.  No image, no compositor
readback, no person in the loop.

    (:version 1
     :policy \"LATTICE-POLICY\"
     :cursor (0 (4 . 4))
     :outputs ((:name \"WL-1\" :rect (:x 0 :y 0 :w 1280 :h 720)
                :scale 1 :workspace 0))
     :windows ((:app-id \"foot\" :title \"...\" :rect (:x .. :y ..)
                :floating nil :fullscreen nil :minimized nil
                :focused t :output \"WL-1\"))
     :surfaces ((:kind :echo :name \"echo\" :output \"WL-1\" :visible t
                 :rect (:x .. :y .. :w 1280 :h 26) :ops 9
                 :lines (\"workspace 1/1 | foot | 1 window | ...\")))
     :paint-faults ())

Over the control socket the printer clamps length, so ask for the whole form:
    ./latticewm --eval '(let ((*print-length* nil) (*print-level* nil)) (screen-state))'"
  (list :version 1
        :policy (replay-policy-name)
        :cursor (and *world* (copy-list (c:world-cursor *world*)))
        :outputs (mapcar (lambda (output)
                           (list :name (c:output-name output)
                                 :rect (serialize-rect (c:output-rect output))
                                 :scale (or (c:output-scale output) 1)
                                 :workspace (c:prop output :workspace)))
                         (all-outputs))
        :windows (sort (mapcar #'screen-window-row (all-windows))
                       #'replay-row-less-p)
        :surfaces (mapcar #'screen-surface-row
                          (sort (copy-list (all-overlays))
                                #'screen-surface-less-p))
        :paint-faults (mapcar (lambda (fault)
                                (list :overlay (car fault)
                                      :rects (mapcar #'serialize-rect
                                                     (cdr fault))))
                              *paint-faults*)))

;;; ----------------------------------------------------------- the ASCII grid

(defun %grid-box (grid cols rows ox oy cell-w cell-h rect label focused)
  "Draw RECT on GRID as a labelled box, clipped to COLS x ROWS."
  (let* ((c0 (floor (- (c:rect-x rect) ox) cell-w))
         (r0 (floor (- (c:rect-y rect) oy) cell-h))
         (c1 (1- (ceiling (- (c:rect-right rect) ox) cell-w)))
         (r1 (1- (ceiling (- (c:rect-bottom rect) oy) cell-h)))
         (c0 (max 0 (min (1- cols) c0)))
         (r0 (max 0 (min (1- rows) r0)))
         (c1 (max 0 (min (1- cols) c1)))
         (r1 (max 0 (min (1- rows) r1)))
         (corner (if focused #\* #\+)))
    (labels ((put (r c ch)
               (when (and (<= 0 r) (< r rows) (<= 0 c) (< c cols))
                 (setf (aref grid r c) ch))))
      (when (and (>= (- c1 c0) 1) (>= (- r1 r0) 1))
        (loop for c from c0 to c1
              do (put r0 c #\-) (put r1 c #\-))
        (loop for r from r0 to r1
              do (put r c0 #\|) (put r c1 #\|))
        (put r0 c0 corner) (put r0 c1 corner)
        (put r1 c0 corner) (put r1 c1 corner)
        (let* ((inner (max 0 (- (- c1 c0) 1)))
               (text (if (<= (length label) inner)
                         label
                         (subseq label 0 (max 0 inner)))))
          (loop for i from 0 below (length text)
                do (put r0 (1+ c0) (char text i)))))
      (unless (and (>= (- c1 c0) 1) (>= (- r1 r0) 1))
        (loop for r from r0 to r1
              do (loop for c from c0 to c1
                       do (put r c #\#)))))))

(defun %grid-fill (grid cols rows c0 r0 c1 r1 ch)
  "Fill a cell rectangle of GRID with CH, clipped."
  (loop for r from (max 0 r0) to (min (1- rows) r1)
        do (loop for c from (max 0 c0) to (min (1- cols) c1)
                 do (setf (aref grid r c) ch))))

(defun %grid-overlay (grid cols rows output overlay cell-w cell-h)
  "Draw OVERLAY's current buffer onto GRID at its placed position."
  (let* ((canvas (or (overlay-committed overlay) (overlay-canvas overlay)))
         (area (c:output-rect output))
         (ov-rect (overlay-rect overlay))
         (ox (c:rect-x area))
         (oy (c:rect-y area)))
    (when canvas
      (dolist (op (reverse (canvas-ops canvas)))
        (let* ((ax (+ (c:rect-x ov-rect) (canvas-op-x op)))
               (ay (+ (c:rect-y ov-rect) (canvas-op-y op)))
               (c0 (floor (- ax ox) cell-w))
               (r0 (floor (- ay oy) cell-h))
               (c1 (1- (ceiling (- (+ ax (canvas-op-w op)) ox) cell-w)))
               (r1 (1- (ceiling (- (+ ay (canvas-op-h op)) oy) cell-h))))
          (ecase (canvas-op-kind op)
            (:text
             (let* ((stride (if (plusp (canvas-op-cell-w op))
                                (max 1 (round (canvas-op-cell-w op) cell-w))
                                1))
                    (text (canvas-op-text op)))
               (loop for i from 0 below (length text)
                     for ch = (char text i)
                     do (let ((c (+ c0 (* i stride)))
                              (r r0))
                          (when (and (<= 0 r) (< r rows)
                                     (<= 0 c) (< c cols))
                            (setf (aref grid r c) ch))))))
            (:fill
             (cond ((and (<= (canvas-op-w op) 4) (> (canvas-op-h op) 4))
                    ;; a vertical stroke: canvas-rect's sides, a caret
                    (loop for r from r0 to r1
                          do (when (and (<= 0 r) (< r rows) (<= 0 c0) (< c0 cols))
                               (setf (aref grid r c0) #\|))))
                   ((and (<= (canvas-op-h op) 4) (> (canvas-op-w op) 4))
                    (loop for c from c0 to c1
                          do (when (and (<= 0 r0) (< r0 rows) (<= 0 c) (< c cols))
                               (setf (aref grid r0 c) #\-))))
                   (t (%grid-fill grid cols rows c0 r0 c1 r1 #\Space))))
            (:blit
             (%grid-fill grid cols rows c0 r0 c1 r1 #\#))))))))

(defun screen-text (&optional output)
  "One output as ASCII lines: windows as labelled boxes, overlays drawn over them.

A COARSE VIEW ON PURPOSE.  One character per font cell, the window manager's
own surfaces drawn where they sit with their text at its own coordinates and
their fills blanking what is under them.  It is what a person would read off
the screen if the screen were a terminal, printable with `dolist' and
comparable with `equal' between two steps of a session.

Client content is not drawn — the window manager cannot see it — so a window is
its border and its title.  Overlays are our own buffers and are exact to the
cell for the shipped font."
  (let ((output (or output (current-output) (first (all-outputs)))))
    (if (null output)
        (list "(no output)")
        (let* ((area (c:output-rect output))
               (ox (c:rect-x area))
               (oy (c:rect-y area))
               (cell-w (max 1 (text-width "m")))
               (cell-h (max 1 (text-height)))
               (cols (max 1 (floor (c:rect-w area) cell-w)))
               (rows (max 1 (floor (c:rect-h area) cell-h)))
               (grid (make-array (list rows cols) :initial-element #\Space))
               (focused (focused-window))
               (header (format nil "policy=~a output=~a ~dx~d scale=~d ~
                                    workspace=~@[~a~] cursor=~s windows=~d surfaces=~d"
                               (replay-policy-name)
                               (or (c:output-name output) "?")
                               (c:rect-w area) (c:rect-h area)
                               (or (c:output-scale output) 1)
                               (c:prop output :workspace)
                               (and *world* (copy-list (c:world-cursor *world*)))
                               (count-if (lambda (window)
                                           (eq output (output-of-window window)))
                                         (all-windows))
                               (count-if #'overlay-visible-p (all-overlays)))))
          (dolist (window (all-windows))
            (let ((rect (c:window-rect window)))
              (when (and rect (not (c:rect-empty-p rect))
                         (eq output (output-of-window window)))
                (let ((label (format nil "~a ~a"
                                     (or (c:window-app-id window) "?")
                                     (or (c:window-title window) ""))))
                  (%grid-box grid cols rows ox oy cell-w cell-h rect
                             (string-right-trim " " label)
                             (eq window focused))))))
          (dolist (overlay (sort (remove-if-not #'overlay-visible-p
                                                 (all-overlays))
                                 #'screen-surface-less-p))
            (when (eq output (overlay-output overlay))
              (%grid-overlay grid cols rows output overlay cell-w cell-h)))
          (cons header
                (loop for r from 0 below rows
                      collect (string-right-trim
                               " "
                               (coerce (loop for cc from 0 below cols
                                             collect (aref grid r cc))
                                       'string))))))))

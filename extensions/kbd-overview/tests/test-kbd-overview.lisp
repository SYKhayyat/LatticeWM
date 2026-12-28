;;;; tests/test-kbd-overview.lisp --- The keyboard is the overview.

(defpackage #:kbd-overview/tests
  (:use #:cl #:fiveam)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime)
                    (#:t* #:latticewm/tests)
                    (#:ko #:kbd-overview))
  (:export #:run-all))

(in-package #:kbd-overview/tests)

(def-suite kbd-overview :description "Zoom out to a keyboard of windows.")
(in-suite kbd-overview)

(t*:register-extension-suite "KBD-OVERVIEW/TESTS" "KBD-OVERVIEW")

(defun run-all ()
  "Run the KBD-OVERVIEW suite (called through RUN-ALL's registry walk)."
  (let ((results (run 'kbd-overview)))
    (explain! results)
    (values (results-status results) (length results))))

(defun make-window (app-id)
  (make-instance 'c:window :app-id app-id
                           :identifier (symbol-name (gensym))))

(defmacro with-overview (&body body)
  `(let ((ko::*enabled* t)
         (ko::*active* nil)
         (ko::*letter-layout* "asdfghjklqwertyuiopzxcvbnm")
         (ko::*windows-function* nil)
         (ko::*marked* '())
         (ko::*saved-workspaces* '())
         (ko::*assignments* '())
         (ko::*entry-index* 0)
         (p:*pending-keymap* nil)
         (r:*world* (c:make-world))
         (p:*policy* (make-instance 'p:conventional-policy)))
     ,@body))

(defun ensure-workspace-slot (stack index)
  (loop while (<= (c:container-count stack) index)
        do (c:insert-child stack (c:container-count stack) (c:make-leaf))))

(defun put-window-at (index window)
  "Put WINDOW into workspace INDEX as its whole content."
  (let ((stack (c:world-workspaces r:*world*)))
    (ensure-workspace-slot stack index)
    (c:remove-child stack index)
    (c:insert-child stack index (c:make-leaf window))))

;;; ================================================================ tests

(test assign-letters-deals-home-row-first
  "The first window gets A -- home row, strongest finger -- then S, then D.
The order IS the policy."
  (let* ((windows (list (make-window "w1") (make-window "w2")
                        (make-window "w3")))
         (assignments (ko::assign-letters windows)))
    (is (= 3 (length assignments)))
    (is (equal "a" (car (first assignments))))
    (is (equal "s" (car (second assignments))))
    (is (equal "d" (car (third assignments))))))

(test rows-of-layout-cuts-three-qwerty-rows
  "The physical geometry: three rows of ten, nine and seven, with the home
row starting at A -- the shape of the thing your fingers know."
  (let ((rows (ko::rows-of-layout)))
    (is (= 3 (length rows)))
    (is (= 10 (length (first rows))))
    (is (= 9 (length (second rows))))
    (is (= 7 (length (third rows))))
    (is (equal #\a (elt (second rows) 0)) "the second row starts at A")))

(test build-keyboard-tree-holds-every-window
  "Twelve assigned windows produce twelve panes arranged as rows -- and no
keyboard-shaped graveyard of empty panes for letters nobody needed."
  (let* ((windows (loop repeat 12 collect (make-window "app")))
         (tree (ko::build-keyboard-tree (ko::assign-letters windows))))
    (is (= 12 (length (c:node-leaves tree))))
    (is (= 12 (length (c:node-windows tree))))))

(test enter-gathers-all-windows-onto-the-entry-workspace
  "Zooming out pulls every tiled window onto the workspace you started on,
arranged under letters -- including windows from other workspaces, because
GO has to be able to reach them."
  (with-overview
    (let ((w1 (make-window "editor"))
          (w2 (make-window "mail")))
      ;; Two windows on two different workspaces; entry is ws zero.
      (put-window-at 1 w1)
      (put-window-at 2 w2)
      (setf ko::*windows-function* (lambda () (list w2 w1)))
      (ko:enter-overview)
      ;; Both windows are now panes on the ENTRY workspace.
      (is (= 2 (length (c:node-windows (c:child-at
                                        (c:world-workspaces r:*world*) 0)))))
      ;; Their home workspaces were swapped out -- empty for the moment.
      (is (= 0 (length (c:node-windows (c:child-at
                                        (c:world-workspaces r:*world*) 1)))))
      (is (= 0 (length (c:node-windows (c:child-at
                                        (c:world-workspaces r:*world*) 2)))))
      (is (= 3 (length ko::*saved-workspaces*)) "all three originals saved")
      (is-true (ko:active-p))
      ;; And the letters are dealt.
      (is (= 2 (length (ko:assignments)))))))

(test exit-restores-the-exact-prior-trees
  "Snap-back swaps the ORIGINAL nodes back by reference: every window ends
on its own workspace again, and the entry workspace is as empty as it was."
  (with-overview
    (let ((w1 (make-window "editor")))
      (put-window-at 1 w1)
      (setf ko::*windows-function* (lambda () (list w1)))
      ;; Sanity: the window really did move to the entry workspace...
      (ko:enter-overview)
      (is (member w1 (c:node-windows (c:child-at
                                      (c:world-workspaces r:*world*) 0))))
      ;; ...and snap-back puts it home again.
      (ko:exit-overview)
      (is (= 1 (length (c:node-windows (c:child-at
                                        (c:world-workspaces r:*world*) 1)))))
      (is (= 0 (length (c:node-windows (c:child-at
                                        (c:world-workspaces r:*world*) 0)))))
      (is-false (ko:active-p)))))

(test toggle-arms-and-disarms-the-mode
  "TOGGLE enters, building and arming the letter keymap; the second call
exits.  The armed map binds each letter to a closure -- which is what makes
per-window GO work without any new input plumbing."
  (with-overview
    (let ((w1 (make-window "editor")))
      (put-window-at 1 w1)
      (setf ko::*windows-function* (lambda () (list w1)))
      ;; Enter.
      (is-true (ko:toggle-kbd-overview))
      (is-true (ko:active-p))
      (is-true p:*pending-keymap* "the overview keymap is armed")
      (is-true (functionp (r:lookup-key p:*pending-keymap* (r:kbd "a"))))
      ;; Toggle again: exit.
      (is-false (ko:toggle-kbd-overview))
      (is-false (ko:active-p)))))

(test twenty-seven-windows-the-extras-wait-at-home
  "More windows than letters: the first twenty-six take the keyboard and
the rest simply stay home -- their workspaces are untouched by the
rearrangement, because a window without a letter was never moved.  Nothing
vanishes; something waits for the next zoom."
  (with-overview
    (let ((windows (loop repeat 14 collect (make-window "left")))
          (windows2 (loop repeat 14 collect (make-window "right"))))
      ;; 28 windows across two workspaces: 14 and 14, each workspace a
      ;; horizontal split of its own leaves.
      (let ((stack (c:world-workspaces r:*world*)))
        (loop while (< (c:container-count stack) 3)
              do (c:insert-child stack
                                 (c:container-count stack)
                                 (c:make-leaf)))
        (c:remove-child stack 1)
        (c:insert-child stack 1
                        (c:make-split :horizontal
                                      (mapcar #'c:make-leaf windows)
                                      nil))
        (c:remove-child stack 2)
        (c:insert-child stack 2
                        (c:make-split :horizontal
                                      (mapcar #'c:make-leaf windows2)
                                      nil)))
      (setf ko::*windows-function*
            (lambda () (append windows windows2)))
      (ko:enter-overview)
      ;; The keyboard holds exactly 26 panes -- every letter dealt.
      (is (= 26 (length (c:node-leaves
                         (c:child-at (c:world-workspaces r:*world*) 0)))))
      (is (= 26 (length (ko:assignments))))
      ;; Snap back: all 28 come home.
      (ko:exit-overview)
      (is (= 14 (length (c:node-windows (c:child-at
                                         (c:world-workspaces r:*world*) 1)))))
      (is (= 14 (length (c:node-windows (c:child-at
                                         (c:world-workspaces r:*world*) 2))))))))

(test repeated-zoom-cycles-are-stable
  "Ten zoom-out/snap-back cycles in a row leave the world exactly as it
started -- the mode must be a round trip, not a ratchet."
  (with-overview
    (let ((w1 (make-window "editor"))
          (stack (c:world-workspaces r:*world*)))
      (put-window-at 1 w1)
      (setf ko::*windows-function* (lambda () (list w1)))
      (dotimes (i 10)
        (ko:enter-overview)
        (is (= 1 (length (c:node-windows (c:child-at stack 0))))
            "cycle ~d: window on the keyboard" i)
        (ko:exit-overview)
        (is (= 1 (length (c:node-windows (c:child-at stack 1))))
            "cycle ~d: window home again" i))
      (is (= 2 (c:container-count stack)) "workspace count never drifted")
      (is-false ko::*saved-workspaces* "no saved trees leaked"))))

(test marking-then-cancelling-moves-nothing
  "Mark three windows, then cancel: marks are forgotten and the snap-back
is the same perfect no-op it always is."
  (with-overview
    (let ((w1 (make-window "one"))
          (w2 (make-window "two"))
          (w3 (make-window "three")))
      (put-window-at 1 w1)
      (setf ko::*windows-function* (lambda () (list w3 w2 w1)))
      (ko:enter-overview)
      (ko::toggle-marked w1)
      (ko::toggle-marked w2)
      (ko::toggle-marked w3)
      (is (= 3 (length ko::*marked*)) "three marked")
      (ko:exit-overview)              ; the ESC path, minus the submap
      (is (= 0 (length ko::*marked*)) "marks forgotten on exit")
      ;; And every window is back where it started.
      (is (member w1 (c:node-windows
                      (c:child-at (c:world-workspaces r:*world*) 1))))
      (is-false (member w2 (c:node-windows
                            (c:child-at (c:world-workspaces r:*world*) 1)))))))

(test enable-installs-and-disable-removes-the-badge-painter
  "DRAW-BADGES is attached to :DRAW-OVERLAYS by ENABLE and detached by
DISABLE, so entering the overview actually draws the promised letter
badges instead of defining a painter nothing calls (#329)."
  (let ((ko::*enabled* nil)
        (ko::*active* nil)
        (p:*hooks* (make-hash-table :test #'eq)))
    (ko:enable)
    (is-true (member 'ko::draw-badges (gethash :draw-overlays p:*hooks*))
             "ENABLE installs the badge painter on the overlay hook")
    (ko:disable)
    (is-false (member 'ko::draw-badges (gethash :draw-overlays p:*hooks*))
              "DISABLE removes it again")))

(test enable-disable-round-trip-and-double-enable
  "Loading kbd-overview is invisible until ENABLE: the toggle refuses while
disabled, DISABLE snaps back if active, and enabling twice is safe."
  (let ((ko::*enabled* nil)
        (ko::*active* nil)
        (ko::*saved-workspaces* '())
        (p:*pending-keymap* nil)
        (r:*world* (c:make-world))
        (p:*policy* (make-instance 'p:conventional-policy)))
    (is-false (ko:enabled-p))
    (is-false (ko:toggle-kbd-overview) "disabled: the toggle refuses")
    (ko:enable)
    (ko:enable)
    (is-true (ko:enabled-p))
    (ko:disable)
    (is-false (ko:enabled-p))
    (ko:enable)
    (is-true (ko:enabled-p) "enabling a second time after disable works")
    (ko:disable)))

;;; ------------------------------------------------- readable badge colours
;;;
;;; #233.  The badge colours were passed as 0-255 channels to R:ARGB, which
;;; takes floats in [0,1] and clamps every component to 1.0.  Fill and letter
;;; both packed to opaque white, so every badge was a blank white rectangle.

(defun canvas-pixel (canvas x y)
  "The device pixel at (X, Y) of CANVAS, as a 32-bit word."
  (sb-sys:sap-ref-32 (r::canvas-data canvas)
                     (* 4 (+ (* y (r::canvas-width canvas)) x))))

(test badges-are-a-light-box-with-a-dark-readable-letter
  "A badge is a light box with a visibly darker letter in it."
  (with-overview
    (let* ((w 80) (h 48)
           (vector (make-array (* 4 w h) :element-type '(unsigned-byte 8)
                                           :initial-element 0)))
      (sb-sys:with-pinned-objects (vector)
        (let ((canvas (r::%make-canvas
                       :width w :height h :scale 1 :stride (* 4 w)
                       :size (length vector)
                       :data (sb-sys:vector-sap vector))))
          (ko::draw-badge canvas 0 0 "a")
          (is (= ko::*badge-fill* (canvas-pixel canvas 1 1))
              "the box is painted in the light fill colour")
          (is (not (= ko::*badge-fill* ko::*badge-ink*))
              "the letter colour differs from the fill")
          (is (< (ldb (byte 8 16) ko::*badge-ink*) 128)
              "the letter colour is dark, not white-on-white")
          (is (loop for py below h
                    thereis (loop for px below w
                                  thereis (= ko::*badge-ink*
                                             (canvas-pixel canvas px py))))
              "the letter was actually inked in that colour on the box"))))))

(test shift-letter-marks-the-window-and-keeps-the-overview-armed
  "Issue #305: a captured Shift+letter arrives as the unshifted keysym with
:shift set.  The PULL binding must match that, not an uppercase keysym."
  (with-overview
    (let ((w1 (make-window "editor")))
      (put-window-at 1 w1)
      (setf ko::*windows-function* (lambda () (list w1)))
      (ko:enter-overview)
      (setf p:*pending-keymap* (ko:overview-keymap))
      (let ((p:*keys-suspended* nil)
            (p:*help-visible* nil)
            (r::*prompt* nil))
        (r::handle-captured-key (char-code #\a) '(:shift))
        (is (= 1 (length ko::*marked*))
            "Shift+A marked the window assigned A")
        (is (eq w1 (first ko::*marked*)))
        (is-true p:*pending-keymap*
                 "and the overview stays armed for the next pick")))))

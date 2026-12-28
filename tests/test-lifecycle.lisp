;;;; tests/test-lifecycle.lisp --- Spawning, closing, floating, minimizing.

(in-package #:latticewm/tests)
(in-suite lifecycle)

(defun fresh-world ()
  "A world in its shipped starting shape: one workspace, one empty pane."
  (c:make-world))

;;; Two policies an extension author might really write, defined here rather
;;; than installed onto CONVENTIONAL-POLICY by a test that then puts the
;;; shipped method back.  A test that restores by re-DEFMETHODing a hand-copied
;;; body leaves a frozen duplicate of the shipped algorithm on a *more specific*
;;; class for the rest of the image, and every later test dispatches through it
;;; -- which is the exact mistake FINDINGS.org core edit 3 exists to prevent.
;;; A subclass costs one line and cannot do that.

(defclass floats-below-policy (p:conventional-policy) ()
  (:documentation "Floats render underneath the tiled windows."))

(defmethod p:render-order ((policy floats-below-policy) placements)
  (stable-sort (copy-list placements) #'<
               :key (lambda (placement)
                      (let ((node (first placement)))
                        (if (and (typep node 'c:leaf)
                                 (c:leaf-window node)
                                 (c:window-floating-p (c:leaf-window node)))
                            0
                            1)))))

(defclass sloppy-focus-policy (p:conventional-policy) ()
  (:documentation
   "Keyboard focus stays on the last window rather than clearing over an empty
pane -- what most tiling window managers do, and what D18 deliberately does
not.  It is the obvious thing somebody will want back."))

(defmethod p:focus-target ((policy sloppy-focus-policy) world)
  (or (call-next-method) (c:prop world :last-focused)))

(test a-fresh-world-is-one-empty-pane
  (let ((world (fresh-world)))
    (is (equal '(:stack 0 (:leaf nil)) (shape (c:world-root world))))
    (is (equal '(0) (c:world-cursor world)))
    (is (null (c:world-focus-window world)))))

(test first-window-fills-the-empty-pane
  ;; An empty pane exists because the user made a place for something.  Putting
  ;; the next thing there is the only reading that respects the gesture.
  (let ((world (fresh-world)) (pol (policy)))
    (p:on-window-open pol world (win "emacs"))
    (is (equal '(:stack 0 (:leaf "emacs")) (shape (c:world-root world))))
    (is (equal "emacs" (c:window-app-id (c:world-focus-window world))))))

(test second-window-splits-the-focused-pane
  (let ((world (fresh-world)) (pol (policy)))
    (p:on-window-open pol world (win "emacs"))
    (p:on-window-open pol world (win "term"))
    (is (equal '(:stack 0 (:h (:leaf "emacs") (:leaf "term")))
               (shape (c:world-root world))))
    (is (equal "term" (c:window-app-id (c:world-focus-window world)))
        "and focus followed the new window")))

(test three-windows-stay-one-split
  (let ((world (fresh-world)) (pol (policy))
        (p:*split-axis* :horizontal))
    (dolist (app '("a" "b" "c"))
      (p:on-window-open pol world (win app)))
    (is (equal '(:stack 0 (:h (:leaf "a") (:leaf "b") (:leaf "c")))
               (shape (c:world-root world)))
        "n-ary splits keep three side-by-side windows flat")))

(test split-axis-longer-alternates
  (let ((world (fresh-world)) (pol (policy)))
    ;; A wide output makes the first cut horizontal and the second vertical.
    (push (make-instance 'c:output :rect (c:make-rect 0 0 1000 500))
          (c:world-outputs world))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (is (eq :horizontal
            (c:split-axis (c:resolve-path (c:world-root world) '(0)))))))

(test focus-new-windows-can-be-turned-off
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-new-windows* nil))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (is (equal "a" (c:window-app-id (c:world-focus-window world))))))

(test dialogs-float-and-are-not-tiled
  (let* ((world (fresh-world)) (pol (policy))
         (parent (win "gimp"))
         (dialog (win "gimp")))
    (setf (c:window-parent-window dialog) parent)
    (p:on-window-open pol world parent)
    (is (null (p:on-window-open pol world dialog))
        "a floated window returns no tiled path")
    (is-true (c:window-floating-p dialog))
    (is (equal '(:stack 0 (:leaf "gimp")) (shape (c:world-root world)))
        "and never entered the tree")))

(test a-fixed-size-window-floats
  (let ((world (fresh-world)) (pol (policy)) (w (win "splash")))
    (setf (c:window-min-width w) 400 (c:window-max-width w) 400
          (c:window-min-height w) 300 (c:window-max-height w) 300)
    (is-true (p:should-float-p pol w))
    (p:on-window-open pol world w)
    (is-true (c:window-floating-p w))))

(test floating-can-be-turned-off-wholesale
  (let ((pol (policy)) (p:*float-dialogs* nil)
        (dialog (win "gimp")))
    (setf (c:window-parent-window dialog) (win "gimp"))
    (is-false (p:should-float-p pol dialog))))

(test closing-collapses-and-the-sibling-grows
  (let ((world (fresh-world)) (pol (policy)) (a (win "a")))
    (p:on-window-open pol world a)
    (p:on-window-open pol world (win "b"))
    (let ((path (c:node-path-to (c:world-root world)
                                (c:leaf-holding (c:world-root world) a))))
      (p:on-window-close pol world a path))
    (is (equal '(:stack 0 (:leaf "b")) (shape (c:world-root world))))
    (is (equal "b" (c:window-app-id (c:world-focus-window world))))))

(test closing-the-last-window-leaves-an-empty-pane-not-a-hole
  (let ((world (fresh-world)) (pol (policy)) (a (win "a")))
    (p:on-window-open pol world a)
    (p:on-window-close pol world a '(0))
    (is (equal '(:stack 0 (:leaf nil)) (shape (c:world-root world)))
        "the workspace survives as a place you can spawn into")
    (is (equal '(0) (c:world-cursor world)))))

(test emptying-a-multi-pane-workspace-keeps-the-workspace-in-the-stack
  ;; #115.  The workspace whose child is a leaf took the right path already; one
  ;; holding a split went through the split, the split simplified to nothing,
  ;; and the workspace was removed from the stack -- taking every later index
  ;; with it.  D19 is about the workspace, not about how deep its contents are.
  (let* ((a (win "a")) (b (win "b"))
         (workspace (c:make-split :horizontal
                                  (list (c:make-leaf a) (c:make-leaf b))))
         (other (win "z"))
         (root (c:make-stack (list workspace (c:make-leaf other)) 0))
         (world (c:make-world :root root))
         (pol (policy)))
    (let ((r:*world* world))
      (p:on-window-close pol world a
                         (c:node-path-to root (c:leaf-holding root a)))
      (p:on-window-close pol world b
                         (c:node-path-to (c:world-root world)
                                         (c:leaf-holding (c:world-root world) b)))
      (is (equal '(:stack 0 (:leaf nil) (:leaf "z"))
                 (shape (c:world-root world)))
          "the emptied workspace is still workspace 0, and z is still workspace 1")
      (is (= 2 (c:container-count (c:world-workspaces world))))
      (is (equal '(0) (c:workspace-path world))))))

(test minimizing-the-last-window-keeps-its-workspace-and-its-home
  ;; Same edge, on the minimize path, and RESTORE must still find the slot: the
  ;; pane was emptied rather than removed, so the window's remembered place
  ;; survives the trip to the scratchpad.
  (let* ((a (win "a"))
         (other (win "z"))
         (root (c:make-stack (list (c:make-leaf a) (c:make-leaf other)) 0))
         (world (c:make-world :root root))
         (pol (policy)))
    (let ((r:*world* world))
      (p:on-minimize pol world a)
      (is (equal '(:stack 0 (:leaf nil) (:leaf "z"))
                 (shape (c:world-root world)))
          "the workspace survives empty")
      (is (equal '(0) (c:window-home-path a)))
      (p:on-restore pol world a)
      (is (equal '(:stack 0 (:leaf "a") (:leaf "z"))
                 (shape (c:world-root world)))
          "and restore lands back in workspace 0"))))

(test focus-after-close-stays-put-by-default
  ;; The governing property: nothing moves the viewport except the user.
  (let ((world (fresh-world)) (pol (policy)))
    (dolist (app '("a" "b" "c"))
      (p:on-window-open pol world (win app)))
    (let* ((root (c:world-root world))
           (b (c:leaf-window (c:resolve-path root '(0 1)))))
      (p:on-window-close pol world b '(0 1))
      (is (equal "c" (c:window-app-id (c:world-focus-window world)))
          "landed on the pane that took the closed one's place"))))

(test focus-after-close-mru-is-one-option-away
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-after-close* :mru))
    (dolist (app '("a" "b" "c"))
      (p:on-window-open pol world (win app)))
    ;; Visit "a" so it is the most recent survivor, then come back and close "c".
    (p:jump-cursor pol world '(0 0))
    (p:jump-cursor pol world '(0 2))
    (let ((c-window (c:leaf-window (c:resolve-path (c:world-root world) '(0 2)))))
      (p:on-window-close pol world c-window '(0 2))
      (is (equal "a" (c:window-app-id (c:world-focus-window world)))))))

(test closing-a-window-on-another-workspace-leaves-the-cursor-alone
  "#319: a background window closing on a workspace whose whole content is
that window must not drag the cursor onto that hidden, now-empty leaf."
  (let* ((a (win "a"))
         (cwin (win "c"))
         (b (win "b"))
         (ws0 (c:make-split :horizontal (list (c:make-leaf a)
                                              (c:make-leaf cwin))))
         (ws1 (c:make-leaf b))
         (root (c:make-stack (list ws0 ws1) 0))
         (world (c:make-world :root root))
         (pol (policy))
         (p:*focus-after-close* :stay)
         (p:*seat* nil))
    (setf (c:world-cursor world) '(0 0)
          (c:window-live-p b) nil)
    (p:on-window-close pol world b '(1))
    (is (equal '(0 0) (c:world-cursor world))
        "the cursor stays on the focused window")
    (is (eq a (c:world-focus-window world))
        "and the keyboard stays with it")
    (is (eql 0 (c:container-selection (c:world-workspaces world)))
        "the workspace selection is untouched")
    (is (= 2 (c:container-count (c:world-workspaces world)))
        "workspace 1 survives")
    (is (null (c:leaf-window (c:child-at (c:world-workspaces world) 1)))
        "as an empty pane at its old index")))

(test mru-close-shows-the-workspace-it-focuses
  "#320: closing the focused window under *focus-after-close* :mru may pick
a window on another workspace, but the screen and the stack selection must
follow the cursor so the focused window is on a workspace an output displays."
  (let* ((a (win "a"))
         (b (win "b"))
         (stack (c:make-stack (list (c:make-leaf a) (c:make-leaf b)) 0))
         (world (c:make-world :root stack))
         (output (make-instance 'c:output :name "one"
                                :rect (c:make-rect 0 0 1000 800)))
         (pol (policy))
         (r:*world* world)
         (p:*policy* pol)
         (p:*seat* nil)
         (p:*focus-after-close* :mru)
         (p:*hooks* (make-hash-table :test #'eq))
         (p:*echo-message* nil)
         (p:*log-level* nil)
         (r:*server* (make-instance 'r::server)))
    (setf (c:world-outputs world) (list output)
          (c:prop output :workspace) 0
          (c:world-cursor world) '(0))
    ;; Focus B on workspace 1, then show workspace 0 and focus A, so the
    ;; focus history is A then B.
    (p:jump-cursor pol world '(1))
    (setf (c:container-selection stack) 0)
    (p:jump-cursor pol world '(0))
    (r::detach-window a)
    (is (eql 1 (first (c:world-cursor world)))
        "the cursor went to the MRU window on workspace 1")
    (is (eq b (c:world-window-at world (c:world-cursor world)))
        "which really is B")
    (is (eql 1 (c:container-selection stack))
        "the workspace selection followed the cursor")
    (is (eql 1 (c:prop output :workspace))
        "and the screen followed it rather than showing a hidden workspace")
    (is (eq b (c:world-focus-window world))
        "so the keyboard focus is on a window an output displays")))

(test closing-a-background-sibling-does-not-apply-focus-after-close-next
  "#319: *focus-after-close* :next is about the focused window closing.  An
unfocused sibling closing must not move the cursor onto the next pane."
  (let* ((a (win "a"))
         (cwin (win "c"))
         (d (win "d"))
         (ws0 (c:make-split :horizontal (list (c:make-leaf a)
                                              (c:make-leaf cwin)
                                              (c:make-leaf d))))
         (root (c:make-stack (list ws0) 0))
         (world (c:make-world :root root))
         (pol (policy))
         (p:*focus-after-close* :next)
         (p:*seat* nil))
    (setf (c:world-cursor world) '(0 0)
          (c:window-live-p d) nil)
    (p:on-window-close pol world d '(0 2))
    (is (equal '(0 0) (c:world-cursor world))
        "the cursor stays on the pane that was focused")
    (is (eq a (c:world-focus-window world)))
    (is (equal '(:stack 0 (:h (:leaf "a") (:leaf "c")))
               (shape (c:world-root world)))
        "and the closed sibling is gone")))

(test minimize-takes-the-window-out-of-the-tree
  ;; The stated requirement, honoured literally: the remaining windows retile
  ;; without it.  Not "hide it somewhere".
  (let ((world (fresh-world)) (pol (policy)))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (let ((b (c:leaf-window (c:resolve-path (c:world-root world) '(0 1)))))
      (p:on-minimize pol world b)
      (is (equal '(:stack 0 (:leaf "a")) (shape (c:world-root world))))
      (is (equal (list b) (c:world-scratchpad world)))
      (is-true (c:window-minimized-p b))
      (is (equal '(0 1) (c:window-home-path b)) "it remembered where it was"))))

(test restore-returns-to-the-remembered-slot-when-it-survives
  (let ((world (fresh-world)) (pol (policy)))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    ;; Clear the pane rather than closing it, so the slot outlives the window.
    (let* ((root (c:world-root world))
           (leaf (c:resolve-path root '(0 1)))
           (b (c:leaf-window leaf)))
      (setf (c:window-home-path b) '(0 1)
            (c:leaf-window leaf) nil)
      (push b (c:world-scratchpad world))
      (p:on-restore pol world b)
      (is (equal '(:stack 0 (:h (:leaf "a") (:leaf "b")))
                 (shape (c:world-root world))))
      (is (null (c:world-scratchpad world))))))

(test restore-falls-back-to-the-cursor
  (let ((world (fresh-world)) (pol (policy)))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (let ((b (c:leaf-window (c:resolve-path (c:world-root world) '(0 1)))))
      (p:on-minimize pol world b)
      (p:on-restore pol world b)
      (is (= 2 (length (c:node-windows (c:world-root world)))))
      (is (equal "b" (c:window-app-id (c:world-focus-window world)))))))

(defclass ruled-policy (p:conventional-policy) ()
  (:documentation "A policy with a declarative window rule.  The escape hatch
for people who do not want to write methods — implemented, of course, as a
method."))

(defmethod p:window-rule-for ((pol ruled-policy) (w c:window))
  (when (equal (c:window-app-id w) "pinentry") (list :float t)))

(test window-rules-override-the-computed-guess
  (let ((world (fresh-world)) (pol (make-instance 'ruled-policy)))
    (p:on-window-open pol world (win "pinentry"))
    (is (equal '(:stack 0 (:leaf nil)) (shape (c:world-root world)))
        "the rule floated it, so the tree is untouched")))

;;; ------------------------------------------------------ the rules engine
;;;
;;; The table beyond exact/substring: ?/* patterns on app-id and title, the
;;; parent's app-id as a match dimension, and :priority ordering that leaves
;;; the pre-priority list order intact as the tie-break.

(test glob-prepare-pins-and-frees-the-ends
  (is (equal "*firefox-*" (p::prepare-glob "firefox-"))
      "no anchors: free at both ends, a plain substring match")
  (is (equal "firefox-" (p::prepare-glob "^firefox-$"))
      "both anchors pinned")
  (is (equal "firefox-*" (p::prepare-glob "^firefox-"))
      "a start anchor leaves the end free")
  (is (equal "*terminal" (p::prepare-glob "terminal$"))
      "an end anchor leaves the start free"))

(test glob-match-is-a-whole-string-match
  (is-true (p::glob-match-p "abc" "abc"))
  (is-false (p::glob-match-p "abc" "abcd"))
  (is-false (p::glob-match-p "abcd" "abc"))
  (is-false (p::glob-match-p "abc" "abx")))

(test glob-star-matches-any-run-including-none
  (is-true (p::glob-match-p "a*c" "abc"))
  (is-true (p::glob-match-p "a*c" "ac"))
  (is-true (p::glob-match-p "*abc*" "xyzabcdef"))
  (is-false (p::glob-match-p "a*c" "abx")))

(test glob-question-mark-matches-exactly-one-character
  (is-true (p::glob-match-p "g?mp" "gimp"))
  (is-false (p::glob-match-p "g?mp" "giimp"))
  (is-false (p::glob-match-p "g?mp" "gm")))

(test glob-matching-is-case-insensitive
  (is-true (p::glob-match-p (p::prepare-glob "^firefox-") "Firefox-Beta"))
  (is-true (p::glob-match-p (p::prepare-glob "*youtube*")
                            "Some YouTube video")))

(test glob-handles-many-stars-without-backtracking-blowup
  (is-true (p::glob-match-p "***a*a*a*a*a*a*a*a*"
                            (make-string 64 :initial-element #\a)))
  (is-false (p::glob-match-p "***a*a*a*a*a*a*a*a*b"
                             (make-string 64 :initial-element #\a))))

(test app-id-glob-matches-a-prefix
  (is-true (p:window-matches-rule-p (win "firefox-beta")
                                    '(:app-id-glob "^firefox-")))
  (is-true (p:window-matches-rule-p (win "firefox-beta")
                                    '(:app-id-glob "firefox-*")))
  (is-false (p:window-matches-rule-p (win "foofirefox-x")
                                     '(:app-id-glob "^firefox-"))
            "the anchor refuses a match that begins later in the string")
  (is-false (p:window-matches-rule-p (win "firefox")
                                     '(:app-id-glob "firefox-*"))))

(test title-glob-matches-a-substring
  (let ((w (win)))
    (setf (c:window-title w) "Some YouTube video")
    (is-true (p:window-matches-rule-p w '(:title-glob "*YouTube*")))))

(test title-glob-matches-a-suffix
  (let ((w (win)))
    (setf (c:window-title w) "email -- mutt")
    (is-true (p:window-matches-rule-p w '(:title-glob "mutt$")))
    (is-false (p:window-matches-rule-p w '(:title-glob "mail$")))))

(test parent-app-id-matches-the-parents-app
  (is-true (p:window-matches-rule-p
            (let ((dialog (win "gimp")))
              (setf (c:window-parent-window dialog) (win "gimp"))
              dialog)
            '(:parent-app-id "gimp")))
  (is-false (p:window-matches-rule-p (win "gimp")
                                     '(:parent-app-id "gimp"))
            "a window with no parent has no parent app-id to match"))

(test a-glob-rule-floats
  (let ((world (fresh-world)) (pol (policy)))
    (let ((p:*window-rules* '(((:app-id-glob "^firefox") :float t))))
      (p:on-window-open pol world (win "firefox-beta"))
      (is (equal '(:stack 0 (:leaf nil)) (shape (c:world-root world)))
          "the glob floated it, so the tree is untouched"))))

(test a-glob-rule-can-send-to-a-workspace
  (let ((world (fresh-world)) (pol (policy)))
    (let ((p:*window-rules* '(((:title-glob "*terminal*") :workspace 2))))
      (let ((w (win "foot")))
        (setf (c:window-title w) "user@host: LatticeWM — terminal")
        (p:on-window-open pol world w)
        ;; The stack's selection is 1, not 0: the new window takes the cursor
        ;; onto the workspace the rule sent it to, and the selection follows
        ;; the cursor (#214).
        (is (equal '(:stack 1 (:leaf nil) (:leaf "foot"))
                   (shape (c:world-root world)))
            "the terminal landed in workspace two")))))

(test a-float-rule-with-minimize-opens-hidden-on-the-scratchpad
  "#301: ON-WINDOW-OPEN returned NIL for a floating window before consulting
:minimize, so a dialog or :float t rule paired with :minimize appeared on
screen (and usually took the keyboard) instead of going to the scratchpad."
  (let* ((world (fresh-world))
         (pol (policy))
         (server (make-instance 'r::server))
         (window (win "popup"))
         (r:*world* world)
         (r:*server* server)
         (p:*policy* pol)
         (p:*seat* nil)
         (p:*focus-new-windows* t)
         (p:*window-rules* '(((:app-id "popup") :float t :minimize t)))
         (p:*echo-message* nil)
         (p:*log-level* nil)
         (r::*unplaced* (list window))
         (r::*placement-attempts* (make-hash-table :test #'eq)))
    (r::place-unplaced-windows)
    (is-true (c:window-floating-p window) "the rule floated it")
    (is-true (c:window-minimized-p window)
             "and the :minimize override still applied")
    (is (member window (c:world-scratchpad world)) "it is on the scratchpad")
    (is-true (c:float-of-window world window)
             "with a float record, so restoring it can bring it back")
    (is (null (c:world-focused-float world nil))
        "and it did not take the keyboard")
    (is (null (c:leaf-holding (c:world-root world) window))
        "it is not in the tiling tree")))

(test a-rule-workspace-switches-the-screen-with-the-keyboard
  "#302: ON-WINDOW-OPEN's JUMP-CURSOR moves the cursor to the rule's workspace
but does not change the output's :WORKSPACE, so the new window and the keyboard
focus sat on a workspace no screen displayed."
  (let* ((world (fresh-world))
         (output (make-instance 'c:output :name "one"
                                :rect (c:make-rect 0 0 1000 800)))
         (window (win "firefox"))
         (r:*world* world)
         (r:*server* (make-instance 'r::server))
         (p:*policy* (policy))
         (p:*seat* nil)
         (p:*focus-new-windows* t)
         (p:*window-rules* '(((:app-id "firefox") :workspace 2)))
         (p:*echo-message* nil)
         (p:*log-level* nil)
         (r::*unplaced* (list window))
         (r::*placement-attempts* (make-hash-table :test #'eq)))
    (setf (c:world-outputs world) (list output)
          (c:prop output :workspace) 0
          (c:world-cursor world) '(0 0))
    (r::place-unplaced-windows)
    (is (eql 1 (first (c:world-cursor world)))
        "the cursor followed the rule to workspace two")
    (is (= 1 (c:prop output :workspace))
        "and the screen switched with it rather than hiding the focus")
    (is (eq window (c:world-window-at world (c:world-cursor world)))
        "so the new window is both visible and focused")))

(test parent-app-id-rule-floats-dialogs-of-an-app
  (let* ((world (fresh-world)) (pol (policy))
         (parent (win "gimp"))
         (dialog (win "gimp")))
    (setf (c:window-parent-window dialog) parent)
    (let ((p:*window-rules* '(((:parent-app-id "gimp") :float t))))
      (p:on-window-open pol world parent)
      (p:on-window-open pol world dialog)
      (is-true (c:window-floating-p dialog)
               "the dialog floated")
      (is (equal '(:stack 0 (:leaf "gimp")) (shape (c:world-root world)))
          "and the parent tiled exactly as it would have"))))

(test priority-orders-rules-before-list-order
  (let ((pol (policy)))
    (let ((p:*window-rules*
           '(((:app-id "x") :float t)
             ((:app-id "x") :priority 10 :workspace 2)
             ((:app-id "x") :priority 5 :fullscreen t))))
      (is (equal '(:workspace 2) (p:window-rule-for pol (win "x")))
          "the highest priority wins, wherever it sits in the list"))))

(test equal-priorities-keep-list-order
  (let ((pol (policy)))
    (let ((p:*window-rules*
           '(((:app-id "x") :priority 1 :float t)
             ((:app-id "x") :priority 1 :fullscreen t))))
      (is (equal '(:float t) (p:window-rule-for pol (win "x")))
          "the earlier rule in the list wins the tie, and :priority never
          leaks into the returned overrides"))))

(test no-priority-rules-stay-in-list-order
  (let ((pol (policy)))
    (let ((p:*window-rules*
           '(((:app-id "x") :float t)
             ((:app-id "x") :fullscreen t))))
      (is (equal '(:float t) (p:window-rule-for pol (win "x")))
          "a list with no priorities reads exactly as it always has"))))

(test priority-lets-a-later-rule-beat-an-earlier-one
  (let ((world (fresh-world)) (pol (policy)))
    (let ((p:*window-rules*
           '(((:app-id "firefox") :float t)
             ((:app-id-glob "^firefox-") :priority 10 :workspace 2))))
      (p:on-window-open pol world (win "firefox-beta"))
      ;; Selection 1: the cursor followed the window into workspace two (#214).
      (is (equal '(:stack 1 (:leaf nil) (:leaf "firefox-beta"))
                 (shape (c:world-root world)))
          "the later, higher-priority glob rule placed it, not the float rule"))))

(test empty-pane-keys-only-fire-on-an-empty-pane
  (let ((world (fresh-world)) (pol (policy)))
    (is (equal "terminal" (p:key-unbound pol world #\t))
        "the cursor starts on an empty pane")
    (p:on-window-open pol world (win "emacs"))
    (is (null (p:key-unbound pol world #\t))
        "and an unbound key is simply unbound once something is there")))

(test spawn-mode-stack-makes-tabs
  (let ((world (fresh-world)) (pol (policy)) (p:*spawn-mode* :stack))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (is (equal '(:stack 0 (:stack 1 (:leaf "a") (:leaf "b")))
               (shape (c:world-root world))))))

(test spawn-mode-stack-grows-the-tab-bar-rather-than-nesting
  ;; Spawning :STACK onto a pane that is already a tab must add a tab to its
  ;; bar, not wrap it in a fresh stack -- a stack inside a stack.  The first
  ;; two windows make the tab bar (the root's alternatives are workspaces, so
  ;; that first stack is made in place); the third must join it.
  (let ((world (fresh-world)) (pol (policy)) (p:*spawn-mode* :stack))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (p:on-window-open pol world (win "c"))
    (is (equal '(:stack 0 (:stack 2 (:leaf "a") (:leaf "b") (:leaf "c")))
               (shape (c:world-root world)))
        "one tab bar of three, not a nest of stacks")))

(test spawn-mode-fill-first-finds-a-hole
  (let ((world (fresh-world)) (pol (policy)) (p:*spawn-mode* :fill-first))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    ;; Clear the first pane, then spawn: it should land in the hole.
    (setf (c:leaf-window (c:resolve-path (c:world-root world) '(0 0))) nil)
    (p:on-window-open pol world (win "c"))
    (is (equal '(:stack 0 (:h (:leaf "c") (:leaf "b")))
               (shape (c:world-root world))))))

;;; ------------------------------------------------------- targeted spawn

(defun two-pane-world ()
  "A world holding two panes side by side, cursor on the first."
  (let ((world (fresh-world)) (pol (policy)))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (setf (c:world-cursor world) '(0 0))
    (values world pol)))

(test target-here-routes-the-next-spawn-there-not-at-the-cursor
  (multiple-value-bind (world pol) (two-pane-world)
    (let ((r:*world* world))
      (r:target-here))
    ;; Walk away while the latch is armed: this is the whole point.
    (setf (c:world-cursor world) '(0 1))
    (p:on-window-open pol world (win "c"))
    (is (equal (list "a" "c" "b")
               (list (app-at (c:world-root world) '(0 0))
                     (app-at (c:world-root world) '(0 1))
                     (app-at (c:world-root world) '(0 2))))
        "the window joined the targeted pane, not the one the cursor was on")))

(test a-target-is-consumed-by-the-window-it-placed
  (multiple-value-bind (world pol) (two-pane-world)
    (let ((r:*world* world))
      (r:target-here))
    (setf (c:world-cursor world) '(0 1))
    (p:on-window-open pol world (win "c"))
    ;; And the next one follows the cursor again.
    (p:on-window-open pol world (win "d"))
    (is (equal "d" (app-at (c:world-root world) '(0 2)))
        "the second spawn split the cursor's pane, so the latch went")))

(test a-target-with-a-count-places-that-many
  (multiple-value-bind (world pol) (two-pane-world)
    (let ((r:*world* world))
      (r:target-here 2))
    (setf (c:world-cursor world) '(0 1))
    (p:on-window-open pol world (win "c"))
    (p:on-window-open pol world (win "d"))
    (is (equal (list "a" "c" "d" "b")
               (list (app-at (c:world-root world) '(0 0))
                     (app-at (c:world-root world) '(0 1))
                     (app-at (c:world-root world) '(0 2))
                     (app-at (c:world-root world) '(0 3))))
        "both arrivals joined the targeted pane, in the order they opened")))

(test a-target-on-an-empty-pane-fills-it
  (multiple-value-bind (world pol) (two-pane-world)
    (setf (c:leaf-window (c:resolve-path (c:world-root world) '(0 1))) nil)
    (setf (c:world-cursor world) '(0 1))
    (let ((r:*world* world))
      (r:target-here))
    (setf (c:world-cursor world) '(0 0))
    (p:on-window-open pol world (win "c"))
    (is (equal "c" (app-at (c:world-root world) '(0 1)))
        "an empty pane becomes the window rather than being split")))

(test a-stale-target-falls-back-to-the-cursor-and-drops-itself
  (multiple-value-bind (world pol) (two-pane-world)
    (let ((r:*world* world))
      (r:target-here))
    ;; The targeted pane goes away (its window closes, the split collapses).
    (setf (c:world-cursor world) '(0 0))
    (let* ((root (c:world-root world))
           (window (c:leaf-window (c:resolve-path root '(0 0)))))
      (p:on-window-close pol world window '(0 0)))
    (p:on-window-open pol world (win "c"))
    (is (null p:*spawn-target*)
        "the latch was dropped rather than kept pointing at a place that is gone")
    (is (equal 2 (length (c:node-windows (c:world-root world))))
        "and the window was placed at the cursor, so nothing was lost")))

(test clear-target-drops-the-latch
  (multiple-value-bind (world pol) (two-pane-world)
    (declare (ignore pol))
    (let ((r:*world* world))
      (r:target-here)
      (r:clear-target))
    (is (null p:*spawn-target*))))

;;; ----------------------------------------------------------- selection

(test select-window-toggles-the-focused-window
  (let ((world (fresh-world)) (r:*selection* '()))
    (setf (c:world-root world)
          (c:make-stack (list (c:make-split :horizontal
                                            (list (leaf-with "a")
                                                  (leaf-with "b"))))
                        0))
    (setf (c:world-cursor world) '(0 0))
    (let ((r:*world* world))
      (is-true (r:select-window) "the first press marks the focused window")
      (is (= 1 (length (r:selected-windows))))
      (is-false (r:select-window) "the second takes it back")
      (is (null (r:selected-windows))))))

(test a-dead-window-falls-out-of-the-selection
  ;; The world moves between the mark and the act: the same staleness the spawn
  ;; latch guards against.  Acting on a dead proxy is the failure mode.
  (let ((world (fresh-world)) (r:*selection* '()) (gone (win "gone")))
    (declare (ignore world))
    (setf (c:window-live-p gone) nil)
    (push gone r:*selection*)
    (is (null (r:selected-windows)) "a window that is not live is not selected")
    (is (null r:*selection*) "and it is forgotten, not merely hidden")))

(test batch-close-closes-every-marked-window-and-forgets-the-selection
  (let ((r:*server* (make-instance 'r::server))
        (p:*log-level* nil)
        (p:*debug-on-error* nil)
        (r:*selection* '()))
    (multiple-value-bind (world root a b c other)
        (three-window-workspace)
      (declare (ignore root))
      (dolist (window (list a b c other)) (setf (c:window-proxy window) :proxy))
      (let ((r:*world* world))
        ;; One marked from the cursor, the rest from elsewhere -- including one
        ;; on another workspace, since selection is not a property of a plane.
        (r:select-window)
        (mapc #'r:mark-selected (list a c other))
        (is (= 4 (r:batch-close)) "every marked window was asked to close")
        (is (= 4 (length (r::server-pending-closes r:*server*)))
            "and the request went through the ordinary close path")
        (is (null (r:selected-windows)) "the selection is spent")))))

(test batch-minimize-moves-every-marked-window-to-the-scratchpad
  (let ((r:*server* (make-instance 'r::server))
        (p:*policy* (policy))
        (p:*log-level* nil)
        (p:*debug-on-error* nil)
        (r:*selection* '()))
    (multiple-value-bind (world root a b c other)
        (three-window-workspace)
      (declare (ignore a c other))
      (let ((r:*world* world)
            (workspace (c:child-at root 0)))
        (r:select-window)
        (r:mark-selected (c:leaf-window (c:child-at workspace 0)))
        (is (= 2 (r:batch-minimize)))
        (is (= 2 (length (c:world-scratchpad world))))
        (is (null (r:selected-windows)))
        (is (= 1 (length (c:node-windows workspace)))
            "the unmarked window stays where it was")))))

(test batch-send-to-workspace-moves-marked-panes-and-leaves-the-cursor
  (let ((r:*server* (make-instance 'r::server))
        (p:*policy* (policy))
        (p:*log-level* nil)
        (p:*debug-on-error* nil)
        (r:*selection* '()))
    (multiple-value-bind (world root a b c other)
        (three-window-workspace)
      (declare (ignore other))
      (let ((r:*world* world))
        ;; Mark the two windows on either side of the cursor, from marks that
        ;; were made on other panes rather than from the cursor.
        (mapc #'r:mark-selected (list a c))
        (is (= 2 (r:batch-send-to-workspace 2)))
        (is (equal (list b) (c:node-windows (c:child-at root 0)))
            "the workspace kept the window that was not marked")
        (is (subsetp (list a c) (c:node-windows (c:child-at (c:world-root world) 1)))
            "and both marked windows arrived together on workspace 2")
        ;; By window, not by path: moving two panes out collapsed the split the
        ;; survivor was in, so its *address* changed while its identity did not.
        (is (eq b (r:current-window))
            "the cursor did not tour the panes it sent")
        (is (null (r:selected-windows)))))))

;;; ---------------------------------------------------------- bulk verbs

(defun three-window-workspace ()
  "A world of two workspaces; the first holds three tiled windows.

Returns (values WORLD ROOT A B C OTHER), the window objects, with the cursor
resting on B."
  (let* ((a (win "a")) (b (win "b")) (c (win "c"))
         (workspace (c:make-split :horizontal
                                  (list (c:make-leaf a) (c:make-leaf b)
                                        (c:make-leaf c))))
         (other (win "z"))
         (root (c:make-stack (list workspace (c:make-leaf other)) 0))
         (world (c:make-world :root root)))
    (setf (c:world-cursor world)
          (c:node-path-to root (c:leaf-holding root b)))
    (values world root a b c other)))

(test close-others-spares-the-focused-window
  (let ((r:*server* (make-instance 'r::server))
        (p:*log-level* nil)
        (p:*debug-on-error* nil))
    (multiple-value-bind (world root a b c other)
        (three-window-workspace)
      (declare (ignore root other))
      (dolist (window (list a b c)) (setf (c:window-proxy window) :proxy))
      (let ((r:*world* world))
        (is (= 2 (r:close-others)) "two windows were asked to close")
        (let ((pending (r::server-pending-closes r:*server*)))
          (is (and (member a pending) (member c pending))
              "the two that are not the focused window")
          (is (not (member b pending))
              "and not the one the cursor is on"))))))

(test close-workspace-closes-every-window-on-it-and-not-elsewhere
  (let ((r:*server* (make-instance 'r::server))
        (p:*log-level* nil)
        (p:*debug-on-error* nil))
    (multiple-value-bind (world root a b c other)
        (three-window-workspace)
      (declare (ignore root b))
      (dolist (window (list a b c other)) (setf (c:window-proxy window) :proxy))
      (let ((r:*world* world))
        (is (= 3 (r:close-workspace)) "the three windows of this workspace")
        (is (not (member other (r::server-pending-closes r:*server*)))
            "and nothing on the other workspace")))))

(test minimize-others-leaves-the-focused-window-in-place
  (let ((r:*server* (make-instance 'r::server))
        (p:*policy* (policy))
        (p:*log-level* nil)
        (p:*debug-on-error* nil))
    (multiple-value-bind (world root a b c other)
        (three-window-workspace)
      (declare (ignore a c other))
      (let ((r:*world* world)
            (workspace (c:child-at root 0)))
        (is (= 2 (r:minimize-others)) "two were minimized")
        (is (equal (list b) (c:node-windows workspace))
            "the focused window is still the workspace's only one")
        (is (= 2 (length (c:world-scratchpad world)))
            "and the other two are on the scratchpad, restorable")))))

(test minimize-workspace-empties-it-and-keeps-every-window
  (let ((r:*server* (make-instance 'r::server))
        (p:*policy* (policy))
        (p:*log-level* nil)
        (p:*debug-on-error* nil))
    (multiple-value-bind (world root a b c other)
        (three-window-workspace)
      (declare (ignore other))
      (let ((r:*world* world)
            (workspace (c:child-at root 0)))
        (is (= 3 (r:minimize-workspace)) "all three went")
        (is (c:node-empty-p (c:child-at root 0))
            "the workspace is a single empty pane, ready to spawn into")
        (is (= 3 (length (c:world-scratchpad world))))
        (is (every (lambda (window) (member window (c:world-scratchpad world)))
                   (list a b c))
            "nothing was closed: minimize is not close")))))

;;; ------------------------------------------------------------- layout

(test layout-divides-by-weight
  (let* ((pol (policy))
         (root (c:make-split :horizontal
                             (list (leaf-with "a") (leaf-with "b")) '(1 3)))
         (placements (p:layout-node pol root (c:make-rect 0 0 400 100))))
    (destructuring-bind (whole a b) placements
      (declare (ignore whole))
      (is (= 100 (c:rect-w (third a))))
      (is (= 300 (c:rect-w (third b))))
      (is-true (fourth a)))))

(test layout-hides-unselected-tabs-but-still-visits-them
  ;; River shows a window unless it is explicitly hidden, so a hidden tab that
  ;; the layout never visited would be drawn on top of everything.
  (let* ((pol (policy))
         (root (c:make-stack (list (leaf-with "front") (leaf-with "back")) 0))
         (placements (p:layout-node pol root (c:make-rect 0 0 100 100))))
    (is (= 3 (length placements)) "both children were visited")
    (let ((back (find-if (lambda (pl)
                           (equal "back" (let ((w (and (typep (first pl) 'c:leaf)
                                                       (c:leaf-window (first pl)))))
                                           (and w (c:window-app-id w)))))
                         placements)))
      (is-false (fourth back) "and the hidden one is marked invisible"))))

(test layout-gaps-come-out-of-the-panes
  (let* ((pol (policy)) (p:*gaps* 10)
         (root (c:make-split :horizontal (list (leaf-with "a") (leaf-with "b"))))
         (placements (p:layout-node pol root (c:make-rect 0 0 100 100))))
    (is (= 45 (c:rect-w (third (second placements)))))))

(test window-dimensions-leave-room-for-the-border
  (let* ((pol (policy)) (p:*border-width* 3)
         (leaf (leaf-with "a")))
    (multiple-value-bind (w h) (p:window-dimensions pol leaf (c:make-rect 0 0 100 50))
      (is (= 94 w))
      (is (= 44 h)))))

(test gravity-centres-a-window-that-refused-its-size
  (let* ((pol (policy))
         (r (p:gravity pol (leaf-with "a") (c:make-rect 0 0 100 100) 40 40)))
    (is (= 30 (c:rect-x r)))
    (is (= 30 (c:rect-y r)))))

(test render-order-puts-floats-above-tiles
  (let* ((pol (policy))
         (tiled (leaf-with "tiled"))
         (floated (leaf-with "floated")))
    (setf (c:window-floating-p (c:leaf-window floated)) t)
    (let ((ordered (p:render-order pol (list (list floated '(1) nil t)
                                             (list tiled '(0) nil t)))))
      (is (eq tiled (first (first ordered))))
      (is (eq floated (first (second ordered)))))))

(test render-order-decides-the-whole-list-and-not-half-of-it
  "THE FLOAT CLAUSE OF THE SHIPPED METHOD USED TO BE UNREACHABLE.

Floats are deliberately not in the tree, so they were never in the PLACEMENTS
this generic was handed: the runtime asked it about the tiled half and then
appended the floats itself, above everything, unconditionally.  A policy that
wanted a float *below* a tiled window wrote a method, watched nothing happen,
and had every reason to conclude the generic was broken rather than the caller.

So the assertion is not `floats end up on top' — the test above already says
that.  It is that a method saying otherwise is obeyed, which is the property
that was false."
  (let* ((tiled (leaf-with "tiled"))
         (floated (leaf-with "floated"))
         (placements (list (list tiled '(0) nil t)
                           (list floated nil nil t))))
    (setf (c:window-floating-p (c:leaf-window floated)) t)
    (let ((ordered (p:render-order (policy) placements)))
      (is (= 2 (length ordered))
          "a float handed in as a placement must come back as one")
      (is (eq floated (first (second ordered)))))
    ;; And now a policy that wants its floats underneath.  One method.
    (let ((below (make-instance 'floats-below-policy)))
      (let ((ordered (p:render-order below placements)))
        (is (eq floated (first (first ordered)))
            "the policy put floats at the bottom and was overruled")
        (is (eq tiled (first (second ordered))))))))

;;; ------------------------------------------------------------ D18, as policy

(test focus-target-is-the-shipped-rule-and-is-a-decision
  "D18 IS THE IDEA THE README ASKS YOU TO READ FIRST AND IT WAS A COND.

Focus is a place; Wayland keyboard focus is *derived* from where the cursor
rests.  That derivation lived inline in runtime/windows.lisp, so a policy could
change where the cursor went, what it looked like, and what happened after it
moved -- and could not change what focus meant.  The one idea the project leads
with was the one decision no method could reach.

Two assertions, and the second is the one that was false: the shipped rule is
still the shipped rule, and something else is now writable."
  (let ((world (fresh-world)) (pol (policy)))
    ;; A fresh world is one empty pane, so the honest answer is `nothing'.
    (is (null (p:focus-target pol world))
        "an empty pane must clear the keyboard, not leave it where it was")
    (p:on-window-open pol world (win "emacs"))
    (is (equal "emacs" (c:window-app-id (p:focus-target pol world))))
    ;; A float takes the keyboard from the cursor's pane, because it is on top
    ;; and is what the user is looking at.
    (let* ((floated (win "dialog"))
           (float (make-instance 'c:floating-window :window floated
                                                    :rect (c:make-rect 0 0 10 10))))
      (push float (c:world-floats world))
      (setf (c:world-focused-float world) float)
      (is (eq floated (p:focus-target pol world))))))

(test sloppy-focus-is-one-method

  "The obvious other rule, written the way an extension author would write it."
  (let ((world (fresh-world))
        (sloppy (make-instance 'sloppy-focus-policy))
        (remembered (win "editor")))
    (setf (c:prop world :last-focused) remembered)
    (is (null (p:focus-target (policy) world))
        "the shipped policy clears over an empty pane")
    (is (eq remembered (p:focus-target sloppy world))
        "and a policy that does not want that says so in one method")))

;;; ------------------------------------------------------------ persistence

(test the-layout-round-trips-through-the-state-file
  ;; The first version of the format wrote weights positionally and read them
  ;; back by asking which elements were conses.  Weights *are* a cons, so every
  ;; restart grew a spurious empty pane at the front of every split — a tree
  ;; that was subtly wrong in a way that looked like a layout bug.
  (let* ((world (fresh-world))
         (pol (policy)))
    (dolist (app '("a" "b" "c"))
      (p:on-window-open pol world (win app)))
    ;; Give each window an identifier, as river would.
    (loop for window in (c:node-windows (c:world-root world))
          for i from 0
          do (setf (c:window-identifier window) (format nil "id~d" i)))
    ;; Make the tree non-trivial: a nested split with uneven weights.
    (let ((split (c:resolve-path (c:world-root world) '(0))))
      (setf (c:weights split) '(3 1 2)))
    (let* ((before (shape (c:world-root world)))
           (weights (copy-list (c:weights (c:resolve-path (c:world-root world) '(0)))))
           (form (funcall (read-from-string "latticewm/runtime::serialize-node")
                          (c:world-root world)))
           (index (let ((table (make-hash-table :test #'equal)))
                    (dolist (window (c:node-windows (c:world-root world)) table)
                      (setf (gethash (c:window-identifier window) table) window))))
           (after (funcall (read-from-string "latticewm/runtime::read-node")
                           form index)))
      (is (equal before (shape after))
          "the tree came back identical, with no phantom panes")
      (is (equal weights (c:weights (c:resolve-path after '(0))))
          "and the weights survived, so a restart does not re-equalize"))))

(test the-state-file-is-readable-and-self-describing
  (let* ((world (fresh-world)) (pol (policy)))
    (p:on-window-open pol world (win "a"))
    (let ((form (funcall (read-from-string "latticewm/runtime::serialize-node")
                         (c:world-root world))))
      (is (eq :stack (first form)))
      (is (member :children form) "fields are named, not positional")
      ;; And it must survive a print/read cycle, since that is what the file is.
      (let ((*package* (find-package :keyword)))
        (is (equal form (read-from-string (prin1-to-string form))))))))

(test an-unknown-container-degrades-to-its-contents
  ;; A layout saved with an extension loaded, reloaded without it.  The
  ;; arrangement is lost; the windows must not be.
  (let* ((index (make-hash-table :test #'equal))
         (a (win "a")) (b (win "b")))
    (setf (gethash "ia" index) a (gethash "ib" index) b)
    (let ((node (funcall (read-from-string "latticewm/runtime::read-node")
                         '(:unknown :type "GRID"
                           :children ((:leaf :window "ia") (:leaf :window "ib")))
                         index)))
      (is (equal '("a" "b") (mapcar #'c:window-app-id (c:node-windows node)))
          "both windows survived a container kind that is no longer loaded"))))

(test a-restored-cursor-is-always-on-a-screen
  ;; The bug: restart while on workspace 3 of a single-monitor session.  The
  ;; cursor came back on workspace 3 and the output came back showing workspace
  ;; 1, because which workspace an output displays lives on the output and
  ;; outputs are made fresh at startup.  The result is a black screen and a
  ;; status line confidently reporting [3/3].
  (let* ((stack (c:make-stack (leaves 3)))
         (world (c:make-world :root stack))
         (output (make-instance 'c:output :name "DP-1")))
    (setf (c:world-outputs world) (list output)
          (c:world-cursor world) '(2)
          (c:stack-selected stack) 2)
    (let ((r::*world* world))
      ;; No saved mapping at all -- an older state file, or a monitor that has
      ;; been swapped for a different one.
      (r::restore-output-workspaces '())
      (is (= 2 (c:prop output :workspace))
          "the output follows the cursor when nothing else says otherwise"))))

(test a-saved-output-keeps-its-own-workspace
  (let* ((stack (c:make-stack (leaves 4)))
         (world (c:make-world :root stack))
         (left (make-instance 'c:output :name "DP-1"))
         (right (make-instance 'c:output :name "HDMI-A-1")))
    (setf (c:world-outputs world) (list left right)
          (c:world-cursor world) '(3)
          (c:stack-selected stack) 3)
    (let ((r::*world* world))
      (r::restore-output-workspaces '(("DP-1" . 3) ("HDMI-A-1" . 1)))
      (is (= 3 (c:prop left :workspace)))
      (is (= 1 (c:prop right :workspace))
          "the second monitor keeps its own workspace rather than being
           dragged to the cursor's"))))

(test a-saved-workspace-that-no-longer-exists-is-ignored
  (let* ((stack (c:make-stack (leaves 2)))
         (world (c:make-world :root stack))
         (output (make-instance 'c:output :name "DP-1")))
    (setf (c:world-outputs world) (list output)
          (c:world-cursor world) '(1))
    (let ((r::*world* world))
      (r::restore-output-workspaces '(("DP-1" . 9)))
      (is (= 1 (c:prop output :workspace))
          "an index past the end of the stack is dropped, not clamped to it"))))

(test a-forgotten-output-global-forgets-its-name-and-scale
  "#94, verified rather than assumed.  Wayland reuses global ids, so a stale
name here is not a leak that grows -- it is the *next* monitor inheriting the
last one's identity.  FORGET-GLOBAL is what makes `unplug it and plug in a
different one' a no-op instead of a wrong answer, and the tables it clears are
the whole of what a reused id could inherit."
  (let ((r:*server* (make-instance 'r:server)))
    (setf (gethash 7 (r::server-output-names r:*server*)) "DP-1"
          (gethash 7 (r::server-output-scales r:*server*)) 2)
    (r::forget-global r:*server* 7)
    (is-false (gethash 7 (r::server-output-names r:*server*))
              "the name does not survive the global")
    (is-false (gethash 7 (r::server-output-scales r:*server*))
              "nor the scale")))

;;; ==================================================================
;;; THE HANGUP NOTHING REPORTED
;;; ==================================================================
;;;
;;; Kill the compositor and the window manager used to spin a core for as long
;;; as the machine was up: the socket becomes readable at end of file, the wait
;;; returns instantly for ever, and wayflan cannot say whether the zero bytes it
;;; read mean `gone' or `not yet'.  poll(2) can, and R::CONNECTION-HUNG-UP-P is
;;; the question.
;;;
;;; A pipe with its writer closed, because it is the same fd state and a unit
;;; test can make one in two lines.  The socket case is measured against a real
;;; river, killed on purpose, and written up in FINDINGS.org.

(test a-descriptor-whose-other-end-is-gone-is-recognised
  (multiple-value-bind (read-end write-end) (sb-posix:pipe)
    (unwind-protect
         (progn
           (is (null (r::connection-hung-up-p read-end))
               "an open descriptor with nothing on it has not hung up, which
                is the case this runs in sixty times a second")
           (sb-posix:close write-end)
           (is (r::connection-hung-up-p read-end)
               "and a descriptor whose other end is gone has"))
      (ignore-errors (sb-posix:close read-end)))))

(test the-hangup-question-tolerates-being-asked-about-nothing
  (is (null (r::connection-hung-up-p nil))
      "DISPLAY-FD answers NIL when wayflan's internals move, and the loop still
       has to run"))

;;; ==================================================================
;;; THE WAKEUP THAT GOES MISSING
;;; ==================================================================
;;;
;;; A lost wakeup is not an error: the loop waits its full interval, wakes on
;;; the timeout, drains the queue and carries on, and what the user sees is a
;;; screen that was stale for half a minute and is now correct.  It has cost
;;; this project two separate findings and the second was reached "by the one
;;; path the first fix did not cover".

(test a-pending-wakeup-is-taken-once-and-only-once
  (let ((r::*wakeup-pending* t))
    (is (r::consume-wakeup) "the first caller finds it")
    (is (null r::*wakeup-pending*) "and takes it")
    (is (null (r::consume-wakeup)) "so the second finds nothing")))

(test a-wait-that-ran-its-whole-length-with-work-queued-says-so
  (let ((p::*notes-said* (make-hash-table :test #'eq))
        (r::*wm-thread-queue* (list (lambda () nil))))
    (r::note-lost-wakeup (- (get-internal-real-time)
                            (* 2 r::*poll-interval*
                               internal-time-units-per-second)))
    (is (gethash :lost-wakeup p::*notes-said*)
        "waiting the whole interval with something already in the queue is the
         signature, because whatever put it there was supposed to wake us")))

(test an-idle-wait-and-a-short-one-say-nothing
  ;; Both halves of the test matter: waiting the full interval is *normal* on a
  ;; desktop nobody is touching, and a queue is normal on a busy one.  Only the
  ;; two together mean anything, and a diagnostic that fires on either alone is
  ;; one nobody will read by the time it matters.
  (let ((p::*notes-said* (make-hash-table :test #'eq)))
    (let ((r::*wm-thread-queue* '()))
      (r::note-lost-wakeup (- (get-internal-real-time)
                              (* 2 r::*poll-interval*
                                 internal-time-units-per-second)))
      (is (null (gethash :lost-wakeup p::*notes-said*))
          "a full wait with nothing queued is an idle desktop"))
    (let ((r::*wm-thread-queue* (list (lambda () nil))))
      (r::note-lost-wakeup (get-internal-real-time))
      (is (null (gethash :lost-wakeup p::*notes-said*))
          "and work that arrived while we were awake is the ordinary case"))))

;;; ==================================================================
;;; TWO MONITORS, AND THE ONE WORKSPACE BETWEEN THEM
;;; ==================================================================
;;;
;;; MEASURED ON TWO REAL OUTPUTS, and invisible to everything that existed at
;;; the time.  ENSURE-WORKSPACES-FOR-OUTPUTS was called when an output appeared
;;; and nowhere else; restoring a saved layout replaces the workspace stack
;;; afterwards, so a layout saved on one monitor and reloaded on two left one
;;; workspace for two outputs.  OUTPUT-CONTENT clamps an index into range, both
;;; outputs clamped to the same one, and the second monitor went black while its
;;; status line reported `workspace 1/1, 0,0, 1 window'.
;;;
;;; Nothing could see it and the list of what looked is the finding: gate 14
;;; fires every hook during the integration run, and :LAYOUT-RESTORED fires
;;; there with *one* output, where a one-workspace stack is the right answer.
;;; The integration suite drives a headless river, whose backend announces one
;;; output.  The unit suite constructs worlds, and so constructs their outputs —
;;; which is what these tests are, pointed at the case nobody had constructed.

(defun two-monitor-world (workspaces &key (names '("WL-1" "WL-2")))
  "A world with WORKSPACES workspaces and one output per name."
  (let* ((stack (c:make-stack (leaves workspaces)))
         (world (c:make-world :root stack))
         (outputs (mapcar (lambda (name) (make-instance 'c:output :name name))
                          names)))
    (setf (c:world-outputs world) outputs)
    (values world stack outputs)))

(test a-layout-restored-onto-more-monitors-than-it-was-saved-with-does-not-collapse
  (multiple-value-bind (world stack outputs) (two-monitor-world 1)
    (destructuring-bind (left right) outputs
      (let ((policy (make-instance 'p:conventional-policy)))
        (let ((p:*policy* policy))
          ;; The state as it was actually measured: the props are right, and
          ;; there is one workspace for the two of them to be right about.
          (setf (c:prop left :workspace) 0
                (c:prop right :workspace) 1)
          (is (eq (p:output-content policy world left)
                  (p:output-content policy world right))
              "without the repair both outputs clamp onto the one workspace
               there is, which is the whole bug")
          (p:ensure-workspaces-for-outputs world)
          (is (= 2 (c:container-count stack))
              "the stack grows to cover the monitors that are actually there")
          (is (not (eq (p:output-content policy world left)
                       (p:output-content policy world right)))
              "and no two monitors are showing the same node"))))))

(test two-outputs-that-both-claim-one-workspace-are-moved-apart
  ;; The other half of the invariant, and the one the original lacked: the
  ;; stack is big enough and the *assignment* is wrong.  Reachable from a state
  ;; file written before this rule existed, and from an extension that writes
  ;; the property itself.
  (multiple-value-bind (world stack outputs) (two-monitor-world 4)
    (destructuring-bind (left right) outputs
      (setf (c:prop left :workspace) 2
            (c:prop right :workspace) 2)
      (let ((p:*policy* (make-instance 'p:conventional-policy)))
        (p:ensure-workspaces-for-outputs world)
        (is (= 4 (c:container-count stack))
            "nothing is created, because there were enough already")
        (is (= 2 (c:prop left :workspace))
            "the first output keeps what it had")
        (is (not (eql 2 (c:prop right :workspace)))
            "and the second is moved off it")
        (is (< -1 (c:prop right :workspace) 4)
            "onto a workspace that exists")))))

(test an-output-pointing-past-the-end-of-the-workspace-list-is-brought-back
  (multiple-value-bind (world stack outputs) (two-monitor-world 2)
    (declare (ignore stack))
    (destructuring-bind (left right) outputs
      (setf (c:prop left :workspace) 0
            (c:prop right :workspace) 9)
      (let ((p:*policy* (make-instance 'p:conventional-policy)))
        (p:ensure-workspaces-for-outputs world)
        (is (= 1 (c:prop right :workspace))
            "an index with nothing behind it is repaired rather than clamped
             onto whatever the last workspace happens to be")))))

(test the-invariant-does-nothing-at-all-when-nothing-is-wrong
  ;; It runs before every layout, so `cheap and idempotent' is part of the
  ;; contract rather than an implementation note.
  (multiple-value-bind (world stack outputs) (two-monitor-world 5)
    (destructuring-bind (left right) outputs
      (setf (c:prop left :workspace) 3
            (c:prop right :workspace) 1)
      (let ((p:*policy* (make-instance 'p:conventional-policy)))
        (dotimes (n 3) (p:ensure-workspaces-for-outputs world))
        (is (= 5 (c:container-count stack)) "no workspace was created")
        (is (= 3 (c:prop left :workspace)))
        (is (= 1 (c:prop right :workspace))
            "and nobody was moved")))))

(test switching-to-a-workspace-the-other-monitor-is-showing-trades-for-it
  ;; The third door, and no restore is involved: two monitors, ask for the
  ;; workspace the other one has, and both monitors used to end up on it.
  (multiple-value-bind (world stack outputs) (two-monitor-world 4)
    (destructuring-bind (left right) outputs
      (setf (c:prop left :workspace) 0
            (c:prop right :workspace) 2)
      (let ((r::*world* world) (p:*policy* (make-instance 'p:conventional-policy)))
        (r::show-workspace-on left 2)
        (is (= 2 (c:prop left :workspace))
            "the monitor you are looking at shows what you asked for")
        (is (= 0 (c:prop right :workspace))
            "and the other one takes the workspace you left, rather than
             mirroring you")
        (is (= 4 (c:container-count stack))
            "and nothing was created to do it")))))

(test trading-with-an-output-that-has-nothing-to-trade-leaves-the-invariant-to-fix-it
  (multiple-value-bind (world stack outputs) (two-monitor-world 3)
    (declare (ignore stack))
    (destructuring-bind (left right) outputs
      (setf (c:prop right :workspace) 1)
      (let ((r::*world* world) (p:*policy* (make-instance 'p:conventional-policy)))
        (r::show-workspace-on left 1)
        (is (= 1 (c:prop left :workspace)))
        (is (null (c:prop right :workspace))
            "the other output is left with nothing, which is a state that
             exists for as long as it takes to lay out")
        (p:ensure-workspaces-for-outputs world)
        (is (and (c:prop right :workspace)
                 (/= 1 (c:prop right :workspace)))
            "and the layout gives it one of its own before anything is drawn")))))

;;; ==================================================================
;;; WHAT A NEW WORKSPACE IS MADE OF
;;; ==================================================================
;;;
;;; "Infinite workspaces" was always true — the workspace list is a stack and a
;;; stack grows — and it was true in a way that quietly stopped short: the four
;;; sites that grow it each built an empty pane by hand, so the *shape* of a new
;;; workspace was not a decision anything could take part in.  An extension that
;;; changes what a workspace is could change the ones that existed when it
;;; loaded and no others.
;;;
;;; MAKE-WORKSPACE is the decision, and these are the core's half of it.

(defun conventional-world (&optional (root nil))
  "A world and a conventional policy, ready for the workspace verbs."
  (values (if root (c:make-world :root root) (c:make-world))
          (make-instance 'p:conventional-policy)))

(test asking-for-a-workspace-that-is-not-there-yet-makes-it-and-every-one-before
  ;; This is the whole of "infinite workspaces", and it is four lines of LOOP.
  (multiple-value-bind (world policy) (conventional-world)
    (let ((r::*world* world) (p:*policy* policy))
      (r::workspace 40)
      (is (= 40 (c:container-count (c:world-root world))))
      (is (= 39 (c:container-selection (c:world-root world))))
      (is (equal '(39) (c:world-cursor world))
          "and you are standing in the one you asked for"))))

(test a-new-workspace-is-an-empty-pane-unless-something-says-otherwise
  (multiple-value-bind (world policy) (conventional-world)
    (is (c:empty-pane-p (p:make-workspace policy world 3))
        "DESIGN D19's starting state: a place with nothing in it")))

(test new-workspace-can-be-a-function-of-the-world-and-the-index
  (multiple-value-bind (world policy) (conventional-world)
    (let ((r::*world* world)
          (p:*policy* policy)
          (p:*new-workspace*
            (lambda (world index)
              (declare (ignore world))
              (c:make-split :horizontal
                            (list (c:make-leaf) (c:make-leaf) (c:make-leaf))
                            (list 1 1 index)))))
      (r::workspace 3)
      (is (equal '(:h (:leaf nil) (:leaf nil) (:leaf nil))
                 (shape (c:child-at (c:world-root world) 2)))
          "the workspace is whatever the option returned")
      (is (equal '(1 1 2) (c:weights (c:child-at (c:world-root world) 2)))
          "and it was told which workspace it was making"))))

(test a-broken-new-workspace-function-costs-a-log-line-and-not-the-switch
  ;; This runs on the path that creates the workspace you are in the middle of
  ;; switching to.  A bad lambda in a configuration file must not be able to
  ;; leave you nowhere.
  (multiple-value-bind (world policy) (conventional-world)
    (let ((r::*world* world)
          (p:*policy* policy)
          (p:*new-workspace* (lambda (world index)
                               (declare (ignore world index))
                               (error "deliberately broken"))))
      (finishes (r::workspace 2))
      (is (c:empty-pane-p (c:child-at (c:world-root world) 1))
          "the shipped answer, rather than a hole in the workspace list")
      (is (equal '(1) (c:world-cursor world))
          "and the switch happened"))))

(test a-window-sent-past-the-end-of-the-workspace-list-lands-in-one-place-only
  ;; The duplication bug this command used to have, checked at the far end of
  ;; the growth path rather than the near one.
  (multiple-value-bind (world policy) (conventional-world)
    (let ((r::*world* world) (p:*policy* policy))
      (p:on-window-open policy world (win "a"))
      (p:on-window-open policy world (win "b"))
      (r::send-to-workspace 6)
      (is (= 6 (c:container-count (c:world-root world))))
      (is (equal '("a" "b")
                 (sort (mapcar #'c:window-app-id
                               (c:node-windows (c:world-root world)))
                       #'string<))
          "two windows in the world, not three"))))

;;; ==================================================================
;;; LAYOUT UNDO
;;; ==================================================================
;;;
;;; Nearly free, given the design that enables it — every surgery function
;;; already returns a new root and COPY-NODE already makes a structural copy —
;;; and impossible before COPY-NODE became a generic, because the old TYPECASE
;;; version returned an empty container for any kind it did not know.  An undo
;;; ring built on that would have destroyed a lattice on every press.

;;; UNDO IS TAKEN WHERE THE WORLD SETTLES, NOT WHERE A COMMAND RUNS, and these
;;; three checks are written against that rather than against RUN-COMMAND --
;;; which is the point of the change.  None of them runs a command.  Under the
;;; old mechanism, a change made without going through P:RUN-COMMAND produced
;;; no undo entry at all, and `Super+;', the control socket and SWANK are all
;;; exactly that.
(defun settle (label)
  "The settle point, called the way AFTER-COMMAND calls it."
  (funcall (find-symbol "NOTE-LAYOUT-SETTLED" (find-package "LATTICEWM/RUNTIME"))
           label))

(defun fresh-undo-state (world)
  "A world with no history and no baseline, as at the first settle."
  (setf (c:prop world :undo-ring) '()
        (c:prop world :redo-ring) '()
        (c:prop world :undo-baseline) nil))

(test undo-and-redo-walk-the-layout-back-and-forward
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (dolist (app '("a" "b")) (p:on-window-open pol world (win app)))
    (settle "start")
    (let ((before (shape (c:world-root world))))
      ;; Change the tree with no command anywhere in sight, then settle.
      (p:on-window-open pol world (win "c"))
      (settle "split")
      (is (= 1 (length (funcall (find-symbol "UNDO-RING" r))))
          "a change that changed something is on the ring")
      (funcall (find-symbol "UNDO" r))
      (is (equal before (shape (c:world-root world)))
          "and undo puts the tree back exactly")
      (funcall (find-symbol "REDO" r))
      (is (= 3 (length (c:node-windows (c:world-root world))))
          "and redo takes you forward again"))))

(test undo-records-nothing-when-nothing-changed
  ;; The signature test, and it is what keeps the ring meaningful: plenty of
  ;; verbs decline to act -- MOVE at the edge of the world, TAB with no sibling
  ;; -- and without this, pressing an inert key ten times would fill the ring
  ;; with ten identical trees and undo would appear not to work.
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world (win "a"))
    (settle "start")
    ;; A pure focus move: the cursor is not part of the signature.
    (p:move-cursor pol world :right)
    (settle "move")
    (is (null (funcall (find-symbol "UNDO-RING" r)))
        "moving the cursor is not a layout change")))

(test a-settle-that-changed-nothing-copies-nothing
  ;; THE COST, ASSERTED RATHER THAN CLAIMED.  Undo used to deep-copy every
  ;; workspace -- all forty, if you had ever pressed `workspace 40' -- and
  ;; hash the result twice, on every arrow key, to record nothing.  Meanwhile
  ;; tools/image.lisp shrinks BYTES-CONSED-BETWEEN-GCS to 8 MB specifically
  ;; because "a GC pause during a keystroke is input latency, directly and
  ;; visibly": the one file that argues GC pressure matters was undermined by
  ;; the one that generated it per keystroke.
  ;;
  ;; EQ on the baseline is the observable form of "no copy was made".  A
  ;; settle that recorded something replaces the baseline object; one that did
  ;; not leaves it alone, and there is no other way for it to have copied.
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world (win "a"))
    (settle "start")
    (let ((baseline (funcall (find-symbol "UNDO-BASELINE" r))))
      (is (not (null baseline)) "the first settle establishes a baseline")
      (dotimes (i 10)
        (p:move-cursor pol world :right)
        (p:move-cursor pol world :left)
        (settle "move"))
      (is (eq baseline (funcall (find-symbol "UNDO-BASELINE" r)))
          "twenty inert keystrokes copy the tree zero times")
      (p:on-window-open pol world (win "b"))
      (settle "open")
      (is (not (eq baseline (funcall (find-symbol "UNDO-BASELINE" r))))
          "and a real change does take a fresh one"))))

(test undo-covers-the-doors-run-command-never-reached
  ;; THE FINDING, STATED AS A TEST.  Undo was a wrapper on P:*COMMAND-WRAPPERS*
  ;; whose reach is exactly P:RUN-COMMAND, and none of EVAL-EXPRESSION,
  ;; EVALUATE-FOR-IPC or SWANK go through it -- so `Super+; (setf (c:world-root
  ;; *world*) (c:make-leaf))' destroyed a layout with no undo entry while
  ;; Super+h recorded a snapshot for a cursor move that changed nothing.
  ;;
  ;; This is what an eval through any of those three does: replace the root
  ;; outright, then settle.
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (dolist (app '("a" "b")) (p:on-window-open pol world (win app)))
    (settle "start")
    (let ((before (shape (c:world-root world))))
      (setf (c:world-root world) (c:make-leaf))
      (settle "eval")
      (is (= 1 (length (funcall (find-symbol "UNDO-RING" r))))
          "an eval that flattened the world is recoverable")
      (funcall (find-symbol "UNDO" r))
      (is (equal before (shape (c:world-root world)))
          "and undo gets the whole layout back"))))

(test undo-drops-windows-that-closed-while-it-was-waiting
  ;; An undone tree points at the same live windows -- there is only ever one
  ;; of those -- but a window that closed in the meantime is gone, and putting
  ;; a dead one back would leave a pane nothing can ever fill or focus.
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (doomed (win "doomed")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (p:on-window-open pol world doomed)
    (let ((snapshot (funcall (find-symbol "SNAPSHOT-LAYOUT" r) "before")))
      (setf (c:window-live-p doomed) nil)
      (funcall (find-symbol "PRUNE-DEAD-WINDOWS" r)
               (funcall (find-symbol "LAYOUT-SNAPSHOT-ROOT" r) snapshot))
      (is (null (c:node-windows
                 (funcall (find-symbol "LAYOUT-SNAPSHOT-ROOT" r) snapshot)))
          "the dead window is not put back"))))

;;; ==================================================================
;;; THE CONTROL SOCKET'S FRAMING
;;; ==================================================================

(test an-answer-is-always-one-line
  ;; The wire is one form in, one line out.  Two things produce embedded
  ;; newlines without being asked: a condition report written as a paragraph,
  ;; which the good ones here are, and the pretty printer wrapping a long list.
  ;; Either truncates the answer at a client that reads with READ-LINE -- and
  ;; the half that is lost is the half saying what to do instead.
  (let* ((r (find-package "LATTICEWM/RUNTIME"))
         (one-line (find-symbol "ONE-LINE" r))
         (restore (find-symbol "RESTORE-NEWLINES" r)))
    (dolist (text (list "plain"
                        (format nil "two~%lines")
                        (format nil "a backslash \\ and a ~%newline")
                        (format nil "~%~%")
                        "trailing backslash \\"))
      (let ((encoded (funcall one-line text)))
        (is (null (find #\Newline encoded))
            "~s encodes to a single line" text)
        (is (string= (remove #\Return text) (funcall restore encoded))
            "and decodes back to exactly itself")))))

;;; ==================================================================
;;; SMART GAPS — one pane has nothing to be separated from
;;; ==================================================================
;;;
;;; *SMART-GAPS* WAS REGISTERED, DOCUMENTED, EXPORTED AND READ BY NOTHING, from
;;; the commit that added it until the one these tests came with.  Gate 11 is
;;; what stops the next one; these are about the behaviour, and in particular
;;; about the three cases the option's original docstring got wrong.  It said
;;; "when a workspace holds exactly one window", and a promise nobody
;;; implements is a design claim nobody checks against the rest of the design.

(defun solo (policy node &optional (rect (c:make-rect 0 0 1000 500)))
  (p:solo-window policy node rect))

(test smart-gaps-sees-one-window-alone-on-a-workspace
  (let* ((pol (policy))
         (leaf (leaf-with "solo")))
    (is (eq (c:leaf-window leaf) (solo pol leaf))
        "a workspace that is one leaf holding one window")
    (is (eq (c:leaf-window leaf)
            (solo pol (c:make-stack (list leaf))))
        "and the same window through a container that places only it")))

(test smart-gaps-does-not-fire-on-an-empty-pane
  "THE CASE THE ORIGINAL WORDING MOST OBVIOUSLY COVERED AND MUST NOT.

A split holding one window and one empty pane holds exactly one window.
Dropping the borders there is precisely the failure D18 names: focus is a
*place*, an empty pane has no window to hang a border on, and an unmarked one
reads as a broken keyboard rather than as a place."
  (let* ((pol (policy))
         (window (leaf-with "only")))
    (is (null (solo pol (c:make-split :horizontal (list window (c:make-leaf)))))
        "one window and one empty pane is two panes")
    (is (null (solo pol (c:make-leaf)))
        "and an empty workspace has no window to be alone")))

(test smart-gaps-counts-panes-on-the-screen-not-windows-in-the-tree
  (let* ((pol (policy))
         (a (leaf-with "a"))
         (b (leaf-with "b"))
         (c (leaf-with "c")))
    (is (null (solo pol (c:make-split :horizontal (list a b))))
        "two tiled windows are two panes")
    (is (eq (c:leaf-window a) (solo pol (c:make-stack (list a b c) 0)))
        "three tabs are one pane -- that is what is on the screen")
    (is (eq (c:leaf-window c) (solo pol (c:make-stack (list a b c) 2)))
        "and it is whichever tab is selected, because LAYOUT-CHILDREN is asked
rather than a second copy of the rule being kept here")))

(test smart-gaps-is-off-when-the-option-is-off
  (let ((p:*smart-gaps* nil))
    (is (null (solo (policy) (leaf-with "solo")))
        "the one place the option is read")))

(test smart-gaps-drops-the-border-and-nothing-else-does
  (let* ((pol (policy))
         (leaf (leaf-with "solo"))
         (other (leaf-with "other"))
         (p:*border-width* 3))
    (is (= 3 (p:border-width pol leaf nil))
        "no relayout has happened, so there is no screen to be alone on")
    (let ((p:*solo-windows* (list (cons :an-output (c:leaf-window leaf)))))
      (is (= 0 (p:border-width pol leaf nil)))
      (is (= 3 (p:border-width pol other nil))
          "a window that is not the solo one keeps its border")
      (setf (c:prop (c:leaf-window leaf) :border-width) 5)
      (is (= 5 (p:border-width pol leaf nil))
          "a window rule is a narrower statement than a global and still wins"))))

(test smart-gaps-drops-the-screen-edge-gap-and-keeps-the-reserved-space
  (let* ((pol (policy))
         (output (make-instance 'c:output :rect (c:make-rect 0 0 1000 500)))
         (window (win "solo"))
         (p:*outer-gaps* 12))
    (let ((normal (p:outer-rect pol output))
          (solo (let ((p:*solo-windows* (list (cons output window))))
                  (p:outer-rect pol output))))
      ;; Asserted as a difference rather than against absolute numbers,
      ;; because RESERVED-SPACE runs the :RESERVE-SPACE hooks and the echo
      ;; area is on one of them.  The difference is the gap and only the gap,
      ;; which is the claim.
      (is (= 12 (- (c:rect-x normal) (c:rect-x solo))))
      (is (= 24 (- (c:rect-w solo) (c:rect-w normal))))
      (is (= (- (c:rect-h solo) 24) (c:rect-h normal))
          "the reserved strip is untouched: a status bar drew in it"))))

(test smart-gaps-needs-no-case-for-the-inner-gap
  "The claim GAPS' docstring makes, asserted rather than asserted-in-prose.

DIVIDE-RECT spends GAP once per *boundary between* children, so a container
with one child already spends none and a solo workspace has nothing for an
inner gap to sit between.  If that ever stops being true, the smart-gaps
implementation grows a third reader and this fails first."
  (let ((one (c:divide-rect (c:make-rect 0 0 100 50) :horizontal '(1) :gap 20)))
    (is (= 1 (length one)))
    (is (= 100 (c:rect-w (first one))))))

(test smart-gaps-sizes-the-window-for-the-border-it-actually-gets
  "THE BUG A SECOND COMPUTATION WOULD HAVE PRODUCED.

BORDER-WIDTH is asked twice per relayout -- by WINDOW-DIMENSIONS on the way
down, to size the window inside its pane, and by EMIT-BORDERS on the way out,
to send the border.  River draws borders *around* the content rectangle, so if
those two disagree the window overflows its pane by twice the difference.
That is why the runtime computes the solo set once and binds it around both
passes instead of asking twice."
  (let* ((pol (policy))
         (leaf (leaf-with "solo"))
         (rect (c:make-rect 0 0 100 50))
         (p:*border-width* 3))
    (let ((p:*solo-windows* (list (cons :an-output (c:leaf-window leaf)))))
      (multiple-value-bind (w h) (p:window-dimensions pol leaf rect)
        (is (= 100 w) "no border, so the window gets the whole pane")
        (is (= 50 h))
        (is (= 0 (p:border-width pol leaf nil))
            "and that is the same number the emitter will send")))))

;;; ------------------------------------------------------ the manage sequence

(test one-layout-change-asks-river-for-one-manage-sequence
  "REQUEST-MANAGE sent manage_dirty every time it was called.

Every caller sends unconditionally and every caller is right to: none of them
can know what the others just did.  River answers N of them with one manage
sequence, so the surplus is latency and nothing else — and it is not
hypothetical, because river sends one `dimensions' event per resized window
and windows.lisp calls MARK-DIRTY for each, so one real layout change asked
for N+1 round trips of a protocol whose own docstring says `it is not a frame
clock'.

What is asserted here is the rule, not the wire: the send itself needs a
compositor, and this suite is the half that does not have one.  The failing
send *is* real — :NOT-A-PROXY is not a wl_proxy — and it is the case worth
having, because a flag left set by a request that never went out is a window
manager that has gone quietly deaf, which no log line would report."
  (let ((r:*server* (make-instance 'r::server))
        (p:*log-level* nil)
        (p:*debug-on-error* nil))
    (is-false (r::manage-request-wanted-p)
              "with no manager bound there is nobody to ask")
    (setf (r::server-manager r:*server*) :not-a-proxy)
    (is-true (r::manage-request-wanted-p) "and with one, nothing is outstanding")
    (r:request-manage)
    (is-true (r::manage-request-wanted-p)
             "the send failed, so it is not a request outstanding — the flag is
set after the request and inside the BEST-EFFORT, so this fails towards asking
again rather than towards silence")
    ;; What a send that reaches river leaves behind.
    (setf (r::server-manage-requested r:*server*) t)
    (is-false (r::manage-request-wanted-p)
              "the second, third and Nth caller ask for a sequence that is
already coming")
    ;; :MANAGE-START, which is the top of RUN-MANAGE-SEQUENCE.
    (setf (r::server-manage-requested r:*server*) nil)
    (is-true (r::manage-request-wanted-p)
             "and it is cleared before the body of the sequence runs, so the
work done inside one can still ask for the next")))

(test the-default-layer-output-is-set-with-no-seat-and-follows-the-cursor
  "#269: SET-DEFAULT-LAYER-OUTPUT was only called inside the
SERVER-BINDINGS-DIRTY block of RUN-MANAGE-SEQUENCE, so a seatless session
never sent set_default and a default sent once went stale when the cursor
moved to another output.  The manage sequence itself must send it for the
current output every time."
  (let* ((world (c:make-world))
         (left (make-instance 'c:output :name "left"
                              :rect (c:make-rect 0 0 1000 800)))
         (right (make-instance 'c:output :name "right"
                               :rect (c:make-rect 1000 0 1000 800)))
         (left-layer (list :left-layer))
         (right-layer (list :right-layer))
         (sent '()))
    (setf (c:world-outputs world) (list left right)
          (c:prop left :layer-shell) left-layer
          (c:prop right :layer-shell) right-layer)
    (let ((r:*server* (make-instance 'r::server))
          (r:*world* world)
          (r::*unannounced-outputs* '())
          (r::*unplaced* '())
          (p:*policy* (policy))
          (p:*log-level* nil)
          (p:*debug-on-error* nil)
          (current left))
      (setf (r::server-manager r:*server*) :not-a-proxy
            (r::server-bindings-dirty r:*server*) nil
            (r::server-dirty r:*server*) nil
            (r::server-seats r:*server*) '())
      (let ((original-finish (symbol-function 'w:wm-manage-finish))
            (original-set-default (symbol-function 'w:layer-output-set-default))
            (original-current-output (symbol-function 'r:current-output)))
        (unwind-protect
             (progn
               (setf (symbol-function 'w:wm-manage-finish)
                     (lambda (manager) (declare (ignore manager)) nil)
                     (symbol-function 'w:layer-output-set-default)
                     (lambda (layer) (push layer sent) nil)
                     ;; Only the choice of output is stubbed; everything else
                     ;; in the manage sequence runs for real.
                     (symbol-function 'r:current-output)
                     (lambda () current))
               (r::run-manage-sequence)
               (is (equal (list left-layer) (reverse sent))
                   "a manage sequence with no seat still sent set_default")
               (is-false (r::server-bindings-dirty r:*server*))
               (setf current right)
               (r::run-manage-sequence)
               (is (equal (list left-layer right-layer) (reverse sent))
                   "a later sequence sent it for the output the cursor is on"))
          (setf (symbol-function 'w:wm-manage-finish) original-finish
                (symbol-function 'w:layer-output-set-default)
                original-set-default
                (symbol-function 'r:current-output) original-current-output))))))

(test a-caller-with-no-thread-yet-queues-instead-of-marshalling
  "NO SESSION AND NOT YET ARE DIFFERENT ANSWERS (#150).  IN-WM-THREAD-P says yes
when there is no window manager thread, because queueing work for a thread that
will never come deadlocks the caller -- that is how the integration harness
drives the model after a session has ended.  But START connects, binds the
registry and does a round trip before RUN-EVENT-LOOP takes the socket, and in
that window every thread used to look like the owner: a caller marshalled into
the buffer the session thread was about to write, which is #148's two writers
and one buffer, and a connection lost with `invalid object N'."
  (let ((r:*server* (make-instance 'r::server))
        (r::*session-starting* t)
        (r::*wm-thread* nil)
        (r::*wm-thread-queue* '())
        (p:*log-level* nil))
    (setf (r::server-manager r:*server*) :not-a-proxy)
    (is-false (r:in-wm-thread-p)
              "nobody owns the socket yet, and a session is on its way")
    (r:request-manage)
    (is-false (r::server-manage-requested r:*server*)
              "so the request is queued rather than sent")
    (is (= 1 (length r::*wm-thread-queue*))
        "and the loop will run it when it gets there")
    ;; And once there is no session at all, the old answer comes back.
    (let ((r::*session-starting* nil)
          (r::*wm-thread-queue* '()))
      (is-true (r:in-wm-thread-p)
               "with no session starting and none running, the caller runs it"))))

;;; ==================================================================
;;; FOCUS STEALING (#19)
;;; ==================================================================
;;;
;;; The problem is real and the naming has been wrong for thirty years: nobody
;;; "steals" anything, the window manager *gives* the cursor away.  These checks
;;; are about which arrivals get it.
;;;
;;; Every one of them opens a second window onto a session that is already using
;;; the first, because that is the only arrangement in which the question has an
;;; answer: with nothing focused, nothing can be stolen.

(defun focus-after-open (world)
  "The application the cursor is on, which is the cursor's own answer."
  (let ((window (c:world-focus-window world)))
    (and window (c:window-app-id window))))

(test the-default-is-that-a-new-window-takes-the-cursor
  (let ((world (fresh-world)) (pol (policy)))
    (p:on-window-open pol world (win "a"))
    (is (equal "a" (focus-after-open world)))
    (p:on-window-open pol world (win "b"))
    (is (equal "b" (focus-after-open world))
        ":ALWAYS is what every window manager of the last thirty years does")))

(test focus-stealing-off-means-the-cursor-stays-put
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-steal-policy* :never))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (is (equal "a" (focus-after-open world))
        "the window is placed and the cursor does not follow it")))

(test focus-new-windows-off-is-still-the-master-switch
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-new-windows* nil)
        (p:*focus-steal-policy* :always))
    (p:on-window-open pol world (win "a"))
    (p:on-window-open pol world (win "b"))
    (is (equal "a" (focus-after-open world))
        "the older switch still turns it off, whatever the newer mode says")))

(test smart-focus-follows-a-window-from-the-same-application
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-steal-policy* :smart))
    (p:on-window-open pol world (win "editor"))
    (p:note-user-activity)          ; the user is typing, right now
    (p:on-window-open pol world (win "editor"))
    (is (equal "editor" (focus-after-open world))
        "a second window from the application you are using is a continuation
of what you are doing, so it earns the cursor even mid-sentence")))

(test smart-focus-follows-a-dialog-because-something-asked-for-it
  "A dialog floats, so the decision is recorded on the window rather than
applied by ON-WINDOW-OPEN -- which answers NIL for a floated window and lets
PLACE-UNPLACED-WINDOWS give it a rectangle.  The float is made here the way the
runtime makes it, from that same prop."
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-steal-policy* :smart)
        (parent (win "gimp"))
        (dialog (win "gimp-preferences")))
    (setf (c:window-parent-window dialog) parent)
    (p:on-window-open pol world parent)
    (p:note-user-activity)          ; busy, so nothing else would be allowed
    (is (null (p:on-window-open pol world dialog)) "it floats, so it is untitled")
    (is-true (c:prop dialog :focus-on-open)
             "a window with a parent is an answer to a click that was made")
    (let ((r:*world* world) (p:*policy* pol) (p:*seat* nil))
      (r:float-window-now pol dialog :focus (c:prop dialog :focus-on-open))
      (is (eq dialog (c:world-focus-window world))
          "and the float slot is where the keyboard goes"))))

(test a-popup-that-may-not-take-focus-does-not-take-the-float-slot
  "The half of #19 that the float path would otherwise undo: FLOAT-WINDOW-NOW
used to hand the keyboard to every window it was given a rectangle for."
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-steal-policy* :smart)
        (popup (win "chat-popup")))
    (setf (c:window-parent-window popup) (win "chat"))
    (p:on-window-open pol world (win "editor"))
    (p:note-user-activity)
    (p:on-window-open pol world popup)
    (is-true (c:prop popup :focus-on-open)
             "a dialog is allowed, which is why this one is asked for by a
window that is live rather than a stranger")
    (let ((p:*focus-steal-policy* :never))
      (p:on-window-open pol world popup)
      (is-false (c:prop popup :focus-on-open) "and this mode refuses it")
      (let ((r:*world* world) (p:*policy* pol) (p:*seat* nil))
        (r:float-window-now pol popup :focus (c:prop popup :focus-on-open))
        (is (equal "editor" (focus-after-open world))
            "so it is placed, and the cursor stays where the user put it")))))

(test smart-focus-refuses-an-unasked-for-window-while-you-are-busy
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-steal-policy* :smart)
        (p:*float-dialogs* nil))
    (p:on-window-open pol world (win "editor"))
    (p:note-user-activity)
    (p:on-window-open pol world (win "chat"))
    (is (equal "editor" (focus-after-open world))
        "different application, no parent, a keystroke half a second ago: this
is an interruption and it does not get the keyboard")))

(test smart-focus-accepts-the-same-window-after-silence
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-steal-policy* :smart)
        (p:*focus-quiet-seconds* 0))
    (p:on-window-open pol world (win "editor"))
    (p:note-user-activity)
    (p:on-window-open pol world (win "mailer"))
    (is (equal "mailer" (focus-after-open world))
        "with the quiet threshold at zero, silence is what the machine has:
a window arriving now is most likely the one you launched")))

(test focus-quiet-p-reads-the-clock-and-not-a-mode
  (let ((p:*focus-quiet-seconds* 60)
        (p:*last-user-activity* nil))
    (is-true (p:focus-quiet-p)
             "nothing has happened yet, so nothing has been interrupted")
    (p:note-user-activity)
    (is-false (p:focus-quiet-p) "a keystroke a moment ago is not quiet")
    (let ((p:*focus-quiet-seconds* 0))
      (is-true (p:focus-quiet-p) "and a zero threshold is quiet immediately"))))

(test a-rule-still-wins-over-the-focus-stealing-mode
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-steal-policy* :never)
        (p:*window-rules* '(((:app-id "chat") :focus t))))
    (p:on-window-open pol world (win "editor"))
    (p:on-window-open pol world (win "chat"))
    (is (equal "chat" (focus-after-open world))
        "per-application exceptions are ordinary window rules: a whitelist
entry beats the mode, which is what makes the mode safe to switch on whole")))

(test a-rule-can-also-refuse-under-the-always-mode
  (let ((world (fresh-world)) (pol (policy))
        (p:*focus-steal-policy* :always)
        (p:*window-rules* '(((:app-id "chat") :focus nil))))
    (p:on-window-open pol world (win "editor"))
    (p:on-window-open pol world (win "chat"))
    (is (equal "editor" (focus-after-open world))
        "and a blacklist entry beats :ALWAYS, which is the case people file
bugs about")))

(test the-focus-stealing-command-sets-the-mode-and-says-so
  (let ((p:*focus-steal-policy* :always)
        (p:*echo-message* nil))
    (r:focus-steal :never)
    (is (eq :never p:*focus-steal-policy*) "the option moved")
    (is (search "never" (car p:*echo-message*))
        "and the echo area said which mode you are in")))

(test a-world-prints-how-many-windows-it-holds-not-how-many-are-tiled
  "The printed world is where a person first reads the number -- in a REPL, in a
log, in a backtrace.  Counting the tree alone said a world of two tiled windows
and a floating dialog held two windows (#140)."
  (let* ((world (fresh-world))
         (a (win "a"))
         (b (win "b"))
         (c (win "c"))
         (d (win "d")))
    (setf (c:world-root world)
          (c:make-stack (list (c:make-leaf a) (c:make-leaf b)) 0))
    (setf (c:world-scratchpad world) (list c))
    (setf (c:world-floats world)
          (list (make-instance 'c:floating-window :window d :anchor nil
                                                   :rect (c:make-rect 0 0 10 10))))
    (is (= 4 (c:world-window-count world)) "two tiled, one away, one floating")
    (is (search "4 window" (princ-to-string world))
        "and the printed world says so: ~a" (princ-to-string world))
    ;; A window the model forbids being in two places at once -- but the count
    ;; must not depend on that being true, or the number moves when a bug does.
    (setf (c:world-scratchpad world) (list a))
    (is (= 3 (c:world-window-count world))
        "a window recorded twice counts once")))

;;; ------------------------------- floats, which are part of the layout too

(defun float-count (world) (length (c:world-floats world)))

(test undo-of-a-float-does-not-leave-the-window-in-two-places
  "FLOATING IS A LAYOUT CHANGE: TOGGLE-FLOAT removes the window from the tree, so
it is recorded, and an undo that put the window back without taking the float
record away left it tiled *and* floating -- placed twice by the emitter, while
WORLD-WINDOWS deduplicated it into invisibility (#141)."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (p:on-window-open pol world b)
    (settle "start")
    (is (= 0 (float-count world)))
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (is (= 1 (float-count world)) "b is floating")
    (is (not (member b (c:node-windows (c:world-root world))))
        "and the tree does not mention it")
    (funcall (find-symbol "UNDO" r))
    (settle "undo")
    (is (member b (c:node-windows (c:world-root world))) "undo puts b back in the tree")
    (is (= 0 (float-count world)) "and stops it floating, so it is in one place")
    (funcall (find-symbol "REDO" r))
    (settle "redo")
    (is (= 1 (float-count world)) "redo floats it again")
    (is (not (member b (c:node-windows (c:world-root world)))) "and takes it out of the tree")))

(test undo-of-a-float-keeps-the-floating-flag-in-step
  "#300: RECONCILE-FLOATS rebuilt WORLD-FLOATS from the snapshot but never
updated WINDOW-FLOATING-P, so a tiled window kept saying it was floating and
could be put into the tree twice."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (is (c:window-floating-p b) "b floats before the undo")
    (funcall (find-symbol "UNDO" r))
    (settle "undo")
    (is (member b (c:node-windows (c:world-root world)))
        "undo puts b back in the tree")
    (is (not (c:window-floating-p b))
        "and clears the floating flag with the float record")
    (is (equal '(:tiled) (c:window-state world b))
        "so b is honestly reported as tiled, not floating")
    ;; The other direction: undo an unfloat, which restores a float record.
    (funcall (find-symbol "REDO" r))
    (settle "redo")
    (is (c:window-floating-p b) "redo floats b again")
    (funcall (find-symbol "UNFLOAT-WINDOW" r) b)
    (settle "unfloat")
    (is (not (c:window-floating-p b)) "unfloat tiles b")
    (funcall (find-symbol "UNDO" r))
    (settle "undo unfloat")
    (is (= 1 (float-count world)) "undo puts b back on the float list")
    (is (c:window-floating-p b)
        "and restores the floating flag the restored record implies")))

(test undo-refloats-an-unlisted-dialog-instead-of-losing-it
  "#299: a live floating window the restored snapshot did not list lost its
float record in RECONCILE-FLOATS and was then skipped by the unlisted-window
loop because WINDOW-FLOATING-P was still true.  It was alive, in no tree and
on no float list, so EMIT-FLOATS never emitted it and HIDE-UNPLACED-WINDOWS
hid it for ever."
  (let* ((world (fresh-world))
         (pol (policy))
         (server (make-instance 'r::server))
         (a (win "a"))
         (dialog (win "dialog"))
         (r:*world* world)
         (r:*server* server)
         (p:*policy* pol)
         (p:*seat* nil)
         (p:*echo-message* nil)
         (p:*log-level* nil)
         (r::*placement-attempts* (make-hash-table :test #'eq)))
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (settle "start")
    (setf (c:window-parent-window dialog) a)
    (is (null (p:on-window-open pol world dialog))
        "the dialog floats, so the policy answers with no tiled path")
    (r:float-window-now pol dialog)
    (setf (gethash a (r::server-windows server)) a
          (gethash dialog (r::server-windows server)) dialog)
    (settle "dialog")
    (funcall (find-symbol "UNDO" (find-package "LATTICEWM/RUNTIME")))
    (let ((float (c:float-of-window world dialog)))
      (is-true float "the unlisted dialog got its float record back")
      (is-true (c:window-floating-p dialog)
               "with the floating flag the restored record implies")
      (is (member :floating (c:window-state world dialog))
          "so WINDOW-STATE reports it as floating, not unplaced"))))

(defun float-rect-values (world window)
  "The rectangle WORLD has WINDOW floating at, as four numbers, or NIL."
  (let ((float (c:float-of-window world window)))
    (when float
      (let ((rect (c:float-rect float)))
        (list (c:rect-x rect) (c:rect-y rect) (c:rect-w rect) (c:rect-h rect))))))

(defun move-float-to (world window x y)
  "Put WINDOW's float at X,Y, keeping its size -- what a drag ends up doing."
  (let* ((float (c:float-of-window world window))
         (rect (c:float-rect float)))
    (setf (c:float-rect float)
          (c:make-rect x y (c:rect-w rect) (c:rect-h rect)))))

(test a-float-the-user-has-since-dragged-stays-put-through-an-unrelated-undo
  "#141's RULE, KEPT UNDER #147's: undoing something that had nothing to do with
the float must not move it.

This used to hold because a float move was not recorded at all -- the signature
was the tree and a float is not in the tree -- so the back door had to be closed
by keeping the *current* rectangle on the way back in.  Now that a move is its
own step, the door is closed from the other side: the snapshot holds the
rectangle from the moment it was taken, and every change to that rectangle since
is a step in front of it."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (move-float-to world b 111 222)
    ;; The hand came up, which is where a drag settles.
    (settle "drag a window")
    ;; A tiling change that has nothing to do with the float.
    (p:on-window-open pol world (win "c"))
    (settle "split")
    (funcall (find-symbol "UNDO" r))
    (settle "undo")
    (is (= 1 (float-count world)) "the float is still a float")
    (is (equal '(111 222) (subseq (float-rect-values world b) 0 2))
        "and it is where the user left it, not where the older snapshot saw it")))

(test a-float-move-is-a-step-and-undo-puts-the-rectangle-back
  "#147: MOVING A FLOAT IS THE WHOLE REASON TO FLOAT SOMETHING, and it was the
one layout change undo could not walk back -- the signature that decides whether
a step happened was the tree's, and the point of a float is that it is not in
the tree."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (let ((home (float-rect-values world b))
          (ring (find-symbol "UNDO-RING" r)))
      (let ((before-move (length (funcall ring))))
        (move-float-to world b 300 400)
        (settle "drag a window")
        (is (= (1+ before-move) (length (funcall ring))) "the move is a step"))
      (funcall (find-symbol "UNDO" r))
      (settle "undo")
      (is (= 1 (float-count world)) "it is still a float, not back in the tree")
      (is (equal home (float-rect-values world b))
          "and it is back at the rectangle the float was made with"))))

(test redo-puts-a-moved-float-back-where-the-hand-put-it
  "The other direction, which is where a snapshot taken by value rather than by
reference earns its keep: redo has to have the *dragged* rectangle to hand."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (move-float-to world b 300 400)
    (settle "drag a window")
    (funcall (find-symbol "UNDO" r))
    (settle "undo")
    (funcall (find-symbol "REDO" r))
    (settle "redo")
    (is (equal '(300 400) (subseq (float-rect-values world b) 0 2))
        "redo puts the float back where the hand left it")))

(test a-settle-that-moved-no-float-is-not-a-step
  "A SIGNATURE THAT IS TOO EAGER IS WORSE THAN ONE THAT IS TOO BLIND: an undo ring
full of steps nobody took, each of which walks back one nowhere.  A float's
anchor is a NODE OBJECT and a snapshot holds a copy of the tree, so identity in
the signature would do exactly that after every undo."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (ring (find-symbol "UNDO-RING" r))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (let ((settled (length (funcall ring))))
      (settle "nothing at all")
      (settle "nothing at all")
      (is (= settled (length (funcall ring)))
          "three settles over an unchanged world are one step, not three")
      (funcall (find-symbol "UNDO" r))
      (settle "undo")
      (funcall (find-symbol "REDO" r))
      (settle "redo")
      (is (= settled (length (funcall ring)))
          "and an undo and a redo do not leave steps behind them"))))

(test a-drag-is-one-step-and-one-undo-puts-the-whole-drag-back
  "THE POINTER IS THE FIFTH DOOR, and it is the only one a mouse has (#147).

APPLY-POINTER-DELTA runs once per motion event, so a step per delta would fill
the ring with a drag's interim rectangles and make undo a rewind button.  It is
one step, taken when the hand comes up, because that is the one moment the
rectangle is final."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (seat (make-instance (find-symbol "SEAT" r) :proxy nil))
         (ring (find-symbol "UNDO-RING" r))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (let ((home (float-rect-values world b))
          (settled (length (funcall ring))))
      (funcall (find-symbol "START-POINTER-OP" r) seat :move b)
      ;; River sends cumulative deltas from the start of the operation.
      (dolist (delta '((10 10) (20 25) (60 70)))
        (funcall (find-symbol "APPLY-POINTER-DELTA" r) seat
                 (first delta) (second delta)))
      (is (= settled (length (funcall ring)))
          "nothing is recorded while the hand is still down")
      (is (not (equal home (float-rect-values world b)))
          "and the window followed the pointer")
      (funcall (find-symbol "END-POINTER-OP" r) seat)
      (is (= (1+ settled) (length (funcall ring)))
          "letting go records one step for the whole gesture")
      (funcall (find-symbol "UNDO" r))
      (settle "undo")
      (is (equal home (float-rect-values world b))
          "and one undo puts the drag back, not a third of it"))))

(test the-rectangle-a-restore-hands-back-is-a-copy
  "AN UNDO AND A REDO MUST NOT LEAVE THE RING AND THE LIVE WORLD SHARING ONE
RECTANGLE, or the ring holds whatever the emitter last wrote into it -- and the
emitter writes into it every frame."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (move-float-to world b 300 400)
    (settle "drag a window")
    (funcall (find-symbol "UNDO" r))
    (settle "undo")
    (let ((live (c:float-rect (c:float-of-window world b)))
          (held (c:float-rect
                 (first (funcall (find-symbol "LAYOUT-SNAPSHOT-FLOATS" r)
                                 (first (funcall (find-symbol "REDO-RING" r))))))))
      (is (= 300 (c:rect-x held)) "redo has the dragged rectangle to hand")
      (is (not (eq live held)) "and it is not the object the world is using")
      (setf (c:rect-x live) 1)
      (is (= 300 (c:rect-x held))
          "so writing into the live rectangle does not write into the ring"))))

(test a-snapshot-carries-its-floats-and-their-own-rectangles
  (let* ((world (fresh-world))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (setf (c:world-floats world)
          (list (make-instance 'c:floating-window :window a :anchor nil
                                                   :rect (c:make-rect 1 2 3 4))))
    (let* ((snapshot (funcall (find-symbol "SNAPSHOT-LAYOUT" r)))
           (copy (first (funcall (find-symbol "LAYOUT-SNAPSHOT-FLOATS" r) snapshot))))
      (is (= 1 (length (funcall (find-symbol "LAYOUT-SNAPSHOT-FLOATS" r) snapshot))))
      (is (eq a (c:float-window copy)) "the snapshot names the same window")
      (is (not (eq (c:float-rect copy) (c:float-rect (first (c:world-floats world)))))
          "and has a rectangle of its own, so a snapshot is not something you edit")
      (is (= 3 (c:rect-w (c:float-rect copy)))))))

(test undo-of-a-minimize-leaves-the-window-in-one-place
  "MINIMIZING TAKES A WINDOW OUT OF THE TREE TOO, so it is recorded like a float
(#141 was the float half).  Undo puts the window back in the tree while it is
still minimized and still in the scratchpad -- and then RESTORE-WINDOW brings it
back a second time, because its old slot is not empty any more (the restored
tree filled it with the window itself), so the policy splits the cursor's pane
instead.  The window ends up twice in the tree, and river is told to tile one
surface in two places."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "MINIMIZE-WINDOW" r) b)
    (settle "minimize")
    (is (c:window-minimized-p b) "b is minimized")
    (is (not (member b (c:node-windows (c:world-root world))))
        "and out of the tree")
    (funcall (find-symbol "UNDO" r))
    (settle "undo")
    (is (member b (c:node-windows (c:world-root world))) "undo puts b back")
    (is (not (c:window-minimized-p b))
        "and it is tiled, so it is not still minimized")
    (is (not (member b (c:world-scratchpad world)))
        "nor in the scratchpad -- a window is in one place")
    (funcall (find-symbol "RESTORE-WINDOW" r) b)
    (settle "restore")
    (is (= 1 (count b (c:node-windows (c:world-root world))))
        "restoring it again does not put a second copy in the tree: ~d"
        (count b (c:node-windows (c:world-root world))))))

(test an-undo-that-unfloats-a-window-gives-the-keyboard-back
  "A FOCUS FLAG IS ABOUT A PLACE.  Clicking a float gives it the seat's keyboard
(`world-focused-float`), and UNFLOAT-WINDOW clears that on the way out -- but a
restore reconciles the float list wholesale, so a seat whose only claim was the
float it was pointing at keeps a focus that no longer exists.  The emitter reads
a focused float as \"the keyboard is elsewhere\", so the tiled window under the
cursor would be drawn as unfocused (#143)."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (setf (c:world-focused-float world) (c:float-of-window world b))
    (is (not (null (c:world-focused-float world))) "b's float has the keyboard")
    (funcall (find-symbol "UNDO" r))
    (settle "undo")
    (is (null (c:world-floats world)) "the float is gone")
    (is (null (c:world-focused-float world))
        "and no seat is holding a keyboard for a float that is not there")))

(test an-undo-that-keeps-a-float-leaves-the-keyboard-on-it
  "THE OTHER HALF OF #143, and the symptom is a misdirected verb rather than a
stale flag.  A seat's focus on a float is the float RECORD, and
FORGET-UNPLACED-FLOAT-FOCUS asks whether that exact object is still on the list —
by EQ.  So a restore that rebuilt the identity of every record, rather than only
its rectangle, dropped the keyboard on every undo, and the next `toggle-float' —
meaning \"put this one back\" — floated the tiled window *beside* it instead.  Caught
by the integration suite on the first run against a real compositor, which is the
only place a drag, an undo and a keypress happen in that order."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (let ((float (c:float-of-window world b)))
      (setf (c:world-focused-float world p:*seat*) float)
      (move-float-to world b 300 400)
      (settle "drag a window")
      (funcall (find-symbol "UNDO" r))
      (settle "undo")
      (is (eq float (c:world-focused-float world p:*seat*))
          "the seat still holds the same float record, not a copy of it")
      (is (eq b (funcall (find-symbol "FOCUSED-WINDOW" r)))
          "so the keyboard is still on the float")
      (funcall (find-symbol "TOGGLE-FLOAT" r))
      (is (not (c:window-floating-p b)) "and toggle-float puts the float back")
      (is (not (c:window-floating-p a)) "rather than floating its neighbour")
      (is (equal '("a" "b")
                 (sort (mapcar #'c:window-app-id (c:node-windows (c:world-root world)))
                       #'string<))
          "with both windows in the tree"))))

(defun anchor-table (node)
  "A render index holding NODE at one rectangle, as a relayout would leave one.

KEYED BY THE NODE, which is what FLOAT-PLACED-RECT and ANCHOR-FLOAT look up; a
table keyed by paths (as one older test builds) answers nothing and made a
silent no-op look like a passing check."
  (let ((table (make-hash-table :test #'eq)))
    (setf (gethash node table) (c:make-rect 50 50 800 600))
    table))

(defun a-pane-node (world window)
  "The leaf in WORLD's tree that holds WINDOW -- a node, to anchor a float to."
  (c:leaf-holding (c:world-root world) window))

(test an-anchored-float-still-hangs-on-its-pane-after-an-undo
  "A NODE OBJECT DOES NOT SURVIVE A COPY (#149).  The snapshot copies the tree, so
the anchor a float record points at is a node of the tree the snapshot was taken
FROM.  Undo installs the copy, and that object is then in no tree at all — the
render index has no rectangle for it, so the float is not placed and, since #145,
not drawn either.  Found while putting float moves on the undo ring, and the
symptom is the one nobody would guess: `undo' makes a picture-in-picture vanish."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (let ((anchor (a-pane-node world a)))
      (setf (c:prop world :rect-index) (anchor-table anchor))
      (setf (c:float-anchor (c:float-of-window world b)) anchor
            (c:float-rect (c:float-of-window world b)) (c:make-rect 12 34 300 200))
      ;; A settle, so the anchor is part of what the snapshot is of rather than
      ;; part of the change the undo below is meant to walk back.
      (settle "anchor-float")
      ;; A tiling change that has nothing to do with the float, so there is
      ;; something to undo.
      (p:on-window-open pol world (win "c"))
      (settle "split")
      (funcall (find-symbol "UNDO" r))
      (settle "undo")
      (let* ((float (c:float-of-window world b))
             (now (and float (c:float-anchor float))))
        (is (not (null float)) "the float survives the undo")
        (is (not (null now)) "and it still has an anchor")
        (is (eq (a-pane-node world a) now)
            "which is the pane at that path in the tree that came back")
        ;; A relayout indexes whatever nodes are current, so index the pane in
        ;; the tree that came back, not the anchor the float is holding -- which
        ;; is the difference this test is about.
        (setf (c:prop world :rect-index) (anchor-table (a-pane-node world a)))
        (is (equal '(62 84 300 200)
                   (let ((rect (c:float-placed-rect float (c:prop world :rect-index))))
                     (and rect (list (c:rect-x rect) (c:rect-y rect)
                                     (c:rect-w rect) (c:rect-h rect)))))
            "so it is placed again: the pane's rectangle plus the offset")))))

(test an-undo-of-an-anchor-float-gives-the-anchor-back
  "THE OTHER DIRECTION, which #147 made possible: anchoring changes the float's
rectangle (it re-expresses it against the pane) and the anchor itself, so it is
a step.  Undo has to give back both -- an unanchored float at the rectangle it
had -- rather than un-widening it while leaving it tied to the pane."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world b)
    (settle "start")
    (funcall (find-symbol "FLOAT-AWAY-FROM-TREE" r) pol b)
    (settle "float")
    (let ((anchor (c:resolve-path (c:world-root world) '(0))))
      (setf (c:prop world :rect-index) (anchor-table anchor)))
    (setf (c:float-rect (c:float-of-window world b)) (c:make-rect 90 90 300 200))
    ;; A settle first: a rectangle set without one is part of the next change,
    ;; so undoing the anchor would take it away as well and the test would be
    ;; asserting the wrong thing in a way that still passed.
    (settle "place the float")
    (setf (c:world-focused-float world p:*seat*) (c:float-of-window world b))
    (funcall (find-symbol "ANCHOR-FLOAT" r) '(0))
    (settle "anchor-float")
    (is (not (null (c:float-anchor (c:float-of-window world b))))
        "the float is anchored")
    (funcall (find-symbol "UNDO" r))
    (settle "undo")
    (let* ((float (c:float-of-window world b))
           (rect (c:float-rect float)))
      (is (null (c:float-anchor float)) "and undo lets go of the pane again")
      (is (equal '(90 90 300 200)
                 (list (c:rect-x rect) (c:rect-y rect) (c:rect-w rect) (c:rect-h rect)))
          "with the rectangle it had before it was anchored, not the offset"))))

(test a-float-anchored-to-nothing-the-tree-holds-survives-a-restore
  "ANCHOR-PATHS ONLY RECORDS ANCHORS THAT WERE IN THE TREE, and a float whose
anchor was already elsewhere has no path to follow.  The restore leaves that
anchor alone rather than guessing: an incorrect anchor places the window
somewhere it has never been, which reads as a bug in the layout."
  (let* ((world (fresh-world))
         (r (find-package "LATTICEWM/RUNTIME"))
         (b (win "b"))
         (stray (c:make-leaf)))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (setf (c:world-floats world)
          (list (make-instance 'c:floating-window :window b :anchor stray
                                                   :rect (c:make-rect 1 2 3 4))))
    (let ((snap (funcall (find-symbol "SNAPSHOT-LAYOUT" r))))
      (is (null (funcall (find-symbol "LAYOUT-SNAPSHOT-ANCHOR-PATHS" r) snap))
          "no path is recorded for an anchor the tree does not hold")
      (funcall (find-symbol "RESTORE-SNAPSHOT" r) snap)
      (is (eq stray (c:float-anchor (c:float-of-window world b)))
          "and the anchor it had is left where it was"))))

(test a-window-that-already-has-a-place-is-not-placed-again
  "`*UNPLACED*` is the arrival list, and PLACE-UNPLACED-WINDOWS drains it by
asking the policy to open each window.  A restore can put a window the
compositor announced but this program has not yet placed into the tree from a
snapshot, and then the manage pass placed it a second time -- a world of two
windows ending up with three and one of them twice (#144)."
  (let* ((world (fresh-world))
         (pol (policy))
         (r (find-package "LATTICEWM/RUNTIME"))
         (a (win "a"))
         (b (win "b")))
    (setf (symbol-value (find-symbol "*WORLD*" r)) world)
    (fresh-undo-state world)
    (p:on-window-open pol world a)
    (p:on-window-open pol world b)
    (settle "start")
    (let ((before (length (c:node-windows (c:world-root world)))))
      (setf (symbol-value (find-symbol "*UNPLACED*" r)) (list b))
      (funcall (find-symbol "PLACE-UNPLACED-WINDOWS" r))
      (is (= before (length (c:node-windows (c:world-root world))))
          "a window that is already tiled is not placed again")
      (is (= 1 (count b (c:node-windows (c:world-root world))))
          "and appears exactly once")
      ;; AND THE GUARD DOES NOT TURN THE MANAGE PASS OFF: a window with no place
      ;; is still placed.
      (let ((d (win "d")))
        (setf (symbol-value (find-symbol "*UNPLACED*" r)) (list d))
        (funcall (find-symbol "PLACE-UNPLACED-WINDOWS" r))
        (is (= (1+ before) (length (c:node-windows (c:world-root world))))
            "a window with no place is still placed by the manage pass")))))

;;; ------------------------------------------- #207, #209: the runtime family

(test closing-a-focused-float-clears-every-seats-keyboard
  "A float that closes must not stay in any seat's focused-float slot (#207).
The dead record kept LEAF-FOCUS-STATE drawing the real tiled focus as a cursor
pane, made CURSOR-ON-EMPTY-PANE-P refuse to spawn, and left FOCUS-FLOAT
cycling around a record no longer in WORLD-FLOATS."
  (let* ((world (fresh-world))
         (pol (policy))
         (server (make-instance 'r::server))
         (other-seat :another-seat)
         (window (win "floaty"))
         (r:*world* world)
         (p:*policy* pol)
         (p:*seat* nil)
         (r:*server* server))
    (p:on-window-open pol world window)
    (r:float-away-from-tree pol window)
    (let ((float (c:float-of-window world window)))
      (setf (c:world-focused-float world) float
            (c:world-focused-float world other-seat) float)
      (r::detach-window window)
      (is (null (c:world-focused-float world))
          "the default seat is no longer holding the dead float")
      (is (null (c:world-focused-float world other-seat))
          "and neither is a seat that had it too"))))

(defclass flaky-on-open-policy (p:conventional-policy)
  ((fails :initform t :accessor flaky-policy-fails))
  (:documentation "A policy whose ON-WINDOW-OPEN signals until told otherwise."))

(defmethod p:on-window-open ((policy flaky-on-open-policy) world (window c:window))
  (if (flaky-policy-fails policy)
      (error "on-window-open is broken")
      (call-next-method)))

(defclass stubborn-on-open-policy (p:conventional-policy)
  ((calls :initform 0 :accessor stubborn-policy-calls))
  (:documentation "A policy whose ON-WINDOW-OPEN always signals, counting calls."))

(defmethod p:on-window-open ((policy stubborn-on-open-policy)
                             world (window c:window))
  (declare (ignore world window))
  (incf (stubborn-policy-calls policy))
  (error "on-window-open is broken forever"))

(test an-on-window-open-error-keeps-the-window-for-the-next-pass
  "A policy error costs one delayed placement, not the window (#209).
PLACE-UNPLACED-WINDOWS clears the arrival list before the guarded call, so a
window whose placement signalled was neither in the tree, floating, nor put
away -- and the next manage sequence had no way to retry it."
  (let* ((world (fresh-world))
         (pol (make-instance 'flaky-on-open-policy))
         (server (make-instance 'r::server))
         (window (win "stranded"))
         (r:*world* world)
         (p:*policy* pol)
         (p:*seat* nil)
         (r:*server* server)
         (r::*unplaced* (list window)))
    (r::place-unplaced-windows)
    (is (member window r::*unplaced*)
        "the window is put back in the arrival list for another attempt")
    (is (null (c:leaf-holding (c:world-root world) window))
        "and the failed pass did not pretend it was placed")
    (setf (flaky-policy-fails pol) nil)
    (r::place-unplaced-windows)
    (is (null r::*unplaced*) "the next pass drains it")
    (is (member window (c:node-windows (c:world-root world)))
        "and the window is finally in the tree")))

(test a-window-that-can-never-be-placed-stops-being-requeued
  "A policy whose ON-WINDOW-OPEN always fails used to have its window pushed
back into *UNPLACED* and another manage sequence requested on every pass, with
no attempt cap (#265): the window manager spun for ever on one window.  Retries
are bounded now, after which the window is left unplaced and no longer retried."
  (let* ((world (fresh-world))
         (pol (make-instance 'stubborn-on-open-policy))
         (server (make-instance 'r::server))
         (window (win "hopeless"))
         (r:*world* world)
         (p:*policy* pol)
         (p:*seat* nil)
         (r:*server* server)
         (r::*unplaced* (list window))
         (r::*placement-attempts* (make-hash-table :test #'eq)))
    (dotimes (i 100)
      (r::place-unplaced-windows))
    (is (null r::*unplaced*)
        "after the retry cap the window is no longer re-queued")
    (is (= r::+placement-attempts+ (stubborn-policy-calls pol))
        "and ON-WINDOW-OPEN is not asked again after the cap: ~d calls"
        (stubborn-policy-calls pol))
    (is (null (c:leaf-holding (c:world-root world) window))
        "the window is left where it was, unplaced")))

(test window-rules-reference-names-every-accepted-key
  "The *window-rules* reference enumerated every override key but the two
that open a window snapped or pinned, though +WINDOW-RULE-KEYS+ and
ON-WINDOW-OPEN honour both -- so a reader would take them for typos (#257).
The option text is what --list-options and the generated documents print."
  (let ((documentation (p:option-documentation :window-rules)))
    (dolist (key p::+window-rule-keys+)
      (is-true (search (string-downcase (format nil "~s" key)) documentation)
               "the option's reference lists ~s" key))))

;;; ----------------------------------------- #244/#245: removing a pane

(test remove-pane-on-a-single-pane-workspace-empties-it-in-place
  "Removing the only pane of a workspace must not delete the workspace node
from the workspace stack and renumber every later workspace (D19)."
  (let* ((world (c:make-world
                 :root (c:make-stack (list (c:make-leaf) (c:make-leaf)) 0)))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*seat* nil)
         (p:*echo-message* nil))
    (setf (c:world-cursor world) '(0))
    (r:remove-pane)
    (is (= 2 (c:container-count (c:world-workspaces world)))
        "the workspace stack still has both workspaces")
    (is (null (c:leaf-window (c:child-at (c:world-workspaces world) 0)))
        "the first workspace survives as an empty pane")
    (is (equal '(0) (c:world-cursor world))
        "and the cursor stays on it")))

(test remove-pane-on-an-occupied-pane-closes-its-window
  "Removing a pane that holds a window must dispose of the window through the
ordinary close path rather than ignoring it and leaving it alive in no place."
  (let* ((window (win "a"))
         (world (c:make-world
                 :root (c:make-stack
                        (list (c:make-split :horizontal
                                            (list (c:make-leaf window)
                                                  (c:make-leaf)))
                              (c:make-leaf))
                        0)))
         (r:*server* (make-instance 'r::server))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*seat* nil)
         (p:*echo-message* nil))
    (setf (c:window-proxy window) :proxy
          (c:world-cursor world) '(0 0))
    (r:remove-pane)
    (is (member window (r::server-pending-closes r:*server*))
        "the window was asked to close through the normal path")
    (is (null (c:leaf-holding (c:world-root world) window))
        "its leaf went with the pane")
    (is (= 2 (c:container-count (c:world-workspaces world)))
        "both workspaces remain")
    (is (null (c:leaf-window (c:child-at (c:world-workspaces world) 0)))
        "and the vacated pane collapsed to an empty leaf in place")))


;;; ------------------------------------- #246/#263: restoring shows the home workspace

(defvar *restore-workspace-changes* nil
  "Workspace indices reported to :WORKSPACE-CHANGED by the restore tests.")

(defun note-restore-workspace-change (index)
  (push index *restore-workspace-changes*))

(test restoring-a-minimized-window-shows-its-home-workspace
  "ON-RESTORE moves the cursor to the window's home slot, and a cursor move
does not switch the output.  Restoring a window whose home is on another
workspace used to leave the screen on the old workspace while the restored
window and the keyboard focus were on a workspace no output displayed."
  (let* ((window (win "w"))
         (world (c:make-world
                 :root (c:make-stack (list (c:make-leaf window)
                                           (c:make-leaf))
                                     0)))
         (output (make-instance 'c:output :name "one"
                                :rect (c:make-rect 0 0 1000 800)))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*seat* nil)
         (p:*echo-message* nil))
    (setf (c:world-outputs world) (list output)
          (c:prop output :workspace) 0
          (c:world-cursor world) '(0))
    (r:minimize-window window)
    (r:workspace 2)
    (is (= 1 (c:prop output :workspace)))
    (r:restore-last)
    (is (= 0 (c:prop output :workspace))
        "the output now displays the restored window's workspace")
    (is (equal '(0) (c:world-cursor world)))
    (is (eq window (r:current-window))
        "and the restored window is the one on screen")))

(test restoring-announces-the-workspace-switch-it-makes
  "RESTORE-WINDOW changes the output's displayed workspace, and before #263 it
did that by calling SHOW-WORKSPACE-ON directly with no :workspace-changed
announcement, so extensions following the documented hook kept showing the
workspace that was left."
  (let* ((window (win "w"))
         (world (c:make-world
                 :root (c:make-stack (list (c:make-leaf window)
                                           (c:make-leaf))
                                     0)))
         (output (make-instance 'c:output :name "one"
                                :rect (c:make-rect 0 0 1000 800)))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*seat* nil)
         (p:*hooks* (make-hash-table :test #'eq))
         (p:*echo-message* nil)
         (*restore-workspace-changes* nil))
    (setf (c:world-outputs world) (list output)
          (c:prop output :workspace) 0
          (c:world-cursor world) '(0))
    (p:add-hook :workspace-changed 'note-restore-workspace-change)
    (r:minimize-window window)
    (r:workspace 2)
    (setf *restore-workspace-changes* nil)
    (r:restore-last)
    (is (= 0 (c:prop output :workspace)))
    (is (equal '(0) *restore-workspace-changes*)
        "the restored switch is announced with the workspace index it landed on")))

(test restoring-all-windows-shows-the-workspace-they-came-back-to
  (let* ((window (win "w"))
         (world (c:make-world
                 :root (c:make-stack (list (c:make-leaf window)
                                           (c:make-leaf))
                                     0)))
         (output (make-instance 'c:output :name "one"
                                :rect (c:make-rect 0 0 1000 800)))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*seat* nil)
         (p:*echo-message* nil))
    (setf (c:world-outputs world) (list output)
          (c:prop output :workspace) 0
          (c:world-cursor world) '(0))
    (r:minimize-window window)
    (r:workspace 2)
    (is (= 1 (r:restore-all)))
    (is (= 0 (c:prop output :workspace))
        "restore-all leaves the screen on the restored window's workspace")
    (is (eq window (r:current-window)))))

(test a-start-that-cannot-connect-leaves-no-session-starting
  "#336: a failed connect returns from START before the cleanup that clears
*SESSION-STARTING*, leaving every later caller queued for a thread that never
ran.  The connect now happens inside the unwind-protect, so the flag is cleared
however the start ends."
  (let ((r:*world* (fresh-world))
        (r:*server* nil)
        (r::*session-starting* nil)
        (r::*session-restored* t)
        (r::*shutdown-run* nil)
        (r::*layout-saving-enabled* nil)
        (p:*emergency-thunks* '())
        (p:*hooks* (make-hash-table :test #'eq))
        (p:*log-file* nil)
        (p:*log-level* nil)
        (p:*log-stream* (make-broadcast-stream))
        (sb-ext:*invoke-debugger-hook* sb-ext:*invoke-debugger-hook*)
        (*debugger-hook* *debugger-hook*)
        (*error-output* (make-broadcast-stream)))
    (let ((original (symbol-function 'r::connect-to-compositor)))
      (unwind-protect
           (progn
             (setf (symbol-function 'r::connect-to-compositor)
                   (lambda ()
                     (error 'r::cannot-start
                            :summary "no compositor in this test")))
             (is (null (r:start :config nil :restore nil :save nil))
                 "a connect that cannot start makes START return NIL")
             (is (null r::*session-starting*)
                 "and leaves *SESSION-STARTING* cleared rather than stuck true")
             (is-true (r:in-wm-thread-p)
                      "so later callers run in place instead of queueing forever"))
        (setf (symbol-function 'r::connect-to-compositor) original)))))

(test start-clears-timers-animations-and-capture-state-left-by-a-previous-session
  "#341: a dumped image carries *TIMERS* (and the frame clock and capture jobs),
so a resumed session -- or a second START in one image -- inherited the old
session's timers and fired them against the new world.  START clears the
per-session runtime state before it loads the configuration."
  (let ((r:*world* (fresh-world))
        (r:*server* nil)
        (r::*timers* (make-hash-table :test #'equal))
        (r::*animations* (make-hash-table :test #'eq))
        (r::*animation-origin* nil)
        (r::*capture-current* nil)
        (r::*capture-queue* '())
        (r::*sync-capture-active* nil)
        (r::*wm-thread-queue* '())
        (r::*session-starting* nil)
        (r::*session-restored* t)
        (r::*shutdown-run* nil)
        (r::*layout-saving-enabled* nil)
        (p:*emergency-thunks* '())
        (p:*hooks* (make-hash-table :test #'eq))
        (p:*log-file* nil)
        (p:*log-level* nil)
        (p:*log-stream* (make-broadcast-stream))
        (sb-ext:*invoke-debugger-hook* sb-ext:*invoke-debugger-hook*)
        (*debugger-hook* *debugger-hook*)
        (*error-output* (make-broadcast-stream)))
    (r:add-timer :idle-lock 60 (lambda () nil))
    (r:start-animation :probe)
    (setf r::*capture-current* (r::%make-capture-job))
    (is (plusp (hash-table-count r::*timers*))
        "the old session left timers behind")
    (is (plusp (hash-table-count r::*animations*)))
    (let ((original (symbol-function 'r::connect-to-compositor)))
      (unwind-protect
           (progn
             (setf (symbol-function 'r::connect-to-compositor)
                   (lambda ()
                     (error 'r::cannot-start
                            :summary "no compositor in this test")))
             (is (null (r:start :config nil :restore nil :save nil)))
             (is (zerop (hash-table-count r::*timers*))
                 "START clears the previous session's timers before loading configuration")
             (is (zerop (hash-table-count r::*animations*))
                 "and stops its animations")
             (is (null r::*animation-origin*)
                 "the frame clock is not left running")
             (is (null r::*capture-current*)
                 "and no capture job outlives the session that made it"))
        (setf (symbol-function 'r::connect-to-compositor) original)))))

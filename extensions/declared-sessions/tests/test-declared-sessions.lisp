;;;; tests/test-declared-sessions.lisp --- What should be open, said out loud.

(defpackage #:declared-sessions/tests
  (:use #:cl #:fiveam)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime)
                    (#:t* #:latticewm/tests)
                    (#:ds #:declared-sessions))
  (:export #:run-all))

(in-package #:declared-sessions/tests)

(def-suite declared-sessions :description "Sessions from a file.")
(in-suite declared-sessions)

(t*:register-extension-suite "DECLARED-SESSIONS/TESTS" "DECLARED-SESSIONS")

(defun run-all ()
  "Run the DECLARED-SESSIONS suite (called through RUN-ALL's registry walk)."
  (let ((results (run 'declared-sessions)))
    (explain! results)
    (values (results-status results) (length results))))

(defun fresh-sessions-directory ()
  (let ((dir (merge-pathnames (format nil "ds-test-~d-~d/"
                                      (sb-posix:getpid) (random (expt 2 30)))
                              (uiop:temporary-directory))))
    (ensure-directories-exist dir)))

(defun write-session (name text)
  "Write a manifest into the test sessions directory."
  (let ((file (merge-pathnames (make-pathname :name name :type "lisp")
                               ds::*sessions-directories*)))
    (with-open-file (out file :direction :output :if-exists :supersede
                              :if-does-not-exist :create)
      (write-string text out))
    name))

(defvar *spawned* '())

(defmacro with-sessions (&body body)
  `(let ((ds::*sessions-directories* (fresh-sessions-directory))
         (ds::*pending-arrivals* '())
         ;; Tests must never run a manifest's commands for real: the spawn
         ;; seam records what WOULD have been launched.
         (ds::*spawn-function* (lambda (argv)
                                 (push (copy-list argv) *spawned*)))
         (*spawned* '())
         (p:*hooks* (make-hash-table :test #'eq))
         (r:*world* (c:make-world))
         (p:*policy* (make-instance 'p:conventional-policy)))
     (ds:enable)
     (unwind-protect (progn ,@body)
       (ds:disable))))

;;; ---------------------------------------------------------------- tests

(test manifests-spawn-through-the-seam
  "A loaded session records exactly what it WOULD launch -- and in tests,
records instead of launching, because a test suite has no business opening
windows on anybody's desktop."
  (with-sessions
    (write-session "work"
                   "(workspace 1
                      (split :horizontal
                             (app \"emacsclient -c\")
                             (app \"foot\")))")
    (is (equal "work" (ds:load-session "work")))
    (is (= 2 (length *spawned*)))
    (is (member '("emacsclient" "-c") *spawned* :test #'equal)
        "the emacsclient command was recorded")
    (is (member '("foot") *spawned* :test #'equal)
        "and so was the foot command")))
(test skeleton-is-built-before-the-windows-exist
  "Loading a session grows the workspace list and builds the declared split
as empty panes -- the panes wait for the windows, not the other way round."
  (with-sessions
    (write-session "work"
                   "(workspace 1
                      (split :horizontal
                             (app \"emacsclient -c\")
                             (app \"foot\")))")
    (ds:load-session "work")
    (is (= 1 (c:container-count (c:world-workspaces r:*world*))))
    (let ((node (c:child-at (c:world-workspaces r:*world*) 0)))
      (is (= 2 (length (c:node-leaves node))) "two declared panes")
      (is (= 0 (length (c:node-windows node))) "and no windows yet"))
    (is (= 2 (length (ds:pending-arrivals)))
        "two arrivals pending")))

(test arrivals-answer-placement-with-a-path
  "A window whose app-id is pending gets its pane's path as a :PATH rule --
which is how the window finds the pane that was built for it."
  (with-sessions
    (write-session "solo" "(workspace 1 (app \"foot\"))")
    (ds:load-session "solo")
    ;; The bridge answers through :WINDOW-RULE like placement asks.
    (let ((answers (p:run-hooks :window-rule
                                (make-instance 'c:window :app-id "foot"))))
      (is (equal '((:path (0))) (remove nil answers))
          "the pending arrival names its pane"))))

(test paths-distinguish-siblings-in-a-split
  "Two applications declared in one split get two different panes."
  (with-sessions
    (write-session "split"
                   "(workspace 1 (split :horizontal
                                        (app \"a\")
                                        (app \"b\")))")
    (ds:load-session "split")
    (let ((left (p:run-hooks :window-rule
                             (make-instance 'c:window :app-id "a")))
          (right (p:run-hooks :window-rule
                              (make-instance 'c:window :app-id "b"))))
      (is (equal '((:path (0 0))) (remove nil left)))
      (is (equal '((:path (0 1))) (remove nil right))))))

(test filling-consumes-one-arrival-per-window
  "When a window arrives, its arrival retires; two terminals declared means
two arrivals exist, each window consumes its own."
  (with-sessions
    (write-session "two"
                   "(workspace 1 (split :horizontal
                                        (app \"foot\")
                                        (app \"foot\")))")
    (ds:load-session "two")
    (is (= 2 (length (ds:pending-arrivals))))
    ;; First terminal arrives.
    (p:run-hooks :window-opened (make-instance 'c:window :app-id "foot"))
    (is (= 1 (length (ds:pending-arrivals))))
    ;; Second arrives.
    (p:run-hooks :window-opened (make-instance 'c:window :app-id "foot"))
    (is (= 0 (length (ds:pending-arrivals))) "all filled")))

(test a-window-placed-by-another-extension-does-not-retire-this-promise
  "Two extensions may each wait for the same app-id at different panes.  The
window is placed by one extension's :PATH rule; the other extension's
:WINDOW-OPENED handler must not consume its own arrival just because the
app-id matches (#327)."
  (unless (find-package "AUTO-RESPAWN")
    (asdf:load-system "auto-respawn"))
  (let* ((auto-respawn (find-package "AUTO-RESPAWN"))
         (ar-enable (find-symbol "ENABLE" auto-respawn))
         (ar-disable (find-symbol "DISABLE" auto-respawn))
         (ar-pending (find-symbol "*PENDING-ARRIVALS*" auto-respawn)))
    ;; Scenario one: AUTO-RESPAWN's rule answers first and places the window;
    ;; DECLARED-SESSIONS must keep its own arrival for the pane it promised.
    (with-sessions
      (write-session "both-extensions"
                     "(workspace 1 (split :horizontal
                                          (app \"foot\")
                                          (app \"bar\")))")
      (is (equal "both-extensions" (ds:load-session "both-extensions")))
      (progv (list ar-pending) (list (list (cons "foot" '(0 1))))
        (funcall ar-enable)
        (unwind-protect
             (let ((window (make-instance 'c:window :app-id "foot")))
               (is-true (p:on-window-open p:*policy* r:*world* window))
               (is (equal '(0 1) (ds::leaf-path-of-window window))
                   "auto-respawn's rule is the one that placed the window")
               (p:run-hooks :window-opened window)
               (is (equal '(0 0) (cdr (assoc "foot" ds::*pending-arrivals*
                                             :test #'equal)))
                   "declared-sessions keeps the promise it did not fill")
               (is (null (symbol-value ar-pending))
                   "auto-respawn's promise was the one filled"))
          (funcall ar-disable))))
    ;; Scenario two: the reverse hook order.  DECLARED-SESSIONS places the
    ;; window and consumes its own arrival; AUTO-RESPAWN must keep its own.
    (with-sessions
      (ds:disable)
      (write-session "reverse-order"
                     "(workspace 1 (split :horizontal
                                          (app \"foot\")
                                          (app \"bar\")))")
      (progv (list ar-pending) (list (list (cons "foot" '(0 1))))
        (funcall ar-enable)
        (ds:enable)
        (unwind-protect
             (progn
               (is (equal "reverse-order" (ds:load-session "reverse-order")))
               (let ((window (make-instance 'c:window :app-id "foot")))
                 (is-true (p:on-window-open p:*policy* r:*world* window))
                 (is (equal '(0 0) (ds::leaf-path-of-window window))
                     "declared-sessions' rule placed the window")
                 (p:run-hooks :window-opened window)
                 (is (equal (list (cons "foot" '(0 1)))
                            (symbol-value ar-pending))
                     "auto-respawn keeps the promise it did not fill")
                 (is (equal (list (cons "bar" '(0 1)))
                            ds::*pending-arrivals*)
                     "declared-sessions consumed only its own arrival")))
          (funcall ar-disable))))))

(test a-floated-or-minimized-window-leaves-the-promise-for-its-pane
  "A window of the promised app-id that floats (a dialog) or is minimized has
not filled the pane promised to the tiled window still to come (#333)."
  (with-sessions
    (write-session "solo" "(workspace 1 (app \"foot\"))")
    (is (equal "solo" (ds:load-session "solo")))
    (let ((dialog (make-instance 'c:window :app-id "foot")))
      (setf (c:window-parent-window dialog)
            (make-instance 'c:window :app-id "foot"))
      (p:on-window-open p:*policy* r:*world* dialog)
      (is-true (c:window-floating-p dialog) "the dialog floated")
      (p:run-hooks :window-opened dialog)
      (is (equal (list (cons "foot" '(0)))
                 ds::*pending-arrivals*)
          "the float leaves the promised pane waiting"))
    (let ((p:*window-rules* '(((:app-id "foot") :minimize t)))
          (stashed (make-instance 'c:window :app-id "foot")))
      (p:on-window-open p:*policy* r:*world* stashed)
      (is-true (c:window-minimized-p stashed) "the rule minimized it")
      (p:run-hooks :window-opened stashed)
      (is (equal (list (cons "foot" '(0)))
                 ds::*pending-arrivals*)
          "the minimized window leaves the promised pane waiting"))
    ;; The tiled window the pane was promised to now fills it.
    (let ((window (make-instance 'c:window :app-id "foot")))
      (is-true (p:on-window-open p:*policy* r:*world* window))
      (is (equal '(0) (ds::leaf-path-of-window window))
          "the tiled window landed at the promised path")
      (p:run-hooks :window-opened window)
      (is (null ds::*pending-arrivals*) "and consumed its own promise"))))

(test unknown-applications-do-not-consume-a-slot
  "A window whose app-id nothing waits for leaves the arrivals alone."
  (with-sessions
    (write-session "one" "(workspace 1 (app \"foot\"))")
    (ds:load-session "one")
    (p:run-hooks :window-opened (make-instance 'c:window :app-id "firefox"))
    (is (= 1 (length (ds:pending-arrivals)))
        "still waiting for foot")))

(test occupied-workspaces-are-left-alone
  "The declaration describes what SHOULD be open, not permission to drop
what IS: a workspace holding windows is skipped with a note."
  (with-sessions
    ;; Put a window on workspace one first.
    (p:on-window-open p:*policy* r:*world*
                      (make-instance 'c:window :app-id "live-window"))
    (write-session "grabby" "(workspace 1 (app \"new-thing\"))")
    (ds:load-session "grabby")
    (is (= 1 (length (c:node-windows
                      (c:child-at (c:world-workspaces r:*world*) 0))))
        "the live window survived")
    (is (= 0 (length (ds:pending-arrivals)))
        "and no arrival was promised to a pane that does not exist")))

(test unreadable-manifests-decline
  "A manifest that is not a list of workspace declarations is declined,
not half-loaded.  Two shapes are covered: something readable but wrong
(an unknown top-level form), and the truncated file -- which READ silently
closes at end of file, so structural validation, not the reader, is what
catches it."
  (with-sessions
    (write-session "nonsense" "(frobnicate 42)")
    (is-false (ds:load-session "nonsense"))
    (is (= 0 (length (ds:pending-arrivals)))))

  (with-sessions
    (write-session "broken" "(workspace 1 (split :horizontal")
    (is-false (ds:load-session "broken"))
    (is (= 0 (length (ds:pending-arrivals))))))

(test missing-session-declines
  "Asking for a session nobody wrote says so and changes nothing."
  (with-sessions
    (is-false (ds:load-session "never-written"))))

;;; ====================================================== any kind, one DSL
;;;
;;; A manifest may embed ANY serialized node form -- the core's
;;; deserializer knows every kind this image has and degrades gracefully
;;; for kinds it does not.  To prove it without depending on the lattice,
;;; declare a private container kind exactly the way an extension would:
;;; one DESERIALIZE-NODE method is the whole contract.

(defmethod r:deserialize-node ((tag (eql :ds-tests/box)) plist index)
  (declare (ignore index))
  (let ((children (mapcar (lambda (child-form)
                            (r:deserialize-node (first child-form)
                                                (rest child-form)
                                                (make-hash-table
                                                 :test #'equal)))
                          (getf plist :children))))
    (cond ((rest children)
           (c:make-split :horizontal children nil))
          (children (first children))
          (t (c:make-leaf)))))

(defun box-children-of (node)
  "The child forms of a :DS-TESTS/BOX manifest form."
  (getf (rest node) :children))

(test serialized-forms-pass-through-to-the-deserializer
  "A keyword-tagged form this module has no sugar for is handed to the
core's deserializer verbatim -- which is how every node kind this image has
(or ever gains) becomes declarable without this module growing a case for
it."
  (with-sessions
    (write-session
     "boxes"
     "(workspace 1
        (:ds-tests/box :children ((:leaf) (:leaf))))")
    (ds:load-session "boxes")
    (is (= 2 (length (c:node-leaves
                      (c:child-at (c:world-workspaces r:*world*) 0))))
        "the custom kind built two panes")
    ;; And the spawn seam saw nothing: a box declares no applications.
    (is (= 0 (length *spawned*)))))

(test app-sugar-works-inside-serialized-forms
  "(:APP ...) nested anywhere inside a passthrough form still registers an
arrival at its real path -- the sugar and the kinds compose."
  (with-sessions
    (write-session
     "boxed-app"
     "(workspace 1
        (:ds-tests/box :children ((:app \"foot\")
                                  (:leaf))))")
    (ds:load-session "boxed-app")
    (is (= 1 (length (ds:pending-arrivals))))
    (is (equal '(("foot" . (0 0))) ds::*pending-arrivals*)
        "foot waits at the first pane of the box")))

(test labels-survive-in-manifests
  "A leaf may be declared with a label, the way the serialization format
already carries them."
  (with-sessions
    (write-session
     "labelled"
     "(workspace 1 (:leaf :label \"notes\"))")
    (ds:load-session "labelled")
    (is (equal "notes"
               (c:node-label (c:child-at (c:world-workspaces r:*world*) 0)))
        "the label came back")))

(test enable-disable-round-trip-and-double-enable
  "Loading declared-sessions is invisible until ENABLE: LOAD-SESSION refuses
until enabled, DISABLE removes the hooks again, and enabling twice is safe."
  (let ((ds::*enabled* nil)
        (ds::*pending-arrivals* '((leftover . (0))))
        (ds::*sessions-directories* (fresh-sessions-directory))
        (p:*hooks* (make-hash-table :test #'eq)))
    (is-false (ds:enabled-p))
    (is-false (ds:load-session "anything")
              "disabled: LOAD-SESSION refuses")
    (ds:enable)
    (ds:enable)
    (is-true (ds:enabled-p))
    (is-true (gethash :window-rule p:*hooks*) "enable installs the rule hook")
    (ds:disable)
    (is-false (ds:enabled-p))
    (is-false (gethash :window-rule p:*hooks*)
              "disable removes the rule hook")
    (is-false (gethash :window-opened p:*hooks*)
              "disable removes the opened hook")
    (is (= 0 (length ds::*pending-arrivals*))
        "and forgets pending arrivals")
    (ds:enable)
    (is-true (ds:enabled-p) "enabling a second time after disable works")
    (ds:disable)))

;;; ----------------------------------------- the manifest shorthand and kinds
;;;
;;; #230, #231 and #232.  A workspace declared with several bare children was
;;; synthesized with the extension's own SPLIT symbol instead of :SPLIT with
;;; an axis, so it built one empty pane and spawned nothing; an :app inside a
;;; passthrough container was given a pane but never spawned; and a lattice
;;; grid cell addressed its pending arrival with the proper list (X Y) rather
;;; than the cons (X . Y) that C:RESOLVE-PATH looks up.

(test multiple-bare-children-build-a-split-and-spawn-both
  "The (workspace 1 (app \"foot\") (app \"firefox\")) shorthand behaves like
(split :horizontal ...): two panes, both applications launched."
  (with-sessions
    (write-session "shorthand"
                   "(workspace 1
                      (app \"foot\")
                      (app \"firefox\"))")
    (is (equal "shorthand" (ds:load-session "shorthand")))
    (is (= 2 (length *spawned*))
        "both applications were spawned")
    (is (member '("foot") *spawned* :test #'equal))
    (is (member '("firefox") *spawned* :test #'equal))
    (is (= 2 (length (c:node-leaves
                      (c:child-at (c:world-workspaces r:*world*) 0))))
        "a two-pane skeleton was built")
    (is (equal '((0 0) (0 1))
               (mapcar #'cdr (reverse (ds:pending-arrivals))))
        "each application is promised its own pane")))

(test nested-app-inside-a-container-is-spawned
  ":app sugar inside a passthrough form gets a pane -- and a launch."
  (with-sessions
    (write-session
     "boxed"
     "(workspace 1
        (:ds-tests/box :children ((:app \"foot\")
                                  (:leaf))))")
    (ds:load-session "boxed")
    (is (equal '(("foot")) *spawned*)
        "the nested application was launched")))

(test generic-container-shapes-walk-columns-and-grid-cells
  ":columns lists and grid-style :cells child lists are walked with position
addresses, the same way :children is."
  (with-sessions
    (write-session
     "strip"
     "(workspace 1
        (:scrolling-columns/strip :visible 2
          :columns ((:app \"foot\") (:app \"bar\"))))")
    (ds:load-session "strip")
    (is (equal '(("foot") ("bar")) (reverse *spawned*))
        "both strip columns launched")
    (is (equal '(0 1) (cdr (assoc "bar" ds::*pending-arrivals* :test #'equal)))
        "the second column is addressed by position"))
  (with-sessions
    (write-session
     "grid"
     "(workspace 1
        (:grid/grid :columns 2
          :cells ((:app \"foot\") (:app \"bar\"))))")
    (ds:load-session "grid")
    (is (equal '(("foot") ("bar")) (reverse *spawned*))
        "both grid cells launched")
    (is (equal '(0 1) (cdr (assoc "bar" ds::*pending-arrivals* :test #'equal))))))

(test lattice-grid-cell-arrival-path-resolves
  "An :app inside a lattice grid cell is addressed by the cell cons, so the
pending path resolves to the pane the skeleton built."
  (with-sessions
    (write-session
     "plane"
     "(workspace 1
        (:lattice/grid
         :cells ((0 0 (:app \"foot\"))
                 (1 0 (:app \"firefox\")))))")
    (ds:load-session "plane")
    (is (equal '(("foot") ("firefox")) (reverse *spawned*))
        "both applications launched")
    (let ((foot (cdr (assoc "foot" ds::*pending-arrivals* :test #'equal)))
          (firefox (cdr (assoc "firefox" ds::*pending-arrivals* :test #'equal))))
      (is (equal '(0 (0 . 0)) foot) "cell (0,0) addressed by its cons")
      (is (equal '(0 (1 . 0)) firefox) "cell (1,0) addressed by its cons")
      (is-true (c:resolve-path (c:world-root r:*world*) foot)
               "the first cell's path resolves")
      (is-true (c:resolve-path (c:world-root r:*world*) firefox)
               "the second cell's path resolves"))))

(test load-session-is-the-registered-command-name
  "The README tells the reader M-x load-session; the registry must know that
name and dispatch it to the extension's function (#249)."
  (let ((command (r:find-command "load-session")))
    (is-true command "M-x load-session finds a command")
    (is (string= "load-session" (r:command-name command))))
  (with-sessions
    (write-session "work" "(workspace 1 (app \"foot\"))")
    (is (equal "work" (r:run-command "load-session" "work"))
        "and running it through the registry loads the manifest")))

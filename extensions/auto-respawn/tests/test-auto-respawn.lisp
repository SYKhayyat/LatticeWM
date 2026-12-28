;;;; tests/test-auto-respawn.lisp --- Pick up where you left off.

(defpackage #:auto-respawn/tests
  (:use #:cl #:fiveam)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime)
                    (#:t* #:latticewm/tests)
                    (#:ar #:auto-respawn))
  (:export #:run-all))

(in-package #:auto-respawn/tests)

(def-suite auto-respawn
    :description "Recording launchers and respawning the arrangement.")
(in-suite auto-respawn)

(t*:register-extension-suite "AUTO-RESPAWN/TESTS" "AUTO-RESPAWN")

(defun run-all ()
  "Run the AUTO-RESPAWN suite."
  (let ((results (run 'auto-respawn)))
    (explain! results)
    (values (results-status results) (length results))))

(defun fresh-save-directory ()
  "A directory that exists and holds nobody else's session.  Unique per run:
RANDOM alone is deterministic on hosts whose entropy is quiet."
  (t*:fresh-temporary-directory "ar-test"))

(defmacro with-session (&body body)
  "A fresh world with auto-respawn enabled and its hooks installed.

ENABLE and DISABLE are the only ways the hooks are installed now (#165), so a
test that runs a respawn path has to go through the same ENABLE a user does
rather than only binding the flag."
  `(let ((ar::*enabled* nil)
         (ar::*launcher-commands* '())
         (ar::*recent-spawns* '())
         (ar::*pending-arrivals* '())
         (ar::*save-directory* (fresh-save-directory))
         (ar::*spawn-function* nil)
         (ar::*window-command-guesses* '())
         (ar::*last-save* 0)
         (ar::*save-pending* nil)
         (r:*world* (c:make-world))
         (p:*policy* (make-instance 'p:conventional-policy)))
     (ar:enable)
     (unwind-protect (progn ,@body)
       (ignore-errors (ar:disable))
       (r:remove-timer ar::*save-timer-name*))))

;;; ============================================================ recording

(test a-spawns-window-is-recorded-by-its-app-id
  "A spawn whose first word is the window's app-id is the launcher."
  (with-session
    (ar::note-spawn '("foot"))
    (ar::note-window-opened (make-instance 'c:window :app-id "foot"))
    (is (equal '(("foot" "foot")) ar::*launcher-commands*))))

(test the-guess-table-fills-what-the-spawn-cannot-attribute
  "A launcher whose first word is not the app-id is attributed by the guess
table, not by the unseen spawn."
  (with-session
    (let ((ar::*window-command-guesses*
           '(("emacs" . "emacsclient -c"))))
      (ar::note-spawn '("emacsclient" "-c"))
      ;; The spawn's first word is emacsclient, which does not match; the
      ;; guess table's answer is the fallback.
      (ar::note-window-opened (make-instance 'c:window :app-id "emacs"))
      (is (equal '(("emacs" "emacsclient" "-c")) ar::*launcher-commands*)
          "the guessed command, split on spaces, was recorded"))))

(test a-window-with-no-visible-launcher-is-not-recorded
  "A window whose launch was never seen is absent from the record — an honest
blank, not a guess."
  (with-session
    (ar::note-window-opened (make-instance 'c:window :app-id "firefox"))
    (is (null ar::*launcher-commands*))))

(test the-first-recording-of-an-app-id-wins
  "Reopening a window does not clobber the launch that survives a reboot."
  (with-session
    (ar::note-spawn '("foot"))
    (ar::note-window-opened (make-instance 'c:window :app-id "foot"))
    (ar::note-spawn '("foot" "--old"))
    (ar::note-window-opened (make-instance 'c:window :app-id "foot"))
    (is (equal '(("foot" "foot")) ar::*launcher-commands*))))

;;; ============================================================ enable

(test enable-installs-and-disable-removes-the-recording-hooks
  "ENABLE attaches the recording handler and the spawn wrapper; DISABLE takes
them back.  Membership, not counts."
  (with-session
    (unwind-protect
         (progn
           (ar:enable)
           (is-true (member 'ar::note-window-opened
                            (gethash :window-opened p:*hooks*))
                    "the recorder listens to :window-opened")
           (is-true (member 'ar::record-spawn-wrapper p:*command-wrappers*)
                    "the spawn wrapper is installed")
           (ar:disable)
           (is-false (member 'ar::note-window-opened
                             (gethash :window-opened p:*hooks*))
                     "and detached"))
      (ignore-errors (ar:disable)))))

(test disable-forgets-pending-arrivals
  "A pending arrival belongs to the enabled lifetime that promised it.  DISABLE
must clear it so that re-enabling never places a fresh window into a pane
promised during an earlier, abandoned respawn (#325)."
  (with-session
    (setf ar::*pending-arrivals* '(("foot" . (0 0))))
    (ar:disable)
    (is (null ar::*pending-arrivals*)
        "disable forgets every pending arrival")
    (ar:enable)
    (is (null (ar::rule-hook-bridge
               (make-instance 'c:window :app-id "foot")))
        "and re-enabling installs no rule that can place an unrelated window")))

(test the-wrapper-records-the-launcher-commands-only
  "The wrapper leaves every non-launcher command alone."
  (with-session
    (let ((p:*terminal* "foot"))
      (is (null (ar::launcher-argv (p:find-command "focus") (list :left))))
      (is (equal '("foot") (ar::launcher-argv (p:find-command "terminal") ())))
      (is (equal '("emacsclient" "-c")
                 (ar::launcher-argv (p:find-command "spawn")
                                    (list "emacsclient" "-c")))))))

;;; ================================================================ saving

(test save-writes-app-ids-not-identifiers
  "The session file names windows by application id, because an identifier is
a compositor-local fact and the whole point is that it outlives one."
  (with-session
    (let ((emacs (make-instance 'c:window :app-id "emacs" :identifier "E"))
          (mail (make-instance 'c:window :app-id "thunderbird" :identifier "T")))
      (p:on-window-open p:*policy* r:*world* emacs)
      (p:on-window-open p:*policy* r:*world* mail)
      (setf ar::*launcher-commands*
            (list (cons "emacs" '("emacsclient" "-c"))
                  (cons "thunderbird" '("thunderbird"))))
      (ar::save-session))
    (let* ((form (with-open-file (in (ar::session-file))
                   (let ((*package* (find-package :keyword))) (read in))))
           (commands (getf form :commands))
           (workspaces (getf form :workspaces))
           (ws0 (cadr (assoc 0 workspaces))))
      (is (eql ar::+session-version+ (getf form :version)))
      (is (equal '("emacs" . ("emacsclient" "-c"))
                 (first (member "emacs" commands :test #'equal :key #'car)))
          "the launcher and its argv round-tripped")
      (is (eq :split (first ws0)))
      (is (equal '("emacs" "thunderbird")
                 (sort (mapcar (lambda (leaf)
                                 (getf (rest leaf) :window))
                               (getf (rest ws0) :children))
                       #'string<))
          "the leaves name windows by app-id, not identifier"))))

;;; ============================================================ restoring

(defun arrive (app-id)
  "A window of APP-ID appears, as the runtime would deliver it: placement
through the policy, then the :window-opened bookkeeping."
  (let ((window (make-instance 'c:window :app-id app-id)))
    (p:on-window-open p:*policy* r:*world* window)
    (p:run-hooks :window-opened window)
    window))

(defun workspace-leaves ()
  (c:node-leaves (c:child-at (c:world-workspaces r:*world*) 0)))

(defun workspace-app-ids ()
  (sort (mapcar #'c:window-app-id (c:node-windows
                                    (c:child-at (c:world-workspaces r:*world*) 0)))
        #'string<))

(defun seed-session ()
  "Record and save a two-window session: emacs left of thunderbird."
  (let ((emacs (make-instance 'c:window :app-id "emacs" :identifier "E"))
        (mail (make-instance 'c:window :app-id "thunderbird" :identifier "T")))
    (p:on-window-open p:*policy* r:*world* emacs)
    (p:on-window-open p:*policy* r:*world* mail))
  (setf ar::*launcher-commands*
        (list (cons "emacs" '("emacsclient" "-c"))
              (cons "thunderbird" '("thunderbird"))))
  (ar::save-session))

(test respawn-roundtrips-across-a-reboot
  "Save yesterday, throw the world away, respawn — and the commands run again
into the arrangement they left."
  (with-session
    (seed-session)
    ;; Today: a fresh world, as a reboot leaves it, and a spawn seam that
    ;; records instead of launching.
    (setf r:*world* (c:make-world))
    (setf ar::*launcher-commands* '()
          ar::*pending-arrivals* '())
    (let (spawned)
      (setf ar::*spawn-function* (lambda (argv) (push argv spawned)))
      (is (= 2 (ar:respawn-session)) "both launchers ran again")
      (is (= 2 (length spawned)))
      (dolist (app-id (mapcar #'car ar::*pending-arrivals*))
        (arrive app-id))
      (is (equal '("emacs" "thunderbird") (workspace-app-ids))
          "each application landed in the pane it left")
      (is (null ar::*pending-arrivals*) "and no arrival is still promised"))))

(test respawn-leaves-an-empty-pane-for-a-lost-command
  "A recorded launcher whose window never arrives leaves the empty pane it was
promised — an incomplete morning beats no morning at all."
  (with-session
    (seed-session)
    (setf r:*world* (c:make-world))
    (setf ar::*launcher-commands* '())
    (let ((ar::*spawn-function* (lambda (argv) (declare (ignore argv)))))
      (ar:respawn-session)
      (arrive "emacs")          ; thunderbird never comes back
      (is (= 2 (length (workspace-leaves))) "the split keeps both panes")
      (is (= 1 (length (remove nil (mapcar #'c:leaf-window
                                           (workspace-leaves)))))
          "one window, one empty pane")
      (is (assoc "thunderbird" ar::*pending-arrivals* :test #'equal)
          "thunderbird's pane is still promised"))))

(test respawn-refuses-a-version-it-does-not-know
  "A session file of another version is declined rather than half-understood."
  (with-session
    (with-open-file (out (ar::session-file) :direction :output
                                              :if-exists :supersede
                                              :if-does-not-exist :create)
      (let ((*package* (find-package :keyword)))
        (write '(:version 999 :commands () :workspaces ()) :stream out)))
    (is (null (ar:respawn-session)))))

(test respawn-declines-when-there-is-no-session
  "No file, no respawn — and no error."
  (with-session
    (is (null (ar:respawn-session)))))

;;; ------------------------------------------------------- a failed save
;;
;; #104.  GUARDED-SAVE wrote the session with :IF-EXISTS :SUPERSEDE, which
;; truncates before the first byte — and this file is written automatically on
;; every layout change and again at shutdown, exactly when something else may
;; already be going wrong.  Both checks fail the write on purpose: once
;; through SAVE-SESSION, and once through the hooks that call it, because the
;; automatic path is the one nobody asks for and the one that must be safe.

(test a-save-that-cannot-write-keeps-the-last-session
  (with-session
    (setf ar::*launcher-commands* '(("foot" "foot")))
    (is-true (ar::save-session))
    (let* ((file (ar::session-file))
           (blocked (t*:block-the-replacement file)))
      (unwind-protect
           (progn
             (setf ar::*launcher-commands* '(("firefox" "firefox")))
             (is-true (ar::save-session)
                      "a failed save is still non-fatal, as it must be")
             (let (spawned)
               (setf ar::*spawn-function* (lambda (argv) (push argv spawned)))
               (is (= 1 (ar:respawn-session))
                   "the load path still finds a session")
               (is (equal '(("foot")) spawned)
                   "and it is the one from before the failed save")))
        (t*:unblock-the-replacement blocked))
      (is-false (probe-file (r:temporary-state-path file))
                "with no temporary left behind"))))

(test the-automatic-save-goes-through-the-same-replacement
  "The :LAYOUT-CHANGED and :SHUTDOWN hooks save through the helper too."
  (with-session
    (unwind-protect
         (progn
           (ar:enable)
           (setf ar::*launcher-commands* '(("foot" "foot")))
           (is-true (ar::save-session))
           (let* ((file (ar::session-file))
                  (before (getf (ar::guarded-read file) :commands))
                  (blocked (t*:block-the-replacement file)))
             (unwind-protect
                  (progn
                    (setf ar::*launcher-commands* '(("firefox" "firefox"))
                          ar::*last-save* 0)
                    (p:run-hooks :layout-changed)
                    (p:run-hooks :shutdown)
                    (is (equal before (getf (ar::guarded-read file) :commands))
                        "the automatic saves could not truncate the session"))
               (t*:unblock-the-replacement blocked))))
      (ignore-errors (ar:disable)))))
;;; ------------------------------------------------------- reachability

(test respawn-session-is-a-command-and-not-only-a-function
  "Three documents sent the user to \"the extension's respawn-session
command\" while the definition was a plain DEFUN -- so --list-commands had no
line for it, M-x could not find it, and a key binding had nothing to name.
(#118)"
  (let ((command (r:find-command "respawn-session")))
    (is-true command "the command the README tells you to run is a command")
    (is (eq 'ar:respawn-session (r:command-symbol command))
        "and it is the extension's own function behind it, not a second copy")
    (is-true (search "recorded launcher" (r:command-documentation command))
             "with the docstring M-x shows you"))
  (is (null (r:run-command "respawn-session"))
      "and running it through the registry is the same call: no session file
here, so it declines -- which is the documented answer, not an error"))

(test respawn-session-refuses-while-disabled-and-installs-no-hooks
  "A command that ran after DISABLE used to re-add the two arrival hooks.  A
disabled extension must stay disabled, and RESPAWN-SESSION is a no-op with a
sentence rather than a back door into its hooks."
  (with-session
    (setf ar::*launcher-commands* '(("foot" "foot")))
    (is-true (ar::save-session))
    (ar:enable)
    (ar:disable)
    (is-false (ar:enabled-p))
    (let ((rules (copy-list (gethash :window-rule p:*hooks*)))
          (opened (copy-list (gethash :window-opened p:*hooks*))))
      (is (null (ar:respawn-session)))
      (is (equal rules (gethash :window-rule p:*hooks*)))
      (is (equal opened (gethash :window-opened p:*hooks*))))))

;;; ------------------------------------------------- a trailing debounced save
;;;
;;; #227.  SAVE-SESSION-SOON used to drop a change made inside the throttle
;;; window: it returned without writing anything and nothing scheduled a
;;; later write, so a layout change soon after a save was lost on a crash.

(test a-change-inside-the-throttle-window-is-saved-when-it-expires
  "A change asked for inside the interval is remembered and written out when
the window expires, not silently dropped."
  (with-session
    (setf ar::*launcher-commands* '(("foot" "foot")))
    (is-true (ar::save-session))
    ;; A change right after a save: inside the throttle window.
    (setf ar::*launcher-commands* '(("firefox" "firefox"))
          ar::*last-save* (get-internal-real-time))
    (ar::save-session-soon)
    (is (equal '(("foot" "foot"))
               (getf (ar::guarded-read (ar::session-file)) :commands))
        "nothing is written before the window expires")
    (let ((timer (gethash ar::*save-timer-name* r::*timers*)))
      (is-true timer "a trailing save was scheduled for the remaining time")
      ;; Simulate the window expiring and drive the real timer loop.
      (setf (r::timer-due timer) 0)
      (r::run-due-timers))
    (is (equal '(("firefox" "firefox"))
               (getf (ar::guarded-read (ar::session-file)) :commands))
        "the change was saved when the window expired")
    (is-false (gethash ar::*save-timer-name* r::*timers*)
              "and the one-shot timer is gone")))

;;; ------------------------------------------- strip and grid container kinds
;;;
;;; #228 and #232.  SUBSTITUTE-LEAVES only knew :CHILDREN and lattice-style
;;; :CELLS triples, so a scrolling-columns strip's :COLUMNS and a grid
;;; extension's child-form :CELLS were passed through untouched: no pane was
;;; promised for their windows, and lattice cells were addressed by (X Y)
;;; instead of the (X . Y) cons the grid stores them under.

(defun write-recorded-session (workspace-form &optional (commands '(("foot"))))
  "Write a session file holding WORKSPACE-FORM as workspace 0."
  (with-open-file (out (ar::session-file) :direction :output
                                       :if-exists :supersede
                                       :if-does-not-exist :create)
    (let ((*package* (find-package :keyword)))
      (write (list :version ar::+session-version+
                   :commands commands
                   :workspaces (list (list 0 workspace-form)))
             :stream out))))

(test a-saved-strip-promises-each-columns-pane
  "A leaf inside a scrolling-columns strip's :COLUMNS is replaced and its
arrival path registered."
  (with-session
    (write-recorded-session
     '(:scrolling-columns/strip :label nil :offset 0 :visible 2
       :columns ((:leaf :window "foot" :label nil)
                 (:leaf :window "bar" :label nil))))
    (setf ar::*spawn-function* (lambda (argv) (declare (ignore argv))))
    (ar:respawn-session)
    (is (equal '(0 0) (cdr (assoc "foot" ar::*pending-arrivals* :test #'equal)))
        "the first strip column promises (0 0)")
    (is (equal '(0 1) (cdr (assoc "bar" ar::*pending-arrivals* :test #'equal)))
        "the second strip column promises (0 1)")))

(test a-saved-grid-extension-cell-promises-its-pane
  "A grid/grid writes :CELLS as a plain list of child forms; each is walked
with its position as the address, keeping the whole leaf form intact."
  (with-session
    (write-recorded-session
     '(:grid/grid :label nil :columns 2
       :cells ((:leaf :window "foot" :label "notes")
               (:leaf :window "bar" :label "mail"))))
    (setf ar::*spawn-function* (lambda (argv) (declare (ignore argv))))
    (ar:respawn-session)
    (is (equal '(0 0) (cdr (assoc "foot" ar::*pending-arrivals* :test #'equal))))
    (is (equal '(0 1) (cdr (assoc "bar" ar::*pending-arrivals* :test #'equal)))
        "the grid's second cell is at position 1")))

(test a-saved-lattice-grid-cell-uses-the-cons-address
  "A lattice grid cell address is the cons (X . Y), which is what resolves
through C:RESOLVE-PATH."
  (with-session
    (write-recorded-session
     '(:lattice/grid :label nil
       :cells ((0 0 (:leaf :window "foot" :label nil)))))
    (setf ar::*spawn-function* (lambda (argv) (declare (ignore argv))))
    (ar:respawn-session)
    (let ((path (cdr (assoc "foot" ar::*pending-arrivals* :test #'equal))))
      (is (equal '(0 (0 . 0)) path)
          "the lattice cell is addressed by its cons")
      (is-true (c:resolve-path (c:world-root r:*world*) path)
               "and that path resolves to the promised pane"))))

;;; ------------------------------------------------ what fills a promise

(test a-floated-or-minimized-window-does-not-retire-a-promise
  "A dialog or a minimized window that arrives with the promised app-id has
not filled the pane promised to the tiled window still to come (#333)."
  (with-session
    (write-recorded-session '(:leaf :window "foot" :label nil))
    (setf ar::*spawn-function* (lambda (argv) (declare (ignore argv))))
    (ar:respawn-session)
    (let ((path (cdr (assoc "foot" ar::*pending-arrivals* :test #'equal))))
      (is-true path "the recorded foot was promised a pane")
      (let ((dialog (make-instance 'c:window :app-id "foot")))
        (setf (c:window-parent-window dialog)
              (make-instance 'c:window :app-id "foot"))
        (p:on-window-open p:*policy* r:*world* dialog)
        (is-true (c:window-floating-p dialog) "the dialog floated")
        (p:run-hooks :window-opened dialog)
        (is (equal path (cdr (assoc "foot" ar::*pending-arrivals*
                                     :test #'equal)))
            "the float leaves the promise for the tiled window"))
      (let ((p:*window-rules* '(((:app-id "foot") :minimize t)))
            (stashed (make-instance 'c:window :app-id "foot")))
        (p:on-window-open p:*policy* r:*world* stashed)
        (is-true (c:window-minimized-p stashed) "the rule minimized it")
        (p:run-hooks :window-opened stashed)
        (is (equal path (cdr (assoc "foot" ar::*pending-arrivals*
                                     :test #'equal)))
            "the minimized window leaves the promise for the tiled window"))
      ;; The tiled window arrives and lands in the pane reserved for it.
      (let ((window (make-instance 'c:window :app-id "foot")))
        (is-true (p:on-window-open p:*policy* r:*world* window))
        (is (equal path (ar::leaf-path-of-window window))
            "the tiled window landed at the promised path")
        (p:run-hooks :window-opened window)
        (is (null (assoc "foot" ar::*pending-arrivals* :test #'equal))
            "and filled its own promise")))))

;;; ------------------------------------------------------- documentation

(test the-readme-nickname-ar-names-the-package
  "The README tells the reader to type `ar:' in front of the extension's
names; an :LOCAL-NICKNAME aliases another package inside AUTO-RESPAWN, it is
not a name AUTO-RESPAWN answers to.  The package must actually have the
nickname (#248)."
  (is (eq (find-package "AUTO-RESPAWN") (find-package "AR"))
      "AR is the package's nickname")
  (is (eq 'auto-respawn:respawn-session
          (read-from-string "ar:respawn-session"))
      "so the reader can type the prefix the README prints"))

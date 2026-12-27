;;;; tools/sequences.lisp --- Random command sequences, checked after every step (#167).
;;;;
;;;;   make sequences                      # the fixed seed, as `make check' runs it
;;;;   make sequences SEED=4242 SEQUENCES=40 STEPS=16
;;;;
;;;; WHY.  In the first bare-metal session (2026-12-07) a person found three
;;;; layout bugs in minutes -- #162, #163, #164 -- that 3,500 unit checks and the
;;;; whole integration run had not.  Each needed an ORDER of ordinary commands
;;;; that nobody had written down.  This writes orders down at random, runs them
;;;; against a headless river exactly as integration does, and checks the rules
;;;; below after every step.
;;;;
;;;; A SEQUENCE THAT BREAKS A RULE IS SHRUNK to the fewest steps that still
;;;; break it, then printed and written to build/sequences/ as command log
;;;; lines (#160), which `make replay LOG=...' runs again.
;;;;
;;;; KNOWN BUGS ARE EXPECTED FAILURES, KEYED TO THEIR ISSUE.  *EXPECTED* holds,
;;;; for each, the rule it breaks and the shortest sequence this tool found for
;;;; it on its own.  Every run replays those, and one that no longer breaks its
;;;; rule FAILS the run: the bug was fixed, or changed, and the table has to be
;;;; told.  A random sequence breaking an expected rule is reported and passes;
;;;; one breaking any other rule is a new bug, and fails the run until it is
;;;; filed and added here.
;;;;
;;;; The seed is fixed unless SEED is set, so `make check' is reproducible;
;;;; .github/workflows/nightly.yml sets a fresh one every night.

(load (merge-pathnames "session.lisp" *load-truename*))

(in-package #:latticewm/integration)

(defun env-integer (name default)
  (let ((value (sb-posix:getenv name)))
    (or (and value (plusp (length value))
             (ignore-errors (parse-integer value)))
        default)))

(defparameter *fixed-seed* 167)
(defparameter *seed* (env-integer "LATTICEWM_SEED" *fixed-seed*))
(defparameter *sequence-count* (env-integer "LATTICEWM_SEQUENCES" 24))
(defparameter *sequence-length* (env-integer "LATTICEWM_STEPS" 12))
(defparameter *out-directory*
  (merge-pathnames "../build/sequences/" (make-pathname :name nil :type nil
                                                        :defaults *load-truename*)))

;;; -------------------------------------------------------------- the rules
;;;
;;; Checked on the window manager's thread after every step, against a
;;; SNAPSHOT taken before it.  Each is an invariant a person would state without
;;; being asked, and each is cheap.

(defun lattice-viewport ()
  "(COLS ROWS X Y) of the plane the cursor is in, or NIL."
  (when (extension-on-p "lattice")
    (let ((grid (late-call "lattice:current-grid")))
      (when grid
        (let* ((viewport (late-call "lattice:grid-viewport" grid))
               (origin (late-call "lattice:viewport-origin" viewport)))
          (list (late-call "lattice:viewport-cols" viewport)
                (late-call "lattice:viewport-rows" viewport)
                (late-call "lattice:cell-x" origin)
                (late-call "lattice:cell-y" origin)))))))

(defun snapshot ()
  (list :fullscreen (remove-if-not #'c:window-fullscreen-p (all-windows))
        :viewport (lattice-viewport)
        ;; The commit-time damage check's monotonic count (runtime/journal.lisp).
        ;; A step that under-damages an overlay is the stale-pixel class the
        ;; suite cannot see otherwise, and it is checked after every step here
        ;; the same way the live journal checks it after every command.
        :faults r::*paint-fault-count*))

(defun app-id (window)
  (or (c:window-app-id window) "?"))

(defparameter *rules*
  '((:command-error  "every command finishes without signalling")
    (:one-leaf       "a window is in at most one leaf of the tree")
    (:window-placed  "every window is in the tree, floating, or minimized")
    (:cursor-on-leaf "the cursor names a leaf")
    (:damage-fault  "damage covers every rectangle the canvas painted")
    (:fullscreen-through-zoom
     "a viewport change does not leave a window fullscreen under the plane")
    (:master-stack-shape
     "master-stack draws one master column and one stack column"))
  "Every rule, and what it says.  The names are what *EXPECTED* keys on.")

(defun one-line (text)
  "TEXT with its runs of whitespace made single spaces: a condition's report
can span lines, and a rule's WHAT is printed on one."
  (with-output-to-string (out)
    (let ((space nil))
      (loop for char across text
            do (if (member char '(#\Space #\Tab #\Newline #\Return))
                   (setf space t)
                   (progn (when space (write-char #\Space out) (setf space nil))
                          (write-char char out)))))))

(defun violations (before status &optional message)
  "The rules the last step broke, as ((RULE . WHAT) ...).  WM thread."
  (let ((root (c:world-root *world*))
        (found '()))
    (flet ((note (rule control &rest arguments)
             (push (cons rule (apply #'format nil control arguments)) found)))
      (unless (eq status :ok)
        (note :command-error "the step ended ~(~a~)~@[: ~a~]" status
              (and message (one-line message))))
      (let ((leaves (make-hash-table :test #'eq)))
        (dolist (path (c:leaf-paths root))
          (let ((node (c:resolve-path root path)))
            (when (and (typep node 'c:leaf) (c:leaf-window node))
              (push path (gethash (c:leaf-window node) leaves)))))
        (maphash (lambda (window paths)
                   (when (rest paths)
                     (note :one-leaf "~a is in ~d leaves: ~{~s~^ ~}"
                           (app-id window) (length paths) (reverse paths))))
                 leaves)
        (dolist (window (all-windows))
          (unless (or (gethash window leaves)
                      (c:float-of-window *world* window)
                      (member window (c:world-scratchpad *world*)))
            (note :window-placed "~a is not in the tree, not floating and ~
                                  not minimized" (app-id window)))))
      (let ((node (c:resolve-path root (current-path))))
        (unless (typep node 'c:leaf)
          (note :cursor-on-leaf "the cursor ~s names ~a"
                (current-path) (and node (type-of node)))))
      (let ((then (getf before :viewport))
            (now (lattice-viewport)))
        (when (and then now (not (equal then now)))
          (dolist (window (getf before :fullscreen))
            (when (and (member window (all-windows))
                       (c:window-fullscreen-p window))
              (note :fullscreen-through-zoom
                    "~a stayed fullscreen while the viewport went from ~s to ~s"
                    (app-id window) then now)))))
      (let ((then (getf before :faults))
            (now r::*paint-fault-count*))
        (when (and then (< then now))
          (note :damage-fault
                "~d new damage fault~:p: ~s" (- now then)
                (mapcar (lambda (fault)
                          (list (car fault)
                                (length (cdr fault))))
                        (subseq r::*paint-faults*
                                0 (min (- now then) (length r::*paint-faults*)))))))
      (when (and (extension-on-p "master-stack")
                 (not (extension-on-p "lattice")))
        (let ((columns
                (remove-duplicates
                 (loop for (node nil rect visible) in (c:prop *world* :last-placements)
                       when (and visible rect (typep node 'c:leaf)
                                 (c:leaf-window node)
                                 (not (c:window-fullscreen-p (c:leaf-window node))))
                         collect (c:rect-x rect)))))
          (when (> (length columns) 2)
            (note :master-stack-shape
                  "tiled windows stand in ~d columns (x = ~{~d~^, ~}), not a ~
                   master and a stack" (length columns) (sort columns #'<))))))
    (nreverse found)))

;;; ------------------------------------------------------------ the steps
;;;
;;; Chosen by weight from those that make sense in the state the window manager
;;; is in: lattice verbs only with the lattice on, window verbs only with a
;;; window focused.  The state is asked, not modelled, so the generator cannot
;;; drift from the program.

(defvar *app-ids* 0)

(defun spawn-entry ()
  (let* ((program (or *client-program*
                      (setf *client-program*
                            (find-program "foot" "alacritty" "kitty" "xterm"))))
         (name (pathname-name program)))
    (list :name "spawn"
          ;; The bare name when PATH finds the same program, so a saved
          ;; sequence replays on a machine with a different store path.
          :args (list* (if (equal (namestring (truename program))
                                  (ignore-errors
                                   (namestring
                                    (truename
                                     (string-right-trim
                                      '(#\Newline)
                                      (uiop:run-program
                                       (list "sh" "-c"
                                             (format nil "command -v ~a" name))
                                       :output :string))))))
                           name
                           (namestring program))
                       (client-command program (format nil "seq-~d"
                                                       (incf *app-ids*)))))))

(defun state ()
  (wm (lambda ()
        (list :lattice (extension-on-p "lattice")
              :master-stack (extension-on-p "master-stack")
              :windows (length (all-windows))
              :focused (and (focused-window) t)
              :tiled (and (step-window) t)))))

(defun pick (random-state choices)
  "One of CHOICES, a list of (WEIGHT . THUNK), by weight; its thunk's value."
  (let* ((total (reduce #'+ choices :key #'car))
         (at (random (float total) random-state)))
    (loop for (weight . thunk) in choices
          do (decf at weight)
          when (minusp at) return (funcall thunk)
          finally (return (funcall (cdr (car (last choices))))))))

(defun next-entry (random-state state)
  (let ((r random-state))
    (flet ((one-of (&rest items) (nth (random (length items) r) items))
           (command (name &rest args) (list :name name :args args))
           (do-step (name &rest args) (list :step t :name name :args args)))
      (let ((lattice (getf state :lattice))
            (master (getf state :master-stack))
            (windows (getf state :windows))
            (focused (getf state :focused))
            (tiled (getf state :tiled)))
        (pick r
              (remove nil
                      (list
                       (and (< windows 5) (cons 4 #'spawn-entry))
                       (and (plusp windows) (cons 1 (lambda () (command "close"))))
                       (cons 2 (lambda ()
                                 (command "focus" (one-of :left :right :up :down))))
                       (cons 2 (lambda ()
                                 (command "split" (one-of :horizontal :vertical))))
                       (and focused (cons 1 (lambda () (command "toggle-float"))))
                       (and focused (cons 1.5 (lambda () (command "toggle-fullscreen"))))
                       (and tiled (cons 1 (lambda () (do-step "drag-float"))))
                       (and lattice (cons 1.5 (lambda () (command "zoom-out"))))
                       (and lattice (cons 1 (lambda () (command "zoom-in"))))
                       (and lattice (cons 1 (lambda ()
                                              (command "pan" (one-of :left :right
                                                                     :up :down)))))
                       (and lattice focused
                            (cons 1 (lambda ()
                                      (command "move-to-cell" (one-of -1 0 1)
                                               (one-of -1 0 1)))))
                       (and lattice tiled
                            (cons 1 (lambda ()
                                      (do-step "drag-to-cell" (one-of -1 0 1)
                                            (one-of -1 0 1)))))
                       (cons 0.3 (lambda ()
                                   (do-step (if lattice "lattice-off" "lattice-on"))))
                       (cons 0.3 (lambda ()
                                   (do-step (if master "master-stack-off"
                                             "master-stack-on")))))))))))

(defun first-entry (random-state)
  "Every sequence starts by choosing what it runs over: the plain tree, the
lattice, or master-stack.  Without this a sequence would be on the plain tree
most of the time, and two of the three bugs live elsewhere."
  (let ((choice (random 3 random-state)))
    (case choice
      (0 (spawn-entry))
      (1 (list :step t :name "lattice-on" :args '()))
      (t (list :step t :name "master-stack-on" :args '())))))

;;; ------------------------------------------------------- running and resetting

(defun reset-session ()
  "Back to one empty workspace with nothing on: what a trial starts from.

The windows go through CLOSE-ALL-WINDOWS (tools/integration.lisp): a close
request each, and then, for a client that has not answered it, termination by
pid.  Waiting for the client to obey was a race against an asynchronous
program -- river's `close' says the window may ignore the request or answer it
late -- and on a loaded runner it lost: a foot still there after fifteen
seconds stopped the whole run with `1 window would not close'."
  (when (wm (lambda () (extension-on-p "lattice")))
    (wm (lambda () (late-call "lattice:disable"))))
  (when (wm (lambda () (extension-on-p "master-stack")))
    (wm (lambda () (late-call "master-stack:disable"))))
  (close-all-windows)
  (wm (lambda ()
        (let ((root (c:make-stack (list (c:make-leaf)) 0)))
          (setf (c:world-root *world*) root
                (c:world-floats *world*) '()
                (c:world-scratchpad *world*) '()
                (c:world-cursor *world*) (c:first-leaf-path root))
          (clrhash (c::world-focused-floats *world*))
          (when (find-package "LATTICE")
            (setf (late-value "lattice:*drag-dock*") nil))
          (relayout :force t))))
  (settle))

(defun run-checked (entry)
  "Run ENTRY and check every rule.  Returns the violations, or ((:SESSION-DEAD))."
  (let ((before (wm #'snapshot)))
    (multiple-value-bind (status message) (run-entry entry)
      (if (eq status :dead)
          (list (cons :session-dead "the window manager died"))
          (multiple-value-bind (found how)
              (wm (lambda () (violations before status message)))
            (if (eq how :ok)
                found
                (list (cons :command-error
                            (format nil "checking the rules ended ~a" how)))))))))

(defun trial (entries)
  "Reset, then run ENTRIES until one breaks a rule.
Returns (values INDEX VIOLATIONS), or NIL if all ran clean."
  (reset-session)
  (loop for entry in entries
        for index from 0
        for found = (run-checked entry)
        when found return (values index found)))

(defun breaks-p (entries rule &optional match)
  "Does a fresh run of ENTRIES break RULE, at the first step that breaks
anything -- and, given MATCH, with MATCH in what it says?  Returns the
shortened sequence that does, or NIL."
  (multiple-value-bind (index found) (trial entries)
    (and index
         (find-if (lambda (violation)
                    (and (eq (car violation) rule)
                         (or (null match) (search match (cdr violation)))))
                  found)
         (subseq entries 0 (1+ index)))))

(defun what-match (rule what)
  "The part of WHAT that names this breakage and not another of the same RULE,
or NIL when the rule alone does.  Only :COMMAND-ERROR needs one: `command
focus' failing and `command close' failing are two bugs, and the context
GUARDED names (up to the condition's own report) tells them apart."
  (when (eq rule :command-error)
    (let* ((start (search ": " what))
           (end (and start (search ": " what :start2 (+ start 2)))))
      (subseq what 0 (or end (length what))))))

(defun shrink (entries rule &optional match)
  "The shortest sequence found by deleting steps from ENTRIES that still breaks
RULE.  Delta debugging in its simple form: try dropping chunks, halving the
chunk size each time nothing goes, until single steps do not go either."
  (let ((size (max 1 (floor (length entries) 2))))
    (loop
      (let ((shrunk nil))
        (loop for start from 0 below (length entries) by size
              for candidate = (append (subseq entries 0 start)
                                      (nthcdr (min (length entries) (+ start size))
                                              entries))
              do (when candidate
                   (let ((still (breaks-p candidate rule match)))
                     (when still
                       (setf entries still shrunk t)
                       (return)))))
        (cond (shrunk)                    ; go round again at this size
              ((= size 1) (return entries))
              (t (setf size (max 1 (floor size 2)))))))))

;;; -------------------------------------------------------- known failures

(defun spawned (n)
  "The SPAWN entry SPAWN-ENTRY makes for window N, written out for *EXPECTED*."
  (list :name "spawn"
        :args (list "foot" "--app-id" (format nil "seq-~d" n)
                    "sh" "-c" "exec sleep 3600")))

(defparameter *expected*
  '()
  "(ISSUE RULE ENTRIES [MATCH]) for every known bug: the rule it breaks, the
shortest sequence this tool found for it, which every run replays, and for a
rule several bugs can break, the WHAT-MATCH that names this one.

Empty since #164 (nested splits are flattened by master-stack) and #169 (an
unknown container kind is inert for motion) were fixed.  The table stays so a
regression found by a future seed has a place to wait with its issue number.")

(defun expected-issue (rule what)
  "The issue a breakage of RULE saying WHAT is already filed as, or NIL."
  (first (find-if (lambda (expected)
                    (destructuring-bind (issue known entries &optional match)
                        expected
                      (declare (ignore issue entries))
                      (and (eq known rule)
                           (or (null match) (search match what)))))
                  *expected*)))

;;; -------------------------------------------------------------- reporting

(defun print-entries (entries &optional (stream *standard-output*))
  (dolist (entry entries)
    (format stream "~a~%" (command-line (append entry
                                                (unless (getf entry :step)
                                                  (list :source :sequences
                                                        :depth 0)))))))

(defun save-entries (rule entries)
  "Write ENTRIES where `make replay' and CI's artifact upload find them."
  (ensure-directories-exist *out-directory*)
  (let ((path (merge-pathnames (format nil "~(~a~)-seed-~d.log" rule *seed*)
                               *out-directory*)))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (print-entries entries out))
    path))

;;; ------------------------------------------------------------------ the run

(defun run-sequences ()
  ;; Warnings off: every lattice step logs #155 (the overlay's set_position
  ;; sent outside a render sequence) several times, and a report buried under
  ;; them is not read.  The rules above are what this run judges by.
  (setf *log-level* :error)
  (let ((random-state (sb-ext:seed-random-state *seed*))
        (found (make-hash-table :test #'equal)) ; (rule match) -> shrunk
        (unexpected '())
        (still-fixed '())
        (clean 0))
    (format t "~&~%======== SEQUENCES ========~%seed ~d~:[~; (fixed)~], ~d ~
               sequences of up to ~d steps~%~%"
            *seed* (= *seed* *fixed-seed*) *sequence-count* *sequence-length*)
    ;; The random half.
    (dotimes (n *sequence-count*)
      (reset-session)
      (let ((entries '())
            (broke nil))
        (loop repeat *sequence-length*
              for entry = (if entries
                              (next-entry random-state (state))
                              (first-entry random-state))
              do (setf entries (append entries (list entry)))
                 (let ((violations (run-checked entry)))
                   (when violations
                     (setf broke violations)
                     (return))))
        (cond
          ((null broke)
           (incf clean)
           (format t "~3d  clean  ~d steps~%" (1+ n) (length entries)))
          ((assoc :session-dead broke)
           (format t "~3d  the window manager died after ~d steps:~%"
                   (1+ n) (length entries))
           (print-entries entries)
           (push (cons :session-dead entries) unexpected)
           (return))
          (t
           (let* ((rule (car (first broke)))
                  (what (cdr (first broke)))
                  (match (what-match rule what))
                  (issue (expected-issue rule what)))
             (format t "~3d  step ~d broke ~(~a~)~@[ (#~d, expected)~]: ~a~%"
                     (1+ n) (length entries) rule issue what)
             (unless (gethash (list rule match) found)
               (format t "     shrinking ~d steps..." (length entries))
               (finish-output)
               (let ((shrunk (or (shrink entries rule match) entries)))
                 (setf (gethash (list rule match) found) shrunk)
                 (format t " ~d:~%" (length shrunk))
                 (print-entries shrunk)
                 (format t "     written to ~a~%"
                         (save-entries rule shrunk))
                 (unless issue
                   (push (cons rule shrunk) unexpected)))))))))
    ;; The known half: every expected failure must still fail.
    (format t "~%known bugs, each replayed from its saved sequence:~%")
    (dolist (expected *expected*)
      (destructuring-bind (issue rule entries &optional match) expected
        (let ((still (breaks-p entries rule match)))
          (format t "  #~d ~(~a~)  ~:[NO LONGER FAILS~;still fails, as expected~]~
                     ~@[  (the random half found it too)~]~%"
                  issue rule still (gethash (list rule match) found))
          (unless still (push issue still-fixed)))))
    (format t "~%~d of ~d sequences clean; ~d rule~:p broken~%"
            clean *sequence-count* (hash-table-count found))
    (when unexpected
      (format t "~%NEW: ~{~(~a~)~^, ~} broke and is not in *EXPECTED*.  File it ~
                 (the sequence above is the repro), then add it there.~%"
              (mapcar #'car unexpected)))
    (when still-fixed
      (format t "~%FIXED?  ~{#~d~^, ~} stopped failing.  If that is ~
                 the fix, take them out of *EXPECTED* in tools/sequences.lisp ~
                 and close the issue.~%"
              still-fixed))
    (let ((ok (and (null unexpected) (null still-fixed))))
      (format t "~%~:[FAIL~;PASS~]~%" ok)
      ok)))

(let ((ok nil))
  (cond
    ((not (boot-session))
     (format t "~&sequences need river and a terminal client.~%")
     (setf ok (not (strict-p))))
    ((not (or *client-program*
              (setf *client-program*
                    (find-program "foot" "alacritty" "kitty" "xterm"))))
     (format t "~&no terminal client to open windows with.~%")
     (setf ok (not (strict-p))))
    (t
     (unwind-protect
          (setf ok (handler-case (run-sequences)
                     (error (condition)
                       (format t "~&~%sequences stopped: ~a~%FAIL~%" condition)
                       nil)))
       (end-session))))
  (sb-ext:quit :unix-status (if ok 0 1)))

;;;; tests/test-replay.lisp --- a session that can be replayed, and says where it ended.
;;;;
;;;; #172, FENCED HERE RATHER THAN ONLY FILED.  The audit asked for it plainly:
;;;; the session logs on this machine are a population of sequences, and replaying
;;;; one must not crash and must end in the state the snapshot says.
;;;;
;;;; TWO MEASUREMENTS ON THE FILES THAT EXIST DECIDED THE SHAPE.
;;;;
;;;; The recorded debug snapshot cannot carry the claim: it holds one
;;;; #<STANDARD-CLASS ...>, which no reader accepts, and its window key is the
;;;; TITLE -- ten windows behind two distinct titles.  The file that can carry it
;;;; is the saved layout: src/runtime/state.lisp keys a leaf on the river window
;;;; identifier and READ-NODE reads it back, and SAVE-STATE / LOAD-STATE are the
;;;; program's own round trip.  So "the state the snapshot says" is asked of the
;;;; layout the program actually persists.
;;;;
;;;; And the bare-metal session of 2026-12-07 has no command record at all --
;;;; journalling (#160) landed after it -- so the population of replayable logs is
;;;; the committed fixture recorded in the same format the harness writes.  The
;;;; last fence here reads that fixture (or LATTICEWM_LOGS when set), and fails
;;;; with the paths it tried when there is nothing to look at: a fence with
;;;; nothing to look at is not a fence.

(in-package #:latticewm/tests)
(in-suite replay)

(defun a-replay-world (&rest identifiers)
  "A world with one screen and a window per IDENTIFIER, opened in that order.

The identifiers are the key a saved layout restores on, so a replay world has to
agree with the recorded one about them -- the agreement LOAD-STATE's docstring
makes when it says it matches windows by identifier."
  (let ((world (conservation-world))
        (policy (p:current-policy)))
    (let ((r:*world* world))
      (dolist (identifier identifiers)
        (p:on-window-open policy world (win identifier))))
    world))

(defun a-state-signature (world)
  "What a saved layout is supposed to restore, as one comparable value.

The serialized tree -- each leaf's window IDENTIFIER, each split's axis and
weights, each node's label -- plus the cursor path.  Compared with EQUAL so a
difference prints itself."
  (list :tree (r::serialize-node (c:world-root world))
        :cursor (c:world-cursor world)))

(defun a-seeded-walk (world seed steps)
  "Drive STEPS of the seeded verb walk over WORLD, and answer the end state."
  (let ((state seed)
        (policy (p:current-policy)))
    (with-a-driveable-world (policy world)
      (dotimes (step steps)
        (multiple-value-bind (next operation) (drive-a-step world state)
          (declare (ignore operation))
          (setf state next))))
    (a-state-signature world)))

(defun session-log-directory ()
  "Where replayable session logs are, or NIL.

LATTICEWM_LOGS is the override; otherwise the committed fixture recorded in the
same format `make sequences' writes is used.  The fixture makes the fence
hermetic: a fresh checkout and a developer's tree agree on what is read, while
setting LATTICEWM_LOGS checks a real session's logs instead."
  (let* ((root (uiop:ensure-directory-pathname
                (or (uiop:getenv "LATTICEWM_ROOT")
                    (merge-pathnames "../.."
                                     (or *load-truename*
                                         *default-pathname-defaults*)))))
         (candidates (list (uiop:getenv "LATTICEWM_LOGS")
                           (merge-pathnames "tests/fixtures/replay/" root))))
    (find-if (lambda (directory)
               (and directory
                    (probe-file directory)
                    (directory (merge-pathnames "*.log" directory))))
             candidates)))

(defun command-names-in-log (path)
  "Every command name a replayable log records, in order.

A name comes back as the STRING the log spells, and a line of the right shape
that does not read comes back as (UNREADABLE . LINE).

The format is the one `make sequences' writes and tools/replay.lisp parses: a
line holding `command (:NAME ... :ARGS ...)'.  A line of that shape which does
not read comes back as a STRING, so the fence can report it instead of dropping
it silently."
  (let ((names '()))
    (with-open-file (in path :external-format :utf-8)
      (loop for line = (read-line in nil in)
            until (eq line in)
            do (let ((at (search "command (" line)))
                 (when at
                   ;; AT + 8 is the open paren of the plist: "command " is eight
                   ;; characters, and reading from the COLON instead gives the
                   ;; keyword rather than the list -- which reads as `a line that
                   ;; does not read' and hid the real bug for one run.
                   (let ((form (read-from-string line nil nil
                                                  :start (+ at 8))))
                     ;; A NAME, or (UNREADABLE . LINE) -- not the line itself,
                     ;; because a command name in these logs IS a string and the
                     ;; first version of this could not tell the two apart.
                     (if (and (consp form) (stringp (getf form :name)))
                         (push (getf form :name) names)
                         (push (cons :unreadable line) names)))))))
    (nreverse names)))

(test a-session-saved-and-loaded-comes-back-as-the-same-tree
  "SAVE-STATE then LOAD-STATE into a world arranged differently, and compare.

The second world is deliberately NOT the same shape as the first before the load,
so a restore that kept its own arrangement instead of the file's would pass a
comparison of window sets and fail this one."
  (let ((directory (fresh-temporary-directory))
        (old (uiop:getenv "XDG_STATE_HOME")))
    (sb-posix:setenv "XDG_STATE_HOME" (namestring directory) 1)
    (let* ((recorded (a-replay-world "one" "two" "three"))
           (signature (a-seeded-walk recorded *conservation-seed* 12)))
      (let ((r:*world* recorded))
        (r::save-state))
      (let ((path (r::state-file)))
        (is-true (probe-file path) "nothing was saved to ~a" path)
        (let* ((other (a-replay-world "one" "two" "three"))
               (policy (p:current-policy)))
          (with-a-driveable-world (policy other)
            (r:split-pane :vertical))
          (is-false (equal signature (a-state-signature other))
                    "the second world starts in a different shape, so the ~
                     comparison is not a tautology: ~s"
                    (a-state-signature other))
          (let ((r:*world* other))
            (r::load-state path)
            (is (equal signature (a-state-signature other))
                "loading the saved session gives back the tree it recorded: ~
                 ~s vs ~s" signature (a-state-signature other))))))
    (if old
        (sb-posix:setenv "XDG_STATE_HOME" old 1)
        (sb-posix:unsetenv "XDG_STATE_HOME"))))

(test replaying-the-same-commands-lands-in-the-same-tree
  "Drive the seeded walk twice, from the same seed, on two worlds.

A replay is only a claim if it is deterministic: same commands, same windows, same
tree.  The walk is the LCG in test-conservation, so this holds a year from now."
  (let* ((first (a-replay-world "one" "two"))
         (second (a-replay-world "one" "two"))
         (one (a-seeded-walk first *conservation-seed* 14))
         (two (a-seeded-walk second *conservation-seed* 14))
         (third (a-replay-world "one" "two"))
         (three (a-seeded-walk third (1+ *conservation-seed*) 14)))
    (is (equal one two)
        "the same fourteen steps from the same seed end in different trees: ~s ~
         vs ~s" one two)
    (is-false (equal one three)
              "a different seed produced the same tree, so the walk is not ~
               reaching anything: ~s" three)))

(test every-command-a-recorded-session-ran-is-still-a-command
  "The logs that exist, as a population, against today's registry.

What this catches is drift nobody would otherwise see: a log recorded last week
naming a verb that has since been renamed.  The replay tool would skip it, the run
would stay green, and the log would have stopped being evidence.

WHY `STEP (...)' LINES ARE NOT IN THE POPULATION, said out loud rather than left
to be noticed: those are the sequences harness's own notation for switching an
extension on and off (`lattice-on', `master-stack-on'), not commands a person
typed, so there is no registry entry for them to drift against.  A `step' line is
therefore neither checked nor dropped -- the sequences tool owns it."
  (let ((directory (session-log-directory)))
    (is-true directory
             "no replayable session logs found in tests/fixtures/replay/ ~
              (set LATTICEWM_LOGS to point at a session's own logs).  A ~
              session recorded before #160 has no command lines, which is why the ~
              bare-metal 2026-12-07 log cannot serve")
    (when directory
      (let ((logs (directory (merge-pathnames "*.log" directory)))
            (checked 0))
        (is-true logs "~a holds no .log files" (namestring directory))
        (dolist (log logs)
          (let ((names (command-names-in-log log)))
            (is-true names "~a records no commands" (file-namestring log))
            (dolist (name names)
              (incf checked)
              (if (consp name)
                  (is-false t "~a: a command line that does not read: ~a"
                            (file-namestring log) (cdr name))
                  (is-true (p:find-command name)
                           "~a ran ~s, which is not a registered command any ~
                            more" (file-namestring log) name)))))
        (is (plusp checked) "read ~d command line~p across ~d log~p"
            checked (length logs))))))

;;; ------------------------------------------------ the replay expectation (#172)

(test a-replay-snapshot-records-windows-cursor-and-policy
  "The snapshot written beside a log is the program's own description of the
ending state: policy class, cursor path, and every window's rectangle and
disposition.  A comparison must notice each of those changing."
  (let* ((world (a-replay-world "one" "two"))
         (policy (p:current-policy)))
    (with-a-driveable-world (policy world)
      (let* ((windows (c:node-windows (c:world-root world)))
             (snapshot (r::replay-snapshot-form windows)))
        (is (eql 1 (getf snapshot :version)))
        (is (stringp (getf snapshot :policy))
            "the policy class is named as a readable string")
        (is (equal (c:world-cursor world) (getf snapshot :cursor)))
        (is (= (length windows) (length (getf snapshot :windows)))
            "every window has a row")
        (multiple-value-bind (differences notes)
            (r::replay-snapshot-differences snapshot snapshot)
          (is (null differences) "a snapshot agrees with itself: ~s" differences)
          (is (null notes)))
        ;; Rectangles are part of what is compared, not just the window set.
        (let ((moved (copy-tree snapshot)))
          (setf (getf (first (getf moved :windows)) :rect)
                (list :x 12345 :y 0 :w 10 :h 10))
          (multiple-value-bind (differences notes)
              (r::replay-snapshot-differences snapshot moved)
            (declare (ignore notes))
            (is (plusp (length differences))
                "a moved window is a difference: ~s" differences)))
        ;; The cursor path is part of it too.
        (let ((cursor-moved (copy-tree snapshot)))
          (setf (getf cursor-moved :cursor) '(:elsewhere))
          (multiple-value-bind (differences notes)
              (r::replay-snapshot-differences snapshot cursor-moved)
            (declare (ignore notes))
            (is (plusp (length differences))
                "a different cursor is a difference: ~s" differences)))
        ;; A policy class absent from this image is a note, not a false fail.
        (let ((absent (copy-tree snapshot)))
          (setf (getf absent :policy) "NO-SUCH-PACKAGE:POLICY")
          (multiple-value-bind (differences notes)
              (r::replay-snapshot-differences absent snapshot)
            (is (null differences))
            (is (some (lambda (note) (search "not present" note)) notes)
                "the missing policy class is explained: ~s" notes)))
        ;; A policy class that is present but different is a difference.
        (let ((other-policy (copy-tree snapshot)))
          (setf (getf other-policy :policy) "COMMON-LISP:STANDARD-OBJECT")
          (multiple-value-bind (differences notes)
              (r::replay-snapshot-differences other-policy snapshot)
            (declare (ignore notes))
            (is (plusp (length differences))
                "two present policy names that differ are a difference: ~s"
                differences)))))))

(test a-replay-snapshot-round-trips-through-a-file
  "Writing and reading the snapshot beside a log keeps the exact form, and a
file that is missing or not a version-1 plist is unreadable rather than guessed."
  (let* ((world (a-replay-world "one" "two"))
         (policy (p:current-policy)))
    (with-a-driveable-world (policy world)
      (let* ((windows (c:node-windows (c:world-root world)))
             (snapshot (r::replay-snapshot-form windows))
             (directory (fresh-temporary-directory))
             (path (merge-pathnames "wm-test.log.state.lisp" directory)))
        (r::write-replay-snapshot path windows)
        (is (equal snapshot (r::read-replay-snapshot path)))
        (let ((bad (merge-pathnames "bad.state.lisp" directory)))
          (with-open-file (out bad :direction :output :if-exists :supersede)
            (write-string "(:version 99)" out))
          (is (eq :unreadable (r::read-replay-snapshot bad)))
          (is (eq :unreadable (r::read-replay-snapshot
                               (merge-pathnames "missing.state.lisp" directory)))))))))

(test an-empty-expect-asks-for-no-snapshot
  "#292: the Makefile exports EXPECT=\"\" on every replay, and an empty string is
non-NIL in Common Lisp, so it used to become a snapshot path and make the run
fail looking for a snapshot nobody asked for."
  (is (null (r::replay-expect-path "/tmp/x.log" nil))
      "an unset EXPECT asks for no snapshot")
  (is (null (r::replay-expect-path "/tmp/x.log" ""))
      "and neither does the empty string the Makefile exports")
  (is (equal (pathname "/tmp/x.log.state.lisp")
             (r::replay-expect-path "/tmp/x.log" "1"))
      "1 asks for the default snapshot beside the log")
  (is (equal (pathname "/tmp/x.log.state.lisp")
             (r::replay-expect-path "/tmp/x.log" "--expect")))
  (is (equal "/tmp/somewhere.state.lisp"
             (r::replay-expect-path "/tmp/x.log" "/tmp/somewhere.state.lisp"))
      "and anything else is the path that was given"))

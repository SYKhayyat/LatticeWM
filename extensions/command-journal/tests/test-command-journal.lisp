;;;; tests/test-command-journal.lisp --- Storage discipline, verified.

(defpackage #:command-journal/tests
  (:use #:cl #:fiveam)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime)
                    (#:t* #:latticewm/tests)
                    (#:cj #:command-journal))
  (:export #:run-all))

(in-package #:command-journal/tests)

(def-suite command-journal :description "Record and replay.")
(in-suite command-journal)

(t*:register-extension-suite "COMMAND-JOURNAL/TESTS" "COMMAND-JOURNAL")

(defun run-all ()
  "Run the COMMAND-JOURNAL suite (called through RUN-ALL's registry walk)."
  (let ((results (run 'command-journal)))
    (explain! results)
    (values (results-status results) (length results))))

;;; A command the tests can watch go through the ordinary path.  Defined at
;;; load time like any other command; nothing here pretends otherwise.
(defvar *marks* '())
(r:defcommand cj-test-mark (&optional (label "x"))
  "Leave a mark the journal tests can find."
  (push label *marks*)
  label)

(defun fresh-journals-directory ()
  "A directory that exists and holds nobody else's file."
  (t*:fresh-temporary-directory "cj-test"))

(defmacro with-journal (&body body)
  `(let ((cj::*enabled* nil)
         (cj::*recording* nil)
         (cj::*journal* '())
         (cj::*journals-directory* (fresh-journals-directory))
         (p:*last-command* nil)
         (*marks* '())
         (r:*world* (c:make-world))
         (p:*policy* (make-instance 'p:conventional-policy)))
     ,@body))

(defun record-run (name &rest args)
  "Run a command the way the real path does, through every wrapper."
  (apply #'p:run-command name args))

;;; ================================================================ tests

(test recording-captures-the-ordinary-path
  "With recording on, a command run through RUN-COMMAND lands in the
journal as (NAME . ARGS) -- one choke point, the whole mechanism."
  (with-journal
    (cj:enable)
    (unwind-protect
         (progn
           (cj:start-journal)
           (record-run "cj-test-mark")
           (record-run "cj-test-mark" "second")
           (is (= 2 (cj:journal-entry-count)))
           (is (equal '("cj-test-mark" . ("second"))
                      (first (last cj::*journal*))))
           (is (equal '("cj-test-mark")
                      (first cj::*journal*))))
      (cj:disable))))

(test not-recording-captures-nothing
  "The wrapper is installed by ENABLE and armed by START; without either,
nothing is recorded."
  (with-journal
    ;; Enabled but never started.
    (cj:enable)
    (unwind-protect
         (progn
           (record-run "cj-test-mark")
           (is (= 0 (cj:journal-entry-count)) "armed matters"))
      (cj:disable)))
  (with-journal
    ;; Started but never enabled -- no wrapper, no record.
    (cj:start-journal)
    (record-run "cj-test-mark")
    (is (= 0 (cj:journal-entry-count)) "installed matters")))

(test disable-ends-recording-and-commands-refuse-while-disabled
  "DISABLE ends the recording session, and START/STOP refuse while the module
is off.  Re-enabling must not silently resume the abandoned journal (#326)."
  (with-journal
    (cj:enable)
    (is-true (cj:start-journal))
    (cj:disable)
    (is-false cj:*recording*
              "disable ends the recording session")
    (is-false (cj:start-journal)
              "start-journal refuses while disabled")
    (is-false cj:*recording*)
    (cj:enable)
    (record-run "cj-test-mark")
    (is (= 0 (cj:journal-entry-count))
        "re-enabling does not resume the abandoned recording")
    (cj:disable)
    (is-false (cj:stop-journal)
              "stop-journal refuses while disabled")))

(test disable-removes-the-wrapper-after-a-redefinition
  "An extension's command wrapper is installed by symbol, so reloading the
function cannot strand an old wrapper object in *command-wrappers* that
DISABLE then fails to remove (#328)."
  (with-journal
    (let ((p:*command-wrappers* '())
          (original (symbol-function 'cj::record-command)))
      (unwind-protect
           (progn
             (cj:enable)
             (is (equal '(cj::record-command) p:*command-wrappers*)
                 "the wrapper is installed by symbol")
             ;; Reevaluating the extension replaces the function object.
             (setf (symbol-function 'cj::record-command)
                   (lambda (command arguments thunk)
                     (declare (ignore command arguments))
                     (funcall thunk)))
             (cj:disable)
             (is (null p:*command-wrappers*)
                 "disable still removes the wrapper enable installed"))
        (setf (symbol-function 'cj::record-command) original)))))

(test excluded-commands-pass-through
  "The journal's own verbs are looked straight through, and so is everything a
LOOK rather than a move: a journal replays actions, not retractions of actions
or echoes of actions (#5)."
  (with-journal
    (cj:enable)
    (unwind-protect
         (progn
           (cj:start-journal)
           (record-run "undo")
           (record-run "repeat")
           (record-run "zoom-in")
           (record-run "pan")
           (record-run "start-journal")
           (is (= 0 (cj:journal-entry-count)) "the look was not journaled")))
      (cj:disable)))

(test stop-stops-without-forgetting
  "STOP ends recording; the entries stay until cleared."
  (with-journal
    (cj:enable)
    (unwind-protect
         (progn
           (cj:start-journal)
           (record-run "cj-test-mark")
           (cj:stop-journal)
           (record-run "cj-test-mark")
           (is (= 1 (cj:journal-entry-count))
               "one recorded, one after the stop not")))
      (cj:disable)))

(test replay-runs-everything-in-order
  "Replay sends each entry through RUN-COMMAND, in order, and reports."
  (with-journal
    (cj:enable)
    (unwind-protect
         (progn
           (cj:start-journal)
           (record-run "cj-test-mark" "first")
           (record-run "cj-test-mark" "second")
           (cj:stop-journal)
           (setf *marks* '())
           (multiple-value-bind (total failed) (cj:replay-journal)
             (is (= 2 total))
             (is (= 0 failed))
             ;; MARKS pushes, so REVERSE puts them in replay order.
             (is (equal '("first" "second") (reverse *marks*)))))
      (cj:disable))))

(test save-and-load-roundtrip
  "A saved journal reads back as the same entries, into a session that was
never running when they were recorded."
  (with-journal
    (cj:enable)
    (unwind-protect
         (progn
           (cj:start-journal)
           (record-run "cj-test-mark" "kept")
           (cj:save-journal-as "morning")
           (is (equal '("morning") (cj:all-journal-names)))
           (cj:clear-journal)
           (is (= 0 (cj:journal-entry-count)))
           (is (equal "morning" (cj:load-journal "morning")))
           (is (equal '(("cj-test-mark" . ("kept"))) cj::*journal*)))
      (cj:disable))))

(test load-of-nonsense-declines
  "A file that is not a readable journal is declined, not half-loaded --
the same ruling the core makes about hand-edited state files."
  (with-journal
    (let ((file (merge-pathnames "nonsense.lisp" cj::*journals-directory*)))
      (with-open-file (out file :direction :output)
        (princ "(this is not a journal" out))
      (is-false (cj:load-journal "nonsense"))
      (is (= 0 (cj:journal-entry-count))))))

;;; ------------------------------------------------------- a failed save
;;
;; #104: the same truncation the core's state file had, in the file a journal
;; exists to keep.  SAVE-JOURNAL-AS opened the named file with :IF-EXISTS
;; :SUPERSEDE, so the write that failed had already destroyed the previous
;; one.  The check stands where the save stands: the temporary it writes
;; through is made impossible, so the write fails, and the file must be
;; yesterday's journal.

(test a-save-that-cannot-write-keeps-the-last-journal
  (with-journal
    (setf cj::*journal* '(("cj-test-mark" . ("yesterday"))))
    (is (equal "keepme" (cj:save-journal-as "keepme")))
    (let* ((file (cj::journal-file "keepme"))
           (blocked (t*:block-the-replacement file)))
      (unwind-protect
           (progn
             (setf cj::*journal* '(("cj-test-mark" . ("today"))))
             (is (eq :failed
                     (handler-case (progn (cj:save-journal-as "keepme") :saved)
                       (error () :failed)))
                 "the save could not be written")
             (setf cj::*journal* '())
             (is (equal "keepme" (cj:load-journal "keepme"))
                 "the load command still reads the previous journal")
             (is (equal '(("cj-test-mark" . ("yesterday"))) cj::*journal*)
                 "with yesterday's entries, not a fragment"))
        (t*:unblock-the-replacement blocked))
      (is-false (probe-file (r:temporary-state-path file))
                "with no temporary left behind"))))

;;; ------------------------------------------ a successful NIL return is not a failure
;;;
;;; #229.  REPLAY-JOURNAL read the command's return value as the success
;;; flag, so any command that returns NIL on success (SPAWN and many focus
;;; and move verbs do) was reported as failed.  These two commands stand in
;;; for the two outcomes the report must tell apart.

(r:defcommand cj-test-nil ()
  "Succeed by returning NIL, the way SPAWN does."
  nil)

(r:defcommand cj-test-boom ()
  "Signal, so the replay counts it as failed."
  (error "boom"))

(test replay-counts-a-normally-returning-nil-command-as-replayed
  "A journal entry whose command returns NIL without signalling is replayed,
not failed."
  (with-journal
    (setf cj::*journal* '(("cj-test-nil")))
    (multiple-value-bind (total failed) (cj:replay-journal)
      (is (= 1 total))
      (is (= 0 failed) "the NIL-returning success was not counted failed"))))

(test replay-counts-a-signalling-or-unknown-command-as-failed
  "A command that signals and an unknown name are both reported failed."
  (with-journal
    (setf cj::*journal* '(("cj-test-boom") ("no-such-command-here")))
    (multiple-value-bind (total failed) (cj:replay-journal)
      (is (= 2 total))
      (is (= 2 failed)))))

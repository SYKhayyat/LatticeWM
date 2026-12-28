;;;; tests/test-session.lisp --- the session's manager events and how it ends.
;;;;
;;;; #171: river_window_manager_v1.unavailable is the first and only event a
;;;; refused session sees (another window manager already holds the display).
;;;; The handler has to log it and end the session with a distinct cause rather
;;;; than sit there managing nothing.  It is driven through the same
;;;; HANDLE-MANAGER-EVENT the proxy hook calls, because the event comes from a
;;;; compositor and no proxy can be constructed.

(in-package #:latticewm/tests)
(in-suite session)

(test unavailable-ends-the-session-and-says-why
  "window management refused: the session ends with its own cause and a warning
naming the event (#171)."
  (let* ((server (make-instance 'r:server :display nil))
         (r:*server* server)
         (r:*session-end* nil)
         (p:*log-level* :warn)
         (p:*log-file* nil)
         (p:*log-stream* (make-string-output-stream)))
    (setf (r:server-running server) t)
    (r::handle-manager-event server :unavailable)
    (is-false (r:server-running server)
              "the running flag went false, so the event loop ends")
    (is (eq :unavailable r:*session-end*)
        "and the end has its own cause, not :disconnected or :stopped")
    (let ((text (get-output-stream-string p:*log-stream*)))
      (is (search "unavailable" text)
          "the log names the event: ~s" text))))

(test a-manager-event-nobody-handles-only-logs
  "An unknown manager event is a debug line, not an error, and leaves the
session running."
  (let* ((server (make-instance 'r:server :display nil))
         (r:*server* server)
         (r:*session-end* nil)
         (p:*log-level* :debug)
         (p:*log-file* nil)
         (p:*log-stream* (make-string-output-stream)))
    (setf (r:server-running server) t)
    (r::handle-manager-event server :some-future-event 1 2)
    (is-true (r:server-running server))
    (is (null r:*session-end*))))

;;; ------------------------------------------------------ command line validation

(test no-restore-implies-no-save-and-no-save-is-its-own-flag
  "The command line's half of #202.  --no-restore starts from an empty layout,
so its session must not save that trial layout over the saved one; --no-save
is the explicit switch for a session that restores but must not write.  The
flag is accepted like every other one, and --help names both."
  (is-true (r::layout-saves-enabled '())
           "a plain session restores and saves")
  (is-true (r::layout-saves-enabled '("--no-config"))
           "an unrelated flag leaves saving on")
  (is-false (r::layout-saves-enabled '("--no-restore"))
            "--no-restore does not save over the layout it refused")
  (is-false (r::layout-saves-enabled '("--no-save"))
            "--no-save says it explicitly")
  (is-false (r::layout-saves-enabled '("--no-restore" "--no-save")))
  (multiple-value-bind (unknown problems)
      (r::validate-arguments '("--no-save" "--no-restore"))
    (is (null unknown) "--no-save is an accepted flag")
    (is (null problems)))
  (is (search "--no-save" r::+usage+) "and --help names it")
  (is (search "--no-restore" r::+usage+)))

(test command-line-validation-rejects-missing-and-malformed-values
  "Unknown flags were already refused, but a missing value or a malformed one
slipped through: --eval with no form exited 0, --swank-port abc disabled
SWANK, and --log-level bogus interned a keyword.  VALIDATE-ARGUMENTS catches
all three before MAIN acts on any of them."
  (flet ((problems (arguments)
           (multiple-value-bind (unknown problems)
               (r::validate-arguments arguments)
             (values unknown problems))))
    (multiple-value-bind (unknown problems) (problems '("--eval"))
      (is (null unknown))
      (is (= 1 (length problems)))
      (is (search "needs a value" (first problems))))
    (multiple-value-bind (unknown problems)
        (problems '("--eval" "--log-level" "debug"))
      (is (null unknown))
      (is (= 1 (length problems)))
      (is (search "needs a value before" (first problems))))
    (dolist (arguments '(("--swank-port" "abc")
                         ("--swank-port" "70000")
                         ("--swank-port" "-1")
                         ("--log-level" "bogus")))
      (multiple-value-bind (unknown problems) (problems arguments)
        (is (null unknown))
        (is (= 1 (length problems)) "~s should have one problem" arguments)))
    (multiple-value-bind (unknown problems)
        (problems '("--log-level" "debug" "--eval" "(+ 1 2)" "--bogus"))
      (is (equal '("--bogus") unknown))
      (is (null problems))
      (is (null (problems '("--swank-port" "0" "--log-level" "none")))))))

(test log-level-spellings-the-validator-accepts-mean-the-same-thing
  "THE REGRESSION TEST FOR --log-level NONE.

OPTION-VALUE-PROBLEM accepts the level names with STRING-EQUAL, but MAIN used
STRING= to recognize `none'.  `--log-level NONE' therefore interned :NONE,
which LOGMSG treats as an unknown keyword and gives the default INFO threshold,
so asking for no logging turned logging on.  Every accepted spelling must map
to the same value as its lowercase form."
  (multiple-value-bind (unknown problems)
      (r::validate-arguments '("--log-level" "NONE"))
    (is (null unknown))
    (is (null problems) "validation accepts NONE"))
  (dolist (pair '(("NONE" . nil) ("none" . nil)
                  ("DeBuG" . :debug) ("INFO" . :info)
                  ("Warn" . :warn) ("ERROR" . :error)))
    (is (eq (cdr pair) (r::log-level-named (car pair)))
        "~s names ~s" (car pair) (cdr pair)))
  (let ((p:*log-level* (r::log-level-named "NONE"))
        (p:*log-file* nil)
        (p:*log-stream* (make-string-output-stream)))
    (is (null p:*log-level*))
    (p:logmsg :error "this must not be written")
    (is (string= "" (get-output-stream-string p:*log-stream*))
        "--log-level NONE silences logging at every level")))

;;; ------------------------------------------- a config check that sees failures

(test a-failed-extension-is-a-problem-check-config-reports
  "Issue #311: load-extension used to notify and log, neither of which reaches
  a --check-config process with no display.  A configuration that loads a
  missing extension was declared clean and exited 0."
  (let ((dir (fresh-temporary-directory "lw-check-extension"))
        (p:*keymap* (p:make-keymap))
        (p:*modifier* :super)
        (p:*log-level* :error)
        (p:*log-file* nil)
        (p:*log-stream* (make-string-output-stream)))
    (unwind-protect
         (let ((path (merge-pathnames "init.lisp" dir)))
           (with-open-file (out path :direction :output :if-exists :supersede
                                     :if-does-not-exist :create)
             (format out "(in-package #:latticewm/user)~%~
                          (load-extension \"w63-no-such-extension\")~%"))
           (let ((output (with-output-to-string (*standard-output*)
                           (is-false (r:check-config path)
                                     "a failed extension makes --check-config say so"))))
             (is (search "w63-no-such-extension" output)
                 "and the report names the extension that failed")))
      (ignore-errors (uiop:delete-directory-tree dir :validate t)))))

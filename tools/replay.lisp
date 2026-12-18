;;;; tools/replay.lisp --- Drive a headless session through a command log (#160).
;;;;
;;;;   make replay LOG=~/.local/state/latticewm/latticewm.log
;;;;
;;;; At :DEBUG the window manager writes one line per command that ran:
;;;;
;;;;   21:48:23 [debug] command (:NAME "zoom-out" :ARGS () :SOURCE (:KEY "s-minus")
;;;;                             :DEPTH 0 :BEFORE (0 1) :AFTER (0))
;;;;
;;;; (on one line).  This reads those lines back and runs the same commands, in
;;;; order, against a headless river -- so a bug met on bare metal becomes a
;;;; sequence anyone can run, and tools/sequences.lisp writes its failures in
;;;; the same format so that they replay the same way.
;;;;
;;;; WHAT IS RUN.  Depth-0 entries only: a command that another command ran
;;;; (depth 1 and up) happens again when its caller does.  An entry whose
;;;; arguments were printed as #<...> cannot be read back and is reported as
;;;; skipped, not guessed at.  Windows the session had before the log began are
;;;; not in the log, so a log taken from a running session replays against an
;;;; empty one; the cursor columns say where the two diverged.
;;;;
;;;; Lines marked `[debug] step' are the things a sequence did that are not
;;;; commands (an extension switched on, the pointer half of a drag); see
;;;; *STEPS* in tools/session.lisp.  tools/sequences.lisp writes them.
;;;;
;;;; --expect SNAPSHOT (#172) compares the session's ending state with the
;;;; replay expectation written beside a log at shutdown (the file
;;;; `<log>.state.lisp`; see r::REPLAY-SNAPSHOT-FILE).  It compares the policy
;;;; class, the cursor path, and every managed window's set, rectangle and
;;;; disposition.  `--expect' without a path uses the snapshot beside LOG;
;;;; EXPECT=path in the Makefile passes one explicitly.  A policy class the
;;;; running image does not have is reported as a note and skipped, so a replay
;;;; without an extension still compares the windows and the cursor.  If a
;;;; snapshot is expected and missing, the run fails rather than passing
;;;; silently.
;;;;
;;;; Exit status: 0 when every entry ran, 1 when one signalled or the session
;;;; died, or when --expect found a difference or a missing snapshot.
;;;; Divergence of the cursor from the log's is reported, not failed:
;;;; a log from a live session started from somewhere else.

(load (merge-pathnames "session.lisp" *load-truename*))

(in-package #:latticewm/integration)

(defun replay-entries (path)
  "The log at PATH as (LINE-NUMBER . PLIST-OR-:UNREADABLE), oldest first."
  (with-open-file (in path :external-format :utf-8)
    (loop for line = (read-line in nil)
          for number from 1
          while line
          for entry = (parse-command-line line)
          when entry collect (cons number entry))))

(defun replay (path &key expect expect-given)
  (let* ((entries (replay-entries path))
         (runnable (remove-if (lambda (entry)
                                (or (eq (cdr entry) :unreadable)
                                    (plusp (or (getf (cdr entry) :depth) 0))))
                              entries))
         (unreadable (count :unreadable entries :key #'cdr))
         (failed '())
         (snapshot-failed nil)
         (diverged 0)
         (expect-path (cond (expect expect)
                            (expect-given (r::replay-snapshot-file path))
                            ((uiop:getenv "EXPECT")
                             (let ((value (uiop:getenv "EXPECT")))
                               (if (member value '("1" "-" "--expect") :test #'string=)
                                   (r::replay-snapshot-file path)
                                   value)))
                            (t nil))))
    (format t "~&~%======== REPLAY ========~%~a~%~d command line~:p, ~d to run~
               ~[~:;, ~:*~d unreadable and skipped~]~%~%"
            path (length entries) (length runnable) unreadable)
    (unless (boot-session)
      (sb-ext:quit :unix-status 1))
    (unwind-protect
         (progn
           (dolist (entry runnable)
             (destructuring-bind (number . plist) entry
               (let* ((name (getf plist :name))
                      (arguments (getf plist :args))
                      (status (run-entry plist))
                      (cursor (wm (lambda () (current-path)))))
                 (when (and (getf plist :after)
                            (not (equal cursor (getf plist :after))))
                   (incf diverged))
                 (unless (eq status :ok) (push (cons number name) failed))
                 (format t "~5d  ~:[~a~;ok~*~]  ~:[~;step ~]~a~{ ~s~}~40t~s  cursor ~s~
                            ~:[  (log: ~s)~;~*~]~%"
                         number (eq status :ok) status (getf plist :step)
                         name arguments (getf plist :source) cursor
                         (or (getf plist :step) (null (getf plist :after))
                             (equal cursor (getf plist :after)))
                         (getf plist :after))
                 (when (eq status :dead) (return)))))
           (when expect-path
             (format t "~&~%======== SNAPSHOT ~a ========~%" expect-path)
             (cond
               ((not (probe-file expect-path))
                (format t "the expected snapshot is missing.~%")
                (setf snapshot-failed t))
               (t
                (let ((expected (r::read-replay-snapshot expect-path))
                      (actual (wm #'r::replay-snapshot-form)))
                  (cond
                    ((eq expected :unreadable)
                     (format t "the snapshot could not be read.~%")
                     (setf snapshot-failed t))
                    (t
                     (multiple-value-bind (differences notes)
                         (r::replay-snapshot-differences expected actual)
                       (dolist (note notes)
                         (format t "note: ~a~%" note))
                       (dolist (difference differences)
                         (format t "difference: ~a~%" difference))
                       (format t "~d difference~:p from the snapshot~%"
                               (length differences))
                       (when differences (setf snapshot-failed t))))))))))
      (end-session))
    (format t "~%~d run, ~d failed, cursor differed from the log after ~d~%"
            (length runnable) (length failed) diverged)
    (when expect-path
      (format t "snapshot ~a: ~:[FAILED~;MATCHES~]~%"
              expect-path (not snapshot-failed)))
    (format t "~:[PASS~;FAIL~]~%" (or failed snapshot-failed))
    (sb-ext:quit :unix-status (if (or failed snapshot-failed) 1 0))))

(defun replay-command-line ()
  "Parse LOG / --expect [PATH] from the command line, environment as fallback."
  (let ((arguments (rest sb-ext:*posix-argv*))
        (log nil) (expect nil) (expect-given nil))
    (loop while arguments
          for argument = (pop arguments)
          do (cond
               ((string= argument "--expect")
                (setf expect-given t)
                (when (and arguments (not (char= #\- (char (first arguments) 0))))
                  (setf expect (pop arguments))))
               ((string= argument "--log")
                (when arguments (setf log (pop arguments))))
               ((and (plusp (length argument))
                     (not (char= #\- (char argument 0)))
                     (null log))
                (setf log argument))))
    (setf log (or log (sb-posix:getenv "LOG")))
    (values log expect expect-given)))

(multiple-value-bind (path expect expect-given) (replay-command-line)
  (cond ((or (null path) (string= path "") (not (probe-file path)))
         (format t "~&usage: make replay LOG=path/to/latticewm.log [EXPECT=snapshot]~%~
                    (the log must have been written at :debug; set ~
                    *log-level* to :debug in your config)~%")
         (sb-ext:quit :unix-status 2))
        (t (replay path :expect expect :expect-given expect-given))))

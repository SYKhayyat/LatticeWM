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
;;;; Exit status: 0 when every entry ran, 1 when one signalled or the session
;;;; died.  Divergence of the cursor from the log's is reported, not failed:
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

(defun replay (path)
  (let* ((entries (replay-entries path))
         (runnable (remove-if (lambda (entry)
                                (or (eq (cdr entry) :unreadable)
                                    (plusp (or (getf (cdr entry) :depth) 0))))
                              entries))
         (unreadable (count :unreadable entries :key #'cdr))
         (failed '())
         (diverged 0))
    (format t "~&~%======== REPLAY ========~%~a~%~d command line~:p, ~d to run~
               ~[~:;, ~:*~d unreadable and skipped~]~%~%"
            path (length entries) (length runnable) unreadable)
    (unless (boot-session)
      (sb-ext:quit :unix-status 1))
    (unwind-protect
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
      (end-session))
    (format t "~%~d run, ~d failed, cursor differed from the log after ~d~%"
            (length runnable) (length failed) diverged)
    (format t "~:[PASS~;FAIL~]~%" failed)
    (sb-ext:quit :unix-status (if failed 1 0))))

(let ((path (or (second sb-ext:*posix-argv*) (sb-posix:getenv "LOG"))))
  (cond ((or (null path) (string= path "") (not (probe-file path)))
         (format t "~&usage: make replay LOG=path/to/latticewm.log~%~
                    (the log must have been written at :debug; set ~
                    *log-level* to :debug in your config)~%")
         (sb-ext:quit :unix-status 2))
        (t (replay path))))

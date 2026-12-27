;;;; tools/session.lisp --- One headless session, for the tools that drive one.
;;;;
;;;; tools/replay.lisp (#160) and tools/sequences.lisp (#167) both need what
;;;; tools/integration.lisp already has: a headless river, the window manager
;;;; on a thread of this image, a client to open windows with, and WM / SETTLE
;;;; / VERB to drive it.  Copying that fixture would give it two places to
;;;; rot, and it has been hard-won (read START-RIVER's docstring), so this
;;;; file READS integration.lisp and evaluates its forms up to the marker
;;;; where its own run begins -- the same thing tools/run-gates.lisp does with
;;;; gates.lisp.  Everything after the marker is integration's checks, which
;;;; these tools do not want.
;;;;
;;;; Loaded by the tools, never on its own.  After it, the reader is in
;;;; LATTICEWM/INTEGRATION and BOOT-SESSION / END-SESSION exist.

(require :asdf)

(defparameter cl-user::*integration-file*
  (merge-pathnames "integration.lisp" *load-truename*))

(let ((*package* *package*))
  (with-open-file (in cl-user::*integration-file*)
    (loop for form = (read in nil in)
          ;; THE MARKER: the first form of integration's run,
          ;; (setf *river* (start-river)).  integration.lisp says so beside it.
          until (or (eq form in)
                    (and (consp form) (eq (first form) 'setf)
                         (symbolp (second form))
                         (string= (symbol-name (second form)) "*RIVER*")))
          do (eval form))))

(in-package #:latticewm/integration)

(defun boot-session ()
  "Start river and the window manager, and wait until both answer.

Returns true, or prints why not and returns NIL.  The caller decides whether
that is fatal; under LATTICEWM_REQUIRE_INTEGRATION it is, as it is for
integration."
  (setf *river* (start-river))
  (unless *river*
    (format t "~&river was not found; nothing to drive.~%")
    (return-from boot-session nil))
  (setf *display* (poll-until #'read-display-name 20))
  (unless (and *display* (poll-until (lambda () (probe-file (socket-path))) 10))
    (format t "~&river did not come up.~%")
    (return-from boot-session nil))
  (start-window-manager)
  (add-hook :layout-changed 'note-relayout)
  (let ((server (poll-until (lambda () *server*) 10)))
    (unless (and server (poll-until (lambda () (server-manager server)) 10))
      (format t "~&the window manager did not connect.~%")
      (return-from boot-session nil)))
  (settle)
  t)

(defun end-session ()
  "integration.lisp's teardown, for a session this file booted."
  (dolist (process *clients*)
    (ignore-errors (uiop:terminate-process process :urgent t)))
  (setf *clients* '())
  (ignore-errors (stop-ipc-server))
  (when *river* (ignore-errors (uiop:terminate-process *river* :urgent t)))
  (ignore-errors (delete-file *display-file*))
  (when *display* (ignore-errors (delete-file (socket-path))))
  (when *scratch* (ignore-errors (uiop:delete-directory-tree
                                  (uiop:ensure-directory-pathname *scratch*)
                                  :validate t))))

;;; ------------------------------------------------------------ errors logged

(defvar *errors-logged* '()
  "The :ERROR lines the window manager logged since RUN-ENTRY last began, newest
first.  GUARDED turns an error inside a command into a log line and a NIL --
right for a session, since one bad method must not freeze the desktop, but it
means the command's own return says nothing.  The log line is the only trace,
so the log line is what a check watches.")

(defun note-logged-error (logmsg level format &rest arguments)
  "LOGMSG, encapsulated: remember an :ERROR line, then log as usual."
  (when (eq level :error)
    (push (ignore-errors (apply #'format nil format arguments)) *errors-logged*))
  (apply logmsg level format arguments))

(unless (sb-int:encapsulated-p 'logmsg 'errors-logged)
  (sb-int:encapsulate 'logmsg 'errors-logged #'note-logged-error))

;;; ------------------------------------------------------ the command log line

(defparameter +command-marker+ "[debug] command "
  "What precedes the plist on a command log line; see P::LOG-COMMAND.")

(defparameter +step-marker+ "[debug] step "
  "What precedes the plist on a STEP line.

A step is something a person did that is not a command, so the window manager's
own log has no line for it: turning an extension on or off, or the pointer
half of a drag.  tools/sequences.lisp does those things, so a sequence it writes
has to say so, and replay has to be able to do them again.  The vocabulary is
the fixed table *STEPS* below -- a name and arguments, never a form to EVAL --
so a log file stays data.")

(defun parse-command-line (line)
  "The plist on LINE if it is a command or step line, :UNREADABLE if it is one
that cannot be read back (an argument printed as #<...>), and NIL otherwise.
A step line's plist has :STEP T in it."
  (let* ((step-at (search +step-marker+ line))
         (at (or (search +command-marker+ line) step-at))
         (marker (if step-at +step-marker+ +command-marker+)))
    (when at
      (handler-case
          (let ((*read-eval* nil)
                (*package* (find-package '#:cl-user)))
            (let ((plist (read-from-string (p::decode-log-text line) t nil
                                           :start (+ at (length marker)))))
              (cond ((not (and (listp plist) (stringp (getf plist :name))))
                     :unreadable)
                    (step-at (list* :step t plist))
                    (t plist))))
        (error () :unreadable)))))

(defun command-line (plist)
  "PLIST as the command log writes it, timestamp and all, so a file of these
is something `make replay' reads exactly as it reads a real log.  A plist with
:STEP T is written as a step line."
  (multiple-value-bind (second minute hour) (decode-universal-time
                                             (get-universal-time))
    (format nil "~2,'0d:~2,'0d:~2,'0d ~a~a" hour minute second
            (if (getf plist :step) +step-marker+ +command-marker+)
            (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil)
                  (*print-readably* nil) (*package* (find-package '#:cl-user)))
              (prin1-to-string (if (getf plist :step)
                                   (loop for (key value) on plist by #'cddr
                                         unless (eq key :step)
                                           append (list key value))
                                   plist))))))

(defun window-total ()
  "Windows the session knows, in the tree or floating."
  (length (all-windows)))

(defun run-logged (name arguments &key (spawn-wait 10))
  "Run the command NAME with ARGUMENTS on the window manager's thread, as
replay does: one entry of a log.  A SPAWN waits for its window to arrive, and
a CLOSE for its window to go, because the next entry was typed after it had.  A
command that left a prompt up has its prompt taken down -- the command the
prompt ran is the log's next entry, so answering it here would run it twice.

Returns STATUS: :OK, :ERROR, :TIMEOUT, :ABANDONED or :DEAD."
  (let ((before (window-total)))
    (multiple-value-bind (result status)
        (wm (lambda ()
              (let ((*command-source* :replay))
                (apply #'run-command name arguments))))
      (declare (ignore result))
      (cond ((string-equal name "spawn")
             (poll-until (lambda () (> (window-total) before)) spawn-wait))
            ((string-equal name "close")
             (poll-until (lambda () (< (window-total) before)) 3)))
      (when (wm (lambda () (reading-p)))
        (wm (lambda () (setf r::*prompt-callback* nil) (end-prompt))))
      (settle :seconds 3)
      status)))

;;; ------------------------------------------------------------------ steps

(defun extension-on-p (name)
  "Is the extension NAME (\"lattice\" or \"master-stack\") loaded and on?"
  (let ((package (find-package (string-upcase name))))
    (and package
         (let ((mixin (find-symbol (if (string-equal name "lattice")
                                       "LATTICE-MIXIN" "MASTER-STACK-MIXIN")
                                   package)))
           (and mixin (find-class mixin nil)
                (typep (p:current-policy) mixin))))))

(defun step-window ()
  "The focused window if it is tiled, else NIL: what a drag could pick up."
  (let ((window (focused-window)))
    (and window (not (c:window-floating-p window))
         (c:leaf-holding (c:world-root *world*) window)
         window)))

(defun drag-float ()
  "What pressing the move chord on a tiled window does (R::START-POINTER-OP):
float it where it stands, so the pointer has a rectangle to move.

FLOAT-AWAY-FROM-TREE, because taking a tiled window out of the tree is what a
drag does -- the leaf must not stay behind while the window is also a float
(#163)."
  (let ((window (step-window)))
    (when window
      (r::float-away-from-tree (p:current-policy) window)
      t)))

(defun drag-to-cell (x y)
  "A whole lattice window drag: press on a tiled window (the lattice records
the drag, then the window floats as above), release over cell X,Y (the release
hook docks it there through LATTICE::DOCK-WINDOW-AT)."
  (let* ((window (step-window))
         (grid (late-call "lattice:current-grid")))
    (when (and window grid)
      (late-call "lattice:record-drag-dock" grid window 0 0)
      (r::float-away-from-tree (p:current-policy) window)
      (late-call "lattice::dock-window-at" (late-call "lattice:cell" x y))
      (setf (late-value "lattice:*drag-dock*") nil)
      t)))

(defparameter *steps*
  `(("lattice-on"
     :load "lattice"
     :run ,(lambda () (late-call "lattice:enable" :cols 1 :rows 1 :keys nil)))
    ("lattice-off" :run ,(lambda () (late-call "lattice:disable")))
    ("master-stack-on" :load "master-stack"
     :run ,(lambda () (late-call "master-stack:enable")))
    ("master-stack-off" :run ,(lambda () (late-call "master-stack:disable")))
    ("drag-float" :run drag-float)
    ("drag-to-cell" :load "lattice" :run drag-to-cell))
  "The things a sequence does that are not commands: NAME, the system it needs
loaded, and the function that does it on the window manager's thread.")

(defun run-step (name arguments)
  "Do the step NAME, as RUN-LOGGED runs a command.  Returns the same STATUS."
  (let ((entry (cdr (assoc name *steps* :test #'string-equal))))
    (unless entry
      (return-from run-step :unknown))
    (when (getf entry :load)
      ;; In this thread, not the window manager's: loading compiles, and the
      ;; window manager's thread has a timeout.
      (let ((*standard-output* (make-broadcast-stream))
            (*error-output* (make-broadcast-stream)))
        (asdf:load-system (getf entry :load))))
    (multiple-value-bind (result status)
        (wm (lambda () (apply (getf entry :run) arguments)))
      (declare (ignore result))
      (settle :seconds 3)
      status)))

(defun run-entry (plist)
  "Run one log entry, a command or a step.  Returns its STATUS, which is
:ERROR, with the first line as a second value, when the entry ran to the end
but the window manager logged an error on the way (see *ERRORS-LOGGED*)."
  (setf *errors-logged* '())
  (let ((status (if (getf plist :step)
                    (run-step (getf plist :name) (getf plist :args))
                    (run-logged (getf plist :name) (getf plist :args)))))
    (if (and (eq status :ok) *errors-logged*)
        (values :error (first (last *errors-logged*)))
        (values status nil))))

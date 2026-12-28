;;;; runtime/ipc.lisp --- A control socket that is not SWANK.
;;;;
;;;; THE PROBLEM WITH SWANK AS THE ONLY EXTERNAL CONTROL SURFACE is not that it
;;;; is bad — it is superb, and live redefinition of a running window manager is
;;;; the best property this program has.  It is that SWANK is a *TCP* server
;;;; offering arbitrary code execution with no authentication step, started
;;;; before the user has done anything, in a program that ships as a session
;;;; binary.  Anything that can reach the port is the logged-in user.  For a
;;;; development tool that is normal; for a default it is the kind of surprise
;;;; that ends up in a CVE database rather than a bug tracker.
;;;;
;;;; So SWANK is opt-in and bound to the loopback interface, and *this* is the
;;;; control surface that is on by default:
;;;;
;;;;   * a Unix domain socket in $XDG_RUNTIME_DIR, mode 0600.  The same trust
;;;;     boundary as the Wayland socket sitting beside it — which is exactly
;;;;     the right answer, because anything that can reach the Wayland socket
;;;;     can already do everything to your session that this can;
;;;;   * one form per line, one result per line, in a package a config file
;;;;     would recognise;
;;;;   * no listener on any network interface, ever.
;;;;
;;;; WHAT IT IS FOR.  Scripting, from a shell or from anything that can open a
;;;; socket, without an editor and without Lisp on the far end:
;;;;
;;;;     latticewm --eval '(workspace 3)'
;;;;     latticewm --eval '(length (all-windows))'
;;;;
;;;; and the same thing from any language, since the protocol is: write a form,
;;;; read a line.
;;;;
;;;; EVERYTHING RUNS IN THE WINDOW MANAGER'S OWN THREAD.  The wayflan client is
;;;; single-threaded, so a form evaluated on the accepting thread would race
;;;; whatever the loop was marshalling — which does not error, it *hangs*,
;;;; holding the desktop.  CALL-IN-WM-THREAD-SYNC is what makes that safe, and
;;;; it is the reason this file is worth more than a shell alias.

(in-package #:latticewm/runtime)

(p:define-option *ipc-socket* t
  "Listen on a Unix domain socket for forms to evaluate.

T uses the default path — $XDG_RUNTIME_DIR/latticewm-$WAYLAND_DISPLAY.sock — a
string or pathname names one, and NIL turns it off entirely.

On by default, and safe to be: a Unix socket in the runtime directory is
reachable only by the user who owns the session, which is the same boundary the
Wayland socket beside it draws.  It is what SWANK should have been and is not.")

(p:define-option *ipc-timeout-seconds* 10
  "How long a single form may run before it is abandoned.

The client gets an answer either way, which is the point: a form that wedges
the window manager should produce a message on the terminal that asked, rather
than a shell that hangs forever with no indication of which side is stuck.

It is the FORM's budget, not the caller's patience — RUN-WITH-DEADLINE starts
its clock when the form starts, and a form that finishes in nine seconds is
never abandoned however busy the window manager was in front of it.  The
caller waits a second longer, which is +IPC-WAIT-GRACE-SECONDS+.  NIL means
no budget at all, and then nothing is abandoned: the form runs until it
returns, which is the behaviour of a REPL and not of a socket.")

(defvar *ipc-thread* nil "The accepting thread, or NIL.")
(defvar *ipc-listener* nil "The listening socket, or NIL.")
(defvar *ipc-path* nil "The path the socket is bound to, for unlinking.")

(defun default-ipc-path ()
  "$XDG_RUNTIME_DIR/latticewm-$WAYLAND_DISPLAY.sock.

Named after the display so that two nested sessions on one machine — which is
the development loop — do not fight over one socket."
  (merge-pathnames
   (format nil "latticewm-~a.sock"
           (or (uiop:getenv "WAYLAND_DISPLAY") "wayland-0"))
   (or (uiop:getenv-absolute-directory "XDG_RUNTIME_DIR")
       (uiop:getenv-absolute-directory "TMPDIR")
       #p"/tmp/")))

(defun ipc-socket-path ()
  "Where the control socket lives, or NIL when it is turned off."
  (case *ipc-socket*
    ((nil) nil)
    ((t) (default-ipc-path))
    (t (pathname *ipc-socket*))))

;;; ------------------------------------------- running things in the right thread

(defconstant +ipc-wait-grace-seconds+ 1
  "How much longer the caller waits than the form's own budget.

A FORM THAT OUTRAN ITS BUDGET AND A THREAD THAT NEVER GOT TO IT ARE DIFFERENT
FAILURES and used to produce the same message, which is the bug this number
exists to keep fixed.  Both clocks start together, both expire at TIMEOUT, so
the form's cleanup and its semaphore land a hair *after* the caller's wait
would have expired — and a caller that gives up a hair early answers `the
window manager did not answer', which is about the thread, when what happened
is that the form outran its deadline, which is about the form.  So the caller
waits past the deadline it is waiting on.  A tiny number, not worth an option:
there is nothing here a user would want to tune.")

(defun run-with-deadline (thunk seconds)
  "Run THUNK, abandoning it if it runs past SECONDS.

Returns (values RESULT STATUS), STATUS :OK, :ERROR or :ABANDONED — where
:ABANDONED means THUNK started, ran past SECONDS, and was interrupted where it
stood.  SECONDS of NIL runs THUNK outright and can only answer :OK or :ERROR.

THE SAME TRADE CALL-WITH-WATCHDOG MAKES FOR A MANAGE SEQUENCE, and the same
reason: a body that never returns is the worst failure this program has, and
unwinding out of it mid-flight can leave the world half-changed.  It is a
*better* trade here, because the manage watchdog guards code a policy method
called and the user did not invoke, while this guards a form the user typed on
a terminal and can watch.

SBCL's timeout interrupts the thread at a safe point, which a tight `(loop)'
reaches — measured, not assumed, because a deadline that cannot interrupt
`(loop)' is a deadline that only guards polite code.  `sb-ext:timeout' extends
SERIOUS-CONDITION rather than ERROR, which is why it has its own handler here
and would slip through a plain ERROR handler if it did not."
  (if (null seconds)
      (handler-case (values (funcall thunk) :ok)
        (error (condition) (values condition :error)))
      (handler-case
          (sb-ext:with-timeout seconds (values (funcall thunk) :ok))
        ;; Signal the timeout before an ERROR clause could: a TIMEOUT is not an
        ;; ERROR, so order does not decide it, but the reader should not have to
        ;; know that.
        (sb-ext:timeout () (values nil :abandoned))
        (error (condition) (values condition :error)))))

(defun call-in-wm-thread-sync (thunk &key (timeout *ipc-timeout-seconds*))
  "Run THUNK in the window manager thread and wait for its value.

Returns (values RESULT :OK), (values CONDITION :ERROR), (values NIL
:ABANDONED) or (values NIL :TIMEOUT).  THE LAST TWO ARE DIFFERENT FAILURES AND
USED TO BE THE SAME ONE.  :TIMEOUT means the window manager thread never got
to THUNK at all — it is stuck somewhere earlier, and no amount of waiting
mints time for it.  :ABANDONED means THUNK ran and ran past TIMEOUT and was
interrupted in place by RUN-WITH-DEADLINE, so the thread is free and the next
form will run.  :TIMEOUT ALSO MEANS THUNK WILL NOT RUN LATER (#99): the entry
left in the queue is withdrawn by a flag that the wrapper reads before it
calls RUN-WITH-DEADLINE, because a form that mutates the tree cannot be
reported as `did not run' and then run minutes later with nobody listening.  Before that function existed the second case produced the
first case's answer and then left THUNK running: `--eval (loop)' answered `the
window manager did not answer within 10 seconds', and every form after it
queued behind a loop that never ended — a control surface that echoed its own
timeout message forever, on a desktop that had no event loop either, because
the event loop is on that thread too.  One form, one shell command, no
recovery but a restart.

The wait is what distinguishes this from CALL-IN-WM-THREAD, and it is why the
timeout is not optional: the window manager thread can be inside a manage
sequence that a bad policy method has wedged, and a control socket that waits
forever for that is a second thing wedged rather than a diagnostic.

Called on the window manager thread already — which happens when a form
evaluated over the socket itself uses this — it simply runs, because queueing
work for the thread you are on and then waiting for it is a deadlock with a
long name."
  (if (in-wm-thread-p)
      (run-with-deadline thunk timeout)
      (let ((started (bt:make-semaphore))
            (done (bt:make-semaphore))
            (result nil)
            (status :timeout)
            ;; THE QUEUE ENTRY OUTLIVES THE ANSWER, and that is the whole of
            ;; #99.  A waiter that gives up has told the client `the window
            ;; manager did not answer', and for a MUTATING form that sentence
            ;; has to be true: an entry that runs when the thread next reaches
            ;; the queue does the opposite of what was reported, minutes
            ;; later, with the terminal already back at a prompt.
            ;;
            ;; There are two handshakes, not one, because the two deadlines
            ;; are different (#28).  WAITING FOR STARTED is the caller's
            ;; patience for the window manager thread to reach this entry;
            ;; once STARTED fires, the form's own deadline is RUN-WITH-DEADLINE's
            ;; budget and the caller waits for DONE.  With one semaphore the
            ;; caller's timeout could fire after the form had started but
            ;; before its own longer budget expired, answering `timeout, not
            ;; run' while the form was still running.  CANCELED is set only
            ;; under the same lock that marks STARTED, so an entry is either
            ;; withdrawn before it can run or is allowed to finish and report.
            (cancel-lock (bt:make-lock "latticewm-ipc-cancel"))
            (state :waiting)
            (canceled nil))
        (call-in-wm-thread
         (lambda ()
           (let ((run nil))
             (bt:with-lock-held (cancel-lock)
               (unless canceled
                 (setf state :running run t)))
             (when run
               (bt:signal-semaphore started)
               (unwind-protect
                    (multiple-value-setq (result status)
                      (run-with-deadline thunk timeout))
                 (bt:with-lock-held (cancel-lock)
                   (setf state :finished))
                 (bt:signal-semaphore done))))))
        (let ((started-in-time
                (if timeout
                    (bt:wait-on-semaphore
                     started
                     :timeout (+ timeout +ipc-wait-grace-seconds+))
                    (progn (bt:wait-on-semaphore started) t))))
          (cond
            ((not started-in-time)
             ;; Either the entry was withdrawn (never started) or it slipped
             ;; in under the lock just as the wait expired.  The lock makes
             ;; that decision atomic: STATE :RUNNING means the form owns the
             ;; thread and must answer for itself.
             (let ((running-p
                     (bt:with-lock-held (cancel-lock)
                       (if (eq state :running)
                           t
                           (progn (setf canceled t) nil)))))
               (if running-p
                   (progn (bt:wait-on-semaphore done)
                          (values result status))
                   (values nil :timeout))))
            (t
             (bt:wait-on-semaphore done)
             (values result status)))))))

(defun explain-evaluation-error (condition)
  "CONDITION as a message, with a hint when the mistake is a known one.

THE MISTAKE WORTH CATCHING: a handful of commands are registered under a name
that is *not* their Lisp symbol, because the good name is a Common Lisp symbol
we may not redefine — `close' is the one that bites, and `split' resolves to
the CORE class of that name rather than to anything callable.  So the obvious
thing to type at a prompt fails with `the function SPLIT is undefined', which
is true and unhelpful.

Naming the command that exists turns a dead end into a correction."
  (let ((text (princ-to-string condition)))
    (if (typep condition 'undefined-function)
        (let* ((name (string-downcase (string (cell-error-name condition))))
               (command (find-command name)))
          (if (and command (command-symbol command)
                   (not (string-equal name (string (command-symbol command)))))
              (format nil "~a~%  -- there is a command called ~s, but its Lisp ~
                           name is ~(~a~).~%     Write (~(~a~) ...), or ~
                           (run-command ~s ...)."
                      text name (command-symbol command)
                      (command-symbol command) name)
              text))
        text)))

(defun one-line (text)
  "TEXT as a single line: backslash doubled, newline as backslash-n.

Applied to the *whole answer*, after it has been printed, rather than to the
text inside it.  Escaping the inner string and then PRIN1-ing it doubles every
backslash a second time, and the client then sees a stray backslash at the end
of each line — which is the shape of the bug this comment exists because of.

*THE FRAMING IS ONE FORM IN, ONE LINE OUT*, and that has to be true of every
answer or the protocol is a lie.  Two things produce embedded newlines without
being asked: a condition report written as a paragraph — which the good ones
here are — and the pretty printer wrapping a long list.  Either truncates the
answer at the client, which reads its reply with READ-LINE.

The first version of this shipped a multi-line diagnostic and the caller saw
its first line, which is the half that says what went wrong and not the half
that says what to do instead."
  (with-output-to-string (out)
    (loop for character across text
          do (case character
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Return nil)
               (t (write-char character out))))))

;;;; ------------------------------------------------------------ the shape of one form

(defun ipc-abandoned-message ()
  "What a terminal is told when its own form outran the deadline.

The three things a person needs from this line, in order: that the failure is
theirs and not the window manager's, what the budget was, and that the window
manager is answering again — because the session was wedged by definition a
moment ago, and the difference between `stuck' and `gone' is most of what the
line is for.  The fourth is a warning, not a comfort: the form was interrupted
where it stood, so whatever it had already done is still done -- possibly only
part of what it meant to do.  An abandoned form is not rolled back (#41);
undo is offered where the change is a layout step."
  (format nil "the form ran for ~a seconds and was abandoned -- it was ~@
               interrupted where it stood, so whatever it had already done is~@
               still done (and possibly only part of it).  Run undo if it ~@
               changed the layout.  The window manager is answering again.  ~@
               Raise ~a for a form that legitimately needs longer."
          *ipc-timeout-seconds* :*ipc-timeout-seconds*))

(defun call-in-wm-thread-or-error (thunk)
  "Run THUNK in the window manager thread and return its value.

CALL-IN-WM-THREAD-SYNC with its status turned into an answer for an
interactive caller: :ERROR re-signals the condition, while :ABANDONED and
:TIMEOUT signal an error describing the deadline.  Used by the IN-WM macro so a
REPL waits for the form and sees its result instead of racing on (#37)."
  (multiple-value-bind (result status)
      (call-in-wm-thread-sync thunk)
    (ecase status
      (:ok result)
      (:error (error result))
      (:abandoned (error "~a" (ipc-abandoned-message)))
      (:timeout
       (error "the window manager did not answer within ~a seconds, so ~
               the form was not run and will not be run later.  The window ~
               manager thread is stuck somewhere that is not your form"
              *ipc-timeout-seconds*)))))

;;;; ---------------------------------------------------------- what is evaluated

(defun ipc-form-thunk (form)
  "FORM as the thunk CALL-IN-WM-THREAD-SYNC runs in the window manager thread.

THE UNWIND-PROTECT IS NOT DECORATION.  `evaluate, then push the consequences'
is the ordinary order — it used to be a PROG1, which is the same thing until
the first form does not return.  The deadline interrupts a form where it stood,
and a signalled form unwinds through whatever it had already done; in both
cases the emitter is never asked whether the tree still fits, so a half-moved
window sits on the screen until some *other* change happens to dirty it.  A
cleanup form runs on every exit, which is exactly once per form and exactly
what that order wanted.

GUARDED because this runs during an unwind that is already in progress.  A
second failure there is not information the user typed a form to get, and a
cleanup that signals would replace a useful answer with an unhelpful one."
  (lambda ()
    (let ((*package* (find-package '#:latticewm/user))
          (*command-source* :socket))
      (unwind-protect (eval form)
        (guarded "pushing the consequences of a form"
          (after-command))))))

(defvar *ipc-no-more-forms* (list nil)
  "READ's EOF value for READ-IPC-FORM, and a fresh cons so it cannot collide.

READ-FROM-STRING compares its eof-value with EQ, and the only value that can
never be a form read out of a line is one allocated here and written into no
text: a line consisting of the symbol NIL is a form, and so is one consisting
of :EOF.")

(defun read-ipc-form (text)
  "The single form TEXT holds, or a condition saying why there is not one.

THE PROTOCOL IS ONE FORM IN, ONE LINE OUT, AND ONLY THE SECOND HALF WAS
ENFORCED.  READ-FROM-STRING reads exactly one form and says nothing about the
rest, so `--eval '(setf *gaps* 8) (relayout :force t)'` evaluated the SETF,
printed (:ok 8), and exited 0 — a command reporting success for work it never
did.  Repeating --eval and wrapping in PROGN both work, so the answer is to say
that there is more than one form rather than to invent a second protocol
answer: a batch would need one answer and one deadline per form to stay honest
about what ran, and that is a different protocol.

Trailing whitespace and comments are not forms, so `(+ 1 2) ; three' still
evaluates exactly one thing."
  (let ((*package* (find-package '#:latticewm/user))
        (*read-eval* nil))
    (multiple-value-bind (form end) (read-from-string text)
      (let ((more (read-from-string text nil *ipc-no-more-forms* :start end)))
        (when (not (eq more *ipc-no-more-forms*))
          (error "one form per line -- this line holds more than one, and only ~
                  the first would have run, so nothing was run.  Wrap them in ~
                  PROGN, or repeat the flag: --eval A --eval B")))
      form)))

(defun evaluate-for-ipc (text)
  "Read one form from TEXT, evaluate it in the window manager thread, answer.

Returns a single line.  Every failure mode produces one — an unreadable form, a
form that signals, a form that never returns — because a control socket whose
answer to a bad question is silence is a control socket nobody can debug.

AND A FORM THAT NEVER RETURNS IS ONE OF THE FAILURE MODES IT NAMES, BECAUSE IT
COST THE SESSION.  This used to answer the timeout that comes from TEXT's own
clock and nothing else, and the form it had abandoned kept running: the socket
stayed readable, the desktop stayed dead, and every later form joined the queue
behind it.  Now one of the two answers is `your form was abandoned', the other
is `the window manager is stuck somewhere that is not you', and only the second
one means the session is in trouble."
  (let ((form (handler-case
                  (read-ipc-form text)
                (error (condition)
                  (return-from evaluate-for-ipc
                    (one-line (format nil "(:error ~s)"
                                      (princ-to-string condition))))))))
    (multiple-value-bind (result status)
        (call-in-wm-thread-sync (ipc-form-thunk form))
      (ecase status
        (:ok (let ((*package* (find-package '#:latticewm/user))
                   (*print-readably* nil)
                   ;; NIL, or the pretty printer wraps a long list across
                   ;; several lines and the client sees the first of them.
                   (*print-pretty* nil)
                   (*print-length* 200)
                   (*print-level* 8))
               (one-line (format nil "(:ok ~a)" (prin1-to-string result)))))
        (:error (one-line (format nil "(:error ~s)"
                                  (explain-evaluation-error result))))
        (:timeout
         (one-line
          (format nil "(:error ~s)"
                  (format nil "the window manager did not answer within ~a ~
                               seconds, so the form was not run and will not be ~
                               run later.  The window manager thread is stuck ~
                               somewhere that is not your form"
                          *ipc-timeout-seconds*))))
        (:abandoned
         (one-line
          (format nil "(:error ~s)"
                  (ipc-abandoned-message))))))))

;;; ------------------------------------------------------------ the server

(defun serve-ipc-connection (stream)
  "Answer forms on STREAM until it closes.  One form in, one line out."
  (loop for line = (handler-case (read-line stream nil nil) (error () nil))
        while line
        do (let ((answer (evaluate-for-ipc line)))
             (handler-case
                 (progn (write-line answer stream) (force-output stream))
               (error () (return))))))

;;; ------------------------------------------------- a bound on the connections

(defconstant +ipc-max-connections+ 16
  "How many control-socket clients may be connected at once.

EACH CONNECTION IS A THREAD AND TWO FILE DESCRIPTORS, and there was no bound at
all (#93): a shell loop around `latticewm --eval' — or a script whose client
half died and left the socket open — grew both until the session could not open
a window.  The count is live connections rather than commands, because the
resource is the thread and the thread lasts as long as the client holds the
socket.

Sixteen is more than any script drives at once (each `--eval' is a connection
that closes when it exits, and `--eval A --eval B' is one connection) and few
enough that a flood is refused while the session is still healthy enough to say
so.  Not an option: nothing a user would tune, and a limit that could be raised
would be a limit whose failure mode people meet by raising it.")

(defvar *ipc-connections* 0
  "Live connection threads, and the number +IPC-MAX-CONNECTIONS+ bounds.")

(defvar *ipc-connection-lock* (bt:make-lock "latticewm-ipc-connections"))

(defun ipc-claim-connection ()
  "Take one of the connection slots, or NIL when they are all taken."
  (bt:with-lock-held (*ipc-connection-lock*)
    (when (< *ipc-connections* +ipc-max-connections+)
      (incf *ipc-connections*)
      t)))

(defun ipc-release-connection ()
  "Give a slot back.  Called from the connection thread's UNWIND-PROTECT."
  (bt:with-lock-held (*ipc-connection-lock*)
    (decf *ipc-connections*)))

(defun ipc-refuse-connection (connection)
  "Tell a client that the socket is full, then close it.

AN ANSWER RATHER THAN A SILENT CLOSE.  The client reads one line and treats
EOF as `no answer', which is indistinguishable from the window manager being
gone; a refusal it can print, and `latticewm --eval' turns it into a non-zero
exit status like any other error.  Best-effort throughout: this runs when the
process is already at a limit, and a refusal that signalled would leak both the
socket and the slot it never took."
  (guarded "refusing a control-socket connection"
    (let ((stream (sb-bsd-sockets:socket-make-stream
                   connection :input t :output t
                              :element-type 'character
                              :external-format :utf-8)))
      (unwind-protect
           (progn
             (write-line (one-line
                          (format nil "(:error ~s)"
                                  (format nil "~d control-socket connections are ~
                                               already open, so this one was ~
                                               refused.  A client that is not ~
                                               closing its socket is holding ~
                                               one of them"
                                          +ipc-max-connections+)))
                         stream)
             (force-output stream))
        (ignore-errors (close stream)))))
  ;; Closed whether or not the stream was made, and whether or not the write
  ;; landed: the refusal must not leak the very descriptor it is refusing.
  (ignore-errors (sb-bsd-sockets:socket-close connection)))

(defun ipc-accept-loop (socket)
  "Accept connections until the socket is closed, at most the cap at a time.

AN ACCEPT ERROR ENDS THE LOOP ONLY WHEN THE LISTENER IS BEING SHUT DOWN (#338).
Every error used to `(return)` silently, leaving the listening socket open and
unserved: clients connected into the kernel backlog and `latticewm --eval' hung
in READ-LINE for ever.  STOP-IPC-SERVER unpublishes the socket before shutting
it down, so the EINVAL that shutdown causes is the one expected error.  Any
other error while this is still the live listener is logged, backed off briefly,
and the loop keeps accepting."
  (loop
    (let ((connection
            (handler-case (sb-bsd-sockets:socket-accept socket)
              (error (condition)
                (if (eq socket *ipc-listener*)
                    (progn
                      (logmsg :warn "control socket: accept on the live ~
                                     listener failed: ~a" condition)
                      (sleep 0.05)
                      nil)
                    (return nil))))))
      (when connection
        (cond
        ((not (ipc-claim-connection))
         (logmsg :warn "control socket: ~d connections already open, refusing one"
                 +ipc-max-connections+)
         (ipc-refuse-connection connection))
        (t
         ;; THE SLOT AND THE SOCKET ARE BOTH GIVEN BACK, including when the
         ;; thread cannot be started at all: a slot claimed and never released
         ;; would tighten the cap by one for the rest of the session, which is
         ;; the same failure this bound exists to prevent, one connection at a
         ;; time.
         (handler-case
             (bt:make-thread
              (lambda ()
                (unwind-protect
                     (with-abandon
                       (let ((stream (sb-bsd-sockets:socket-make-stream
                                      connection :input t :output t
                                                 :element-type 'character
                                                 :external-format :utf-8)))
                         (unwind-protect (serve-ipc-connection stream)
                           (ignore-errors (close stream))
                           (ignore-errors (sb-bsd-sockets:socket-close connection)))))
                  (ipc-release-connection)))
              :name "latticewm-ipc-connection")
           (error (condition)
             (ipc-release-connection)
             (ignore-errors (sb-bsd-sockets:socket-close connection))
             (logmsg :warn "control socket: could not start a connection thread: ~a"
                     condition)))))))))

(defun ipc-socket-in-use-p (path)
  "Is a live listener accepting connections on the socket at PATH?

A stale socket refuses the connection and is ours to remove; one that answers
belongs to a running window manager and must be left alone (#293)."
  (when (probe-file path)
    (handler-case
        (let ((probe (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
          (unwind-protect
               (progn
                 (sb-bsd-sockets:socket-connect probe (namestring path))
                 t)
            (ignore-errors (sb-bsd-sockets:socket-close probe))))
      (error (condition)
        (declare (ignore condition))
        nil))))

(defun bind-ipc-socket (socket path)
  "Bind SOCKET at PATH with mode 0600 without touching the process umask.

bind(2) creates a Unix socket node using the process-wide umask and accepts no
mode argument.  Changing that umask races every other thread creating a file,
so the socket is created inside a fresh 0700 directory in the same parent
directory (same filesystem), chmodded to 0600 there, and renamed into place.
The rename is atomic and keeps the mode; the private directory is removed on
the way out (#40).

A path with a live listener is never unlinked: two sessions on one display used
to unlink the running session's control socket (#293).  Only a stale socket is
removed before binding."
  (ensure-directories-exist path)
  (when (ipc-socket-in-use-p path)
    (error "the control socket ~a already has a live listener" path))
  (ignore-errors (delete-file path))
  (let* ((target (namestring path))
         (directory (let ((directory (directory-namestring path)))
                      (if (string= directory "") "./" directory)))
         (temp-directory (sb-posix:mkdtemp
                          (format nil "~alatticewm-ipc-XXXXXX" directory)))
         (temp-socket (format nil "~a/s" temp-directory)))
    (unwind-protect
         (progn
           ;; mkdtemp creates 0700, and chmod makes that explicit even if a
           ;; future implementation changes its default.
           (ignore-errors (sb-posix:chmod temp-directory #o700))
           (sb-bsd-sockets:socket-bind socket temp-socket)
           (ignore-errors (sb-posix:chmod temp-socket #o600))
           (sb-posix:rename temp-socket target))
      (ignore-errors (delete-file temp-socket))
      (ignore-errors (sb-posix:rmdir temp-directory)))))

(defun start-ipc-server ()
  "Open the control socket and start accepting on it.  Never signals.

A stale socket from a window manager that did not shut down cleanly is unlinked
first, which is safe because the path is named after the Wayland display and
there can only be one of us on it.

A FAILURE AFTER BIND LEAVES NOTHING BEHIND (#342).  A listen error used to
leave the bound socket fd and its node behind, and a thread-creation error left
*IPC-LISTENER* published with no accept thread -- a live listener that clients
connected into and hung on, and that made a retry refuse the path as already in
use.  The socket is closed and the freshly bound path unlinked unless the
accept thread was actually published; a path with a live listener from another
session is still never touched (#293)."
  (let ((path (ignore-errors (ipc-socket-path))))
    (when path
      (let ((socket nil)
            (bound nil)
            (thread nil))
        (handler-case
            (progn
              (setf socket (make-instance 'sb-bsd-sockets:local-socket
                                          :type :stream))
              (bind-ipc-socket socket path)
              (setf bound t)
              (sb-bsd-sockets:socket-listen socket 8)
              ;; Published before the thread exists so IPC-ACCEPT-LOOP can
              ;; recognise the socket as the live listener; the error handler
              ;; withdraws the publication when the thread cannot be created.
              (setf *ipc-listener* socket
                    *ipc-path* path
                    *ipc-thread* nil)
              (setf thread (bt:make-thread (lambda () (ipc-accept-loop socket))
                                           :name "latticewm-ipc"))
              (setf *ipc-thread* thread)
              (logmsg :info "control socket at ~a" path)
              path)
          (error (condition)
            ;; Clean up only what THIS call created: a bind that failed because
            ;; another session's live listener already owns the path must leave
            ;; that session's published state and socket node alone (#293).
            (when (and bound (null thread))
              (setf *ipc-listener* nil *ipc-path* nil *ipc-thread* nil)
              (ignore-errors (delete-file path)))
            (when (and (null thread) socket)
              (ignore-errors
               (sb-bsd-sockets:socket-shutdown socket :direction :io))
              (ignore-errors (sb-bsd-sockets:socket-close socket)))
            (logmsg :warn "could not open the control socket at ~a: ~a"
                    path condition)
            nil))))))

(defun stop-ipc-server ()
  "Close the control socket and unlink it."
  (let ((socket *ipc-listener*)
        (path *ipc-path*))
    (setf *ipc-listener* nil *ipc-path* nil)
    (when socket
      ;; SHUTDOWN, THEN CLOSE.  Closing a listening socket does not wake another
      ;; thread already blocked in ACCEPT -- the descriptor stays referenced by
      ;; the syscall -- so the accept loop would have sat there forever and the
      ;; only way out was DESTROY-THREAD interrupting it mid-accept, which is the
      ;; half-answer #93 names.  SHUTDOWN does wake it: ACCEPT returns EINVAL,
      ;; the loop treats that as the socket being gone and returns on its own.
      (ignore-errors (sb-bsd-sockets:socket-shutdown socket :direction :io))
      (ignore-errors (sb-bsd-sockets:socket-close socket)))
    (when path (ignore-errors (delete-file path)))
    (let ((thread *ipc-thread*))
      (setf *ipc-thread* nil)
      (when (and thread (bt:thread-alive-p thread))
        ;; DESTROY-THREAD stays as the fallback, because a shutdown that can hang
        ;; is worse than one that truncates; it is now the case that does not
        ;; happen rather than the only case.  SBCL's JOIN-THREAD rather than
        ;; BORDEAUX-THREADS', because the portable one has no timeout and a join
        ;; that waits forever is exactly the hang this is here to avoid.
        (when (eq :timeout (sb-thread:join-thread thread :timeout 2))
          (ignore-errors (bt:destroy-thread thread))))))
  nil)

;;; ------------------------------------------------------------ the client

(defun restore-newlines (text)
  "The inverse of ONE-LINE: literal backslash-n becomes a newline again.

The wire carries one line per answer so that the framing is honest; a person
reading a paragraph of diagnosis on a terminal wants it as a paragraph.  Two
functions, four lines each, and the protocol stays a protocol."
  (with-output-to-string (out)
    (let ((i 0)
          (n (length text)))
      (loop while (< i n)
            do (cond ((and (char= #\\ (char text i)) (< (1+ i) n)
                           (char= #\n (char text (1+ i))))
                      (terpri out)
                      (incf i 2))
                     ((and (char= #\\ (char text i)) (< (1+ i) n)
                           (char= #\\ (char text (1+ i))))
                      (write-char #\\ out)
                      (incf i 2))
                     (t (write-char (char text i) out)
                        (incf i)))))))

(defun answer-ok-p (answer)
  "True when ANSWER is an (:OK …) reply from the control socket.

Matched on the prefix rather than READ, and that is deliberate.  The value in
an (:OK …) reply is whatever the form returned, printed — it can be a
structure with no readable representation, it can carry #<…>, and READing it
would fail on exactly the successful cases.  The status is the first token and
the first token is all this needs.

NIL for a NIL answer, which is the connection closing mid-exchange: EVALUATE-
FOR-IPC always writes a line, so silence is a failure whatever caused it."
  (and (stringp answer)
       (let ((text (string-left-trim '(#\Space #\Tab) answer)))
         (or (string= text "(:ok)")
             (and (> (length text) 4) (string= "(:ok " (subseq text 0 5)))))))

(defun ipc-form-line (form)
  "FORM as the single wire line that carries it, or NIL if it cannot be one.

A form holding a newline cannot be sent: the protocol is one form per line,
and WRITE-LINE would split it into several lines the server reads as separate
forms -- the later ones would be evaluated even though the client reports the
first as an error, and every reply after that is attributed to the wrong form."
  (let ((text (if (stringp form) form (prin1-to-string form))))
    (if (or (find #\Newline text) (find #\Return text))
        nil
        text)))

(defun ipc-evaluate (forms &key (path (ipc-socket-path)) (stream *standard-output*))
  "Send FORMS to a running LatticeWM and print what comes back.

This is the other half of `latticewm --eval', and it runs in a *second*
process: the binary is both the window manager and the thing that talks to it,
which means scripting it needs nothing installed that running it did not
already need.

Returns T only when every form was evaluated *successfully*.

IT USED TO RETURN T WHENEVER THE SOCKET WAS REACHABLE.  The wire protocol is
(:OK …) or (:ERROR …), this printed the distinction and then discarded it, and
MAIN turns the return value into the exit status — so `latticewm --eval
'(car 5)'` printed an error and exited 0.  That is against main.lisp's own
contract, which says every branch that is not `run the window manager' exits
with a status because these are things a script may check, and --eval is the
flag most likely to be in a script.

A form after a failing one is still sent.  The forms are independent lines on
one connection, `--eval A --eval B' is documented as one command rather than
two invocations racing each other, and stopping halfway would leave the
desktop in a state neither A nor A-then-B describes.  The status is about the
run, not about the first casualty."
  (unless path
    (format stream "~&no control socket: *ipc-socket* is nil~%")
    (return-from ipc-evaluate nil))
  (handler-case
      (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream))
            (ok t))
        (sb-bsd-sockets:socket-connect socket (namestring path))
        (let ((connection (sb-bsd-sockets:socket-make-stream
                           socket :input t :output t
                                  :element-type 'character
                                  :external-format :utf-8)))
          (unwind-protect
               (dolist (form forms ok)
                 (let ((line (ipc-form-line form)))
                   (cond
                     ((null line)
                      ;; Refused before anything is written: writing it would
                      ;; split one --eval into several wire lines, and the
                      ;; server would evaluate the inner lines even though the
                      ;; client reports the form failed.
                      (setf ok nil)
                      (format stream "~&(:error \"the --eval form contains a ~
                                     newline; the control socket is one form ~
                                     per line -- put the form on one line, or ~
                                     wrap it in PROGN\")~%"))
                     (t
                      (write-line line connection)
                      (force-output connection)
                      (let ((answer (read-line connection nil nil)))
                        (unless (answer-ok-p answer) (setf ok nil))
                        (format stream "~&~a~%"
                                (if answer
                                    (restore-newlines answer)
                                    "(:error \"no answer\")")))))))
            (ignore-errors (close connection))
            (ignore-errors (sb-bsd-sockets:socket-close socket)))))
    ;; A reader that went away is not a connection failure (#335): saying so
    ;; would write another message to the closed stream.  Return NIL and let
    ;; the caller's own broken-pipe guard decide the exit status.
    (#+sbcl sb-int:broken-pipe () nil)
    (error (condition)
      (format stream "~&could not reach LatticeWM at ~a:~%  ~a~%~%~
                      Is it running?  The socket is named after WAYLAND_DISPLAY,~%~
                      which is ~s in this shell.~%"
              path condition (or (uiop:getenv "WAYLAND_DISPLAY") "unset"))
      nil)))

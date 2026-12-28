;;;; tests/test-ipc.lisp --- one form in, one line out, from a socket with no compositor.
;;;;
;;;; THE CONTROL SOCKET HAD NO UNIT TEST.  The reason is the shape of the
;;;; file: it answers a form on a thread that is not the window manager's, so
;;;; every check wants a second thread, and the fixtures in this suite
;;;; construct state rather than run it.  So the one surface the program
;;;; advertises on — "scripting it needs nothing installed that running it did
;;;; not already need" — had exactly the coverage its fixtures allowed, which
;;;; was none.
;;;;
;;;; WHAT IS HERE IS THE HALF THAT NEEDS NO COMPOSITOR, which is most of the
;;;; interesting part.  #85 is not a Wayland bug; it is a *thread* bug.  A form
;;;; that never returned answered the terminal and then kept running, so the
;;;; next form queued behind it and the socket echoed its own timeout message
;;;; forever.  That is answerable with a thread and a flag, and it is answered
;;;; below: evaluate a form that loops, assert that the answer arrives, that it
;;;; names the right failure, and that the socket still works afterwards.
;;;;
;;;; THE REST NEEDS A REAL COMPOSITOR: tools/integration.lisp drives the
;;;; actual daemon, and its control-socket section now checks the same two
;;;; facts against the real event loop — that the answer arrives and that the
;;;; next form runs.  These checks are the ones that fail first.

(in-package #:latticewm/tests)
(in-suite ipc)

;;; ------------------------------------------------------------------ fixtures

(defvar *ipc-mark* nil
  "Set by a form under test, so a check can see that the form *ran*.

A form is read and evaluated in LATTICEWM/USER, so the form names this symbol
by its package-qualified name rather than by a bare `*ipc-mark*' — the latter
would intern a second, unrelated special in the user package and the check
would read a variable nothing wrote.")

(defun marking-form (&optional (body ""))
  "BODY, then a marker, then a form that never returns.

The whole point of the fixture: a form that has demonstrably started and
demonstrably never finished is the subject of #85."
  ;; ONE FORM, because the protocol is one form per line and READ-FROM-STRING
  ;; reads exactly the first — a fixture that sent two would silently test
  ;; only the marker.
  (format nil "(progn (setq latticewm/tests::*ipc-mark* :started) ~a (loop))" body))

(defun newline-count (string)
  "How many newlines STRING contains.  A one-line answer contains none."
  (count #\Newline string))

(defmacro with-fake-wm-thread ((&key (drain t)) &body body)
  "Run BODY with *WM-THREAD* bound to a thread that is not the caller's.

DRAIN runs the real queue drain, so a form queued by CALL-IN-WM-THREAD-SYNC is
executed on a *different* thread than the one waiting for it — the production
path, and the only one #85 lives on.  DRAIN NIL is a window manager that is
wedged somewhere else and never gets to the queue at all.

Restored on the way out, and the thread is terminated rather than left for the
process to reap, because a leaked fake window manager would be a real one for
every later suite in the run."
  (let ((thread (gensym "FAKE-WM-")))
    `(let* ((,thread (bt:make-thread
                      (lambda ()
                        ,(if drain
                             '(loop (ignore-errors (r::drain-wm-queue)) (sleep 0.01))
                             '(loop (sleep 0.05))))
                      :name "latticewm-test-fake-wm"))
            (r::*wm-thread* ,thread))
       (unwind-protect (progn ,@body)
         (ignore-errors (bt:destroy-thread ,thread))
         (setf r::*wm-thread* nil)))))

;;; ------------------------------------------------------- the plain answers

(test a-form-answers-in-one-line
  "One form in, one line out — including when the value prints with newlines."
  (is (string= "(:ok 3)" (r::evaluate-for-ipc "(+ 1 2)")))
  (is (= 0 (newline-count
            (r::evaluate-for-ipc
             "(format nil \"first~%second~%third\")")))))

(test an-unreadable-form-is-an-error-not-a-hang
  "A READ failure answers.  A control socket whose answer to a bad question is
silence is a socket nobody can debug, which is what this file says of itself."
  (let ((answer (r::evaluate-for-ipc "(+ 1 2")))
    (is (stringp answer))
    (is (plusp (length answer)))
    (is (= 0 (newline-count answer)))
    (is (search "(:error" answer))))

(test a-signalling-form-is-an-error-in-one-line
  "A condition that reports as a paragraph is still one line, because ONE-LINE
is applied to the whole answer after it is printed rather than to pieces."
  (let ((answer (r::evaluate-for-ipc
                 "(error \"first line~%second line~%third line\")")))
    (is (search "(:error" answer))
    (is (search "second line" answer))
    (is (= 0 (newline-count answer)))))

;;; ------------------------------------------- #100: one form, or a refusal

(test more-than-one-form-on-a-line-is-an-error
  "THE REGRESSION TEST FOR #100.  READ-FROM-STRING reads exactly one form and
says nothing about the rest, so a single `--eval' argument holding two
evaluated the first, printed `(:ok 8)' and exited 0 — success reported for work
that never happened.  Reported rather than evaluated as a batch: a batch needs
one answer and one deadline per form, which is a second protocol.

The first form does not run either, because the answer is about the line and
`nothing was run' has to be true of it."
  (let ((*ipc-mark* nil))
    (let ((answer (r::evaluate-for-ipc
                   "(setq latticewm/tests::*ipc-mark* :first) ~
                    (setq latticewm/tests::*ipc-mark* :second)")))
      (is (search "(:error" answer))
      (is (search "one form per line" answer))
      (is (null *ipc-mark*)
          "not even the first form runs: the client was told nothing did"))))

(test whitespace-and-a-trailing-comment-are-not-a-second-form
  "The check reads what is *left* after the form, so the things that are not
forms have to stay not-forms — otherwise every line with a comment at the end
becomes an error, which is the kind of over-correction that makes a diagnosis
untrustworthy."
  (is (string= "(:ok 3)" (r::evaluate-for-ipc "  (+ 1 2)  ")))
  (is (string= "(:ok 3)" (r::evaluate-for-ipc "(+ 1 2) ; three")))
  (is (string= "(:ok 6)"
               (r::evaluate-for-ipc "(progn (+ 1 2) (+ 3 0) 6)"))))

;;; ---------------------------------------- #85: the form that never returns

(test a-form-that-never-returns-is-answered-and-named
  "The form that loops gets an answer, and the answer says *which* failure it
is.  Before the fix it said `the window manager did not answer', which is a
statement about the thread; the thread was fine, the form was the problem, and
the form was still running."
  (let ((r::*ipc-timeout-seconds* 1)
        (*ipc-mark* nil))
    (let ((answer (r::evaluate-for-ipc (marking-form))))
      (is (eq :started *ipc-mark*)
          "the form must have started before it can be abandoned")
      (is (stringp answer))
      (is (= 0 (newline-count answer)))
      (is (search "abandoned" answer))
      (is (not (search "did not answer" answer))))))

(test a-form-that-never-returns-leaves-the-socket-usable
  "THE REGRESSION TEST FOR #85.  Before the fix the abandoned thunk kept
running in the window manager thread — which is the event loop — so every form
after it queued behind a loop that never ended.  One `latticewm --eval (loop)'
turned the control surface into a permanent echo of its own timeout message,
with no recovery short of ending the session.

So the answer is not `a form times out'.  The answer is `a form times out *and
the next form is answered normally*'."
  (let ((r::*ipc-timeout-seconds* 1)
        (*ipc-mark* nil))
    (is (search "abandoned" (r::evaluate-for-ipc (marking-form))))
    (is (eq :started *ipc-mark*))
    (is (string= "(:ok 3)" (r::evaluate-for-ipc "(+ 1 2)")))
    (is (string= "(:ok 3)" (r::evaluate-for-ipc "(+ 1 2)")))))

(test a-form-that-finishes-in-time-is-not-abandoned
  "The budget is the form's, not the caller's patience.  A deadline that fired
at forms which merely waited would fail here."
  (let ((r::*ipc-timeout-seconds* 1))
    (is (string= "(:ok :SLOW-BUT-FINE)"
                 (r::evaluate-for-ipc "(progn (sleep 0.25) :slow-but-fine)")))
    (is (string= "(:ok :FAST)" (r::evaluate-for-ipc ":fast")))))

(test the-same-two-checks-on-a-second-thread
  "The same two facts on the production path: a caller that is not the window
manager thread, a form queued onto one, and the deadline applied there.  The
inline path above runs the form where the caller already is, which is what
happens when a form evaluated over the socket calls back into this — not what
`latticewm --eval' does."
  (with-fake-wm-thread ()
    (let ((r::*ipc-timeout-seconds* 1))
      ;; The global, not a binding: the form runs on the fake window manager
      ;; thread, which does not share this thread's dynamic bindings — and that
      ;; is the point of the fixture rather than an inconvenience of it.
      (setf *ipc-mark* nil)
      (is (search "abandoned" (r::evaluate-for-ipc (marking-form))))
      (is (eq :started *ipc-mark*))
      (is (string= "(:ok 3)" (r::evaluate-for-ipc "(+ 1 2)"))))))

;;; ----------------------------------- the other failure, and why it is distinct

(test a-wedged-thread-is-not-blamed-on-the-form
  ":TIMEOUT and :ABANDONED must never collapse into one message.  They are
different failures with different recoveries: raising a deadline fixes the
second and does nothing for the first.  A test that only checked `the caller
got an answer' would pass on a fix that told a user to raise a deadline while
the whole session was wedged — which is worse than the bug."
  (with-fake-wm-thread (:drain nil)
    (let ((r::*ipc-timeout-seconds* 1))
      (let ((answer (r::evaluate-for-ipc "(+ 1 2)")))
        (is (search "did not answer" answer))
        (is (not (search "abandoned" answer)))))))

(defun run-queued-thunks ()
  "Everything CALL-IN-WM-THREAD has queued, run here and now.

The body of DRAIN-WM-QUEUE without its tail, so a check can make a wedged
thread come back at a moment of its choosing rather than the fixture's.  The
queue is emptied first, because that is the order the real drain uses: the
window manager thread takes everything under the lock and runs it outside."
  (let ((thunks (bt:with-lock-held (r::*wm-thread-lock*)
                  (prog1 (nreverse r::*wm-thread-queue*)
                    (setf r::*wm-thread-queue* '())))))
    (dolist (thunk thunks) (funcall thunk))
    thunks))

(test in-wm-waits-for-the-window-manager-and-returns-its-value
  "IN-WM used to queue the form and return T at once, so a SWANK use could read
state while the form was still running and never saw its result or its error
(#37).  It now runs synchronously through the same deadline path as the control
socket and signals failures to the caller."
  (with-fake-wm-thread ()
    (is (eq r::*wm-thread* (r:in-wm sb-thread:*current-thread*))
        "the body ran on the window manager thread")
    (is (= 3 (r:in-wm (+ 1 2)))
        "and the caller got the value")
    (signals error (r:in-wm (error "boom")))))

(test an-off-thread-request-manage-leaves-the-decision-for-the-wm-thread
  "REQUEST-MANAGE read MANAGE-REQUEST-WANTED-P before checking the thread, so
an off-thread caller could observe server state the window manager thread was
changing and could skip queueing based on that racy read (#38).  The whole
decision now runs on the window manager thread."
  (with-fake-wm-thread (:drain nil)
    (let ((r:*server* (make-instance 'r::server))
          (r::*wm-thread-queue* '())
          (p:*log-level* nil))
      (setf (r::server-manager r:*server*) :not-a-proxy
            (r::server-manage-requested r:*server*) t)
      (r:request-manage)
      (is (= 1 (length r::*wm-thread-queue*))
          "queued without reading the debounce flag off-thread")
      ;; Run the queued decision as the window manager thread would: there is
      ;; no send because the flag says one is already outstanding.
      (let ((r::*wm-thread* nil))
        (run-queued-thunks))
      (is (eql t (r::server-manage-requested r:*server*))
          "and the queued check made no request"))))

(test the-control-socket-is-private-and-binding-touches-no-process-umask
  "The socket must be mode 0600 from the instant it exists, without changing
the process-wide umask around bind (#40).  A wrapper on socket-bind records the
umask in force while bind runs, which a process-wide change cannot hide."
  (let* ((directory (fresh-temporary-directory "lw-ipc-mode"))
         (path (merge-pathnames "control.sock" directory))
         (r::*ipc-socket* path)
         (r::*ipc-connections* 0)
         (original (symbol-function 'sb-bsd-sockets:socket-bind))
         (seen-umask nil)
         (old-umask (sb-posix:umask #o022)))
    (unwind-protect
         (progn
           (setf (symbol-function 'sb-bsd-sockets:socket-bind)
                 (lambda (&rest arguments)
                   (let ((current (sb-posix:umask #o022)))
                     (sb-posix:umask current)
                     (setf seen-umask current))
                   (apply original arguments)))
           (is (r::start-ipc-server) "the control socket opens")
           (is (= #o600
                  (logand #o777
                          (sb-posix:stat-mode (sb-posix:stat (namestring path)))))
               "the socket node is 0600")
           (is (= #o022 seen-umask)
               "bind ran under the caller's umask, not a process-wide private one: ~o"
               seen-umask)
           (is (= #o022 (let ((current (sb-posix:umask #o022)))
                          (sb-posix:umask current)
                          current))
               "and the process umask was not changed"))
      (setf (symbol-function 'sb-bsd-sockets:socket-bind) original)
      (ignore-errors (r::stop-ipc-server))
      (ignore-errors (sb-posix:umask old-umask))
      (ignore-errors (uiop:delete-directory-tree directory :validate t
                                                 :if-does-not-exist :ignore)))))

(test a-form-that-starts-late-is-abandoned-not-reported-as-never-run
  "THE REGRESSION TEST FOR #28.  The caller's wait for a thread that has not
reached the queue is shorter than the form's own budget, so a form that starts
just before the caller's patience expires used to be answered `did not answer,
not run' while RUN-WITH-DEADLINE was still running it with a fresh budget.  A
form that has started must be waited for until its own deadline reports it
abandoned, never mislabelled as withdrawn."
  (setf *ipc-mark* nil)
  (let* ((thread (bt:make-thread
                  (lambda ()
                    ;; Let the caller's start-patience expire after 2s while
                    ;; this thread reaches the queue at 1.5s: the form starts
                    ;; before the cutoff and its own 1s budget ends at 2.5s.
                    (sleep 1.5)
                    (r::drain-wm-queue))
                  :name "latticewm-test-delayed-wm"))
         (r::*wm-thread* thread)
         (r::*ipc-timeout-seconds* 1))
    (unwind-protect
         (let ((answer
                 (r::evaluate-for-ipc
                  "(progn (setq latticewm/tests::*ipc-mark* :started) (sleep 2) :finished)")))
           (is (eq :started *ipc-mark*)
               "the form really did start before the caller's cutoff")
           (is (search "abandoned" answer))
           (is (not (search "did not answer" answer))
               "it is not reported as a thread that never reached the form"))
      (ignore-errors (bt:join-thread thread)))))

(test a-form-that-never-started-is-withdrawn-not-run-later
  "THE REGRESSION TEST FOR #99.  `:TIMEOUT' is a statement that the form did
not run, and it has to stay true.  Before the fix the thunk was still on the
queue when the waiter gave up, so a wedged thread that recovered minutes later
would run a `kill-window', `save-state' or `run-command' the client had been
told did not happen — with the terminal back at a prompt and nobody listening.

The answer now says so in words as well as in behaviour: a mutating form that
silently runs later is the worst kind of bug this surface can have, because it
is indistinguishable from the window manager acting on its own."
  (with-fake-wm-thread (:drain nil)
    (let ((r::*ipc-timeout-seconds* 1)
          (*ipc-mark* nil))
      (let ((answer (r::evaluate-for-ipc
                     "(setq latticewm/tests::*ipc-mark* :ran)")))
        (is (search "did not answer" answer))
        (is (search "not run" answer)
            "the answer says the form did not run, not just that the thread is slow")
        (is (null *ipc-mark*))
        ;; The thread comes free and reaches the queue.  What is waiting there
        ;; must do nothing at all: the client was told it would not run.
        (run-queued-thunks)
        (is (null *ipc-mark*)
            "the form the client was told did not run does not run")
        (is (search "did not answer"
                    (r::evaluate-for-ipc "(setq latticewm/tests::*ipc-mark* :ran)")))
        (run-queued-thunks)
        (is (null *ipc-mark*))))))

;;; ----------------------------- what an abandoned form leaves behind, pushed

(test an-abandoned-form-still-pushes-what-it-had-already-done
  "A half-finished form is a world the screen has not been told about.  The
thunk's UNWIND-PROTECT runs AFTER-COMMAND on the way out, so the emitter is
asked whether the tree still fits even though the form never reached the place
it would have pushed from.  Without that cleanup the tree and the screen
disagree until something else happens to dirty them.

Observed through the undo ring rather than the emitter, because the emitter
needs a compositor: NOTE-LAYOUT-SETTLED records a step when the tree changed,
and this form changes it and then hangs."
  (let ((r::*ipc-timeout-seconds* 1)
        (r::*undo-depth* 10)
        (r::*undo-coalesce-seconds* 0))
    (let ((r::*world* (c:make-world)))
      ;; A structural change rather than a label: NODE-SIGNATURE is the thing
      ;; that decides whether a settle is a step, and it records the tree, not
      ;; every slot on every node.
      (flet ((split-string ()
               "(setf (c:child-at (c:world-root *world*) 0)
                      (c:make-split :horizontal
                                    (list (c:make-leaf) (c:make-leaf))))"))
        ;; The first settle of the session records a baseline and no step.
        (is (search "(:ok" (r::evaluate-for-ipc (split-string))))
        (is (= 0 (length (r:undo-ring))))
        ;; A second change is a step.  A leaf's identity and its window are in
        ;; NODE-SIGNATURE, so filling the second pane is a structural change —
        ;; and, unlike flipping a split's axis, one the signature can see (#98).
        (is (search "(:ok" (r::evaluate-for-ipc
                            "(setf (c:child-at (c:world-root *world*) 0)
                                   (c:make-leaf (make-instance 'c:window
                                                               :app-id \"second\")))")))
        (is (= 1 (length (r:undo-ring))))
        ;; And a change followed by a hang is a step too, because the push on
        ;; the way out of the deadline runs.
        (let ((answer
                (r::evaluate-for-ipc
                 "(progn (setf (c:child-at (c:world-root *world*) 0)
                               (c:make-leaf (make-instance 'c:window
                                                           :app-id \"third\")))
                         (loop))")))
          (is (search "abandoned" answer))
          (is (search "only part" answer)
              "the answer warns that the interruption may have left a partial change")
          (is (search "undo" answer)
              "and points at undo for the layout change that was left behind"))
        (is (= 2 (length (r:undo-ring)))
            "the interrupted structural change still became an undo step")
        (r:undo)
        (is (equal "second"
                   (c:window-app-id
                    (c:leaf-window (c:child-at (c:world-root r::*world*) 0))))
            "and undo restores the state before the abandoned form")))))

;;; --------------------------------- #93: the number of clients is bounded

(defun connect-to-ipc (path)
  "A connected client socket and its stream, made the way IPC-EVALUATE does."
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (sb-bsd-sockets:socket-connect socket (namestring path))
    (values socket
            (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                                      :element-type 'character
                                                      :external-format :utf-8))))

(test a-flood-of-clients-is-refused-rather-than-accepted
  "THE REGRESSION TEST FOR #93.  Every connection is a thread and two file
descriptors and there was no bound: a shell loop around `latticewm --eval', or
a client that died and left its socket open, grew both until the session could
not place a window.  The limit is on *live* connections, because that is what
the thread and the descriptors last as long as.

A refusal is an answer and not a silent close: a client that gets EOF cannot
tell the window manager being full from the window manager being gone, and
`latticewm --eval' turns the answer into the exit status a script reads."
  (let* ((path (merge-pathnames (format nil "latticewm-test-~d.sock"
                                        (sb-posix:getpid))
                                (uiop:temporary-directory)))
         (r::*ipc-socket* path))
    ;; THE GLOBAL, not a binding: the accept thread and every connection thread
    ;; read and write this, and a binding here would count in this thread only.
    (setf r::*ipc-connections* 0)
    (is (r::start-ipc-server) "the control socket opens at ~a" path)
    (let ((thread r::*ipc-thread*)
          (clients '()))
      (unwind-protect
           (progn
             ;; The threads land asynchronously, so the cap is read once every
             ;; client has actually been accepted rather than assumed.
             (dotimes (i r::+ipc-max-connections+)
               (push (multiple-value-list (connect-to-ipc path)) clients))
             (is (wait-until (lambda ()
                               (= r::+ipc-max-connections+ r::*ipc-connections*))
                             :timeout 10)
                 "the cap many clients are all being served")
             (multiple-value-bind (socket stream) (connect-to-ipc path)
               (unwind-protect
                    (let ((answer (read-line stream nil nil)))
                      (is (stringp answer)
                          "the one over the cap gets an answer, not a silent close")
                      (is (and answer (search "refused" answer))
                          "and the answer says it was refused: ~s" answer))
                 (ignore-errors (close stream))
                 (ignore-errors (sb-bsd-sockets:socket-close socket))))
             (is (= r::+ipc-max-connections+ r::*ipc-connections*)
                 "a refused client does not take a slot"))
        ;; The client half is what holds a slot, so closing it is what frees
        ;; one — the check is that the count comes back down on its own.
        (dolist (client clients)
          (destructuring-bind (socket stream) client
            (ignore-errors (close stream))
            (ignore-errors (sb-bsd-sockets:socket-close socket))))
        (r::stop-ipc-server)
        (is (wait-until (lambda () (zerop r::*ipc-connections*)) :timeout 10)
            "every slot is given back when the clients go away")
        (when thread
          (is (wait-until (lambda () (not (bt:thread-alive-p thread))) :timeout 5)
              "and the accepting thread ends without being destroyed"))
        (is (not (probe-file path)) "and the socket file is gone")))))

;;; ------------------------------------- #?: a multi-line --eval is refused

(test a-multiline-eval-form-is-refused-before-anything-is-sent
  "THE REGRESSION TEST FOR the multi-line --eval family.

IPC-EVALUATE writes each form with WRITE-LINE, so one --eval containing a
newline became several protocol lines.  The server answered the first (an
incomplete form) with an error while the inner complete line still ran, and
with more than one --eval every later reply belonged to the wrong form.  A form
the one-line protocol cannot carry must be refused before it is written, with
the run failing and no part of it evaluated."
  (let* ((path (merge-pathnames (format nil "latticewm-test-~d.sock"
                                        (sb-posix:getpid))
                                (uiop:temporary-directory)))
         (r::*ipc-socket* path))
    ;; The global, not a binding: the form runs on the connection thread,
    ;; which does not share this thread's dynamic bindings.
    (setf *ipc-mark* nil)
    (setf r::*ipc-connections* 0)
    (is (r::start-ipc-server) "the control socket opens at ~a" path)
    (unwind-protect
         (progn
           ;; The form the issue names: three wire lines, the middle one a
           ;; complete SETF that used to mutate the session.
           (let ((output (make-string-output-stream)))
             (let ((status (r::ipc-evaluate
                            (list (format nil "(progn~%  (setq latticewm/tests::*ipc-mark* 99)~%) "))
                            :path path :stream output)))
               (is (null status) "a refused form makes the run fail")
               (is (null *ipc-mark*)
                   "no line of the refused form was sent or evaluated")
               (let ((text (get-output-stream-string output)))
                 (is (search "newline" text))
                 (is (search "PROGN" text)))))
           ;; The connection is still usable and a one-line form after the
           ;; refused one runs and gets its own reply, not a shifted one.
           (let ((output (make-string-output-stream)))
             (let ((status (r::ipc-evaluate
                            (list (format nil "(progn~%  (setq latticewm/tests::*ipc-mark* 99)~%)")
                                  "(setq latticewm/tests::*ipc-mark* :after)")
                            :path path :stream output)))
               (is (null status) "the run with the refused form is not a success")
               (is (eq :after *ipc-mark*)
                   "only the one-line form ran")
               (is (search "(:ok :AFTER)" (get-output-stream-string output))
                   "the one-line form's own reply arrived, unshifted"))))
      (ignore-errors (r::stop-ipc-server))
      (ignore-errors (delete-file path))
      (setf *ipc-mark* nil))))

(test a-live-control-socket-is-not-unlinked-by-a-second-start
  "#293: a second instance used to unlink the running session's control socket
before finding out that river refuses it as window manager.  A live listener
must be left alone; a stale socket may still be removed."
  (let* ((path (merge-pathnames (format nil "latticewm-test-~d-live.sock"
                                        (sb-posix:getpid))
                                (uiop:temporary-directory)))
         (r::*ipc-socket* path))
    (setf r::*ipc-connections* 0)
    (is (r::start-ipc-server) "the first control socket opens at ~a" path)
    (unwind-protect
         (progn
           (let ((listener r::*ipc-listener*)
                 (thread r::*ipc-thread*))
             (is (null (r::start-ipc-server))
                 "a second start refuses a path that already has a listener")
             (is (eq listener r::*ipc-listener*)
                 "and does not take over the first server's state")
             (is (eq thread r::*ipc-thread*))
             (is (probe-file path) "the live socket path is still there"))
           ;; And the original session still answers on it.
           (multiple-value-bind (socket stream) (connect-to-ipc path)
             (unwind-protect
                  (progn
                    (write-line "(+ 1 2)" stream)
                    (force-output stream)
                    (let ((answer (read-line stream nil nil)))
                      (is (stringp answer) "the live listener answered")
                      (is (search "(:ok 3)" answer))))
               (ignore-errors (close stream))
               (ignore-errors (sb-bsd-sockets:socket-close socket)))))
      (ignore-errors (r::stop-ipc-server))
      (ignore-errors (delete-file path)))))

(test an-accept-error-on-the-live-listener-does-not-kill-the-control-socket
  "#338: any accept error used to return out of IPC-ACCEPT-LOOP silently, leaving
*IPC-LISTENER* published and the listening socket open while nobody accepted on
it.  A client connected into the backlog and hung for ever in READ-LINE.  An
unexpected error is logged and the loop keeps accepting; only the shutdown that
unpublishes the listener ends it."
  (let* ((path (merge-pathnames (format nil "latticewm-test-~d-accept.sock"
                                        (sb-posix:getpid))
                                (uiop:temporary-directory)))
         (r::*ipc-socket* path)
         (original (symbol-function 'sb-bsd-sockets:socket-accept))
         (calls 0))
    (setf r::*ipc-connections* 0)
    (unwind-protect
         (progn
           ;; The first accept signals an unexpected error (the shape of EMFILE
           ;; at the descriptor limit); every later accept is the real one.
           (setf (symbol-function 'sb-bsd-sockets:socket-accept)
                 (lambda (socket)
                   (if (= 1 (incf calls))
                       (error "simulated accept failure")
                       (funcall original socket))))
           (is (r::start-ipc-server) "the control socket opens at ~a" path)
           (is (wait-until (lambda () (>= calls 1)) :timeout 5)
               "the first accept failed while the listener is live")
           (let ((thread r::*ipc-thread*))
             (is (wait-until (lambda () (and (bt:thread-alive-p thread)
                                             (>= calls 2)))
                             :timeout 5)
                 "the accept loop kept going after the unexpected error")
             (multiple-value-bind (socket stream) (connect-to-ipc path)
               (unwind-protect
                    (progn
                      (write-line "(+ 1 2)" stream)
                      (force-output stream)
                      (let ((answer
                              (handler-case
                                  (sb-ext:with-timeout 5
                                    (read-line stream nil nil))
                                (sb-ext:timeout () :timed-out))))
                        (is (stringp answer)
                            "the client gets an answer rather than hanging: ~s"
                            answer)
                        (is (and (stringp answer) (search "(:ok 3)" answer)))))
                 (ignore-errors (close stream))
                 (ignore-errors (sb-bsd-sockets:socket-close socket))))))
      (setf (symbol-function 'sb-bsd-sockets:socket-accept) original)
      (ignore-errors (r::stop-ipc-server))
      (ignore-errors (delete-file path)))))

(test a-failed-control-socket-start-leaves-nothing-behind
  "#342: START-IPC-SERVER's contract is never signals, but a failure after BIND
-- a listen error or a thread-creation error -- returned NIL with the freshly
bound socket node still there, and on the thread path with *IPC-LISTENER* left
published and no thread serving it.  A failed start must leave neither a socket
node nor a live listener behind."
  (let* ((directory (fresh-temporary-directory "lw-ipc-fail"))
         (path (merge-pathnames "control.sock" directory))
         (r::*ipc-socket* path))
    (setf r::*ipc-connections* 0)
    (unwind-protect
         (progn
           ;; The listen fails after the socket has been bound into place.
           (let ((original (symbol-function 'sb-bsd-sockets:socket-listen)))
             (unwind-protect
                  (progn
                    (setf (symbol-function 'sb-bsd-sockets:socket-listen)
                          (lambda (socket backlog)
                            (declare (ignore socket backlog))
                            (error "simulated listen failure")))
                    (let ((r::*ipc-listener* nil)
                          (r::*ipc-path* nil)
                          (r::*ipc-thread* nil)
                          (p:*log-level* nil))
                      (is (null (r::start-ipc-server))
                          "a listen failure makes START-IPC-SERVER return NIL")
                      (is (null r::*ipc-listener*))
                      (is (null r::*ipc-path*))
                      (is (not (probe-file path))
                          "and leaves no bound socket node behind")))
               (setf (symbol-function 'sb-bsd-sockets:socket-listen) original)))
           ;; The thread cannot be created after listen succeeded.
           (let ((original (symbol-function 'bt:make-thread)))
             (unwind-protect
                  (progn
                    (setf (symbol-function 'bt:make-thread)
                          (lambda (&rest arguments)
                            (declare (ignore arguments))
                            (error "simulated thread creation failure")))
                    (let ((r::*ipc-listener* nil)
                          (r::*ipc-path* nil)
                          (r::*ipc-thread* nil)
                          (p:*log-level* nil))
                      (is (null (r::start-ipc-server))
                          "a thread failure makes START-IPC-SERVER return NIL")
                      (is (null r::*ipc-listener*)
                          "and publishes no listener")
                      (is (null r::*ipc-path*))
                      (is (null r::*ipc-thread*))
                      (is (not (probe-file path))
                          "and unlinks the path it had bound")))
               (setf (symbol-function 'bt:make-thread) original))))
      (ignore-errors (r::stop-ipc-server))
      (ignore-errors (delete-file path))
      (ignore-errors (uiop:delete-directory-tree directory :validate t
                                                  :if-does-not-exist :ignore)))))

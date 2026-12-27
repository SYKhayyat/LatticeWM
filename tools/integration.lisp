;;;; tools/integration.lisp --- Drive a real compositor.
;;;;
;;;; THIS IS THE TEST THAT CHANGES THE CATEGORY OF BUG THE PROJECT CAN FIND.
;;;;
;;;; The unit suite is fourteen hundred checks and every one of them
;;;; *constructs* state.  The codebase says so about itself, in
;;;; src/runtime/server.lisp, explaining how a handler for an event that does
;;;; not exist survived for the life of the project:
;;;;
;;;;     The tests pass because they construct state rather than receive it.
;;;;
;;;; That one sentence explains a startup path that reached the debugger, a
;;;; float drawn with the wrong border, a second monitor that was never on, a
;;;; dimension re-proposed on every keystroke and a layout saved only at a
;;;; clean exit.  Every one of them lives in code that can only be exercised by
;;;; assembling globals — so every one was tested, if at all, against an
;;;; arrangement somebody chose rather than one river produced.
;;;;
;;;; So: run river with its headless backend, connect to it as the ordinary
;;;; Wayland client this program is, open windows, drive the real commands, and
;;;; assert on what comes back.  No screen, no graphics card, no second
;;;; machine.
;;;;
;;;; WHY THIS FILE IS SHAPED THE WAY IT IS, which is the second thing it is for.
;;;;
;;;; It used to be one 250-line LET, and it stopped growing at eighteen checks
;;;; against the eight and a half thousand lines of src/runtime/ they were meant
;;;; to cover — because adding the nineteenth meant finding the right nesting
;;;; depth inside somebody else's binding form, and because a single error
;;;; anywhere in it abandoned every check after it.  A harness whose marginal
;;;; check is expensive gets exactly as many checks as its first sitting.
;;;;
;;;; So the marginal check is now cheap and the marginal *section* is nearly
;;;; free.  A section is a name and a body; it catches its own errors, so one
;;;; broken section costs one section; the fixtures — a compositor, a window
;;;; manager, a client, a settled round trip — are functions rather than scope.
;;;; And the file is read in a package that USEs the real ones, so a check is
;;;; written in the vocabulary the program is written in rather than through
;;;; READ-FROM-STRING.
;;;;
;;;; WHAT IT COVERS, and the rule for what belongs here.  If a fact can be
;;;; established by constructing state, it belongs in tests/ where it is
;;;; cheaper.  What belongs here is everything that is only true if a
;;;; compositor agreed: the sequence discipline, the wl_shm path, binding
;;;; objects river actually made, the placements river actually accepted, and
;;;; the difference between "the model changed" and "the screen changed".
;;;;
;;;;   make integration
;;;;   make check                 the same thing, with skips made fatal
;;;;
;;;; Absent river it says so and exits 0, because a machine without a
;;;; compositor is a legitimate place to run the unit suite.  Set
;;;; LATTICEWM_REQUIRE_INTEGRATION=1 — which `make check' does — to make a
;;;; missing dependency a failure instead.  There are two kinds of thing this
;;;; run can decline to check and they are not the same kind, so they are
;;;; counted separately: a *missing dependency* is a tool that should have been
;;;; installed, and it is fatal under that variable; a *structural skip* is
;;;; something a headless backend cannot have — libinput devices, a physical
;;;; scaled display — and it is reported every run and never fatal, because
;;;; making it fatal would only teach people to unset the variable.

(require :asdf)
(require :sb-posix)
(require :sb-bsd-sockets)

(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "latticewm")
  ;; THE OTHER HALF OF THE LAYER-SHELL CONVERSATION.  A panel is a Wayland
  ;; client, so driving the exclusive-zone path from here needs a client that
  ;; is not the window manager: a second display connection, a wl_surface with
  ;; a layer role and an exclusive zone on it.  tools/latticewm-layer-shell-client.asd
  ;; is that client, and it is a system of its own because it is a test
  ;; fixture and not part of the program.
  (asdf:load-system "latticewm-layer-shell-client"))

;;; Read in the program's own vocabulary.  LOAD processes a file form by form,
;;; so the packages this one names exist by the time the reader reaches it.
;;; The alternative — and what this file used to do — is READ-FROM-STRING at
;;; every call site, which costs a quoted string per symbol and gives the
;;; compiler nothing to check.
(defpackage #:latticewm/integration
  (:use #:cl #:latticewm/core #:latticewm/policy #:latticewm/runtime)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime)
                    (#:w #:latticewm/wire)
                    (#:lc #:latticewm/layer-shell-client)))

(in-package #:latticewm/integration)

;;; ================================================================ the harness

(defvar *checks* 0)
(defvar *failures* '() "Failed check descriptions, newest first.")
(defvar *missing* '() "Dependencies that were not installed.  Fatal under strict.")
(defvar *skipped* '() "Things a headless backend cannot have.  Never fatal.")
(defvar *uncovered* '() "Interesting paths this run could not exercise -- a
coverage gap, distinct from a capability a headless backend simply lacks.  Fatal
under strict, because the whole point of the harness comment below is that a
green run which skipped the only question left is worse than a red one.")
(defvar *older-river* '()
  "Things the river under test is too old to do.  Never fatal.

A THIRD CATEGORY, AND IT HAD TO BE ITS OWN.  Since this project stopped
demanding one exact river and started accepting a range, `did not happen' has
three causes and they are not interchangeable: the harness is headless, a
dependency is absent, or the compositor predates the feature.  Folding the
third into the first would report a version gap as a property of the backend,
which sends whoever reads it looking for hardware.  This is the only one of
the three that a person can fix by upgrading, so it says so separately.")
(defvar *sections* '() "(TITLE . CHECK-COUNT), newest first.")
(defvar *section* "start-up" "The section a check belongs to.")

(defvar *logged-warnings* '()
  "Every :WARN or :ERROR line the session logged, newest first.

Captured by encapsulating LOGMSG rather than by reading a log file, because the
harness runs with *LOG-FILE* NIL.  A request refused by the sequence discipline
is logged at :WARN and dropped, which is the only trace it leaves (#155).")

(defvar *logged-warnings-lock* (sb-thread:make-mutex :name "logged-warnings"))

(defun note-integration-warning (logmsg level format &rest arguments)
  (when (member level '(:warn :error))
    (sb-thread:with-mutex (*logged-warnings-lock*)
      (push (apply #'format nil format arguments) *logged-warnings*)))
  (apply logmsg level format arguments))

(unless (sb-int:encapsulated-p 'p:logmsg 'integration-warnings)
  (sb-int:encapsulate 'p:logmsg 'integration-warnings
                      #'note-integration-warning))

(defun logged-warnings ()
  "Every warning the session logged, oldest first."
  (sb-thread:with-mutex (*logged-warnings-lock*)
    (reverse *logged-warnings*)))

(defvar *wm-under-test* nil
  "The thread START is running on.")

(defvar *wm-end* nil
  "Why the thread running START finished, or NIL while it is still going.

START RETURNS FOR TWO REASONS AND ONE OF THEM IS A CRASH.  The harness used to
run it inside IGNORE-ERRORS, which threw away both the condition and the fact
that it had happened: a run that died in the protocol layer looked, from every
later section, like a window manager that answered NIL to questions about its
own server -- thirty-five failures apiece reading like separate bugs (#148).
Capturing it costs one variable and turns all of them into one sentence.")

(defvar *wm-gone* nil
  "True once a section has found the session gone and said so.")

(defvar *session-expected-to-end* nil
  "True once a section has ended the session on purpose.

THE SECTIONS AFTER `shutting down' RUN WITHOUT A WINDOW MANAGER THREAD, and that
is not a fallback: with no thread owning the compositor socket, IN-WM-THREAD-P
is true for whoever is asking, so a queued thunk runs where it stands.  Those
sections are therefore not evidence that the session survived -- which is why
*SESSION-END* has to say *why* it ended, and not merely that it did.")

(defun wm-running-p ()
  "Is the window manager thread still running?

THE THREAD, NOT THE SERVER OBJECT, for the reason the shutdown check spells out:
START's UNWIND-PROTECT sets *SERVER* to NIL after the loop, so a slot read off a
server that has just been cleared is a type error rather than an answer.  The
thread finishing is the one fact that is monotonic."
  (and *wm-under-test* (sb-thread:thread-alive-p *wm-under-test*)))

(defun wm-ended-unexpectedly-p ()
  "Did the session end without anybody in this file asking it to?

START returning normally is how a QUIT ends a session; a condition out of START
is a crash, and so is a session the compositor disconnected.  The three are told
apart by *SESSION-END*, which the runtime records and which, unlike anything on
the server object, outlives the teardown that clears it."
  (and *wm-under-test*
       (not (wm-running-p))
       (not *session-expected-to-end*)))

(defun strict-p ()
  "Is a missing dependency a failure rather than a skip?

An unset variable and an empty one mean the same thing, and so do `0', `no' and
`false' — because this is set from a Makefile, where the difference between
unset and empty is a source of exactly the confusion a test harness must not
have."
  (let ((value (sb-posix:getenv "LATTICEWM_REQUIRE_INTEGRATION")))
    (and value
         (not (member value '("" "0" "no" "false" "off") :test #'string-equal)))))

(defun check (ok format &rest arguments)
  "Record one assertion.  Returns OK, so a check can guard what follows it."
  (incf *checks*)
  (let ((entry (assoc *section* *sections* :test #'equal)))
    (when entry (incf (cdr entry))))
  (if ok
      (format t "  ok    ~?~%" format arguments)
      (progn (push (format nil "[~a] ~?" *section* format arguments) *failures*)
             (format t "  FAIL  ~?~%" format arguments)))
  (force-output)
  ok)

(defun note-wm-gone ()
  "Say once that the session is over, and stop pretending each later check can run.

ONE SENTENCE, NOT THIRTY-FIVE NON-ANSWERS.  A session that ends in the middle of
the run leaves every later section asking a server that is no longer there, and
`SERVER-SEATS was called with NIL' is what that looks like from each of them --
which is why the first report of this read as thirty-five separate bugs (#148)."
  (unless *wm-gone*
    (setf *wm-gone* t)
    (check nil "the session ended here (~a), so the sections after it did not ~
                run"
           ;; A CONDITION OUT OF START FIRST, because that is the crash itself;
           ;; otherwise the runtime's own record of the end, which is how a
           ;; compositor that closed the connection is told apart from a QUIT
           ;; that produced the same `START returned'.
           (cond ((and *wm-end* (not (eq *wm-end* :returned))) *wm-end*)
                 (*session-end*)
                 (*wm-end*)
                 (t :unknown)))))

(defun skip (format &rest arguments)
  "Note something a headless backend cannot have.  Reported, never fatal."
  (let ((text (format nil "~?" format arguments)))
    (push (format nil "[~a] ~a" *section* text) *skipped*)
    (format t "  skip  ~a~%" text)
    (force-output)
    nil))

(defun uncovered (format &rest arguments)
  "Note an interesting path this run could not exercise.  Fatal under strict.

Distinct from SKIP: SKIP is `this backend cannot have a seat/hardware', which
is never a fault; UNCOVERED is `the assertion that was the point of this section
did not get to run', which under LATTICEWM_REQUIRE_INTEGRATION is a run that
went green having tested nothing -- exactly the state the report guards against."
  (let ((text (format nil "~?" format arguments)))
    (push (format nil "[~a] ~a" *section* text) *uncovered*)
    (format t "  ~:[gap ~;UNCOV~]  ~a~%" (strict-p) text)
    (force-output)
    nil))

(defun too-old (format &rest arguments)
  "Note something this river is too old to do.  Reported, never fatal.

Never fatal even under LATTICEWM_REQUIRE_INTEGRATION, unlike a missing
dependency: a river inside the supported range that lacks a feature added
later in that range is the configuration this project deliberately accepts.
Failing here would be the version equality that was removed, put back in the
test suite."
  (let ((text (format nil "~?" format arguments)))
    (push (format nil "[~a] ~a" *section* text) *older-river*)
    (format t "  old   ~a~%" text)
    (force-output)
    nil))

(defun missing (format &rest arguments)
  "Note a dependency that should have been installed.  Fatal under strict."
  (let ((text (format nil "~?" format arguments)))
    (push (format nil "[~a] ~a" *section* text) *missing*)
    (format t "  ~:[skip~;MISS~]  ~a~%" (strict-p) text)
    (force-output)
    nil))

(defun run-section (title thunk)
  "Run one section, and do not let it take the rest of the run with it.

A section that signals is a *failed* section rather than an absent one, and the
sections after it still run.  The old shape had neither property: an error
anywhere unwound the whole driver, and what you got was a backtrace and no
information about the twelve checks that never happened."
  (let ((*section* title))
    (push (cons title 0) *sections*)
    (format t "~&~%---- ~a~%" title)
    (force-output)
    ;; A SECTION THAT CANNOT RUN IS NOT THIRTY FAILED CHECKS.  Everything after
    ;; the session ends would be a question about a server that is no longer
    ;; there, and the answer is always the same one, which was already given
    ;; (#148).  Checked here as well as in WM, because a section that asks the
    ;; model directly would never go through WM to find out.
    (when (wm-ended-unexpectedly-p)
      (note-wm-gone))
    (when *wm-gone*
      (format t "  ----  not run: the window manager stopped above~%")
      (force-output)
      (return-from run-section nil))
    (handler-case (funcall thunk)
      (error (condition)
        (check nil "the section itself signalled: ~a" condition)))))

(defmacro section (title &body body)
  `(run-section ,title (lambda () ,@body)))

(defun poll-until (predicate seconds &optional (step 0.02))
  "Poll PREDICATE until it answers or SECONDS elapse.  Returns its answer.

AN ERROR IN THE PREDICATE IS NOT AN ANSWER OF NO, and this used to treat the
two as the same thing.  Tolerating an error is right — half the predicates here
read state that is being built while they read it, and a transient type error
on the way to the answer is normal.  Swallowing it *silently* is not: a
predicate that is simply wrong then behaves exactly like a condition that never
became true, and what the report says is `waited ten seconds and it did not
happen'.

That cost a day.  The suite's last check asked whether QUIT had ended the
session by reading (SERVER-RUNNING *SERVER*) — and START sets *SERVER* to NIL
on its way out, so on every run where the shutdown got there first the
predicate signalled a type error for ten seconds and the suite reported that
the window manager had *not* exited.  The check failed precisely when the
shutdown was quickest.  Two runs in seven, and a whole section of FINDINGS.org
written about a window manager that always quit.

So the last condition is kept and printed when the wait times out having never
once answered.  One line, on the run where it happens, saying what the
predicate said instead of an answer."
  (let ((deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second)))
        (failure nil))
    (loop
      (multiple-value-bind (answer condition)
          (handler-case (values (funcall predicate) nil)
            (error (condition) (values nil condition)))
        (when condition (setf failure condition))
        (when answer (return answer)))
      (when (> (get-internal-real-time) deadline)
        (when failure
          (format t "  ....  the predicate never answered; it signalled: ~a~%"
                  failure)
          (force-output))
        (return nil))
      (sleep step))))

(defun find-program (&rest names)
  "The first of NAMES that is on PATH or named by an environment variable."
  (loop for name in names
        thereis (or (let ((from-env (sb-posix:getenv (string-upcase name))))
                      (when (and from-env (probe-file from-env))
                        ;; shell.nix exports RIVER as a *store path*, not a
                        ;; binary, so look inside it before believing it.
                        (or (probe-file (merge-pathnames
                                         (format nil "bin/~a" name)
                                         (uiop:ensure-directory-pathname from-env)))
                            (and (not (uiop:directory-pathname-p from-env))
                                 from-env))))
                    (ignore-errors
                     (let ((found (uiop:run-program (list "sh" "-c"
                                                          (format nil "command -v ~a" name))
                                                    :output '(:string :stripped t)
                                                    :ignore-error-status t)))
                       (when (plusp (length found)) (probe-file found)))))))

;;; ================================================================ the fixture

(defvar *river* nil)
(defvar *display* nil)
(defvar *runtime-dir* nil)
(defvar *display-file* nil
  "Where river's init command writes the display name it ended up with.")
(defvar *clients* '() "Launched client processes, for the teardown.")
(defvar *scratch* nil "A directory of our own, for state files and sockets.")

(defun start-river ()
  "Start river on a headless backend, and return its process.

WLR_BACKENDS=headless is what makes this possible without a screen: wlroots
creates a virtual output and never touches DRM or libinput.  The output it
makes is why the geometry checks can assert on a size this program did not
invent.

*THE DISPLAY NAME COMES BACK FROM RIVER, IT IS NOT GIVEN TO IT.*  Setting
WAYLAND_DISPLAY in a compositor's environment says nothing about the socket it
will create: wlroots calls wl_display_add_socket_auto and takes the first free
wayland-N.  So river's init command — the one thing guaranteed to run inside
the session with the right environment — writes the name out, and we read it.
Assuming the name instead is a test that fails on any machine where something
else already holds wayland-1, which is every developer's machine."
  (let ((program (find-program "river")))
    (unless program
      (return-from start-river nil))
    (setf *runtime-dir* (or (sb-posix:getenv "XDG_RUNTIME_DIR") "/tmp")
          *display-file* (format nil "/tmp/latticewm-integration-~d.display"
                                 (sb-posix:getpid)))
    (ignore-errors (delete-file *display-file*))
    (format t "~&river: ~a~%" program)
    (uiop:launch-program
     (list (namestring program)
           "-log-level" "error"
           ;; THE ONLY THING THAT ACTUALLY TURNS XWAYLAND OFF.  This used to be
           ;; an XWAYLAND=0 in the environment below, with a comment saying
           ;; nothing here needs Xwayland -- true, and read by nobody: neither
           ;; river nor wlroots consults that variable.  So Xwayland started on
           ;; every run, and the second it was supposed to save was spent
           ;; anyway, silently, because a started Xwayland looks like a working
           ;; one from out here.
           ;;
           ;; It stops being silent on a machine where /tmp/.X11-unix is not a
           ;; real directory -- WSL makes it a symlink into /mnt/wslg, and
           ;; wlroots refuses a symlink.  There river exits XwaylandCreateFailed
           ;; before it ever creates its Wayland socket, and this whole suite
           ;; reports that river would not start, which is not what happened.
           ;;
           ;; No test below opens an X client, so this costs nothing.
           "-no-xwayland"
           ;; River runs one command as its init.  Ours reports the socket and
           ;; then does nothing: the window manager connects from *this*
           ;; process, so that the test can hold the world and ask it questions.
           "-c" (format nil "sh -c 'printf %s \"$WAYLAND_DISPLAY\" > ~a'"
                        *display-file*))
     :environment (list "WLR_BACKENDS=headless"
                        "WLR_LIBINPUT_NO_DEVICES=1"
                        "WLR_RENDERER=pixman"
                        (format nil "XDG_RUNTIME_DIR=~a" *runtime-dir*)
                        (format nil "HOME=~a" (or (sb-posix:getenv "HOME") "/tmp"))
                        (format nil "PATH=~a" (or (sb-posix:getenv "PATH") "/usr/bin")))
     :output nil :error-output nil)))

(defun read-display-name ()
  "The WAYLAND_DISPLAY river settled on, once its init has written it."
  (and *display-file*
       (probe-file *display-file*)
       (let ((name (with-open-file (in *display-file*)
                     (read-line in nil ""))))
         (and (plusp (length name)) name))))

(defun socket-path ()
  (format nil "~a/~a" *runtime-dir* *display*))


;;; ====================================================== what gets emitted
;;;
;;; THE RUNTIME HALF OF THE REQUEST CENSUS.  tests/test-wire-census.lisp proves,
;;; from the source, that every wrapper names a request the pinned protocol
;;; declares.  That is a proof about the VOCABULARY; it says nothing about what a
;;; session actually sends.  Gate 22 says every send goes through a wrapper, so
;;; recording the wrappers as they are called closes the loop: emitted ⊆ aliased ⊆
;;; declared, with each link measured rather than assumed.
;;;
;;; A SPY ON THE SYMBOL FUNCTION, not a method: the wrappers are DEFUNs, so there
;;; is no generic to specialise.  Replacing the fdefinition is enough because
;;; every call site is compiled as a full call to that cell -- which is asserted
;;; rather than hoped for by the `nothing was recorded' check in the section that
;;; reads this.

(defvar *emitted* '()
  "Wrapper names the session has called, newest first, with repeats.")

(defvar *emission-spy* '()
  "The wrappers already spied on, so a second session does not wrap twice.")

(defun read-alias-targets ()
  "Every (ALIAS-NAME . INTERFACE.REQUEST) the wrapper table defines.

Read from the source rather than asked of the image: an alias's own name says
nothing about which interface it belongs to, and the target symbol is the only
place that is written down."
  (let ((found '()))
    (with-open-file (in (merge-pathnames "src/wire/wrappers.lisp"
                                         (uiop:ensure-directory-pathname
                                          cl-user::*root*)))
      (let ((*package* (find-package :keyword)))
        (loop for form = (let ((*read-eval* nil))
                           (handler-case (read in nil :eof)
                             (error () :eof)))
              until (eq form :eof)
              do (labels ((walk (node)
                            (cond
                              ((and (consp node)
                                    (symbolp (first node))
                                    (string-equal (symbol-name (first node))
                                                  "ALIAS"))
                               (let ((name (second node))
                                     (target (third node)))
                                 (when (and (symbolp name)
                                            (symbolp target)
                                            (position #\. (symbol-name target)))
                                   (push (cons (symbol-name name)
                                               (symbol-name target))
                                         found))))
                              ((consp node) (walk (first node)) (walk (rest node))))))
                   (walk form)))))
    (nreverse found)))

(defun spy-on-wire ()
  "Record every wrapper the runtime calls, from now on."
  (dolist (pair (read-alias-targets))
    (let* ((symbol (find-symbol (car pair) (find-package :latticewm/wire))))
      (when (and symbol (fboundp symbol) (not (member symbol *emission-spy*)))
        (let ((name (car pair))
              (original (symbol-function symbol)))
          (setf (symbol-function symbol)
                (lambda (&rest arguments)
                  (push name *emitted*)
                  (apply original arguments)))
          (push symbol *emission-spy*)))))
  (length *emission-spy*))

(defun start-window-manager ()
  "Run START on a thread, against the headless river.

On a thread because START owns the event loop and does not return until the
session ends, which is exactly the behaviour under test — a driver that called
the pieces by hand would be constructing state again."
  (sb-posix:setenv "WAYLAND_DISPLAY" *display* 1)
  (sb-posix:setenv "XDG_RUNTIME_DIR" *runtime-dir* 1)
  ;; A state directory of our own, so a developer's real session is neither
  ;; read nor written by the test.
  (setf *scratch* (format nil "/tmp/latticewm-integration-~d/" (sb-posix:getpid)))
  (ensure-directories-exist *scratch*)
  (sb-posix:setenv "XDG_STATE_HOME" *scratch* 1)
  (setf *log-level* :warn
        *log-file* nil
        *ipc-socket* nil)
  ;; Before the session thread sends anything: the wrappers are replaced in the
  ;; symbol-function cells the runtime's compiled calls read.
  (spy-on-wire)
  (setf *wm-end* nil
        *wm-gone* nil
        *session-expected-to-end* nil
        *wm-under-test*
        (sb-thread:make-thread
         (lambda ()
           ;; :returned is a session that ended the way QUIT ends one; a
           ;; condition is a session that ended because something broke.
           (setf *wm-end* (handler-case
                              (progn (start :swank-port nil :config nil
                                            :restore nil)
                                     :returned)
                            (error (condition) condition))))
         :name "latticewm-under-test")))

(defun client-environment ()
  (list (format nil "WAYLAND_DISPLAY=~a" *display*)
        (format nil "XDG_RUNTIME_DIR=~a" *runtime-dir*)
        (format nil "HOME=~a" (or (sb-posix:getenv "HOME") "/tmp"))
        (format nil "PATH=~a" (or (sb-posix:getenv "PATH") "/usr/bin"))))

(defun client-command (program app-id)
  "How to ask PROGRAM for one window called APP-ID that then sits still.

A terminal running the user's shell is a terminal that exits when the shell
does, which on a machine with no $SHELL and no tty is immediately — so the
window appears, the checks start, and it vanishes underneath them.  Giving it a
command to run instead makes the window's lifetime ours."
  (let ((name (pathname-name program))
        (idle (list "sh" "-c" "exec sleep 3600")))
    (cond
      ((string= name "foot") (list* "--app-id" app-id idle))
      ((string= name "alacritty") (list* "--class" app-id "-e" idle))
      ((string= name "kitty") (list* "--class" app-id idle))
      ((string= name "xterm") (list* "-class" app-id "-e" idle))
      ;; Only terminals whose spelling for both is known are searched for, so
      ;; there is no fallback here that could hand a stranger a command line it
      ;; would refuse.
      (t idle))))

(defvar *client-program* nil)

(defun launch-client (app-id)
  "Start a client that will open one window, and return its process."
  (let ((program (or *client-program*
                     (setf *client-program*
                           (find-program "foot" "alacritty" "kitty" "xterm")))))
    (when program
      (let ((process (uiop:launch-program
                      (cons (namestring program) (client-command program app-id))
                      :environment (client-environment)
                      :output nil :error-output nil)))
        (push process *clients*)
        process))))

(defun window-named (app-id &optional (seconds 20))
  "Wait for the window APP-ID opened, and return it."
  (poll-until (lambda ()
                (find app-id (all-windows) :key #'c:window-app-id :test #'equal))
              seconds))

(defun client-pid (window)
  "The pid of WINDOW's client, from river's UNRELIABLE_PID, or NIL.

Exact for the clients this harness starts -- each of them owns the connection
its window arrived on -- and NIL when river did not say (it reports -1 for
unknown)."
  (let ((pid (ignore-errors (c:prop window :pid))))
    (and (integerp pid) (plusp pid) pid)))

;; WM is defined under "driving the program" below; declared here so this
;; earlier caller compiles without an undefined-function warning.
(declaim (ftype (function (t &key (:timeout t)) *) wm))

(defun close-all-windows (&key (grace 2) (patience 10))
  "Close every window, without depending on the client to obey.

A close request each first, the way a person does it: CLOSE-WINDOW-LATER
queues them and the next manage sequence drains the queue.  Whether the WINDOW
then goes is the CLIENT's decision, and the protocol says so in as many words:
river's description of `close' reads \"The window may ignore this request or
only close after some delay\".  Waiting for the windows to disappear is
therefore a race against another program -- and it was the one `make
sequences' lost on a loaded runner: a foot that had not answered its close
request within reset-session's fifteen seconds aborted a whole nightly run with
`1 window would not close'.

The windows here are the harness's own clients (a foot that `spawn' or
LAUNCH-CLIENT started), so river's unreliable_pid names the process exactly.
A window still here after GRACE seconds has its client terminated: TERM first,
so a slow reader can still leave cleanly, then KILL for a process that will
never act on it (a stopped one).  The same loop catches a client whose window
shows up late.  What is waited on after that is only the window manager
forgetting the window, which is ours and takes one manage sequence.

TERM AND KILL ARE THE INTEGER SIGNALS, SB-POSIX:SIGTERM AND SB-POSIX:SIGKILL.
This first named them as the keywords :SIGTERM and :SIGKILL, which SB-POSIX:KILL
does not take: every call signalled a type error, IGNORE-ERRORS swallowed it,
and no client was ever terminated -- so the reset waited out its whole patience
and the nightly still stopped with `1 window would not close'.  The compiler
said so as well (a WARNING on each call, derived (MEMBER :SIGKILL) against
(SIGNED-BYTE 32)) and it was read as noise beside the two undefined functions
below; they, at least, are only out of order in this file.

Returns how many clients were terminated."
  (wm (lambda ()
        (dolist (window (copy-list (all-windows)))
          (close-window-later window))))
  (let ((terminated 0))
    (unless (poll-until (lambda () (zerop (length (all-windows)))) grace)
      (let ((deadline (+ (get-internal-real-time)
                         (* patience internal-time-units-per-second)))
            (asked (make-hash-table :test #'eq))   ; window -> when TERM went
            (killed (make-hash-table :test #'eq)))
        (loop
          for windows = (all-windows)
          for now = (get-internal-real-time)
          while (and windows (< now deadline))
          do (dolist (window windows)
               (let ((pid (client-pid window))
                     (since (gethash window asked)))
                 (when pid
                   (cond
                     ((null since)
                      (ignore-errors (sb-posix:kill pid sb-posix:sigterm))
                      (incf terminated)
                      (setf (gethash window asked) now))
                     ((and (not (gethash window killed))
                           (> (- now since)
                              (* grace internal-time-units-per-second)))
                      (ignore-errors (sb-posix:kill pid sb-posix:sigkill))
                      (setf (gethash window killed) t))))))
             (sleep 0.05))))
    (unless (poll-until (lambda () (zerop (length (all-windows)))) patience)
      (error "~d window~:p would not close" (length (all-windows))))
    terminated))

;;; -------------------------------------------------- reaching a later system
;;;
;;; THE LATTICE IS NOT LOADED IN THIS IMAGE UNTIL ONE SECTION LOADS IT, and it
;;; must not be.  Every section before that one is the *core* against a real
;;; compositor, and an extension that registers eighteen commands and twenty-eight
;;; methods before they run would have them asking their questions of a
;;; different program.  That is gate 4's ruling about a clean image, applied to
;;; the one place where it is a *sequence* rather than a separate process.
;;;
;;; Which means the names cannot be read yet: LOAD reads this whole file before
;;; running any of it, and LATTICE:ENABLE is not a readable symbol until the
;;; section has already loaded the system.  So the section resolves them when it
;;; calls them, which is the same thing tools/gates.lisp does for the same
;;; reason.

(defun late-call (name &rest arguments)
  "Call the function named by the string NAME, resolved now rather than at read
time."
  (apply (read-from-string name) arguments))

(defun late-value (name)
  "The value of the special variable named by the string NAME."
  (symbol-value (read-from-string name)))

(defun (setf late-value) (value name)
  (setf (symbol-value (read-from-string name)) value))

;;; ------------------------------------------------------- driving the program
;;;
;;; Every command below runs the way a command run from a REPL runs: queued onto
;;; the window manager thread, outside any protocol sequence, with the emitter
;;; reconciling afterwards.  That is deliberate.  It is the harder of the two
;;; paths — a command invoked from a key binding is already inside a manage
;;; sequence and can send whatever it likes — and it is the path the sequence
;;; discipline exists for.

(defun wm (thunk &key (timeout 10))
  "Run THUNK on the window manager thread and wait for its value.

Returns (values RESULT STATUS), STATUS being :OK, :ERROR, :ABANDONED or
:TIMEOUT.  The last two are distinct: :TIMEOUT is the thread never reaching
THUNK, :ABANDONED is THUNK outrunning TIMEOUT and being interrupted, which
leaves the thread free."
  (cond
    ((wm-running-p) (call-in-wm-thread-sync thunk :timeout timeout))
    ;; AFTER A PLANNED SHUTDOWN the thunk still runs, in the caller's thread:
    ;; with no window manager thread, IN-WM-THREAD-P is true for anybody, and
    ;; three sections depend on that.
    ((not (wm-ended-unexpectedly-p))
     (call-in-wm-thread-sync thunk :timeout timeout))
    ;; NOT A QUEUE AND A TEN-SECOND WAIT: a session that is gone will never
    ;; answer, so asking it thirty-five times costs six minutes and reports
    ;; thirty-five of the same non-answer (#148).
    (t (note-wm-gone)
       (values nil :dead))))

(defvar *relayouts* 0
  "How many times the emitter has finished a relayout.  See SETTLE.")

(defun note-relayout () (incf *relayouts*))

;;; ============================================================ the hook ledger
;;;
;;; FOURTEEN OF THE SEVENTEEN HOOKS HAD NEVER BEEN ATTACHED TO BY ANYTHING, so
;;; nothing had ever executed the two things a hook's contract actually is: the
;;; arguments its functions receive and the moment they receive them.  Both
;;; were guesses, and three were wrong -- including :STARTUP, which ran before
;;; the compositor connection existed while its docstring said it ran after.
;;;
;;; A recorder goes on every declared hook before the window manager starts,
;;; and stays there for the whole run.  The rest of this file then does what it
;;; was already doing -- opening windows, moving focus, switching workspaces,
;;; restoring a layout, quitting -- and the ledger section at the end asks what
;;; came out.  The marginal cost of covering a new hook is one row in a table,
;;; which is the same bargain the section shape made for checks.
;;;
;;; RECORDING RATHER THAN ASSERTING AT THE POINT OF FIRE, because a hook
;;; function runs on the window manager's thread inside a manage sequence, and
;;; a failed CHECK there would be a test harness signalling into the program
;;; under test.  RUN-HOOKS would guard it and the failure would vanish.

(defvar *hook-log* '()
  "(NAME . ARGUMENTS) for every hook that fired, most recent first.")

(defvar *hook-log-lock* (sb-thread:make-mutex :name "hook-log"))

(defun record-hook (name arguments)
  ;; Locked because these fire on the window manager's thread and are read
  ;; from the driver's.  A hook whose whole purpose is to be cheap should not
  ;; be the thing that makes a run flaky.
  (sb-thread:with-mutex (*hook-log-lock*)
    (push (cons name arguments) *hook-log*))
  nil)

(defparameter +cannot-fire-headless+
  '(:input-added :input-removed :keyboard-layout-changed :output-removed
    ;; :POINTER-RELEASED was missing here and the suite said so (#16's
    ;; integration run, which was the first one after #29 added the hook).  It
    ;; fires from a river pointer *binding* coming up, and a binding only comes
    ;; up if a button went down -- which needs a pointer device, and river runs
    ;; here with WLR_LIBINPUT_NO_DEVICES=1.  :POINTER-MOVED is not in this
    ;; position and does not need to be: pointer_position arrives from the
    ;; compositor with no device involved, so it fires every run.
    :pointer-released)
  "Hooks a headless backend structurally cannot produce.

Named one by one rather than counted.  river runs here with
WLR_LIBINPUT_NO_DEVICES=1, so no input device is ever announced and no xkb
layout ever toggles, and a virtual output cannot be unplugged.  Every one of
these is watched in tools/hardware-check.lisp instead, which is the only thing
in the project that runs on a machine.

:POINTER-OP is deliberately not here.  It looks like it belongs — an
interactive drag needs a pointer — but the floating section drives START- and
END-POINTER-OP directly, so it fires every run, and listing it would have been
an excuse for coverage that already existed.

A hook that is *not* on this list and did not fire is a failure, which is what
makes the list the interesting part of the check rather than an excuse in it.
A hook a river is too old to fire is excused separately — this list is about
the backend, and HOOKS-THIS-RIVER-CANNOT-FIRE is about the compositor.")

(defparameter +capture-sessions-since+ 5
  "The river_window_management_v1 version that introduced capture_sessions.

FIVE, AND THE XML SAYS SO: both `river_window_v1.capture_sessions' and
`river_output_v1.capture_sessions' carry since=\"5\", and they are the whole of
what version 5 added — it introduced no requests at all.

So a river offering 4 is not broken and is not misconfigured.  It is inside
the supported range, doing exactly what version 4 says, and the events simply
do not exist there.  Before the range existed this number could not have
mattered, because the only river that would start was the one the XML came
from.  Now it is the first place the range is visible from inside a test.")

(defvar *bound-wm-version* nil
  "The river_window_manager_v1 version this run bound at.

RECORDED WHEN IT IS TRUE, NOT READ WHEN IT IS WANTED.  *SERVER* is NIL after
the shutdown section, and the two sections that report on hooks run after it —
so asking the connection for its version there gets NIL, and a predicate built
on `(and *server* ...)' answers `too old' for every river alive or dead.  That
is the failure mode where an excuse written for river 0.4.5 silently excuses
river 0.5 as well, and the excused hook is one nothing ever drove.")

(defun river-speaks-capture-sessions-p ()
  "Can the river we bound to send capture_sessions at all?

Reads the *bound* version rather than what river advertised: binding is
clamped to the vendored ceiling, so what river knows and what it may send us
are different numbers, and only the second one decides whether an event can
arrive."
  (and *bound-wm-version*
       (>= *bound-wm-version* +capture-sessions-since+)))

(defun hooks-this-river-cannot-fire ()
  "Declared hooks the running river is too old to drive.

Computed rather than listed, because the answer depends on the compositor in
front of us instead of on this file."
  (unless (river-speaks-capture-sessions-p)
    '(:capture-changed)))

(defun hooks-this-river-has-no-protocol-for ()
  "Declared hooks that need a protocol this river does not speak at all.

Not a version gap but an *absence*: river_touch_gestures_v1 arrived in river
0.5.0 and is a separate global, so a compositor either offers it or does not.
Asked of the running connection rather than listed, so the excuse stops
applying the moment the river in front of us has the global."
  (unless (and r:*server* (r:server-touch-gestures r:*server*))
    '(:gesture-start :gesture-end :gesture-motion :gesture-scale
      :gesture-fingers)))

(defun watch-every-hook ()
  "Put a recorder on every declared hook.  Returns how many were attached.

By interned symbol rather than by closure, for the reason ADD-HOOK's docstring
gives: the list holds what it is given, and a fresh closure per call would
accumulate rather than replace."
  (let ((count 0))
    (dolist (row (all-hooks) count)
      (let* ((name (first row))
             (symbol (intern (format nil "WATCH~a" name) '#:latticewm/integration)))
        (unless (fboundp symbol)
          (setf (symbol-function symbol)
                (lambda (&rest arguments) (record-hook name arguments))))
        (add-hook name symbol)
        (incf count)))))

(defun fired (name)
  "Every argument list NAME was run with, oldest first."
  (sb-thread:with-mutex (*hook-log-lock*)
    (loop for (fired . arguments) in (reverse *hook-log*)
          when (eq fired name) collect arguments)))

;;; TWO HOOKS ARE ASSERTED ON WHAT THEY SAW RATHER THAN ON WHAT THEY WERE
;;; HANDED, because both bugs are about *when* and an object read afterwards
;;; has moved on.  An output's name and size arrive in events of their own, so
;;; a check that reads them at the end of the run cannot tell "the hook waited
;;; for them" from "they turned up later anyway" -- which is precisely the
;;; difference this commit is about.

(defvar *startup-saw* nil "The session, as :STARTUP found it.")

(defun note-startup-context ()
  (setf *startup-saw*
        (list :server (and *server* t)
              :manager (and *server* (server-manager *server*) t)
              :outputs (length (world-outputs *world*)))))

(defvar *outputs-as-announced* '()
  "(NAME WIDTH HEIGHT SCALE SIZE-REPORTED POSITION-REPORTED) for each
output, read inside :OUTPUT-ADDED.")

(defun note-output-added (output)
  (let ((rect (output-rect output)))
    (push (list (output-name output) (rect-w rect) (rect-h rect)
                (output-scale output)
                (and (c:prop output :dimensions-known) t)
                (and (c:prop output :position-known) t))
          *outputs-as-announced*)))

(defun settle (&key (seconds 10))
  "Ask for a manage sequence and wait for the relayout it causes.

COUNTED THROUGH THE :LAYOUT-CHANGED HOOK, which RELAYOUT runs as its last act.
Watching a piece of state instead is a race dressed as an assertion: the first
version of this compared the identity of :LAST-PLACEMENTS, which works right up
until a layout legitimately produces none — an empty pane on an empty
workspace — and then waits ten seconds for a change that already happened.  A
counter incremented by the program itself cannot have that problem, and it
exercises the hook mechanism on the way past."
  (let ((before *relayouts*))
    (mark-dirty)
    (poll-until (lambda () (> *relayouts* before)) seconds)))

(defun open-window (app-id)
  "Launch a client and wait for its window to be announced and placed."
  (when (launch-client app-id)
    (let ((window (window-named app-id)))
      (when window
        (poll-until (lambda () (c:leaf-holding (c:world-root *world*) window)) 10)
        (settle))
      window)))

(defun create-seat (name)
  "Ask river for a seat called NAME, and return the runtime SEAT once it arrives.

THE ONLY WAY TO HAVE A SECOND SEAT HERE, and it is the real path rather than a
stub: no headless backend has a second keyboard, but river's input manager
creates seats by name at runtime — which is also how a remote-desktop client
gets its own — and the window manager learns about it through the ordinary
manage sequence, exactly as it would on real hardware.

NIL means river offered no input manager, which is a compositor older than this
feature rather than anything the window manager did wrong."
  (let ((manager (and *server* (r::server-input-manager *server*)))
        (before (and *server* (copy-list (r::server-seats *server*)))))
    (when manager
      ;; ON THE WINDOW MANAGER'S THREAD, LIKE EVERY OTHER REQUEST HERE.  The
      ;; socket's outgoing buffer belongs to whatever is flushing it, and this
      ;; thread is not that -- sent from here it raced the emitter's own
      ;; flushes and the wire layer's bounds assertion fired inside whichever
      ;; request lost, roughly one run in three.  WM is the one door.
      (wm (lambda () (w::river-input-manager-v1.create-seat manager name)))
      (poll-until (lambda ()
                    (find-if (lambda (seat) (not (member seat before)))
                             (r::server-seats *server*)))
                  10))))

(defun destroy-seat (name)
  "Destroy the seat called NAME, and say whether it went away."
  (let ((manager (and *server* (r::server-input-manager *server*)))
        (before (and *server* (length (r::server-seats *server*)))))
    (when manager
      (wm (lambda () (w::river-input-manager-v1.destroy-seat manager name)))
      (poll-until (lambda () (< (length (r::server-seats *server*)) before)) 10))))

(defun verb (name &rest arguments)
  "Run the command NAME with ARGUMENTS, then wait for the screen to catch up.

Returns (values COMMAND-RESULT SETTLED-P)."
  (multiple-value-bind (result status)
      (wm (lambda () (apply #'run-command name arguments)))
    (values result (and (eq status :ok) (settle)) status)))

(defun stand-on (window)
  "Put the cursor on WINDOW's pane, and say whether it got there.

Used wherever a section needs to be *on* a particular window rather than on
whatever the workspace's own DESCEND-TO-LEAF chose.  The sections above leave
empty panes lying about, which is correct behaviour and makes `the focused
pane' a different thing from run to run — so a check that means `send this
window' has to say so."
  (wm (lambda ()
        (let ((leaf (c:leaf-holding (c:world-root *world*) window)))
          (when leaf
            (jump-cursor (current-policy) *world*
                         (c:node-path-to (c:world-root *world*) leaf))))))
  (settle)
  (eq window (current-window)))

(defun placement-of (window)
  "WINDOW's placement in the last layout, as (NODE PATH RECT VISIBLE)."
  (find window (c:prop *world* :last-placements)
        :key (lambda (placement)
               (let ((node (first placement)))
                 (and (typep node 'c:leaf) (c:leaf-window node))))))

(defun rect-of (window)
  (third (placement-of window)))

(defun disjoint-p (a b)
  "Do A and B fail to overlap?  C:RECT-INTERSECT answers NIL for that case."
  (let ((overlap (and a b (c:rect-intersect a b))))
    (or (null overlap) (c:rect-empty-p overlap))))

(defun tree-window-count ()
  "How many windows are in the tree anywhere, on every workspace."
  (length (c:node-windows (c:world-root *world*))))

(defun on-screen-count ()
  "How many windows the last layout actually put on a screen.

Not TREE-WINDOW-COUNT: the root holds every workspace, so counting it answers
`how many windows exist' when the question is `how many are here'."
  (count-if (lambda (placement)
              (destructuring-bind (node path rect visible) placement
                (declare (ignore path rect))
                (and visible (typep node 'c:leaf) (c:leaf-window node))))
            (c:prop *world* :last-placements)))

(defun layout-shape ()
  "The tree's arrangement, in a form that survives a COPY-NODE.

NOT C:NODE-SIGNATURE, which is what the undo ring compares — that includes
NODE-ID, and a copied node deliberately gets a fresh one, so a signature can
say `this changed' about a tree that was restored perfectly.  Paths and windows
are what a person means by the arrangement, and both are copy-stable."
  (let ((root (c:world-root *world*)))
    (mapcar (lambda (path)
              (cons path (let ((node (c:resolve-path root path)))
                           (and (typep node 'c:leaf) (c:leaf-window node)))))
            (c:leaf-paths root))))

(defparameter +emitted-properties+
  '(:shown :position :borders :dimensions :clip :tiled :fullscreen
    :float-dimensions)
  "Every property the emitter diffs, so a snapshot of one window is total.")

(defun emitted-snapshot (window)
  "What the emitter believes it has already sent for WINDOW."
  (mapcar (lambda (property) (cons property (r::emitted window property)))
          +emitted-properties+))

;;; ==================================================================== the run
;;;
;;; THE NEXT FORM IS A MARKER.  tools/session.lisp (replay, sequences) evaluates
;;; this file up to it and no further, so everything above is the fixture and
;;; everything below is integration's own checks.  Keep it the first form of
;;; the run, and keep the fixture above it.

(setf *river* (start-river))

(unless *river*
  (format t "~&~%======== INTEGRATION ========~%~
             river was not found, so the compositor tests did not run.~%~%~
             This is the one test that receives state rather than~%~
             constructing it, and it is worth having: install river, or~%~
             run `nix-shell --run \"make integration\"', which pins one.~%~%")
  (sb-ext:quit :unix-status (if (strict-p) 1 0)))

(unwind-protect
     ;; A BLOCK rather than a PROGN, so that a river that never came up can stop
     ;; here instead of running eighty checks that can only say the same thing
     ;; eighty times.
     (block driving

       (section "the compositor"
         (setf *display* (poll-until #'read-display-name 20))
         (check *display* "river came up and told us its display: ~a"
                (or *display* "(nothing)"))
         (unless *display*
           (format t "~&  river did not start.  Try it by hand:~%~
                        ~4tWLR_BACKENDS=headless river -c true~%")
           (return-from driving))
         (check (poll-until (lambda () (probe-file (socket-path))) 10)
                "with a socket at ~a" (socket-path)))

       ;; BEFORE THE WINDOW MANAGER, not after.  :STARTUP fires once, from
       ;; inside START, so a recorder attached after the thread is launched is
       ;; a race that loses the one firing there will ever be.
       (add-hook :startup 'note-startup-context)
       (add-hook :output-added 'note-output-added)
       (watch-every-hook)

       (start-window-manager)
       ;; SETTLE counts relayouts through this, so it goes on before anything
       ;; asks for one.
       (add-hook :layout-changed 'note-relayout)

       ;; ------------------------------------------------------------------
       (section "the connection"
         ;; POLL FOR THE MANAGER, NOT JUST FOR THE SERVER.  *SERVER* is assigned
         ;; as soon as the object exists; the manager is bound a registry
         ;; roundtrip later.  Asserting on the manager the moment *SERVER*
         ;; appears is a race, and it lost about one run in three -- sometimes
         ;; here, sometimes on the version, sometimes not at all.  A test that
         ;; fails a third of the time for no reason is worse than no test,
         ;; because the next real failure reads as that one.
         (let* ((server (poll-until (lambda () *server*) 10))
                (manager (and server (poll-until (lambda () (server-manager server)) 10))))
           (check server "the window manager connected")
           (unless server (return-from driving))
           (check manager "river_window_manager_v1 is bound")
           ;; Between the floor and the ceiling, not equal to either.  The
           ;; river under test may be newer than the XML we vendored, and that
           ;; is now a supported configuration rather than a refusal -- so the
           ;; assertion is the range, and that we clamped to the ceiling
           ;; instead of binding whatever was on offer.
           (setf *bound-wm-version* (r::server-version server))
           (check (<= r::+window-management-floor+ *bound-wm-version*
                      r::+window-management-version+)
                  "bound at version ~d, inside v~d-v~d"
                  *bound-wm-version* r::+window-management-floor+
                  r::+window-management-version+)
           ;; The globals the rest of this file depends on.  Every one of them
           ;; is a silent feature loss rather than an error when it is missing:
           ;; no wl_shm is a window manager that cannot draw its own echo area
           ;; and says nothing about why.
           ;;
           ;; AND EVERY ONE OF THEM IS POLLED, for the reason directly above,
           ;; which was fixed for the manager and left standing for its three
           ;; neighbours.  The manager being bound orders nothing else: globals
           ;; arrive when the compositor announces them, BIND-GLOBALS binds
           ;; whatever the first roundtrip caught and the registry hook binds
           ;; the rest as they appear, and river_xkb_bindings_v1 is on the far
           ;; side of that line often enough to matter.  It cost about one run
           ;; in two on a loaded machine -- reading as "keybindings are gone",
           ;; which is a catastrophe, in a run where they were merely late.
           (check (poll-until (lambda () (server-compositor server)) 10)
                  "wl_compositor is bound")
           (check (poll-until (lambda () (server-shm server)) 10)
                  "wl_shm is bound, so we can draw our own pixels")
           (check (poll-until (lambda () (r::server-bindings server)) 10)
                  "river_xkb_bindings_v1 is bound")
           (check (poll-until (lambda () (server-seats server)) 10)
                  "and river announced a seat")))

       ;; ------------------------------------------------------------------
       (section "the outputs"
         (let ((outputs (poll-until (lambda () (all-outputs)) 10)))
           (check outputs "river announced ~d output~:p" (length outputs))
           (when outputs
             (let* ((output (first outputs))
                    (rect (c:output-rect output)))
               (check (and (plusp (c:rect-w rect)) (plusp (c:rect-h rect)))
                      "with a size we received rather than assumed: ~dx~d"
                      (c:rect-w rect) (c:rect-h rect))
               ;; OUTPUTS HAD NO NAMES because the event we listened for does
               ;; not exist -- the name arrives on the wl_output, not on the
               ;; river_output_v1 -- and everything keyed on a name silently
               ;; keyed on NIL.  Per-output workspaces and the saved state file
               ;; are both keyed on it.
               ;; Polled, because the join is deliberately race-free rather than
               ;; ordered: river_output_v1.wl_output says *which* wl_output an
               ;; output is and wl_output.name says what that one is called, and
               ;; neither is guaranteed to arrive first.
               (check (poll-until (lambda ()
                                    (let ((name (c:output-name output)))
                                      (and name (plusp (length name)) name)))
                                  10)
                      "and a name from its wl_output: ~a"
                      (or (c:output-name output) "(none)"))
               (check (and (integerp (c:output-scale output))
                           (plusp (c:output-scale output)))
                      "and a scale of ~a" (c:output-scale output))
               ;; The bug this replaces: CURRENT-OUTPUT used to look the output
               ;; up through the cursor's *window*, so an empty pane -- which is
               ;; what a fresh session is -- matched nothing and fell through to
               ;; the first output.
               (check (eq output (current-output))
                      "and CURRENT-OUTPUT finds it from an empty pane")
               (check (equal (list (cons (c:output-name output) 0))
                             (r::output-workspaces))
                      "and the output is showing a workspace the state file can name")))))

       ;; ------------------------------------------------------------------
       (section "the first sequences"
         (check (poll-until (lambda () (c:prop *world* :last-placements)) 10)
                "a manage and a render sequence completed, and the emitter ~
                 produced placements river accepted")
         (check (hash-table-p (c:prop *world* :rect-index))
                "with a rectangle index for motion and pointer hit tests")
         (check (c:world-workspaces *world*)
                "and a workspace stack exists for the outputs river announced")
         (check (settle) "and asking for another round trip completes one"))

       ;; ------------------------------------------------------------------
       ;; THE wl_shm PATH.  DESIGN called it the least-proven part of wayflan,
       ;; and it is the one thing here that cannot be checked without a
       ;; compositor at all: a buffer the compositor refuses is a buffer whose
       ;; CREATE-POOL signalled, and nothing downstream of it exists.
       (section "the shared-memory surface"
         (let* ((overlays (poll-until (lambda () (all-overlays)) 10))
                (canvas (poll-until (lambda ()
                                      (some #'r::overlay-canvas (all-overlays)))
                                    10)))
           (check overlays "an overlay surface exists")
           (check canvas "with a shared-memory buffer river accepted")
           (when canvas
             (check (= (canvas-width canvas)
                       (* (r::canvas-scale canvas) (r::canvas-logical-width canvas)))
                    "whose device width is its logical width times its scale")
             (check (plusp (canvas-height canvas))
                    "and a height of ~d device pixels" (canvas-height canvas)))
           ;; HIDPI, WHICH THE README USED TO CLAIM WAS EXERCISED BY THE TEST
           ;; SUITE AND WHICH NOTHING TOUCHED.  A scaled canvas cannot be
           ;; constructed without a wl_shm, so this is the only place the
           ;; arithmetic that makes a 2x display legible can be run at all.
           ;; The headless backend's output is 1x, so the *canvas* is made at 2x
           ;; by hand; what a real 2x monitor would add is the scale arriving
           ;; from the compositor, which is a one-line assignment either way.
           (let ((shm (server-shm *server*)))
             (cond
               ((null shm) (skip "no wl_shm, so no scaled canvas"))
               (t
                (let ((scaled (wm (lambda () (make-canvas shm 100 40 2)))))
                  (cond
                    ((null scaled) (check nil "a 2x canvas could be created"))
                    (t
                     (check (= 200 (canvas-width scaled))
                            "a 2x canvas is allocated at ~d device pixels wide for 100 logical"
                            (canvas-width scaled))
                     (check (= 80 (canvas-height scaled))
                            "and ~d device pixels tall for 40 logical" (canvas-height scaled))
                     (check (= 100 (r::canvas-logical-width scaled))
                            "and still reports 100 logical pixels wide")
                     (check (= 800 (r::canvas-stride scaled))
                            "with a stride of ~d bytes, four per device pixel"
                            (r::canvas-stride scaled))
                     ;; The drawing routines take logical coordinates.  If they
                     ;; did not multiply, this would write off the end of a row
                     ;; and the run would end in a SIGSEGV rather than a check.
                     (check (progn (canvas-fill scaled (argb 0.0 0.0 0.0 1.0))
                                   (canvas-fill scaled (argb 1.0 1.0 1.0 1.0)
                                                (c:make-rect 10 5 80 30))
                                   t)
                            "and filling a logical rectangle inside it stays inside it")
                     (check (plusp (canvas-text scaled 2 2 "HiDPI" (argb 1.0 1.0 1.0)))
                            "and text drawn at 2x advances by whole device pixels")
                     (wm (lambda () (destroy-canvas scaled)))
                     (check t "and the buffer, pool, mapping and descriptor release")))))))
           (skip "a physically scaled output: wlroots' headless backend is 1x")))

       ;; ------------------------------------------------------------------
       ;; THE ECHO AREA IS ONE SURFACE PER OUTPUT, which it was not: it used to
       ;; be one global, so on a two-monitor desktop the one piece of permanent
       ;; orientation this window manager has existed on exactly one screen and
       ;; stayed there when the cursor left.
       (section "the echo area"
         (wm (lambda () (notify "integration: ~d" 42)))
         (check (settle) "a message settles a round trip")
         (let ((echo (first (all-overlays :echo))))
           (check echo "the echo area has an overlay of its own")
           (when echo
             (check (r::overlay-canvas echo) "with pixels behind it")
             (check (overlay-visible-p echo) "and river is showing it")
             ;; THE BUFFER THE COMPOSITOR IS READING.  For the life of the
             ;; project there was one canvas per overlay, no wl_buffer.release
             ;; listener anywhere in src/, and a docstring stating the
             ;; consequence as a design property: "the compositor is looking at
             ;; the same bytes we are".  The vendored wayland.xml says the
             ;; opposite in as many words, and gate 8 could not see it because
             ;; it checks the events we handle rather than the ones we owe.
             ;;
             ;; The unit suite cannot see it either -- tests/test-overlay.lisp
             ;; asserts the bookkeeping and says so.  This is the only place in
             ;; the project where a real compositor can be asked whether the
             ;; other half happens.
             (check (<= 2 (length (r::overlay-canvases echo)))
                    "the echo area owns ~d buffers, so a redraw has somewhere ~
                     to go that river is not reading"
                    (length (r::overlay-canvases echo)))
             (let* ((shown (r::overlay-committed echo))
                    ;; EVERY COMMITTED BUFFER, in order, not just the last one.
                    ;; This used to compare the committed canvas after a
                    ;; settle with the one before, and that is a parity
                    ;; assertion in disguise: SETTLE asks for a relayout of
                    ;; its own, so a second message often draws twice -- into
                    ;; the other buffer and then back -- and two draws starting
                    ;; at A end at A, correctly, while the check read that as
                    ;; the compositor's buffer having been overwritten.  What
                    ;; the property actually says is that no commit reuses the
                    ;; buffer that is on screen, and that is what the list
                    ;; checks, per commit.
                    (commits (list shown))
                    (watcher (lambda ()
                               (let ((committed (r::overlay-committed echo)))
                                 (when (and committed
                                            (not (eq committed (first commits))))
                                   (push committed commits))))))
               (check shown "and river is showing one of them")
               (add-hook :layout-changed watcher)
               (unwind-protect
                    (progn
                      (wm (lambda () (notify "integration: ~d" 43)))
                      (check (settle) "a second message settles a round trip")
                      (check (poll-until (lambda () (> (length commits) 1)) 10)
                             "which drew into a different buffer and committed ~
                              that, rather than overwriting the one on screen")
                      (let ((ordered (reverse commits)))
                        (check (every (lambda (a b) (not (eq a b)))
                                      ordered (rest ordered))
                               "and every commit during it differed from the ~
                                buffer already on screen"))
                      (check (poll-until
                              (lambda ()
                                (let ((idle (remove (r::overlay-committed echo)
                                                    (r::overlay-canvases echo))))
                                  (and idle (notany #'r::canvas-busy idle))))
                              10)
                             "and river released the buffer it had finished ~
                              with -- the event this program owed the protocol ~
                              and did not answer"))
                 (remove-hook :layout-changed watcher)))
             ;; THE OTHER HALF OF THE SAME OMISSION.  wl_buffer.release says
             ;; when the pixels are ours again; wl_surface.frame says when
             ;; drawing is worth anything at all, and there was no frame
             ;; callback anywhere in src/ either.  Both are inbound
             ;; obligations, both were invisible to gate 8 for the same reason,
             ;; and both are only answerable by a compositor -- the unit suite
             ;; sets the slot by hand and says so.
             ;;
             ;; What is asserted is that river *answers*: a callback goes out
             ;; with the commit and comes back.  A compositor that never
             ;; replied would leave DRAW-WHEN-READY deferring every redraw for
             ;; +FRAME-PATIENCE+ and drawing a second late forever, which is
             ;; exactly the failure the bound exists to make survivable and
             ;; would otherwise be invisible.
             (wm (lambda () (notify "integration: ~d" 44)))
             (check (settle) "a third message settles")
             (check (poll-until (lambda () (null (r::overlay-frame echo))) 10)
                    "and river answered the frame callback that went with it ~
                     -- so drawing is paced by the compositor rather than by ~
                     whatever asked")
             (check (eq (current-output) (overlay-output echo))
                    "belonging to an output rather than to the program")
             (let ((rect (overlay-rect echo))
                   (screen (c:output-rect (current-output))))
               (check (= (c:rect-bottom rect) (c:rect-bottom screen))
                      "sitting on the bottom edge of it: y=~d, height ~d"
                      (c:rect-y rect) (c:rect-h rect))
               (check (= (c:rect-w rect) (c:rect-w screen))
                      "and as wide as the output"))
             ;; RESERVED SPACE.  The echo area takes a strip of the output away
             ;; from the layout through the :RESERVE-SPACE hook, and a layout
             ;; that ignored it would draw windows underneath the status line.
             (let ((outer (outer-rect (current-policy) (current-output)))
                   (screen (c:output-rect (current-output))))
               (check (< (c:rect-bottom outer) (c:rect-bottom screen))
                      "and the layout area stops above it: ~d against ~d"
                      (c:rect-bottom outer) (c:rect-bottom screen))))))

       ;; ------------------------------------------------------------------
       (section "the keyboard"
         (let ((seat (primary-seat)))
           (cond
             ((null seat) (skip "the headless backend announced no seat"))
             (t
              (let ((bound (hash-table-count (r::seat-bound-keys seat)))
                    (wanted (length (p::bindable-keys))))
                (check (= bound wanted)
                       "the keymap binds ~d key~:p and river made ~d binding object~:p"
                       wanted bound))
              ;; A KEYMAP EDIT HAS TO REACH THE COMPOSITOR, or live redefinition
              ;; is a story about a model nobody can see.  This is REBIND-KEYS'
              ;; whole job and nothing exercised it.
              (let ((before (hash-table-count (r::seat-bound-keys seat))))
                (multiple-value-bind (result status)
                    (wm (lambda ()
                          ;; DEFINE-KEY takes the *spec*, not a parsed key --
                          ;; it calls KBD itself, so handing it one twice is an
                          ;; error rather than a no-op.
                          (define-key *keymap* "Ctrl+Alt+Super+F12" "focus-next")
                          (rebind-keys)))
                  (declare (ignore result))
                  (check (eq :ok status) "a key can be bound at run time (~a)" status))
                (settle)
                (let ((after (hash-table-count (r::seat-bound-keys seat))))
                  (check (= after (1+ before))
                         "and binding one more key made one more binding ~
                          object (~d -> ~d)" before after)))
              ;; P:CAPTURE-KEYS is the whole of what a prompt, an empty pane or
              ;; the second key of a chord can ever read, because river delivers
              ;; keys to the focused *window* and hands us only what we asked
              ;; for.  Asking the seat how many binding objects exist is the
              ;; only way to know the answer was acted on: a list nobody turned
              ;; into river_xkb_binding_v1 objects is a keymap that silently
              ;; does nothing, which is precisely what a submap did before its
              ;; bug was found.
              (let ((wanted (length (capture-keys (current-policy))))
                    (made (poll-until (lambda ()
                                        (let ((b (c:prop seat :capture-bindings)))
                                          (and b (length b))))
                                      10)))
                (check (eql wanted made)
                       "the policy asked for ~d capture key~:p and river made ~a binding~:p"
                       wanted (or made 0)))
              ;; A fresh session's cursor is on an empty pane, which is one of
              ;; the three things that want the next keypress -- so the capture
              ;; bindings should be armed, not merely created.
              (check (c:prop seat :capture-armed)
                     "and they are armed, because the cursor is on an empty pane")))))

       ;; ------------------------------------------------------------------
       ;; THE BUG THIS FILE FOUND ON ITS FIRST RUN, and which nothing has
       ;; checked since: pointer bindings were enabled through the *keyboard*
       ;; binding interface, which is a type error inside the generated
       ;; marshaller -- caught, logged, and otherwise completely silent.
       ;; Super+drag did nothing at all.
       (section "the pointer bindings"
         (let ((seat (primary-seat)))
           (cond
             ((null seat) (skip "no seat, so no pointer bindings"))
             (t
              (let ((bindings (c:prop seat :pointer-bindings)))
                (check bindings "river made ~d pointer binding~:p"
                       (length bindings))
                (check (= (length bindings) (length p:*pointer-bindings*))
                       "one for each of the ~d the policy declares"
                       (length p:*pointer-bindings*))
                (check (every #'cdr bindings)
                       "and every one of them is a real river_pointer_binding_v1"))))))

       ;; ------------------------------------------------------------------
       (section "a client window"
         (let ((window (open-window "latticewm-a")))
           (cond
             ((null window)
              (missing "no terminal emulator on PATH, so no window was opened. ~
                        Install foot, alacritty, kitty or xterm — or run ~
                        `nix-shell --run \"make check\"', which pins one."))
             (t
              (check t "a client window was announced")
              (check (equal "latticewm-a" (c:window-app-id window))
                     "and river told us who it is: ~a" (c:window-app-id window))
              (check (c:window-live-p window) "and it is live")
              (check (c:leaf-holding (c:world-root *world*) window)
                     "and it was placed in the tree")
              (check (poll-until (lambda () (plusp (c:window-width window))) 10)
                     "and river told us the size it actually took: ~dx~d"
                     (c:window-width window) (c:window-height window))
              (check (window-river-node window)
                     "and it has a river_node_v1 to be positioned by")
              (let ((rect (rect-of window))
                    (screen (c:output-rect (current-output))))
                (check rect "and the emitter gave it a rectangle")
                (when (and rect screen)
                  (check (and (>= (c:rect-x rect) (c:rect-x screen))
                              (>= (c:rect-y rect) (c:rect-y screen))
                              (<= (c:rect-right rect) (c:rect-right screen))
                              (<= (c:rect-bottom rect) (c:rect-bottom screen)))
                         "inside the output river gave us: ~d,~d ~dx~d"
                         (c:rect-x rect) (c:rect-y rect)
                         (c:rect-w rect) (c:rect-h rect))))
              ;; D18 is the idea the README leads with and it was a COND in an
              ;; event handler until it was P:FOCUS-TARGET.  The window opened
              ;; onto the pane the cursor is on, so the derivation says: that
              ;; window has the keyboard.  Anything short of asking the *seat*
              ;; proves only that the model agrees with itself.
              (let ((seat (primary-seat)))
                (when seat
                  (check (poll-until (lambda () (eq window (r::seat-focused seat))) 10)
                         "and P:FOCUS-TARGET's answer is what river was told to focus")))))))

       ;; ------------------------------------------------------------------
       ;; WINDOW PIXELS (#135).  This program draws only what it draws, so a
       ;; thumbnail of somebody else's window (#130) needs the compositor to
       ;; hand over a copy — and the only way to know that works is against a
       ;; real compositor with a real client in front of it.  Headless counts:
       ;; wlroots renders to its own buffers on a headless backend, so the copy
       ;; has content in it, which is why the last check is "the frame is not
       ;; an empty rectangle" rather than "a frame arrived".
       (section "window pixels"
         (let ((window (window-named "latticewm-a" 1)))
           (cond
             ((null window)
              (missing "no client window, so there is nothing whose pixels ~
                        could be captured"))
             (t
              (check (r:capture-available-p)
                     "the compositor offers the three capture globals")
              ;; ON THE WINDOW MANAGER THREAD, which is not decoration: a
              ;; capture sends thirteen requests, and sending them from this
              ;; thread while the window manager thread is drawing interleaves
              ;; two writers into one protocol buffer.  That was #148 -- the run
              ;; died with `invalid object N' or with an assertion inside
              ;; wayflan's CB-SHIFTOUT, in whichever section happened to be
              ;; unlucky.  CAPTURE-REPORT now refuses to run off that thread, so
              ;; this is enforced rather than remembered.
              (let ((report (wm (lambda () (r:capture-report "latticewm-a")))))
                (cond
                  ((not (getf report :available))
                   ;; A compositor without ext-image-copy-capture-v1 is a
                   ;; supported configuration, not a failure: the deck draws
                   ;; its boxes and says nothing.
                   (too-old "this compositor cannot copy an image (~a)"
                            (getf report :reason)))
                  (t
                   (check (plusp (or (getf report :toplevels) 0))
                          "and it listed ~d toplevel~:p"
                          (or (getf report :toplevels) 0))
                   (check (getf report :matched)
                          "and our window matched one of them by app-id")
                   (check (and (getf report :width) (getf report :height))
                          "and a frame arrived at ~dx~d"
                          (getf report :width) (getf report :height))
                   (check (and (getf report :width)
                               (>= (getf report :width) 1)
                               (>= (getf report :height) 1))
                          "and it is a real size, not a zero one")
                   (check (plusp (or (getf report :non-zero) 0))
                          "and it is not an empty rectangle: ~d of ~d words ~
                           are non-zero, checksum ~x"
                          (or (getf report :non-zero) 0)
                          (or (getf report :words) 0)
                          (or (getf report :checksum) 0)))))))))

       ;; ------------------------------------------------------------------
       ;; THUMBNAILS (#130).  The capture is checked above; what is checked here
       ;; is the half that turns a capture into a deck: the switch, the cache,
       ;; and the pixel copy.  All three are invisible from a unit test -- one
       ;; needs a compositor, one needs a frame being drawn twice, and one needs
       ;; a real canvas whose memory can be read back.
       (section "thumbnails in the deck"
         ;; THE DECK LIVES IN AN EXTENSION, so this section has to have the
         ;; lattice in the image before it can draw one.  Loaded here rather
         ;; than only in the plane section further down because that section
         ;; comes after this one, and a harness that depends on the order of its
         ;; own sections is a harness whose next edit breaks something obscure.
         (handler-bind ((warning #'muffle-warning))
           (unless (find-package "LATTICE")
             (ignore-errors (asdf:load-system "lattice")))
           (unless (find-package "THUMBNAILS")
             (ignore-errors (asdf:load-system "thumbnails"))))
         (let* ((window (window-named "latticewm-a" 1))
               ;; A NODE, NOT THE WINDOW (#152).  WINDOW-NAMED answers with the
               ;; window, and P:CELL-PICTURE is asked about a *node*: the
               ;; thumbnails module answers for a C:NODE, a window is not one,
               ;; and the shipped NIL came back instead.  That was invisible for
               ;; as long as it was, because the deck paints itself on the next
               ;; frame and that paint asks the real leaf -- so the count the
               ;; checks below look at was filled by a frame, not by this call,
               ;; and whether the frame landed before or after the count was
               ;; read was a race (#148's shape: a real fault hidden behind an
               ;; interleaving that usually goes the other way).
               (node (and window
                          (or (c:leaf-holding (c:world-root *world*) window)
                              ;; A window the tree does not hold still has a
                              ;; picture; a leaf of its own says so without
                              ;; asking the tree to agree.
                              (c:make-leaf window))))
               (begin (find-symbol "PREVIEW-BEGIN" "LATTICE"))
               (finish (find-symbol "PREVIEW-END" "LATTICE"))
               (draw (find-symbol "DRAW-PREVIEW-CELL" "LATTICE"))
               (module (find-package "THUMBNAILS")))
           (cond
             ((or (null node) (null begin) (null draw) (null module))
              (missing "nothing to draw: window ~a, node ~a, deck ~a, module ~a"
                       (and window t) (and node t) (and begin t) (and module t)))
             (t
              (flet ((call (name &rest arguments)
                       (apply (symbol-function (find-symbol name "THUMBNAILS"))
                              arguments))
                     (count-of (name)
                       (symbol-value (find-symbol name "THUMBNAILS")))
                     (drawn ()
                       ;; A REAL CANVAS WE OWN, rather than one found on an
                       ;; overlay: the blit is a pixel loop and a pretend canvas
                       ;; would test the loop against nothing -- but *finding*
                       ;; the deck's own buffer made this section depend on a
                       ;; paint that had already happened, and when it had not,
                       ;; the draw quietly did nothing and three checks failed
                       ;; as if the capture were broken.
                       (let ((canvas (and (server-shm *server*)
                                          (wm (lambda ()
                                                (make-canvas (server-shm *server*)
                                                             200 150))))))
                         (when canvas
                           (wm (lambda ()
                                 (funcall draw canvas (c:make-rect 0 0 160 100)
                                          "latticewm-a" node)))
                           (wm (lambda () (destroy-canvas canvas)))
                           t))))
                ;; THE TWO EDGES BY HAND rather than the PREVIEW command, which
                ;; toggles: a section that toggles its way through a cache test
                ;; is a section whose third call closes what its second opened.
                (call "DISABLE")
                (let ((before (count-of "*CAPTURES*")))
                  (cond
                    ((not (drawn)) (missing "no overlay canvas, so nothing was drawn"))
                    (t
                     (check (= before (count-of "*CAPTURES*"))
                            "with the module off, drawing the deck captured nothing")
                     (check (zerop (hash-table-count (count-of "*PICTURES*")))
                            "and cached nothing")
                     ;; ON: ONE LOOK, ONE CAPTURE -- counted over the look and
                     ;; not over one call (#152).  A look captures the cell
                     ;; whichever of its two doors is first: the draw here, or
                     ;; the deck's own paint of the next frame.  Reading the
                     ;; counter before the look starts means the answer does not
                     ;; depend on which of them wins, and the cache means the
                     ;; loser captures nothing extra.
                     (let ((before (count-of "*CAPTURES*")))
                       (call "ENABLE")
                       (wm (lambda () (funcall begin)))
                       (drawn)
                       (settle)
                       (check (= 1 (- (count-of "*CAPTURES*") before))
                              "with it on, one look captured ~d picture~:p in ~
a cell of ~d window~:p"
                              (- (count-of "*CAPTURES*") before)
                              (length (c:node-windows node)))
                       (check (= 1 (hash-table-count (count-of "*PICTURES*")))
                              "and cached it for the window in the cell")
                       (let ((after (count-of "*CAPTURES*")))
                         (drawn)
                         (settle)
                         (check (= after (count-of "*CAPTURES*"))
                                "and drawing the deck again reused it rather ~
                                 than capturing a second time")))
                     ;; THE EDGES: taking the deck down forgets; a new look
                     ;; starts from nothing.
                     (wm (lambda () (funcall finish)))
                     (check (zerop (hash-table-count (count-of "*PICTURES*")))
                            "and taking the deck down forgot every picture")
                     ;; THE HOOK THE MODULE HANGS ITS CACHE ON.  Named here so
                     ;; gate 14 can see that something runs it, and asserted on
                     ;; what it was handed: which edge it fired on.
                     (check (fired :preview-changed)
                            ":preview-changed fired ~d time~:p with the edge it was on"
                            (length (fired :preview-changed)))
                     (check (equal '((t) (nil))
                                   (last (remove-if-not
                                          (lambda (arguments) (= 1 (length arguments)))
                                          (fired :preview-changed))
                                         2))
                            "with the last edge up, T, and the last one down, NIL")
                     ;; THE SAME LOOK, N TIMES, IN ONE SESSION (#175).  A
                     ;; single reading cannot catch a fault that shows up in
                     ;; one run of four; a repetition turns "intermittent"
                     ;; into a number that either holds or does not.  Each
                     ;; look is begin → drawn → settle → finish and must
                     ;; capture exactly one picture.  The fault was re-entrant:
                     ;; CAPTURE-ONE round-trips, and a deck paint dispatched
                     ;; inside that round trip asked for the same window's
                     ;; picture before the first capture stored it, so one look
                     ;; counted two.
                     (let ((repeats 5)
                           (start (count-of "*CAPTURES*")))
                       (dotimes (i repeats)
                         (wm (lambda () (funcall begin)))
                         (drawn)
                         (settle)
                         (wm (lambda () (funcall finish))))
                       (check (= repeats (- (count-of "*CAPTURES*") start))
                              "~d looks in a row captured ~d picture~:p, ~
                               one per look"
                              repeats (- (count-of "*CAPTURES*") start)))
                     (call "DISABLE"))))
                ;; A TAB GROUP IS THE ONE CELL WHERE A PICTURE IS CERTAIN:
                ;; one of its children is selected, so it is one window and it
                ;; is the one on screen (#137).
                ;; THE SECOND WINDOW IS NOT A CLIENT: it exists to be the tab
                ;; that is selected, and opening a real one would leave it in
                ;; the tree for every section below to trip over.  A window
                ;; object the compositor has never heard of captures as NIL,
                ;; which is the honest answer and still proves which window
                ;; the deck asked about.
                (let ((other (make-instance 'c:window :app-id "latticewm-tab")))
                  (cond
                    ((not (drawn)) (skip "no overlay canvas for a tab group"))
                    (t
                     (call "ENABLE")
                     (wm (lambda () (funcall begin)))
                     ;; THE DECK DRAWS ITSELF on the next frame, and that
                     ;; paint captures what it captures: settle first, so the
                     ;; snapshot below is about this cell and not about the
                     ;; whole wall.
                     (settle)
                     (let* ((before (count-of "*CAPTURES*"))
                            (hidden (c:make-leaf other))
                            (stack (c:make-stack
                                    (list (c:make-leaf window) hidden) 1))
                            (canvas (and (server-shm *server*)
                                         (wm (lambda ()
                                               (make-canvas (server-shm *server*)
                                                            200 150))))))
                       (when canvas
                         (wm (lambda ()
                               (funcall draw canvas (c:make-rect 0 0 160 100)
                                        "tab" stack)))
                         (wm (lambda () (destroy-canvas canvas))))
                       (check (= 1 (- (count-of "*CAPTURES*") before))
                              "a tab group captures its selected window, once")
                       (multiple-value-bind (picture present)
                           (gethash other (count-of "*PICTURES*"))
                         (declare (ignore picture))
                         (check present
                                "and the window cached is the one on screen, ~
                                 not the one behind it"))
                       (wm (lambda () (funcall finish)))
                       (call "DISABLE")))))
                ;; A FLOAT IS NOT IN THE TREE, so it was invisible to this
                ;; drawing until #138: the overview said a workspace held one
                ;; window while the screen showed two.  The float is made here
                ;; and taken back, so the sections below find the tree they
                ;; expect.
                (let* ((panel (find-symbol "DRAW-PREVIEW-PANEL" "LATTICE"))
                       (floats-of (find-symbol "FLOATS-OF" "LATTICE"))
                       (free-of (find-symbol "FREE-FLOATS-OF" "LATTICE"))
                       ;; THE WORKSPACE, which both of the deck's questions
                       ;; take: FLOATS-OF asks which floats are anchored *in a
                       ;; workspace's tree* and the panel draws one.  This was
                       ;; handed a window, which answered "no floats" for every
                       ;; window-shaped workspace ever passed to it -- true by
                       ;; accident, and never the question (#152).
                       (workspace (c:current-workspace *world*))
                       (shm (server-shm *server*))
                       (canvas (and shm (wm (lambda () (make-canvas shm 200 150))))))
                  (cond
                    ((or (null panel) (null canvas))
                     (skip "no deck and no canvas, so no float to draw"))
                    (t
                     (verb "toggle-float")
                     (check (c:window-floating-p window) "a window can be floated")
                     (let ((free (wm (lambda () (funcall free-of *world*))))
                           (anchored (wm (lambda () (funcall floats-of workspace *world*)))))
                       (check (= 1 (length free))
                              "and the deck asks about it as a float: ~d"
                              (length free))
                       (check (null anchored)
                              "not as one anchored in a workspace, because it ~
                               is pinned to the screen")
                       (check (wm (lambda ()
                                    (funcall panel canvas (c:make-rect 0 0 200 150)
                                             workspace 0 0 anchored free)
                                    t))
                              "and the panel draws with a float in the session"))
                     (verb "toggle-float")
                     (check (not (c:window-floating-p window))
                            "and putting it back leaves the tree as it was")
                     (wm (lambda () (destroy-canvas canvas))))))
                ;; THE PIXEL COPY, on a canvas we own: a 2x2 picture of four
                ;; known colours drawn into the whole of it, then read back.
                (let ((shm (server-shm *server*)))
                  (cond
                    ((null shm) (skip "no wl_shm, so no blit to check"))
                    (t
                     (let ((canvas (wm (lambda () (make-canvas shm 4 4)))))
                       (cond
                         ((null canvas) (check nil "a canvas could be created"))
                         (t
                          (let ((data (make-array 4 :element-type '(unsigned-byte 32)
                                                    :initial-contents '(#xff112233 #xff445566
                                                                        #xff778899 #xffaabbcc))))
                            (wm (lambda ()
                                  (canvas-blit canvas (list :width 2 :height 2 :data data)
                                               (c:make-rect 0 0 4 4))))
                            (flet ((pixel (x y)
                                     (sb-sys:sap-ref-32 (r::canvas-data canvas)
                                                        (* 4 (+ x (* y (r::canvas-width canvas)))))))
                              (check (= #xff112233 (pixel 0 0))
                                     "a 2x2 picture fills a same-shaped box: ~x" (pixel 0 0))
                              (check (= #xff445566 (pixel 3 0))
                                     "top-right, scaled: ~x" (pixel 3 0))
                              (check (= #xff778899 (pixel 0 3))
                                     "bottom-left, scaled: ~x" (pixel 0 3))
                              (check (= #xffaabbcc (pixel 3 3))
                                     "and bottom-right: ~x" (pixel 3 3)))
                            (wm (lambda () (destroy-canvas canvas)))))))))))))))

       ;; ------------------------------------------------------------------
       ;; A SECOND SEAT (#90).  DESIGN says "The lattice cursor (D18). One per
       ;; seat".  The code had one cursor and one focused float for the whole
       ;; machine, and derived keyboard focus only for the first seat: on a
       ;; two-keyboard machine the second person's typing went nowhere at all,
       ;; because river was never told to focus anything for them.
       ;;
       ;; THE SECOND SEAT HERE IS REAL.  No headless backend has a second
       ;; keyboard, but river's input manager creates seats by name at runtime
       ;; — which is also how a remote-desktop client gets one — so this drives
       ;; the same path hardware would.
       (section "a second seat"
         (let ((first (r:default-seat)))
           (cond
             ((null first) (skip "no seat, so there is no second one"))
             ((null (and *server* (r::server-input-manager *server*)))
              (skip "river offered no input manager, so no seat can be created"))
             (t
              (check (eq first (r:primary-seat))
                     "the first seat is the machine's own, and stays it")
              (let ((second (create-seat "latticewm-second")))
                (cond
                  ((null second)
                   (skip "river did not announce the seat it was asked for"))
                  (t
                   (check t "river created a second seat, and it was attached")
                   (check (eq first (r:default-seat))
                          "and the seat that arrived did not become the default")
                   (check (poll-until
                           (lambda ()
                             (plusp (hash-table-count (r::seat-bound-keys second))))
                           10)
                          "the second seat got its own key bindings: ~d"
                          (hash-table-count (r::seat-bound-keys second)))
                   (let* ((mark (length *clients*))
                          (a (open-window "latticewm-seat-a"))
                          (b (open-window "latticewm-seat-b")))
                     (cond
                       ((or (null a) (null b))
                        (missing "no terminal emulator on PATH, so the two-keyboard half did not run"))
                       (t
                        ;; One seat stands on each window, as that seat.
                        (stand-on a)
                        (wm (lambda ()
                              (r:call-as-seat
                               second
                               (lambda ()
                                 (let ((leaf (c:leaf-holding (c:world-root *world*) b)))
                                   (when leaf
                                     (jump-cursor (p:current-policy) *world*
                                                  (c:node-path-to (c:world-root *world*)
                                                                  leaf))))))))
                        (settle)
                        (check (poll-until (lambda () (eq a (r:seat-focused first))) 10)
                               "the default seat's keyboard is on its own window")
                        (check (poll-until (lambda () (eq b (r:seat-focused second))) 10)
                               "and the second seat's is on the other one")
                        (check (not (eq (r:seat-focused first) (r:seat-focused second)))
                               "two seats, two keyboards, which is the whole point")
                        ;; AND IT SAID WHICH PERSON IT MEANT.  There was one
                        ;; focus report and it was a pair of windows, so two
                        ;; people's moves arrived as one indistinguishable
                        ;; stream.  The new hook names the seat.
                        (let ((firings (remove-if-not
                                        (lambda (given) (eq (first given) second))
                                        (fired :seat-focus-changed))))
                          (check firings
                                 ":seat-focus-changed named the second seat ~d time~:p"
                                 (length firings))
                          (check (every (lambda (given)
                                          (destructuring-bind (seat old new) given
                                            (declare (ignore seat))
                                            (and (or (null old) (typep old 'window))
                                                 (or (null new) (typep new 'window)))))
                                        firings)
                                 "with the windows it moved between, NIL being the ~
                                  honest answer for an empty pane"))
                        ;; The old hook is not replaced, it is narrowed to the
                        ;; default seat -- so a status bar written before any of
                        ;; this goes on working on a one-keyboard machine.
                        (check (find-if (lambda (given)
                                          (destructuring-bind (old new) given
                                            (declare (ignore old))
                                            (eq new a)))
                                        (fired :keyboard-focus-changed))
                               "and :keyboard-focus-changed still reports the default ~
                                seat's window")))
                     ;; The seat goes away, and does not take the other one's
                     ;; focus or place with it.
                     (check (destroy-seat "latticewm-second")
                            "destroying the seat removes it")
                     (check (poll-until (lambda () (eq first (r:default-seat))) 10)
                            "the default seat is still the default seat")
                     (check (or (null a) (eq a (r:seat-focused first)))
                            "and the surviving seat still has its own keyboard")
                     ;; AND THE WINDOWS GO AWAY AGAIN.  The sections below
                     ;; count the tree -- `two windows and the tree' means
                     ;; exactly two -- so a section that leaves two behind
                     ;; makes the next one assert something false.  A window
                     ;; leaves when its client does, so kill the clients this
                     ;; section started and wait for the tree to agree.
                     (dolist (process (subseq *clients* 0 (- (length *clients*) mark)))
                       (ignore-errors (uiop:terminate-process process :urgent t)))
                     (check (poll-until
                             (lambda ()
                               (and (or (null a) (not (c:window-live-p a)))
                                    (or (null b) (not (c:window-live-p b)))
                                    ;; AND THE TREE HAS ALREADY FORGOTTEN THEM.
                                    ;; A window leaves the tree in the next
                                    ;; relayout, not in the event that kills
                                    ;; it, so `the windows are dead' is an
                                    ;; earlier moment than `the layout is what
                                    ;; it would have been without them'.
                                    (or (null a)
                                        (not (c:leaf-holding (c:world-root *world*) a)))
                                    (or (null b)
                                        (not (c:leaf-holding (c:world-root *world*) b)))))
                             15)
                            "and both windows went away, so the sections below ~
                             find the tree they expect")
                     ;; AND THE SCREEN HAS CAUGHT UP WITH THE TREE.  Two relayouts
                     ;; run here on purpose: the collapse that removes the panes
                     ;; those windows stood in moves the *other* windows, and the
                     ;; diff section below compares the emitter's table across
                     ;; two settles — so a relayout this section leaves pending
                     ;; arrives there and looks like an emitter that re-sends
                     ;; geometry nothing changed.  It was one run in three.
                     (settle)
                     (settle)))))))))

       ;; ------------------------------------------------------------------
       ;; THE PAIR OF EVENTS THAT WERE UNHANDLED.  river 0.4.6 added
       ;; capture_sessions to river_window_v1 and to river_output_v1, and
       ;; src/protocol/PINNED recorded that we did not listen for either.
       ;;
       ;; This is the half of handling them that only a compositor can settle.
       ;; The unit suite establishes everything about the count, the
       ;; announcement rule and the listing by constructing state; what it
       ;; cannot see is whether river *sends* the events, and a count of NIL is
       ;; precisely the shape of a handler that never ran.  That is why the
       ;; model keeps NIL and 0 apart -- so this check can tell "nobody is
       ;; recording" from "we are not being told", which is the failure that
       ;; would otherwise look identical from the outside.
       (section "screen capture"
         (let ((output (first (all-outputs)))
               (window (window-named "latticewm-a" 1)))
           (cond
             ((null output) (missing "no output, so no capture count to receive"))
             ;; A COUNT OF NIL MEANS TWO DIFFERENT THINGS NOW, and only one of
             ;; them is a bug.  Against a river that speaks version 5 it is the
             ;; handler that never ran, which is what this section was written
             ;; to catch.  Against a river offering 4 it is the protocol
             ;; working: the event does not exist, nobody sent it, and NIL is
             ;; the honest record of never having been told.  Asserting
             ;; INTEGERP there is asserting that an older river is a newer one.
             ((not (river-speaks-capture-sessions-p))
              (too-old "river speaks v~d and capture_sessions arrived in v~d, ~
                        so no count was sent for the output or the window.  ~
                        The model keeps NIL for exactly this: it has not been ~
                        told, as opposed to having been told zero"
                       *bound-wm-version* +capture-sessions-since+)
              ;; What still holds at any version: nothing is recording, so
              ;; nothing may claim to be.  This is the half of the section that
              ;; does not depend on the event, and it is worth keeping, because
              ;; a captured-p that answered T off a NIL count would be a real
              ;; failure that the skip would otherwise have hidden.
              (check (not (c:output-captured-p output))
                     "and nothing is recording this headless screen anyway")
              (when window
                (check (not (c:window-captured-p window))
                       "with nothing recording the window either")))
             (t
              (check (poll-until (lambda ()
                                   (integerp (c:output-capture-sessions output)))
                                 10)
                     "river reported the output's capture sessions: ~a"
                     (c:output-capture-sessions output))
              (check (not (c:output-captured-p output))
                     "and nothing is recording this headless screen")
              (cond
                ((null window) (missing "no window, so no per-window capture count"))
                (t
                 (check (poll-until (lambda ()
                                      (integerp (c:window-capture-sessions window)))
                                    10)
                        "and the window's own count, which is the other half of ~
                         the event: ~a"
                        (c:window-capture-sessions window))
                 (check (not (c:window-captured-p window))
                        "with nothing recording it either")))))
           (check (null (c:world-captures *world*))
                  "so the listing is empty and the status line says no REC")))

       ;; ------------------------------------------------------------------
       ;; EVERYTHING IS DIFFED, says the emitter's header, and river's spec has
       ;; an `unresponsive' error it will use if we are slow.  A hundred
       ;; unchanged positions re-sent on every keystroke is the failure the diff
       ;; table exists to prevent, and the way to see it is that a settled
       ;; session queues no work.
       (section "the emitter diffs"
         (let ((window (window-named "latticewm-a" 1)))
           (cond
             ((null window) (missing "no window, so nothing to diff"))
             (t
              (settle)
              (check (not (eq :none (r::emitted window :position)))
                     "the window's position was sent once and remembered")
              (check (not (eq :none (r::emitted window :borders)))
                     "and so were its borders")
              (check (eq t (r::emitted window :shown))
                     "and it is recorded as shown")
              (check (not (eq :none (r::emitted window :dimensions)))
                     "and its dimensions were proposed")
              ;; THE DIFF ITSELF.  Every emission goes through WHEN-CHANGED,
              ;; which writes the value it sent into this table — so a table
              ;; that is byte-for-byte identical after another full relayout is
              ;; a relayout that sent nothing.  This is the check for the bug
              ;; the diff exists to prevent: floats re-proposing identical
              ;; dimensions on every keystroke, into a compositor that
              ;; processes every request we send before it can answer input.
              (let ((before (emitted-snapshot window)))
                (settle)
                (settle)
                (check (equal before (emitted-snapshot window))
                       "and two further round trips re-send none of it"))
              ;; The other direction: a forced relayout is how a hot reconnect
              ;; re-sends everything, and after CLRHASH the table can only be
              ;; repopulated by things actually going back out on the wire.
              (wm (lambda () (relayout :force t)))
              (settle)
              (check (not (eq :none (r::emitted window :dimensions)))
                     "while a forced relayout clears the cache and re-sends")))))

       ;; ------------------------------------------------------------------
       ;; SMART GAPS, AND THE REASON IT IS CHECKED HERE RATHER THAN ONLY IN THE
       ;; UNIT SUITE.  *SMART-GAPS* was registered, exported, documented and
       ;; read by nothing for the whole life of the option: the model was
       ;; perfectly consistent with itself and the screen was wrong, which is
       ;; the exact class every bug this file has found belongs to.  A test
       ;; that constructs a world can assert BORDER-WIDTH returns zero.  Only a
       ;; compositor can say the zero was sent.
       ;;
       ;; This section runs while exactly one window is up, which is the state
       ;; the option is about, and it puts it back before the next one opens.
       (section "smart gaps"
         (let ((window (window-named "latticewm-a" 1)))
           (cond
             ((null window) (missing "no window, so nothing is alone on a screen"))
             ((/= 1 (on-screen-count))
              (skip "~d panes are on the screen, so this one is not alone"
                    (on-screen-count)))
             (t
              (settle)
              (check p:*smart-gaps* "the shipped default is on")
              (let ((leaf (c:leaf-holding (c:world-root *world*) window)))
                (check (eql 0 (p:border-width (current-policy) leaf nil))
                       "and the policy answers zero for the window that is alone"))
              (let ((borders (r::emitted window :borders)))
                (check (and (consp borders) (eql 0 (first borders)))
                       "and the border width river was sent is ~s"
                       (and (consp borders) (first borders))))
              ;; THE OPTION, LIVE.  Turning it off has to bring the border and
              ;; the screen-edge gap back on the next relayout, which is the
              ;; property that was false: the value was settable, printed as
              ;; working, and connected to nothing.
              (let ((screen (c:output-rect (current-output)))
                    (gapped nil)
                    (ungapped nil))
                (wm (lambda () (setf p:*outer-gaps* 20)))
                (settle)
                (setf ungapped (outer-rect (current-policy) (current-output)))
                (check (= (c:rect-w ungapped) (c:rect-w screen))
                       "with the option on, a 20px outer gap costs nothing: ~d of ~d"
                       (c:rect-w ungapped) (c:rect-w screen))
                (wm (lambda () (setf p:*smart-gaps* nil)))
                (settle)
                (setf gapped (outer-rect (current-policy) (current-output)))
                (check (= (- (c:rect-w ungapped) 40) (c:rect-w gapped))
                       "and with it off the same gap costs 40: ~d against ~d"
                       (c:rect-w gapped) (c:rect-w ungapped))
                (let ((borders (r::emitted window :borders)))
                  (check (and (consp borders) (eql p:*border-width* (first borders)))
                         "and the border came back at ~d" p:*border-width*))
                ;; Put the world back for the sections below, which assume the
                ;; shipped values.
                (wm (lambda () (setf p:*smart-gaps* t p:*outer-gaps* 0)))
                (settle)
                (check (= (c:rect-w (outer-rect (current-policy) (current-output)))
                          (c:rect-w screen))
                       "and the shipped values are restored"))))))

       ;; ------------------------------------------------------------------
       (section "two windows and the tree"
         (let ((a (window-named "latticewm-a" 1))
               (b (open-window "latticewm-b")))
           (cond
             ((not (and a b)) (missing "two client windows"))
             (t
              (check (= 2 (tree-window-count)) "both windows are in the tree: ~d"
                     (tree-window-count))
              (let ((ra (poll-until (lambda () (rect-of a)) 5))
                    (rb (poll-until (lambda () (rect-of b)) 5)))
                (check (and ra rb) "and both were placed")
                (when (and ra rb)
                  (check (disjoint-p ra rb)
                         "in rectangles that do not overlap: ~d,~d ~dx~d and ~d,~d ~dx~d"
                         (c:rect-x ra) (c:rect-y ra) (c:rect-w ra) (c:rect-h ra)
                         (c:rect-x rb) (c:rect-y rb) (c:rect-w rb) (c:rect-h rb))))
              (check (poll-until (lambda () (plusp (c:window-width b))) 10)
                     "and river sized the second one too: ~dx~d"
                     (c:window-width b) (c:window-height b))
              ;; River leaves the initial render position of a node undefined,
              ;; so every visible window has to be ordered explicitly or
              ;; overlapping windows flicker between frames.
              (let ((signature (c:prop *world* :render-signature)))
                (check (= 2 (length signature))
                       "and both were given an explicit place in the render order: ~d"
                       (length signature)))))))

       ;; ------------------------------------------------------------------
       ;; "ANY KEY CLOSES THIS" WAS FALSE, AND ONLY A COMPOSITOR CAN SAY SO.
       ;;
       ;; The welcome screen, the keymap overlay, an apropos listing and the
       ;; undo history each print that sentence across the top, and
       ;; *HELP-VISIBLE*'s own docstring calls the rule `any key puts it away'.
       ;; The branch implementing it lived in HANDLE-KEY, which river only ever
       ;; reaches for a key that is *bound* -- because a compositor gives the
       ;; window manager only the keys it asked for and gives the rest to the
       ;; focused window.  So the rule meant `any Super chord closes this', and
       ;; on a genuine first run Escape, space, Return, q and x each left the
       ;; welcome overlay exactly where it was.
       ;;
       ;; The unit suite can assert the decision and the key list, and does.
       ;; Neither can see the half that was actually broken: with an overlay up
       ;; and nothing else pending, CAPTURE-ARMED-NOW-P answered NIL, so the
       ;; capture bindings were *disabled* and river was never going to hand us
       ;; the keystroke at all.  Whether river was told to enable them is a
       ;; fact about a compositor, and this is the only place that can ask it.
       (section "an overlay closes on a key that is bound to nothing"
         (let ((seat (primary-seat)))
           (cond
             ((null seat) (skip "no seat, so no capture bindings"))
             ((c:leaf-empty-p (current-leaf))
              (skip "the cursor is on an empty pane, which arms the capture ~
                     bindings by itself -- so this could not tell an overlay ~
                     from a pane"))
             (t
              (wm (lambda () (setf *help-visible* nil)))
              (settle)
              ;; POLL-UNTIL, not a bare check after one settle: disarming is
              ;; lazy -- it happens on the next manage sequence ARM-CAPTURE runs
              ;; on, not the instant *HELP-VISIBLE* clears -- so a single settle
              ;; races it exactly the way the arm checks below already guard
              ;; against by polling.  With the bare check this section flaked
              ;; whenever the timing shifted.
              (check (poll-until (lambda () (not (c:prop seat :capture-armed))) 10)
                     "with nothing on the overlay the keys belong to the ~
                      window under the cursor")
              (multiple-value-bind (result status)
                  (wm (lambda () (run-command "welcome")))
                (declare (ignore result))
                (check (eq :ok status) "the welcome overlay goes up (~a)" status))
              (settle)
              (check (poll-until (lambda () (c:prop seat :capture-armed)) 10)
                     "and river was told to enable the capture bindings -- ~
                      this is the half that was false, and it is why five ~
                      natural keys did nothing")
              ;; q, because it is bound to nothing at all.  If this passed with
              ;; a bound key it would be re-checking HANDLE-KEY, which was
              ;; never the broken path.
              (wm (lambda () (r::handle-captured-key (char-code #\q) '())))
              (settle)
              (check (null *help-visible*)
                     "q closes it, and q is bound to nothing")
              (check (poll-until (lambda ()
                                   (not (c:prop seat :capture-armed)))
                                 10)
                     "and with the overlay gone the keys go back to the window")
              ;; The other two states of the one variable, because the rule has
              ;; to put away whatever is up without knowing what it is.
              (wm (lambda () (run-command "help")))
              (settle)
              (check (poll-until (lambda () (c:prop seat :capture-armed)) 10)
                     "the keymap overlay arms them too")
              (wm (lambda () (r::handle-captured-key #xff1b '())))
              (settle)
              (check (null *help-visible*) "and Escape closes that one")
              (wm (lambda () (show-help-page "integration"
                                             (list (cons "a" "b")))))
              (settle)
              (check (poll-until (lambda () (c:prop seat :capture-armed)) 10)
                     "and so does a page put up by apropos or describe-command")
              (wm (lambda () (r::handle-captured-key (char-code #\Space) '())))
              (settle)
              (check (null *help-visible*) "which space closes")
              (check (server-running *server*)
                     "and river is still talking to us after all of it")))))

       ;; ------------------------------------------------------------------
       ;; THE VERBS.  Forty-four commands ship and five were ever called by a
       ;; test; every binding in both README key tables had a docstring, a gate
       ;; asserting the docstring exists, and nothing that ran it.  What is
       ;; checked here is not the tree surgery -- tests/test-tree.lisp owns that
       ;; and owns it well -- but that the verb reaches the compositor: that the
       ;; command runs from outside a sequence, that the round trip completes,
       ;; and that river was still talking to us afterwards.
       (section "the verbs, against a live compositor"
         (let ((a (window-named "latticewm-a" 1)))
           (cond
             ((null a) (missing "no window, so the verbs have nothing to move"))
             (t
              (multiple-value-bind (result settled) (verb "focus-next")
                (declare (ignore result))
                (check settled "focus-next completes a round trip"))
              (let ((before (current-path)))
                (verb "focus-previous")
                (check (not (equal before (current-path)))
                       "focus-previous moved the cursor: ~s -> ~s"
                       before (current-path)))
              (let ((before (tree-window-count)))
                (multiple-value-bind (result settled) (verb "split" :horizontal)
                  (declare (ignore result))
                  (check settled "split completes a round trip")
                  (check (= before (tree-window-count))
                         "and leaves an empty pane rather than a window")
                  (check (c:leaf-empty-p (current-leaf))
                         "with the cursor standing in it")))
              (multiple-value-bind (result settled) (verb "remove-pane")
                (declare (ignore result))
                (check settled "remove-pane completes a round trip")
                (check (= 2 (tree-window-count)) "and both windows survive it"))
              (multiple-value-bind (result settled) (verb "swap" :right)
                (declare (ignore result))
                (check settled "swap completes a round trip"))
              (multiple-value-bind (result settled) (verb "equalize")
                (declare (ignore result))
                (check settled "equalize completes a round trip"))
              (multiple-value-bind (result settled) (verb "resize" :right 20)
                (declare (ignore result))
                (check settled "resize completes a round trip"))
              (multiple-value-bind (result settled) (verb "tab")
                (declare (ignore result))
                (check settled "tab completes a round trip"))
              (multiple-value-bind (result settled) (verb "untab")
                (declare (ignore result))
                (check settled "untab completes a round trip"))
              (check (server-running *server*)
                     "and after all of them river is still talking to us")
              (check (= 2 (tree-window-count))
                     "with both windows still in the tree")))))

       ;; ------------------------------------------------------------------
       (section "floating, fullscreen and minimizing"
         (let ((a (window-named "latticewm-a" 1)))
           (cond
             ((null a) (missing "no window to float"))
             (t
              (check (stand-on a) "the cursor can be put on the window")
              (verb "toggle-float")
              (check (c:window-floating-p a) "toggle-float takes a window out of the tree")
              (check (c:float-of-window *world* a) "and gives it a rectangle of its own")
              (check (= 1 (on-screen-count))
                     "leaving one window tiled")
              (check (not (eq :none (r::emitted a :tiled)))
                     "and river was told it is no longer tiled")
              ;; DRAG-RESIZE, the third thing README claimed the test suite
              ;; exercised and nothing referenced.  River sends *cumulative*
              ;; deltas, which is the whole reason POINTER-OP keeps the
              ;; rectangle the drag started from; accumulating instead drifts,
              ;; and drifts worst exactly when the pointer leaves the screen and
              ;; comes back.
              ;;
              ;; THE WHOLE DRAG RUNS IN ONE HOP ONTO THE WINDOW MANAGER THREAD,
              ;; and that is not tidiness.  There is no button held down here,
              ;; so the moment op_start_pointer actually reaches river — which,
              ;; since the deferral above, it does — river answers op_release
              ;; and the operation ends.  Driving it a round trip at a time
              ;; would be racing the compositor for the right answer.  What is
              ;; under test is the arithmetic, which is what POINTER-OP's own
              ;; header says this file is for.
              (let ((seat (primary-seat)))
                (cond
                  ((null seat) (skip "no seat, so no drag"))
                  (t
                   (destructuring-bind (operation queued start once twice ended)
                       (or (wm (lambda ()
                                 (let* ((float (c:float-of-window *world* a))
                                        (op (start-pointer-op seat :move a))
                                        (queued (and (r::server-pending-manage-work
                                                      *server*)
                                                     t))
                                        (from (c:copy-rect (c:float-rect float))))
                                   (apply-pointer-delta seat 40 25)
                                   (let ((once (c:copy-rect (c:float-rect float))))
                                     (apply-pointer-delta seat 40 25)
                                     (let ((twice (c:copy-rect (c:float-rect float))))
                                       (end-pointer-op seat)
                                       (list op queued from once twice
                                             (r::seat-pointer-op seat)))))))
                           (list nil nil nil nil nil :unrun))
                     (check operation "a pointer move operation starts on the seat")
                     ;; op_start_pointer IS MANAGE-SEQUENCE-ONLY AND ITS ONLY
                     ;; CALLER IS AN EVENT HANDLER.  Sent directly it was
                     ;; refused, logged and lost, so river never entered
                     ;; pointer-op mode, never sent an op_delta, and Super+drag
                     ;; did nothing at all -- in silence, for the second time and
                     ;; for a different reason than the first.  The queue is the
                     ;; observable proof that it waits for a sequence instead.
                     (check queued
                            "with its manage-only half queued rather than refused")
                     (when (and start once twice)
                       (check (and (= (c:rect-x once) (+ 40 (c:rect-x start)))
                                   (= (c:rect-y once) (+ 25 (c:rect-y start))))
                              "a cumulative delta of 40,25 moves it exactly that far")
                       ;; The same delta again must not move it twice: that is
                       ;; the difference between cumulative and incremental, and
                       ;; it is the drift the struct's docstring is about.
                       (check (c:rect-equal once twice)
                              "and repeating it does not move it again")
                       ;; AND THE DRAG IS ON THE UNDO RING (#147), as ONE step
                       ;; rather than one per motion event: river sends a delta
                       ;; per event, and end-pointer-op is the one moment the
                       ;; rectangle is final.  A float is not in the tree, so the
                       ;; signature that decides whether a step happened had to
                       ;; grow a second half for this to be recorded at all.
                       (verb "undo")
                       (let ((back (c:float-of-window *world* a)))
                         (check (and back (c:rect-equal (c:float-rect back) start))
                                "and one undo puts the whole drag back"))
                       (verb "redo")
                       (let ((again (c:float-of-window *world* a)))
                         (check (and again (c:rect-equal (c:float-rect again) twice))
                                "and redo returns it to where the hand left it")))
                     (check (null ended) "and releasing clears it from the seat"))
                   (settle)
                   (check (null (r::server-pending-manage-work *server*))
                          "and the manage sequence drained what the drag queued")
                   ;; And a resize, which is the half that informs the client
                   ;; that its size is about to change repeatedly.
                   (destructuring-bind (operation was now)
                       (or (wm (lambda ()
                                 (let* ((float (c:float-of-window *world* a))
                                        (op (start-pointer-op
                                             seat :resize a
                                             :edges (list :right :bottom)))
                                        (was (c:copy-rect (c:float-rect float))))
                                   (apply-pointer-delta seat 30 30)
                                   (let ((now (c:copy-rect (c:float-rect float))))
                                     (end-pointer-op seat)
                                     (list op was now)))))
                           (list nil nil nil))
                     (check operation "a pointer resize operation starts")
                     (when (and was now)
                       (check (> (c:rect-w now) (c:rect-w was))
                              "and dragging the right edge makes it wider: ~d -> ~d"
                              (c:rect-w was) (c:rect-w now))
                       (check (= (c:rect-x now) (c:rect-x was))
                              "without moving the edge that was not dragged")))
                   (settle))))
              ;; MAXIMIZE AND UNMAXIMIZE ARE EVENTS FROM RIVER whose answers are
              ;; manage-sequence-only requests (#155).  Calling the window's
              ;; event handler from this thread, outside any sequence, is the
              ;; same path river's dispatch takes.
              (wm (lambda ()
                    (let ((handler (r::evlambda-for-window a)))
                      (funcall handler :maximize-requested)
                      (funcall handler :unmaximize-requested))))
              (settle)
              (check (null (remove-if-not (lambda (line) (search "inform_" line))
                                          (logged-warnings)))
                     "maximize and unmaximize wait for a manage sequence")
              (verb "toggle-float")
              (check (not (c:window-floating-p a)) "toggle-float puts it back in the tree")
              (check (= 2 (on-screen-count)) "and the layout holds both again")
              ;; Fullscreen and minimize are window-management state, so a
              ;; command that sent its own requests worked from a key binding
              ;; and failed from a REPL.  These run from a REPL.
              (let* ((window (focused-window))
                     (before-sent (length *emitted*)))
                (verb "toggle-fullscreen")
                (check (c:window-fullscreen-p (focused-window))
                       "toggle-fullscreen reaches river from outside a sequence")
                (verb "toggle-fullscreen")
                (check (not (c:window-fullscreen-p (focused-window)))
                       "and back again")
                (check (settle) "leaving fullscreen settles")
                (let ((fresh (subseq *emitted* 0
                                     (max 0 (- (length *emitted*) before-sent)))))
                  ;; EXIT_FULLSCREEN makes position and dimensions undefined
                  ;; until the manager sends them again (#27).  The diff cache
                  ;; used to suppress all three because the values matched
                  ;; before fullscreen, leaving river's chosen geometry in
                  ;; place.
                  (check (member "WINDOW-EXIT-FULLSCREEN" fresh :test #'string=)
                         "exit_fullscreen went out")
                  (check (member "WINDOW-PROPOSE-DIMENSIONS" fresh :test #'string=)
                         "propose_dimensions went out after fullscreen")
                  (check (member "NODE-SET-POSITION" fresh :test #'string=)
                         "set_position went out after fullscreen"))
                ;; #27'S CONTRACT, WITHOUT A PRE-CAPTURED RECTANGLE.  This
                ;; compared the rect after the round trip with one remembered
                ;; before it, and that was two moments either side of the
                ;; client's asynchronous answer to PROPOSE_DIMENSIONS: a fast
                ;; run remembered the tiled rect and passed, a slow one
                ;; remembered the window's float-sized transient and failed.
                ;; What the exit contract actually promises is that the window
                ;; is placed by the layout again rather than left at river's
                ;; fullscreen geometry -- so ask the layout where the window
                ;; belongs *now* and compare with where the model says it is.
                (check (poll-until
                        (lambda ()
                          (wm (lambda ()
                                (let* ((leaf (c:leaf-holding
                                              (c:world-root *world*) window))
                                       (placement (and leaf
                                                       (find-if
                                                        (lambda (row)
                                                          (eq (first row) leaf))
                                                        (c:prop *world*
                                                                :last-placements)))
                                       (pane (third placement)))
                                  (and leaf pane
                                       (c:window-rect window)
                                       (c:rect-equal
                                        (r::place-rect (p:current-policy)
                                                       leaf pane window)
                                        (c:window-rect window))))))))
                       10)
                       "and the window's model rectangle is back where the ~
                        layout puts it, not left at river's fullscreen geometry"))
              (let ((window (focused-window)))
                (verb "minimize")
                (check (c:window-minimized-p window) "minimize takes a window off the screen")
                (check (null (r::emitted window :shown))
                       "and river was told to hide it")
                (verb "restore-last")
                (check (not (c:window-minimized-p window)) "and restore-last brings it back")
                (check (eq t (r::emitted window :shown))
                       "and river was told to show it again"))))))

       ;; ------------------------------------------------------------------
       (section "workspaces"
         (let ((a (window-named "latticewm-a" 1)))
           (cond
             ((null a) (missing "no window to send anywhere"))
             (t
              (let ((before (c:container-count (c:world-workspaces *world*))))
                (verb "new-workspace")
                (check (= (1+ before) (c:container-count (c:world-workspaces *world*)))
                       "new-workspace adds one: ~d -> ~d" before
                       (c:container-count (c:world-workspaces *world*))))
              (check (= 0 (on-screen-count))
                     "and the new one is empty, so nothing is on the screen")
              (check (= 2 (tree-window-count))
                     "though both windows still exist, on the workspace we left")
              ;; THE WINDOWS YOU WALKED AWAY FROM ARE NOT INVISIBLE PLACEMENTS,
              ;; THEY ARE ABSENT ONES.  OUTPUT-CONTENT hands the layout the
              ;; workspace the output is showing and no other, so nothing in the
              ;; placement walk mentions workspace 1 while you are on workspace
              ;; 2 -- and for the life of the project nothing hid them.  The
              ;; model was right and the screen was wrong, which is the whole
              ;; category of bug this file exists for.
              (check (poll-until (lambda () (null (r::emitted a :shown))) 5)
                     "and river was told to hide the window left behind")
              (verb "workspace" 1)
              (check (= 2 (on-screen-count)) "going back puts both back on screen")
              (check (poll-until (lambda () (eq t (r::emitted a :shown))) 5)
                     "and river was told to show them")
              ;; Stand on a window rather than on whatever the workspace's
              ;; own DESCEND-TO-LEAF chose.  The sections above leave empty
              ;; panes about, and sending an empty pane to another workspace is
              ;; a perfectly good thing to do and not what this is testing.
              (check (stand-on a) "standing on a window rather than a gap")
              (verb "send-to-workspace" 2)
              (check (= 1 (on-screen-count))
                     "send-to-workspace takes one with it")
              (verb "workspace" 2)
              (check (= 1 (on-screen-count)) "and it is there when you follow")
              ;; A WORKSPACE HOLDING ONE PANE USED TO DECLINE TO SEND IT: the
              ;; pane was the workspace's own child of the stack, and TREE-MOVE
              ;; would have deleted the workspace with it (#247).  The send now
              ;; moves the window and leaves the workspace standing in place as
              ;; an empty pane (D17/D19), so the screen the cursor still stands
              ;; on is empty and the window is on the target workspace.
              (verb "send-to-workspace" 1)
              (check (= 0 (on-screen-count))
                     "a workspace that is a single pane sends its window away")
              (check (= 2 (c:container-count (c:world-workspaces *world*)))
                     "and the workspace it emptied still stands at its index")
              (verb "workspace" 1)
              (check (= 2 (on-screen-count))
                     "and the sent window is there on the workspace it went to")
              ;; With more than one pane there is a path inside the workspace
              ;; to move, and standing on a window is what selects that pane.
              (check (stand-on a) "with somewhere to stand, the cursor is on a window")
              (verb "send-to-workspace" 2)
              (check (= 1 (on-screen-count)) "the pane still leaves")
              (verb "workspace" 2)
              (check (= 1 (on-screen-count)) "and is there when you follow")
              ;; Back to where the sections below expect them: both windows on
              ;; workspace 1, and that workspace on the screen.
              (verb "send-to-workspace" 1)
              (verb "workspace" 1)
              (check (= 2 (on-screen-count)) "and comes back")))))

       ;; ------------------------------------------------------------------
       (section "tags and named scratchpads"
         (let ((a (window-named "latticewm-a" 1)))
           (cond
             ((null a) (missing "no window to tag"))
             (t
              (check (stand-on a) "the cursor can be put on the window")
              (verb "tag-window" "music")
              (check (window-tagged-p a "music") "a real window takes a tag")
              (check (member a (windows-tagged "music"))
                     "and is found by it")
              (verb "focus-next")
              (verb "jump-to-tag" "music")
              (check (eq a (current-window)) "jump-to-tag goes back to it")
              (check (poll-until (lambda () (eq a (r::seat-focused (primary-seat)))) 5)
                     "and river was told to focus it")
              (verb "scratchpad-put" "notes")
              (check (c:window-minimized-p a) "scratchpad-put puts it away")
              (check (eql (normalize-tag "notes") (c:prop a :scratchpad))
                     "under the name it was given, normalised to ~s"
                     (c:prop a :scratchpad))
              (verb "scratchpad-show" "notes")
              (check (not (c:window-minimized-p a)) "and scratchpad-show gets it back")
              (verb "untag-window" "music")
              (check (not (window-tagged-p a "music")) "untag-window removes the tag")))))

       ;; ------------------------------------------------------------------
       ;; UNDO IS A COMMAND WRAPPER, so it covers commands a user writes as well
       ;; as the shipped ones -- which means it runs on every verb above and had
       ;; never once been run against a tree holding real windows.
       (section "undo"
         (let ((before (layout-shape)))
           (verb "split" :vertical)
           (let ((split (layout-shape)))
             (check (not (equal before split)) "a split changes the arrangement")
             (verb "undo")
             (check (equal before (layout-shape)) "undo puts it back")
             (check (= 2 (on-screen-count)) "with both windows still on screen")
             (verb "redo")
             (check (equal split (layout-shape)) "and redo does it again")
             (verb "undo")
             (check (equal before (layout-shape)) "and undo again")
             (check (settle) "and the screen follows the tree each time"))))

       ;; ------------------------------------------------------------------
       ;; THE STATE FILE, whose failure mode is silent data loss on restart and
       ;; which nothing had ever written from a live session.  A tag and a
       ;; named scratchpad are the two facts that are *not* in the tree, and
       ;; they are the two that went missing for the life of the project.
       (section "the saved layout"
         (let ((a (window-named "latticewm-a" 1))
               (path (merge-pathnames "layout.lisp" *scratch*)))
           (cond
             ((null a) (missing "no window, so nothing worth saving"))
             (t
              (check (stand-on a) "the cursor can be put on the window")
              (verb "tag-window" "saved")
              (check (window-tagged-p a "saved") "the window carries a tag")
              (check (wm (lambda () (save-state path))) "the layout writes out")
              (check (probe-file path) "to a file that exists")
              (let ((form (with-open-file (in path)
                            (let ((*package* (find-package :keyword)))
                              (read in nil nil)))))
                (check (consp form) "which reads back as one form")
                (check (eql r::+state-version+ (getf form :version))
                       "at the current version")
                (check (getf form :root) "with a tree in it")
                (check (assoc (c:output-name (current-output)) (getf form :outputs)
                              :test #'equal)
                       "and the output's workspace, keyed by the name river gave it")
                ;; The fact that is not in the tree.
                (let ((facts (getf form :windows)))
                  (check (assoc (c:window-identifier a) facts :test #'equal)
                         "and the window's own state, keyed by river identifier")
                  (let ((row (cdr (assoc (c:window-identifier a) facts :test #'equal))))
                    ;; BY NAME, because this is the file read back rather than
                    ;; the live window: a prompt tag is an uninterned symbol,
                    ;; the file prints it `#:SAVED' and the reader makes a new
                    ;; one.  The tag and the name are one thing (#87); the
                    ;; symbol in the file is not the symbol in memory.
                    (check (member (normalize-tag "saved") (getf row :tags)
                                   :test #'r::tag-name=)
                           "including the tag, which is not part of any node"))))
              ;; And back in.  The windows are the same live windows, so this is
              ;; the restart path minus the process boundary.
              (wm (lambda () (untag-window "saved")))
              (check (not (window-tagged-p a "saved")) "the tag can then be removed")
              (check (wm (lambda () (load-state path))) "the file loads again")
              ;; THE HOOK A POLICY WITH A SHAPE NEEDS.  The restore replaces
              ;; the tree wholesale, so anything the configuration built is
              ;; thrown away and :LAYOUT-RESTORED is the only chance to put it
              ;; back -- without it, enabling the lattice in a config file left
              ;; the policy saying `lattice' and every cell command answering
              ;; NIL.  It is the one hook of the eighteen with a consumer in
              ;; the shipped extension, and nothing had ever watched it fire.
              (check (fired :layout-restored)
                     ":layout-restored ran, so a policy that needs a shape ~
                      gets to re-establish it")
              (settle)
              (check (window-tagged-p a "saved")
                     "and the tag comes back with it")
              (check (= 2 (on-screen-count))
                     "with both windows still placed")
              (wm (lambda () (untag-window "saved")))))))

       ;; ------------------------------------------------------------------
       ;; THE CONTROL SOCKET, which is how a script drives a running window
       ;; manager and which had no test of any kind.  Its whole contract is one
       ;; form in, one line out, whatever happens — including for a form that
       ;; does not read, one that signals, and one that never returns.
       (section "the control socket"
         (let ((path (namestring (merge-pathnames "control.sock" *scratch*))))
           (setf *ipc-socket* path)
           (check (start-ipc-server) "the control socket opens at ~a" path)
           (check (probe-file path) "and the socket file exists")
           (flet ((ask (form)
                    (string-trim '(#\Newline #\Space)
                                 (with-output-to-string (out)
                                   (ipc-evaluate (list form) :path path :stream out)))))
             (check (equal "(:ok 3)" (ask "(+ 1 2)"))
                    "a form goes in and one line comes out: ~s" (ask "(+ 1 2)"))
             (check (search ":ok" (ask "(length (all-windows))"))
                    "it can see the live world")
             (let ((answer (ask "(run-command \"focus-next\")")))
               (check (search ":ok" answer)
                      "and run a command on the window manager thread: ~s" answer))
             ;; (CAR 5) rather than a call to something undefined, which is the
             ;; other obvious choice: EVAL compiles, and compiling a call to a
             ;; function that does not exist prints eight lines of SBCL
             ;; style-warning into the middle of a test run.  A green run that
             ;; looks like a broken one is a cost with no benefit -- and the
             ;; undefined-function hint itself is a pure function over a
             ;; condition, which belongs in tests/ where it is cheaper.
             (let ((answer (ask "(car 5)")))
               (check (search ":error" answer)
                      "a form that signals answers with an error rather than silence"))
             (let ((answer (ask "(")))
               (check (search ":error" answer)
                      "and so does a form that does not even read"))
             ;; ONE FORM IN, ONE LINE OUT HAS TWO HALVES, and only the second
             ;; was ever checked (#100).  A single --eval argument holding two
             ;; forms used to evaluate the first one, print its value and exit
             ;; 0 -- a script told a command succeeded that had done half the
             ;; work.  Both halves are asserted here: the answer names the rule,
             ;; and the first form did not run, because `nothing was run' is what
             ;; it says.
             (let ((before p:*outer-gaps*))
               (let ((answer (ask "(setf *outer-gaps* 8) (relayout :force t)")))
                 (check (search ":error" answer)
                        "two forms on one line are an error: ~s" answer)
                 (check (search "one form per line" answer)
                        "and the answer names the rule rather than half-running it")
                 (check (eql before p:*outer-gaps*)
                        "with neither form run, so the answer is true of the line")))
             (let ((answer (ask "(list 1 2 3)")))
               (check (= 1 (count #\Newline (concatenate 'string answer (string #\Newline))))
                      "and every answer is exactly one line"))
             ;; THE FAILURE MODE THE PARAGRAPH ABOVE PROMISES AND DID NOT CHECK:
             ;; a form that never returns.  Before #85 it answered and then
             ;; kept running in the window manager thread — which is the event
             ;; loop — so the next form queued behind a loop that never ended.
             ;; tests/test-ipc.lisp checks the same thing against a fake
             ;; thread; this is the end-to-end half, and it is the only place
             ;; that can show the *real* event loop running again.
             (let ((saved *ipc-timeout-seconds*))
               (unwind-protect
                    (progn
                      ;; The deadline is read by the accepting thread, so it is
                      ;; the global that has to change, not a binding here.
                      (setf *ipc-timeout-seconds* 1)
                      ;; A client that waits forever for an answer hangs the
                      ;; suite on the very bug it exists to catch, which is the
                      ;; worst way to fail.
                      (flet ((ask-within (seconds form)
                               (handler-case
                                   (sb-ext:with-timeout seconds (ask form))
                                 (sb-ext:timeout () nil))))
                        (let ((answer (ask-within 15 "(loop)")))
                          (check (and answer (search ":error" answer))
                                 "a form that never returns is answered: ~s" answer)
                          (check (and answer (search "abandoned" answer))
                                 "and says the form was abandoned, not that the thread was wedged: ~s"
                                 answer))
                        (check (search "(:ok 3)" (ask-within 5 "(+ 1 2)"))
                               "and the next form runs, because the event loop was freed")))
                 (setf *ipc-timeout-seconds* saved))))
           (stop-ipc-server)
           (setf *ipc-socket* nil)
           (check (not (probe-file path)) "and stopping it takes the socket away")))

       ;; ------------------------------------------------------------------
       ;; INPUT CONFIGURATION.  THE ONLY PLACE THIS CAN BE CHECKED AT ALL:
       ;; three protocols were vendored into src/protocol/ and never compiled,
       ;; and nothing anywhere noticed -- not gate 1, which cannot see an XML no
       ;; component names; not gate 5, which counted only the three that were
       ;; named; not the unit suite, which constructs state and so can construct
       ;; a device without ever asking river for one.
       (section "input configuration"
         (let ((server *server*))
           (check (r::server-input-manager server) "river_input_manager_v1 is bound")
           (check (r::server-xkb-config server) "river_xkb_config_v1 is bound")
           ;; A HEADLESS BACKEND HAS NO INPUT DEVICES AT ALL -- wlroots creates
           ;; a virtual output and no virtual keyboard -- so what follows is
           ;; conditional and says so when it cannot run.  The device path is
           ;; exercised for real by running nested under an ordinary session
           ;; (WLR_BACKENDS=wayland), where river makes one virtual device per
           ;; capability of the parent seat.  It is not done here because
           ;; `make check' would then open a window on whatever desktop it was
           ;; run from.
           (let ((devices (poll-until (lambda () (c:world-inputs *world*)) 3)))
             (cond
               ((null devices)
                (skip "the headless backend has no libinput devices, so no ~
                       device was configured"))
               (t
                (check (some #'c:input-device-name devices)
                       "~d input device~:p, named: ~{~a~^, ~}"
                       (length devices)
                       (remove nil (mapcar #'c:input-device-name devices)))
                ;; Key repeat is river's own request rather than libinput's, so
                ;; it is the one setting a backend with no libinput behind it
                ;; can still take.
                (let ((keyboard (find :keyboard devices :key #'c:input-device-kind)))
                  (cond
                    ((null keyboard) (skip "no keyboard among them"))
                    (t
                     (setf *repeat-rate* 42 *repeat-delay* 250)
                     (wm (lambda () (apply-input-configuration)))
                     (check (eql 42 (c:input-device-setting keyboard :repeat-rate))
                            "and set_repeat_info was accepted at 42/s"))))))))
         (skip "the libinput half — tap, acceleration, click and scroll method ~
                — needs hardware behind the device"))

       ;; ------------------------------------------------------------------
       ;; THE LAYER SHELL, WITH A REAL PANEL ON IT.
       ;;
       ;; This section used to end in a structural skip: "no layer-shell client
       ;; is available headless, so the exclusive-zone arithmetic is
       ;; unexercised".  It was the one path in the program where the model was
       ;; right and the screen was never asked -- river computes the usable area
       ;; and sends non_exclusive_area, the hook turns it into edge numbers, and
       ;; the layout insets the tree by them, and all three were covered only by
       ;; constructing the rectangle they would have produced.
       ;;
       ;; A layer-shell client is a Wayland client, so it can be written in the
       ;; same Lisp as the test: tools/layer-shell-client/ connects on a display
       ;; connection of its own, binds zwlr_layer_shell_v1, makes one surface
       ;; with an exclusive zone and maps it with a wl_shm buffer.  Everything
       ;; below is then river's answer, and the window manager's answer to
       ;; river, measured rather than arranged.
       (section "the layer shell"
         (cond
           ((null (r::server-layer-shell *server*))
            (check nil "zwlr_layer_shell_v1 is bound"))
           (t
            (check t "zwlr_layer_shell_v1 is bound")
            (check (equal '(0 0 0 0) (layer-reserved-edges (current-output)))
                   "and with no panels running it reserves nothing")
            (let* ((output (current-output))
                   (whole (c:output-rect output))
                   (before (wm (lambda () (outer-rect (current-policy) output))))
                   (panel (handler-case
                              (lc:open-layer-client :namespace "latticewm-integration")
                            (error (condition)
                              (check nil "the headless layer-shell client connects: ~a"
                                     condition)
                              nil))))
              (when panel
                (unwind-protect
                     (progn
                       (check (lc:layer-client-create-panel panel :height 40)
                              "a layer-shell client maps a 40px panel on the top ~
                               edge")
                       (check (poll-until
                               (lambda ()
                                 (equal '(40 0 0 0)
                                        (wm (lambda ()
                                              (layer-reserved-edges
                                               (current-output))))))
                               10)
                              "and river's non_exclusive_area makes the output ~
                               reserve the strip the panel claimed")
                       ;; THE COMPOSITOR'S OWN NUMBER, not just what the hook
                       ;; derived from it: the area river said is left, in the
                       ;; output's global coordinates.
                       (let ((area (wm (lambda ()
                                         (c:prop (current-output)
                                                 :non-exclusive-area)))))
                         (check (and area
                                     (= (c:rect-x area) (c:rect-x whole))
                                     (= (c:rect-y area) (+ (c:rect-y whole) 40))
                                     (= (c:rect-w area) (c:rect-w whole))
                                     (= (c:rect-h area) (- (c:rect-h whole) 40)))
                                "as river's non_exclusive_area: the top 40px taken ~
                                 out, the rest left whole (~s)" area))
                       (check (settle)
                              "and a manage sequence laid out again")
                       ;; THE LAYOUT HONOURS IT.  The rectangle the tree is
                       ;; laid out in is what a person means by "windows sit
                       ;; above the bar", and it is the one number downstream of
                       ;; the hook that nothing in this file had ever read with
                       ;; a panel on screen.
                       (let ((after (wm (lambda ()
                                          (outer-rect (current-policy) output)))))
                         (check (= (c:rect-y after) (+ 40 (c:rect-y before)))
                                "so the rectangle the tree lays out in starts ~
                                 40px lower (~d -> ~d)"
                                (c:rect-y before) (c:rect-y after))
                         (check (= (c:rect-h after) (- (c:rect-h before) 40))
                                "and is 40px shorter (~d -> ~d)"
                                (c:rect-h before) (c:rect-h after))))
                  ;; The strip goes back when the panel does, or every section
                  ;; after this one would be laying out into a screen 40px
                  ;; shorter than the one it thinks it has.
                  (lc:close-layer-client panel)
                  (check (poll-until
                          (lambda ()
                            (equal '(0 0 0 0)
                                   (wm (lambda ()
                                         (layer-reserved-edges (current-output))))))
                          10)
                         "and when the panel hangs up, the reserved strip goes ~
                          with it")))))))

       ;; ------------------------------------------------------------------
       ;; THE EXTENSION, AND THE ONE REQUEST NOTHING HAD EVER SENT.
       ;;
       ;; P:CLIP-RECT is river's set_content_clip_box, which DESIGN calls the
       ;; best find in the whole protocol: a cell half over the viewport edge is
       ;; cropped *and its border is redrawn at the crop edge*, free, by the
       ;; compositor.  The lattice's method for it read a property that nothing
       ;; in the tree wrote, so it fell through to the shipped `nothing
       ;; overhangs, clip nothing' on every call for its entire life, and no unit
       ;; test could tell -- an absent property is a legal answer and NIL is a
       ;; legal return.  Gate 13 is the check for the property.
       ;;
       ;; THIS IS THE HALF ONLY A COMPOSITOR CAN SETTLE.  A clip box outside the
       ;; window's content is river's invalid_clip_box error, which does not
       ;; return a value -- it takes the connection down.  So the question "is
       ;; the box we compute one river will accept" cannot be asked of a model,
       ;; of a gate, or of a unit test, and it is the only question left once the
       ;; arithmetic is covered.  It is also the first time anything in this file
       ;; has run the extension against a real compositor at all.
       (section "the plane, and the clip box river accepts"
         (let ((a (window-named "latticewm-a" 1)))
           (cond
             ((null a) (missing "no window, so no cell to crop"))
             ((not (handler-case
                       (progn (handler-bind ((warning #'muffle-warning))
                                (asdf:load-system "lattice"))
                              t)
                     (error (condition)
                       (check nil "the lattice system loads: ~a" condition))))
              nil)
             (t
              (let ((area (outer-rect (current-policy) (current-output)))
                    (mode (late-value "lattice:*zoom-mode*"))
                    (width (late-value "lattice:*cell-width*"))
                    (height (late-value "lattice:*cell-height*")))
                (unwind-protect
                     (progn
                       ;; Three quarters of the plane's rect per cell, so the
                       ;; second of two cells is certain to hang over the edge
                       ;; whatever size the client decides to take.  Full height,
                       ;; so the overhang is on one axis and the numbers below
                       ;; say which.
                       (setf (late-value "lattice:*zoom-mode*") :fixed
                             (late-value "lattice:*cell-width*")
                             (floor (* 3 (c:rect-w area)) 4)
                             (late-value "lattice:*cell-height*") (c:rect-h area))
                       (check (wm (lambda ()
                                    (late-call "lattice:enable"
                                               :cols 2 :rows 1 :keys nil)))
                              "the lattice is enabled live, two cells wide")
                       (check (settle) "and the plane laid out")
                       (check (late-call "lattice:current-grid")
                              "the root of the workspace is a plane")
                       ;; THE STATUS LINE FITS THE SCREEN, and with the lattice
                       ;; loaded is exactly where it did not: the extension adds
                       ;; two facts to the key hint, taking it to about 130
                       ;; characters on a screen that holds 155 all told, and
                       ;; what the display showed was "...past a cell edge =
                       ;; next cel".  Measured against the width river gave us
                       ;; rather than a number chosen here.
                       (let* ((screen (c:output-rect (current-output)))
                              (columns (floor (- (c:rect-w screen) 16)
                                              (max 1 (r::text-width "m"))))
                              ;; With the hint on, which is the state a new user
                              ;; is in and the state the clipping was seen in.
                              ;; An earlier section opens the help overlay,
                              ;; which turns it off for the rest of the run.
                              (p::*keymap-ever-opened* nil)
                              ;; And with no message standing, or the message
                              ;; takes the last segment and the hint -- the
                              ;; long one, the one that was cut -- never gets
                              ;; asked for.  Enabling the lattice posts one.
                              (p::*echo-message* nil)
                              (segments (echo-content (current-policy) *world*
                                                      columns))
                              (drawn (+ (reduce #'+ (mapcar (lambda (segment)
                                                              (length (car segment)))
                                                            segments)
                                                :initial-value 0)
                                        (* 3 (max 0 (1- (length segments)))))))
                         (check (<= drawn columns)
                                "the status line fits the screen it is on: ~d ~
                                 columns of ~d, with the lattice's own hint on it"
                                drawn columns))
                       (check (stand-on a) "standing on the window")
                       (verb "move-to-cell" 1 0)
                       (check (settle) "and it is in cell 1,0, the trailing cell")
                       ;; C:WINDOW-RECT rather than RECT-OF, and the difference
                       ;; is the point of GRAVITY: the layout assigned the cell's
                       ;; rectangle, the client came back two pixels narrower
                       ;; than that, and PLACE-RECT centred the shortfall.  The
                       ;; clip box is computed against the rectangle the window
                       ;; actually got, which is the one river is being told
                       ;; about, so that is the one to compare with.
                       (let ((placed (c:window-rect a)))
                         (cond
                           ((null placed)
                            (check nil "the window still has a placement"))
                           ((<= (c:rect-right placed) (c:rect-right area))
                            ;; UNCOVERED, not SKIP: cropping the overhang is the
                            ;; only question this section exists to answer, and a
                            ;; client that happened to fit means it went unasked.
                            ;; Under strict that is a coverage hole, not a shrug.
                            (uncovered "the client took a size that fits inside ~
                                        the plane's rect, so the content-clip ~
                                        crop path never ran"))
                           (t
                            (check t "the cell overhangs the plane by ~d pixels"
                                   (- (c:rect-right placed) (c:rect-right area)))
                            (let ((clip (r::emitted a :clip)))
                              (check (and (consp clip) (= 4 (length clip)))
                                     "and a content clip box was sent: ~a" clip)
                              (when (and (consp clip) (= 4 (length clip)))
                                (destructuring-bind (x y w h) clip
                                  (declare (ignore y h))
                                  (check (= x (c:rect-x placed))
                                         "starting at the window's own left edge")
                                  (check (= w (- (c:rect-right area) x))
                                         "and ~d pixels wide: the part of it that ~
                                          is on screen" w)))
                              (check (settle)
                                     "and river accepted it -- another sequence ~
                                      completes")
                              (check (server-running *server*)
                                     "with the connection still up, so the box ~
                                      was in range")))))
                       ;; DRAGGING A TILED WINDOW ONTO ANOTHER CELL KEEPS IT
                       ;; IN ONE LEAF (#163).  The real drag floats the window
                       ;; (START-POINTER-OP), moves the pointer over the other
                       ;; cell, and the release hook docks it.  Left unfixed,
                       ;; the float left the old leaf in the tree and the dock
                       ;; added a second one, so the same river window was in
                       ;; two cells at once.
                       (let ((seat (primary-seat))
                             (policy (current-policy))
                             (grid (late-call "lattice:current-grid"))
                             (out (current-output))
                             (area (outer-rect (current-policy) (current-output))))
                         (cond
                           ((or (null seat) (null grid) (null out))
                            (skip "no seat or no plane, so no drag to a cell"))
                           (t
                            (let ((rects (late-call "lattice:cell-rects"
                                                    policy grid area)))
                              (wm (lambda ()
                                    (let* ((from (c:window-rect a))
                                           ;; THE WINDOW OVERHANGS THE OUTPUT in
                                           ;; this section's fixed-width plane,
                                           ;; and a press outside the output is
                                           ;; over no output -- so take the
                                           ;; point from the visible part.
                                           (visible (or (c:rect-intersect
                                                         from (c:output-rect out))
                                                        from))
                                           (sx (+ (c:rect-x visible)
                                                  (floor (c:rect-w visible) 2)))
                                           (sy (+ (c:rect-y visible)
                                                  (floor (c:rect-h visible) 2)))
                                           (dst (cdr (assoc (late-call "lattice:cell" 0 0)
                                                            rects :test #'equal)))
                                           (dx (- (+ (c:rect-x dst)
                                                     (floor (c:rect-w dst) 2))
                                                  sx))
                                           (dy (- (+ (c:rect-y dst)
                                                     (floor (c:rect-h dst) 2))
                                                  sy)))
                                      (p:pointer-press policy *world* sx sy :move)
                                      (r::start-pointer-op seat :move a)
                                      (p:run-hooks :pointer-moved (+ sx dx) (+ sy dy))
                                      (p:run-hooks :pointer-released :move)
                                      (r::end-pointer-op seat))))
                              (check (settle) "the drag-to-cell settles")
                              (check (not (c:window-floating-p a))
                                     "the dragged window is back in the tree, ~
                                      not left floating")
                              (check (null (c:duplicate-windows (c:world-root *world*)))
                                     "the dragged window is in one leaf, not two")
                              (check (= 1 (count a (c:node-windows (c:world-root *world*))))
                                     "and the tree holds one copy of it: ~d"
                                     (count a (c:node-windows (c:world-root *world*))))
                              (check (equal (late-call "lattice:cell" 0 0)
                                            (late-call "lattice:cell-holding" grid a))
                                     "and it landed in the cell the hand let go over")))))
                       ;; Put it back where the clip check left it.  The cursor
                       ;; may have been repaired off the window by the float's
                       ;; removal, so put it back on before asking verbs that act
                       ;; on the focused window.
                       (check (stand-on a) "the cursor can be put back on the window")
                       (verb "move-to-cell" 1 0)
                       (settle)
                       ;; ZOOMING OUT WHILE FULLSCREEN EXITS FULLSCREEN FIRST
                       ;; (#162).  Without it the fullscreen window stayed over
                       ;; the whole output, underneath the zoomed-out plane.
                       (verb "toggle-fullscreen")
                       (check (c:window-fullscreen-p a)
                              "toggle-fullscreen made the window fullscreen")
                       (multiple-value-bind (result settled) (verb "zoom-out")
                         (declare (ignore result))
                         (check settled "zooming out completes a round trip"))
                       (check (not (c:window-fullscreen-p a))
                              "and zooming out exited fullscreen first (#162)")
                       (let* ((grid (late-call "lattice:current-grid"))
                              (policy (current-policy))
                              (rects (late-call "lattice:cell-rects" policy grid area))
                              (address (late-call "lattice:cell-holding" grid a))
                              (cell-rect (cdr (assoc address rects :test #'equal))))
                         (check (and cell-rect (c:window-rect a)
                                     (c:rect-equal cell-rect (c:window-rect a)))
                                "and its window rectangle is its cell's rectangle"))
                       ;; Put the zoom back so the map section below sees the
                       ;; two-cell plane it set up.
                       (verb "zoom-in")
                       (settle)
                       ;; THE DRAWN MAP DOES NOT COVER THE ECHO AREA, and it
                       ;; did.  DRAW-MAP-ON laid its cells out in OUTER-RECT and
                       ;; then sized and committed its canvas at the whole
                       ;; output, so the background fill covered the strip the
                       ;; echo area had reserved and the status line was blank
                       ;; for as long as the map was up.  The policy was right
                       ;; and the screen was wrong, which is the one class of
                       ;; defect no unit test in this project can reach.
                       ;;
                       ;; The threshold is raised rather than the zoom driven
                       ;; out, because the map is a question about the size of a
                       ;; cell and this makes every cell too small by definition.
                       (let ((threshold (late-value "lattice:*map-threshold*")))
                         (unwind-protect
                              (progn
                                (setf (late-value "lattice:*map-threshold*")
                                      (1+ (c:rect-w area)))
                                (wm (lambda () (relayout :force t)))
                                (settle)
                                (let ((map (first (all-overlays :lattice/map)))
                                      (echo (first (all-overlays :echo))))
                                  (check map "the drawn map has an overlay of ~
                                              its own")
                                  (when (and map echo)
                                    (check (overlay-visible-p map)
                                           "and river is showing it")
                                    (let ((drawn (overlay-rect map))
                                          (strip (overlay-rect echo))
                                          (usable (outer-rect (current-policy)
                                                              (current-output))))
                                      (check (null (c:rect-intersect drawn strip))
                                             "and it does not touch the echo ~
                                              area's strip: map ~d..~d, status ~
                                              line ~d..~d"
                                             (c:rect-y drawn) (c:rect-bottom drawn)
                                             (c:rect-y strip) (c:rect-bottom strip))
                                      (check (and (= (c:rect-x drawn) (c:rect-x usable))
                                                  (= (c:rect-y drawn) (c:rect-y usable))
                                                  (= (c:rect-w drawn) (c:rect-w usable))
                                                  (= (c:rect-h drawn) (c:rect-h usable)))
                                             "because it is exactly the area the ~
                                              cells were laid out in")))))
                           (setf (late-value "lattice:*map-threshold*") threshold)
                           (wm (lambda () (relayout :force t)))
                           (settle))))
                  (setf (late-value "lattice:*zoom-mode*") mode
                        (late-value "lattice:*cell-width*") width
                        (late-value "lattice:*cell-height*") height)
                  (wm (lambda () (late-call "lattice:disable")))
                  (settle)))))))

       ;; ------------------------------------------------------------------
       ;; NOTHING IN THIS FILE HAD EVER CLOSED A WINDOW.  Every client it
       ;; launches sits still until the teardown terminates it, so the whole
       ;; removal path -- DETACH-WINDOW, the tree repair through the policy,
       ;; the focus that has to land somewhere -- ran in the unit suite against
       ;; constructed state and never once against a compositor.  The hook
       ;; ledger is what said so: :WINDOW-CLOSED is not a hook a headless
       ;; backend is unable to fire, it is one nothing had asked to fire.
       ;;
       ;; And `close' is the request FINDINGS records being refused on every
       ;; machine, silently, for a week: it is window-management state, it was
       ;; sent from an event handler, and river ignored it.  Super+q did
       ;; nothing at all until CLOSE-WINDOW-LATER put it in a sequence.
       (section "a window going away"
         (let ((window (open-window "latticewm-closing")))
           (cond
             ((null window)
              (missing "no terminal emulator on PATH, so no window to close"))
             (t
              (check (stand-on window) "the cursor is on the window to be closed")
              ;; WHAT THIS PROGRAM OWNS, AND WHERE THAT STOPS.  The close is a
              ;; window-management request, so the assertion is that it is
              ;; queued and that a sequence drains it -- which is the whole of
              ;; the bug FINDINGS records.  Whether the client then goes is the
              ;; *client's* decision: the protocol says in as many words that
              ;; "the window may ignore this request or only close after some
              ;; delay", and a check that waited for foot to agree would be
              ;; this project asserting on somebody else's program.  So the
              ;; window is made to go the commonest way a window goes -- the
              ;; application exits -- and what is asserted below is our own
              ;; removal path.
              (check (wm (lambda () (close-window-later window)))
                     "a close is queued for a manage sequence, which is the ~
                      only place river accepts one")
              (settle)
              (check (null (r::server-pending-closes *server*))
                     "and the sequence drained it, so the request was sent ~
                      rather than refused")
              (let ((process (first *clients*)))
                (when process (ignore-errors (uiop:terminate-process process :urgent t))))
              (check (poll-until (lambda () (not (c:window-live-p window))) 10)
                     "the client exits, river says `closed', and the window ~
                      stops being live")
              ;; POLLED, BECAUSE THE REMOVAL IS NOT THE SAME EVENT AS THE
              ;; DEATH.  WINDOW-LIVE-P goes false the moment river says
              ;; `closed'; taking the leaf out of the tree and running
              ;; :WINDOW-CLOSED happen on our side, just after.  Asserted flat,
              ;; these two raced that gap and failed in about half of all runs
              ;; -- which is worse than failing always, because a check that is
              ;; usually green is a check nobody believes when it goes red.
              ;; POLL-UNTIL is what this file already uses for exactly this, one
              ;; screen up, and its own docstring is about not confusing "has
              ;; not happened yet" with "did not happen".
              (check (poll-until (lambda ()
                                   (null (c:leaf-holding (c:world-root *world*) window)))
                                 5)
                     "the tree no longer holds it")
              (let ((firings (progn (poll-until (lambda ()
                                                  (find window (fired :window-closed)
                                                        :key #'first))
                                                5)
                                    (fired :window-closed))))
                (check (find window firings :key #'first)
                       ":window-closed ran, carrying the window that went")
                (check (every (lambda (given)
                                (and (= 1 (length given))
                                     (typep (first given) 'window)))
                              firings)
                       "with the one argument it declares, every time"))
              ;; The focus half, which is the regression this commit is for:
              ;; ON-WINDOW-CLOSE wrote WORLD-CURSOR directly and announced
              ;; nothing, so the commonest focus change in the program was
              ;; invisible to the hook documented for status bars.
              (check (fired :focus-changed)
                     "and the focus that had to move announced itself")))))

       ;; ------------------------------------------------------------------
       ;; A RESET MUST NOT DEPEND ON THE CLIENT OBEYING A CLOSE REQUEST.
       ;; `make sequences' resets the session between sequences by closing
       ;; every window and waiting for it to go; the protocol says a window
       ;; may ignore `close' or answer it late, and on a loaded runner one
       ;; foot did: the nightly stopped with `1 window would not close'.  A
       ;; stopped process can never answer -- SIGSTOP makes the late client
       ;; deterministic -- and CLOSE-ALL-WINDOWS ends it and waits only for
       ;; the window manager to forget the window.
       (section "a reset does not depend on the client obeying a close request"
         (let ((window (open-window "latticewm-deaf")))
           (cond
             ((null window)
              (missing "no terminal emulator on PATH, so there is no client to stop"))
             (t
              (let ((pid (poll-until (lambda () (client-pid window)) 5)))
                (check pid "river named the client's pid: ~a" pid)
                ;; Deaf on purpose: a stopped process reads no events, so the
                ;; close request is delivered and never answered.
                (when pid (ignore-errors (sb-posix:kill pid sb-posix:sigstop)))
                (let ((started (get-internal-real-time))
                      (terminated 0))
                  (setf terminated (close-all-windows :grace 1))
                  (check (zerop (length (all-windows)))
                         "no window was left, though the client never answered")
                  (check (plusp terminated)
                         "and the stopped client was ended, not waited on")
                  (check (< (- (get-internal-real-time) started)
                            (* 10 internal-time-units-per-second))
                         "and the reset did not wait out the client's silence")))))))

       ;; ------------------------------------------------------------------
       ;; SHUTDOWN RUNS ONCE.  QUIT and RESTART-WM each ran the hooks and saved
       ;; the layout, and START's UNWIND-PROTECT did both again on the way out,
       ;; so every exit ran every shutdown hook twice.  Harmless for the shipped
       ;; hooks; not harmless for a hook that flushes a file or posts a
       ;; notification, which is what a shutdown hook is for.
       (section "the requests this session sent are the ones the protocol declares"
         ;; THE RUNTIME HALF OF THE CENSUS.  tests/test-wire-census.lisp proves from
         ;; the source that every wrapper names a request the pinned protocol
         ;; declares; this proves the session actually used those wrappers and not
         ;; something else.  THE POPULATION IS EVERY CALL A WHOLE RUN MADE, which is
         ;; why it is read here, at the end, rather than in a section of its own.
         (let* ((emitted (remove-duplicates *emitted* :test #'string=))
                (table (read-alias-targets))
                (known (mapcar #'car table))
                (unknown (remove-if (lambda (name) (member name known :test #'string=))
                                    emitted)))
           (check (plusp (length *emitted*))
                  "the spy recorded nothing, so either the symbol-function seam is ~
                   not the one the runtime calls through, or no request was sent -- ~
                   ~d distinct wrappers seen" (length emitted))
           (check (> (length emitted) 20)
                  "a whole session sent ~d distinct requests, which is too few to ~
                   believe: the emitter alone sends tens" (length emitted))
           (check (null unknown)
                  "every wrapper the session called is one the wrapper table ~
                   defines.  Unknown: ~s" unknown)
           ;; And the mapping itself: every name the spy saw resolves to an
           ;; interface.request, which is what makes `declared' checkable at all.
           (let ((unmapped (remove-if (lambda (name)
                                        (cdr (assoc name table :test #'string=)))
                                      emitted)))
             (check (null unmapped)
                    "every recorded wrapper maps to an interface.request: ~s"
                    unmapped))
           (check (plusp (length known))
                  "the wrapper table was read from the source: ~d entries"
                  (length known))))

       (section "a live session saved and loaded comes back as the same tree"
         ;; THE REPLAY CLAIM WITH A COMPOSITOR IN THE LOOP.  tests/test-replay.lisp
         ;; checks the same property at the model level, where nothing is sent;
         ;; here the windows are real river windows with real identifiers, the
         ;; layout goes through the emitter, and the file is written and read by
         ;; the program's own SAVE-STATE / LOAD-STATE.
         (let ((window (open-window "latticewm-replay")))
           (cond
             ((null window)
              (missing "no terminal emulator on PATH, so there is no window to save"))
             (t
              (check (stand-on window) "the cursor is on the window that will be saved")
              (verb "split" :vertical)
              (settle)
              (let* ((path (merge-pathnames "replay-state.lisp"
                                            (uiop:ensure-directory-pathname *scratch*)))
                     (signature (lambda ()
                                  (wm (lambda ()
                                        (list (r::serialize-node (c:world-root *world*))
                                              (c:world-cursor *world*))))))
                     (before (funcall signature)))
                (check before "the live session has a state to save")
                (check (wm (lambda () (r::save-state path)))
                       "the session saves its layout")
                (check (probe-file path) "and the file is there")
                ;; Change the tree, so the comparison below is not a tautology.
                (verb "split" :horizontal)
                (settle)
                (let ((changed (funcall signature)))
                  (check (not (equal before changed))
                         "the live session changed shape after the save, so loading ~
                          is what puts it back")
                  (check (wm (lambda () (r::load-state path)))
                         "the saved layout loads back into the live session")
                  (settle)
                  (check (equal before (funcall signature))
                         "and the tree is the one the file recorded: ~s vs ~s"
                         before (funcall signature))))))))

       ;; ------------------------------------------------------------------
       ;; REPLAY EXPECTATION (#172).  A logged session writes its ending
       ;; snapshot beside the log, and `replay --expect' compares a replay's
       ;; ending state with it: policy class, cursor path, window set and
       ;; per-window rectangles.  This section exercises the same reader,
       ;; writer and comparator the tool uses, with real river windows.
       (section "a replay snapshot records the ending state beside a log"
         (unless (plusp (length (wm #'all-windows)))
           (open-window "latticewm-snapshot")
           (settle))
         (let* ((before (wm #'r::replay-snapshot-form))
                (path (merge-pathnames "replay-expectation.state.lisp"
                                       (uiop:ensure-directory-pathname *scratch*))))
           (check (plusp (length (getf before :windows)))
                  "the live session has windows to record in its snapshot")
           (check (wm (lambda () (r::save-replay-snapshot path)))
                  "the snapshot writes beside the log path")
           (let ((recorded (r::read-replay-snapshot path)))
             (check (not (eq recorded :unreadable))
                    "and reads back as a snapshot")
             (check (equal before recorded)
                    "the written snapshot is what the session was: ~s vs ~s"
                    before recorded)
             (multiple-value-bind (differences notes)
                 (r::replay-snapshot-differences recorded before)
               (check (null differences)
                      "comparing a session with its own snapshot reports no ~
                       difference: ~s" differences)
               (check (null notes) "and no notes: ~s" notes))
             ;; A moved window's rectangle must be a difference, not ignored.
             (let ((moved (copy-tree recorded)))
               (setf (getf (first (getf moved :windows)) :rect)
                     (list :x 999999 :y 0 :w 1 :h 1))
               (multiple-value-bind (differences notes)
                   (r::replay-snapshot-differences recorded moved)
                 (declare (ignore notes))
                 (check (plusp (length differences))
                        "a changed per-window rectangle is reported: ~s"
                        differences)))
             ;; A changed cursor is a difference.
             (let ((cursor-moved (copy-tree recorded)))
               (setf (getf cursor-moved :cursor) '(:nowhere))
               (multiple-value-bind (differences notes)
                   (r::replay-snapshot-differences recorded cursor-moved)
                 (declare (ignore notes))
                 (check (plusp (length differences))
                        "a changed cursor path is reported: ~s" differences)))
             ;; A snapshot from a policy class this image lacks skips only
             ;; the policy comparison and says so.
             (let ((absent (copy-tree recorded)))
               (setf (getf absent :policy) "NO-SUCH-PACKAGE:POLICY")
               (multiple-value-bind (differences notes)
                   (r::replay-snapshot-differences absent before)
                 (check (null differences)
                        "an absent policy class is not a window/cursor difference: ~s"
                        differences)
                 (check (some (lambda (note) (search "not present" note)) notes)
                        "and it is noted as skipped: ~s" notes))))))

       ;; ------------------------------------------------------------------
       ;; GESTURES (#177).  A compositor below 0.5.0 has no
       ;; river_touch_gestures_v1, so the hook ledger below used to skip the
       ;; five gesture hooks on every ordinary run.  Configure a gesture through
       ;; the real command path, drive the runtime's fired/stream seam, and
       ;; assert the configured command actually changed the session.  On a
       ;; river >= 0.5.0 also assert the compositor made a live gesture object.
       (section "a configured gesture runs its command and fires its hooks"
         (let* ((spec '(:fingers 4 :direction :right))
                (workspaces (lambda ()
                              (wm (lambda ()
                                    (let ((root (c:world-root *world*)))
                                      (if (typep root 'c:stack)
                                          (c:container-count root)
                                          1))))))
                (before (funcall workspaces)))
           (wm (lambda () (run-command "gesture" spec "new-workspace")))
           (settle)
           (let ((plan (wm (lambda ()
                             (find-if (lambda (p)
                                        (equal spec (list :fingers (getf p :fingers)
                                                          :direction (getf p :direction))))
                                      (p:gesture-plans))))))
             (check plan "the gesture is in the plan table after configuring it")
             (when plan
               (check (equal "new-workspace" (getf plan :command))
                      "with the command that was configured: ~s" (getf plan :command))
               (wm (lambda () (r::gesture-fired plan)))
               (settle)
               (check (= (1+ before) (funcall workspaces))
                      "firing the gesture ran its configured command (workspaces ~d -> ~d)"
                      before (funcall workspaces))
               (wm (lambda ()
                     (r::gesture-moved 12 -7)
                     (r::gesture-scaled 3/4)
                     (r::gesture-fingers-changed 4)
                     (r::gesture-finished plan)))
               (settle)
               (check (fired :gesture-start)
                      ":gesture-start was announced before the command")
               (check (fired :gesture-motion)
                      ":gesture-motion carried the stream's dx/dy")
               (check (fired :gesture-scale)
                      ":gesture-scale carried the pinch ratio")
               (check (fired :gesture-fingers)
                      ":gesture-fingers carried the touch count")
               (check (fired :gesture-end)
                      ":gesture-end carried the plan")
               (let ((protocol (wm (lambda ()
                                     (and r:*server*
                                          (r:server-touch-gestures r:*server*))))))
                 (cond
                   (protocol
                    (check (wm (lambda ()
                                 (some (lambda (seat)
                                         (not (null (c:prop seat :gestures))))
                                       (r:server-seats r:*server*))))
                           "river >= 0.5.0 holds a live river_touch_gesture_v1 ~
                            object for the configured plan"))
                   (t
                    (format t "  note  this river has no river_touch_gestures_v1; ~
                               the table and command path ran, but no gesture ~
                               object could be configured on the wire~%"))))))))

       ;; ------------------------------------------------------------------
       ;; THE SCREEN AS TEXT: what (screen-state) and (screen-text) report about
       ;; a live session, and that the pixel probe agrees with the op logs.
       (section "the screen as text"
         (wm (lambda () (setf *help-visible* nil)))
         (settle)
         (let* ((state (wm (lambda () (screen-state))))
                (output (first (all-outputs)))
                (output-row (first (getf state :outputs)))
                (surfaces (getf state :surfaces))
                (echo (find :echo surfaces
                            :key (lambda (row) (getf row :kind)))))
           (check (eql 1 (getf state :version))
                  "screen-state reports a version")
           (check (stringp (getf state :policy))
                  "the policy class is named")
           (check (= (length (getf state :outputs)) (length (all-outputs)))
                  "every output is reported")
           (check (and output output-row
                       (equal (list :x (c:rect-x (c:output-rect output))
                                    :y (c:rect-y (c:output-rect output))
                                    :w (c:rect-w (c:output-rect output))
                                    :h (c:rect-h (c:output-rect output)))
                              (getf output-row :rect)))
                  "with the rectangle the model has")
           (check (= (length (getf state :windows)) (length (all-windows)))
                  "every managed window is reported")
           (check echo "the echo overlay is reported")
           (check (and echo (eq t (getf echo :visible)))
                  "as visible")
           (check (and echo
                       (some (lambda (line) (plusp (length line)))
                             (getf echo :lines)))
                  "with the text its buffer holds")
           (check (null (getf state :paint-faults))
                  "no damage fault was recorded in a clean session")
           ;; screen-text: header and a grid with the window's app-id in it.
           (let* ((lines (wm (lambda () (screen-text))))
                  (app-id (and (getf state :windows)
                               (getf (first (getf state :windows)) :app-id))))
             (check (> (length lines) 5) "screen-text prints a grid")
             (check (search "output=" (first lines)) "under a header line")
             (let ((ids (mapcar (lambda (row) (getf row :app-id))
                                (getf state :windows))))
               (declare (ignore app-id))
               (check (some (lambda (line)
                              (some (lambda (id) (and id (search id line)))
                                    ids))
                            lines)
                      "at least one window appears labelled with its app-id: ~
                       ~s" ids))))
         ;; Help opens and closes; the snapshot sees the text go and the
         ;; surface leave the visible set.
         (verb "help")
         (let* ((state (wm (lambda () (screen-state))))
                (help (find :help (getf state :surfaces)
                            :key (lambda (row) (getf row :kind)))))
           (check (and help (eq t (getf help :visible)))
                  "opening help shows a :help surface")
           (check (and help
                       (some (lambda (line) (plusp (length line)))
                             (getf help :lines)))
                  "with key bindings as text"))
         (verb "help")
         (settle)
         (let* ((state (wm (lambda () (screen-state))))
                (help (find :help (getf state :surfaces)
                            :key (lambda (row) (getf row :kind)))))
           (check (or (null help) (not (getf help :visible)))
                  "closing help leaves no visible help surface"))
         ;; The pixel probe: every visible surface either matches its op log
         ;; or says why it cannot be replayed (a blit thumbnail).
         (let* ((probe (wm (lambda () (screen-probe))))
                (rows (getf probe :surfaces)))
           (check (some (lambda (row) (eq t (getf row :log-matches-p))) rows)
                  "the echo surface's pixels match its op log")
           (check (every (lambda (row)
                           (member (getf row :log-matches-p)
                                   '(t :unsupported)))
                         rows)
                  "no visible surface disagrees with its log: ~s" rows)))

       ;; ------------------------------------------------------------------
       ;; THE FLIGHT RECORDER.  A bounded ring of what happened and how long it
       ;; took, plus the live invariant check after every action.
       (section "the flight recorder"
         (wm (lambda () (journal-clear)))
         (verb "equalize")
         (let ((entries (wm (lambda () (journal 80)))))
           (check (some (lambda (e)
                          (and (eq :command (getf e :kind))
                               (string= "equalize" (getf e :label))
                               (numberp (getf e :ms))))
                        entries)
                  "a command wrote a :command entry naming it with a time")
           (check (some (lambda (e) (eq :sequence (getf e :kind))) entries)
                  "manage and render sequences wrote :sequence entries")
           (check (some (lambda (e) (eq :overlay (getf e :kind))) entries)
                  "an overlay commit wrote an :overlay entry")
           (check (notany (lambda (e) (eq :invariant (getf e :kind))) entries)
                  "and no invariant is reported broken in a clean session")))

       ;; ------------------------------------------------------------------
       ;; NO REQUEST WAS REFUSED FOR ITS SEQUENCE (#155).  Every refusal logs
       ;; at :WARN and is dropped, so this is the only place the whole run says
       ;; whether anything asked the wire at the wrong moment.
       (section "no request was refused for its sequence"
         (let ((refused (remove-if-not
                         (lambda (line)
                           (search "may only be sent during" line))
                         (logged-warnings))))
           (check (null refused)
                  "~d request~:p refused for sequence order~@[ (first: ~a)~]"
                  (length refused) (first refused))))

       (section "shutting down"
         (let* ((runs 0)
                ;; Bound once: REMOVE-HOOK compares with EQ, and (FUNCTION F)
                ;; on an FLET is not required to return the same object twice.
                (counter (lambda () (incf runs))))
           (add-hook :shutdown counter)
           (unwind-protect
                (progn
                  (wm (lambda () (run-shutdown-once)))
                  (wm (lambda () (run-shutdown-once)))
                  (check (= 1 runs)
                         "the shutdown hooks run once however many times ~
                          shutdown is asked for (~d run~:p)" runs))
             (remove-hook :shutdown counter)))
         (check (probe-file (state-file))
                "and the layout was written on the way out")
         (wm (lambda () (quit)))
         ;; THE THREAD, NOT THE SERVER OBJECT.  This asked whether
         ;; (SERVER-RUNNING *SERVER*) had gone false, and START's UNWIND-PROTECT
         ;; sets *SERVER* to NIL two lines after the loop it ends — so on a
         ;; quick shutdown the predicate was reading a slot off NIL, POLL-UNTIL
         ;; swallowed the type error, and the suite reported that QUIT had not
         ;; ended the session.  It failed *because* the shutdown was fast.
         ;;
         ;; The session ending is START returning, and START returning is this
         ;; thread finishing.  That fact is monotonic and survives the teardown,
         ;; which is what an assertion about a shutdown has to be made of.
         (check (poll-until (lambda ()
                              (not (sb-thread:thread-alive-p *wm-under-test*)))
                            10)
                "and QUIT ends the session")
         ;; AND WHY IT ENDED, which the sections after this one cannot assume:
         ;; with no window manager thread a queued thunk runs in the caller's
         ;; thread, so `it still answers' stopped being evidence of anything the
         ;; day that fallback landed.  The three ends are told apart by name.
         (check (eq :quit *session-end*)
                "and it says the session ended because it was asked to (~s)"
                *session-end*)
         ;; From here the session is over on purpose, so a section that finds no
         ;; window manager thread is not finding a crash (#148).
         (setf *session-expected-to-end* t))

       ;; ------------------------------------------------------------------
       ;; :USER-ACTIVITY is fired from the seat's own event path, and a
       ;; headless backend has no pointer to move and no key to press -- the
       ;; same shape as :POINTER-OP, which this file already drives directly
       ;; for exactly that reason.  What is under test is the contract: no
       ;; arguments, one firing per call, watchers see what was declared.
       (section "user activity"
         (let ((saw (wm (lambda () (run-hooks :user-activity) t))))
           (check saw "the hook runs against a live session")
           (check (fired :user-activity)
                  "and the watcher on it was handed nothing, as declared")))

       ;; ------------------------------------------------------------------
       ;; LAST, because it reads the whole run.  Every declared hook has had a
       ;; recorder on it since before START was called; this asks what each one
       ;; was handed and when, which is the half of a hook's contract that no
       ;; gate, no document and no unit test can reach.
       (section "the hooks, as a consumer sees them"
         (let ((declared (all-hooks))
               (seen 0))
           (dolist (row declared)
             (destructuring-bind (name documentation attached arguments) row
               (declare (ignore documentation attached))
               (let ((firings (fired name)))
                 (when firings
                   (incf seen)
                   ;; THE DECLARATION, CHECKED AGAINST THE CALL SITE THAT RAN.
                   ;; The compiler macro checks every literal RUN-HOOKS at
                   ;; build time; this checks the ones that actually fired, in
                   ;; the program, against the same declaration.
                   (check (every (lambda (given) (= (length given) (length arguments)))
                                 firings)
                          "~s fired ~d time~:p with the ~d argument~:p it declares"
                          name (length firings) (length arguments))))))
           (check (plusp seen) "~d of ~d declared hooks fired during this run"
                  seen (length declared))
           ;; AND THE ONES THAT DID NOT, which is the half that would have
           ;; caught the original state of this mechanism.  A hook that neither
           ;; fired nor is named as one a headless backend cannot produce is
           ;; a hook nothing in the project has ever executed.
           (dolist (row declared)
             (let ((name (first row)))
               (unless (or (fired name)
                           (member name +cannot-fire-headless+)
                           ;; Not an excuse this file gets to write down: it is
                           ;; recomputed from the version we bound at, so it
                           ;; excuses nothing on a river new enough to have
                           ;; driven the hook.
                           (member name (hooks-this-river-cannot-fire))
                           (member name
                                   (hooks-this-river-has-no-protocol-for)))
                 (check nil "~s never fired, and is not one a headless backend ~
                             is unable to fire.  Drive it, or say here why it ~
                             cannot be driven" name))))
           (dolist (name +cannot-fire-headless+)
             (unless (member name declared :key #'first)
               (check nil "~s is excused from firing and is not a declared ~
                           hook -- the excuse outlived the thing" name)))))

       (section "what the hooks were handed"
         ;; :STARTUP RAN BEFORE THE CONNECTION EXISTED, and said in its own
         ;; docstring that it ran after.  A hook nothing attaches to can say
         ;; anything about itself.
         (check *startup-saw* ":startup ran")
         (when *startup-saw*
           (check (getf *startup-saw* :server)
                  "with the compositor connection up, which is what it promises")
           (check (getf *startup-saw* :manager)
                  "and river_window_manager_v1 bound, so a hook can act on the ~
                   session rather than on an empty world"))

         ;; :OUTPUT-ADDED RAN AT THE MOMENT THE OBJECT WAS MADE, before the
         ;; position, the size and the wl_output join that carries the name and
         ;; the scale.  Read here at the moment of firing, not afterwards,
         ;; because afterwards they have all arrived either way.
         (check *outputs-as-announced* ":output-added ran for the headless output")
         (dolist (row *outputs-as-announced*)
           (destructuring-bind (name width height scale size-reported position-reported) row
             (check (and name (plusp (length name)))
                    "and the monitor already had its name: ~a" (or name "(none)"))
             (check (and (plusp width) (plusp height))
                    "and its size: ~dx~d" width height)
             (check size-reported
                    "and that size came from river, not the placeholder ~
                     rectangle")
             (check position-reported
                    "and the position came from river too")
             (check (and (realp scale) (plusp scale))
                    "and its scale: ~a" scale)))

         ;; :KEYBOARD-FOCUS-CHANGED did not exist.  :FOCUS-CHANGED reports the
         ;; cursor, and the cursor is a place -- focusing a float does not move
         ;; it, so the only focus hook there was could not tell a status bar
         ;; which window was about to receive the keystrokes.
         (let ((firings (fired :keyboard-focus-changed)))
           (check firings ":keyboard-focus-changed ran ~d time~:p" (length firings))
           (check (every (lambda (given)
                           (destructuring-bind (old new) given
                             (and (or (null old) (typep old 'window))
                                  (or (null new) (typep new 'window)))))
                         firings)
                  "with windows or NIL, NIL being the honest answer for an ~
                   empty pane rather than a missing value")
           (check (notany (lambda (given) (eq (first given) (second given))) firings)
                  "and never with the same window twice, because it fires off ~
                   the diff the runtime already had"))

         (let ((firings (fired :focus-changed)))
           (check firings ":focus-changed ran ~d time~:p" (length firings))
           (check (every (lambda (given) (every #'listp given)) firings)
                  "with two paths, which is what a place is"))

         ;; The seam a status bar, a notification popup or a minimap attaches
         ;; to, and the one hook in the system that four things used and
         ;; nothing documented until it was declared.
         (check (fired :draw-overlays)
                ":draw-overlays ran inside the render sequences, ~d time~:p"
                (length (fired :draw-overlays)))
         (check (fired :reserve-space)
                ":reserve-space was asked how much of the screen to keep ~
                 clear, ~d time~:p" (length (fired :reserve-space)))

         ;; The hooks a headless backend structurally cannot fire, reported one
         ;; by one, because "five did not fire" is a sentence somebody has to
         ;; go and decode.  Not fatal, and never made fatal: making them so
         ;; would only teach people to unset the variable.
         (dolist (name +cannot-fire-headless+)
           (unless (fired name)
             (skip "~s: nothing here can produce it -- no input devices, no ~
                    unpluggable monitor, no physical pointer.  Watched in ~
                    tools/hardware-check.lisp instead" name)))
         ;; And the ones this river is too old to drive, named the same way and
         ;; for the same reason -- but reported as a version gap, because that
         ;; is a thing the reader can act on and `no input devices' is not.
         (dolist (name (hooks-this-river-cannot-fire))
           (unless (fired name)
             (too-old "~s: this river binds at v~d, and what drives that hook ~
                       arrived in v~d" name *bound-wm-version*
                      +capture-sessions-since+)))
         ;; And the ones that need a protocol this river does not have at all.
         ;; Reported as a skip rather than a version gap: there is no number to
         ;; act on, there is a compositor release to upgrade to.
         (dolist (name (hooks-this-river-has-no-protocol-for))
           (unless (fired name)
             (skip "~s: needs river_touch_gestures_v1, which this river does ~
                    not offer (river 0.5.0 added it).  The table is still ~
                    planned and reported; nothing can fire" name)))))


  ;; --- teardown ---------------------------------------------------------
  (dolist (process *clients*)
    (ignore-errors (uiop:terminate-process process :urgent t)))
  (ignore-errors (stop-ipc-server))
  (when *river* (ignore-errors (uiop:terminate-process *river* :urgent t)))
  (ignore-errors (delete-file *display-file*))
  (when *display* (ignore-errors (delete-file (socket-path))))
  (when *scratch* (ignore-errors (uiop:delete-directory-tree
                                  (uiop:ensure-directory-pathname *scratch*)
                                  :validate t))))

;;; ================================================================ the report

(format t "~&~%======== INTEGRATION ========~%")
(format t "~d check~:p in ~d section~:p~%" *checks* (length *sections*))
(dolist (entry (reverse *sections*))
  (format t "  ~3d  ~a~%" (cdr entry) (car entry)))

(when *wm-gone*
  (format t "~%THE RUN STOPPED EARLY.  The session ended in the middle of it, so~%~
              the sections after that one did not run and this report is of~%~
              what came before.  That is one cause and not thirty-five, which~%~
              is how it used to read (#148).~%"))

(when *skipped*
  (format t "~%~d thing~:p a headless backend cannot have:~%" (length *skipped*))
  (format t "~{  skip  ~a~%~}" (reverse *skipped*)))

(when *older-river*
  (format t "~%~d thing~:p this river is too old to do~@[ (river_window_manager_v1 ~
             v~d, this build speaks up to v~d)~]:~%"
          (length *older-river*)
          *bound-wm-version*
          (and *bound-wm-version* r::+window-management-version+))
  (format t "~{  old   ~a~%~}" (reverse *older-river*)))

(when *missing*
  (format t "~%~d dependenc~:@p that should have been installed:~%" (length *missing*))
  (format t "~{  ~a~%~}" (reverse *missing*)))

(when *uncovered*
  (format t "~%~d interesting path~:p this run could not exercise~
             ~:[~; -- fatal, because strict is on~]:~%"
          (length *uncovered*) (strict-p))
  (format t "~{  ~a~%~}" (reverse *uncovered*)))

(when *failures*
  (format t "~%~d failure~:p:~%" (length *failures*))
  (format t "~{  FAIL  ~a~%~}" (reverse *failures*)))

;;; A GREEN RUN THAT VERIFIED NOTHING IS WORSE THAN A RED ONE.  Under
;;; LATTICEWM_REQUIRE_INTEGRATION a missing dependency is a failure, because the
;;; default state of a CI container is `no terminal emulator on PATH' and the
;;; sections that need one are most of this file.
(let ((fatal (or *failures* (and (strict-p) (or *missing* *uncovered*)))))
  (format t "~%~:[PASS~;FAIL~]~@[  (~a)~]~%"
          fatal
          (cond ((null fatal) nil)
                (*failures* nil)
                (t "dependencies missing under LATTICEWM_REQUIRE_INTEGRATION")))
  (sb-ext:quit :unix-status (if fatal 1 0)))

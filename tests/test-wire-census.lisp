;;;; tests/test-wire-census.lisp --- what river declares, and what this sends.
;;;;
;;;; THE OTHER DIRECTION OF GATE 8.  Gate 8 asks, for every interface this
;;;; program *handles events* on, whether every event river can send is answered
;;;; or ignored with a written reason.  It says nothing about requests -- the
;;;; messages this program sends -- and #155 is what that costs: overlay
;;;; set_position and inform_unmaximized were sent outside a sequence, refused,
;;;; logged, and lost.
;;;;
;;;; THE POPULATION IS THE ALIAS TABLE, and it is the right one because gate 22
;;;; makes it exhaustive: every request leaves through a wrapper named in
;;;; src/wire/wrappers.lisp, so the aliases ARE the message vocabulary of the
;;;; program.  Read out of the source rather than asked of the image, because an
;;;; alias is a NAME for a generated function and the name alone does not say
;;;; which interface it belongs to.
;;;;
;;;; TWO QUESTIONS, AND THE SECOND IS THE ONE WITH TEETH.
;;;;
;;;;   1. Every alias names a request the pinned XML declares.  This cannot fail
;;;;      today -- the ALIAS macro refuses an unknown symbol at compile time --
;;;;      but a re-vendor is exactly the moment a stale name would compile
;;;;      against a *different* vendored interface, so it is cheap to hold.
;;;;
;;;;   2. On every interface this program sends on, every request river declares
;;;;      is either one we send or one we have written down that we never send.
;;;;      That is a census, not a guess: thirteen requests on twenty-one
;;;;      interfaces, each with the reason in *UNSENT-REQUESTS*.  An interface we
;;;;      neither send on nor handle events on is out of scope by computation --
;;;;      the program does not talk to it -- which is why the list is thirteen
;;;;      lines and not two hundred.
;;;;
;;;; The allowlist carries the three checks the rest of the project uses: a
;;;; declared-but-unsent request with no entry fails; an entry for a request that
;;;; is now sent fails, so the list only shrinks; and an entry naming an
;;;; interface or request that does not exist fails, so it cannot drift into
;;;; promising things about ghosts.

(in-package #:latticewm/tests)
(in-suite wire-census)

;;; ------------------------------------------------------------------ the tree

(defun protocol-directory ()
  "Where the vendored protocol files are, wherever this is being run from.

LATTICEWM_ROOT is what tools/prelude.lisp exports for the gates, and it is what
the Makefile sets; the fallback is this file's own position in the tree, so a
suite loaded by ASDF from anywhere still finds the XML."
  (let* ((root (uiop:getenv "LATTICEWM_ROOT"))
         (from-root (and root (merge-pathnames "src/protocol/"
                                               (uiop:ensure-directory-pathname root))))
         (from-here (merge-pathnames "../../src/protocol/"
                                     (or *load-truename* *default-pathname-defaults*))))
    (cond
      ((and from-root (probe-file from-root)) from-root)
      (t from-here))))

(defun file-text (path)
  (with-open-file (in path :external-format :utf-8)
    (let ((text (make-string (file-length in))))
      (read-sequence text in)
      text)))

(defun declared-requests ()
  "Interface name -> the request names the pinned XML declares for it.

The same shape GATE 8's EVENTS-OF builds for events: find the interface's block,
then walk the requests inside it.  Kept separate from that one because this is a
test and the gate is a tool, and a shared helper would put test code in the
build's path."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (file (directory (merge-pathnames "*.xml" (protocol-directory))))
      (let ((text (file-text file))
            (at 0))
        (loop for hit = (search "<interface name=\"" text :start2 at)
              while hit
              do (let* ((start (+ hit 17))
                        (end (position #\" text :start start))
                        (interface (subseq text start end))
                        (tail (search "</interface>" text :start2 end))
                        (body (subseq text end (or tail (length text))))
                        (requests (gethash interface table)))
                   (loop with from = 0
                         for req = (search "<request name=\"" body :start2 from)
                         while req
                         do (let* ((rs (+ req 15))
                                   (re (position #\" body :start rs)))
                              (push (subseq body rs re) requests)
                              (setf from re)))
                   (setf (gethash interface table) requests)
                   (setf at end)))))
    table))

(defun aliased-requests ()
  "Every (INTERFACE . REQUEST) named by an (ALIAS ...) form in the wrappers.

Read as a form-per-form walk over the source, so a commented-out alias is not
counted and an alias inside a PROGN or a LET is.  The target's symbol name is
INTERFACE-NAME.REQUEST-NAME, which is the only place the interface is written
down -- the alias name itself says nothing about which object it belongs to."
  (let ((found '())
        (path (merge-pathnames
               "src/wire/wrappers.lisp"
               (uiop:ensure-directory-pathname
                (or (uiop:getenv "LATTICEWM_ROOT")
                    (merge-pathnames "../.."
                                     (or *load-truename*
                                         *default-pathname-defaults*)))))))
    (labels ((walk (form)
               (cond
                 ((and (consp form) (eq (first form) 'alias))
                    ;; (ALIAS NAME TARGET), so the target is the third element.
                    (let ((target (third form)))
                      (when (and (symbolp target) (position #\. (symbol-name target)))
                        (let* ((name (symbol-name target))
                               (dot (position #\. name)))
                          (push (cons (subseq name 0 dot) (subseq name (1+ dot)))
                                found)))))
                 ((consp form) (walk (first form)) (walk (rest form))))))
      (with-open-file (in path)
        (loop for form = (read in nil in)
              until (eq form in)
              do (walk form)))
      ;; Names come back as the reader interned them: uppercase, dashes.  The XML
      ;; says snake_case in lowercase, so this is where the two vocabularies meet
      ;; -- in one place, so a caller never has to know about it.
      (mapcar (lambda (pair)
                (cons (string-downcase (substitute #\_ #\- (car pair)))
                      (string-downcase (substitute #\_ #\- (cdr pair)))))
              (remove-duplicates found :test #'equal)))))

;;; --------------------------------------------------------------- the reasons

(defparameter *unsent-requests*
  '(("river_input_device_v1" "map_to_rectangle"
     . "Mapping a device into a rectangle is for a session that positions
pointers itself.  River places the pointer (SEAT-POINTER-WARP) and reports entry
and leave, so nothing here owns a device's coordinate space.")
    ("river_layer_shell_v1" "destroy"
     . "The layer-shell global is the compositor's object.  A client destroys the
surfaces it made (SHELL-SURFACE-DESTROY), not the global.")
    ("river_libinput_device_v1" "apply_accel_config"
     . "One profile and one speed are sent as set_accel_profile and
set_accel_speed (src/wire/wrappers.lisp:407-408).  apply_accel_config is the two
of them behind a result object, which is a second way to say the same thing and
one more object to keep alive.")
    ("river_pointer_binding_v1" "destroy"
     . "A pointer binding is DISABLED rather than destroyed
(POINTER-BINDING-DISABLE, src/wire/wrappers.lisp:353): river ignores a binding
whose modifiers are not held, so nothing leaks, and a binding destroyed on a
config reload would have to be re-created by hand at the next one.")
    ("river_shell_surface_v1" "sync_next_commit"
     . "Synchronised commits are for a client animating its own surface against
the compositor's rendering state.  Every request this program sends is already
inside a manage or render sequence (src/runtime/sequence.lisp), which is that
synchronisation.")
    ("river_touch_gestures_seat_v1" "set_arbitration_timeout"
     . "Arbitration decides how long the compositor waits before calling a touch
sequence a gesture rather than a drag.  That is the compositor's judgement; this
program asks for the gestures it wants and lets river decide what counts.")
    ("river_touch_gestures_v1" "destroy"
     . "The gestures global is the compositor's object.  The gesture objects made
from it are destroyed (GESTURE-DESTROY); the global is not.")
    ("river_window_manager_v1" "destroy"
     . "destroy is documented for after the finished event, and a session that has
received finished has already lost the object it would destroy.  Ending a session
is WM-EXIT-SESSION and the teardown stops with WM-STOP, both of which are
aliased.")
    ("river_window_v1" "get_decoration_above"
     . "Borders are asked for with WINDOW-SET-BORDERS (src/runtime/emit.lisp:521).
A decoration surface is for a client that draws its own titlebar, which this one
does not.")
    ("river_window_v1" "get_decoration_below"
     . "As above: borders arrive through WINDOW-SET-BORDERS, not through a
decoration surface.")
    ("river_xkb_bindings_v1" "destroy"
     . "The bindings global is the compositor's object.  The seat made from it is
destroyed (BINDINGS-SEAT-DESTROY, src/wire/wrappers.lisp:312).")
    ("river_xkb_config_v1" "destroy"
     . "The config object is asked for a keymap and left alive: destroy is
documented for after the finished event, and the session ends long before that
would matter.")
    ("river_xkb_config_v1" "stop"
     . "stop says no more events are wanted on the object.  The keyboard layout
events are wanted for the life of the session -- input configuration is re-read
on a reload."))
  "Requests river declares on interfaces this program sends on, that it never sends.

Each entry is (INTERFACE REQUEST . \"why never\"), matched on the XML's own
lowercase snake_case spelling.  The three checks around it are the project's:
an unsent request with no entry fails, an entry for a request that is now sent
fails (the list only shrinks), and an entry naming an interface or a request the
XML does not declare fails.")

(defun unsent-reason (interface request)
  "The written reason INTERFACE.REQUEST is never sent, or NIL."
  (cddr (find-if (lambda (entry)
                   (and (string= (first entry) interface)
                        (string= (second entry) request)))
                 *unsent-requests*)))

;;; ------------------------------------------------------------------ the tests

(test every-alias-names-a-request-the-pinned-xml-declares
  "The alias table against the vendored protocol, both read from the tree.

A stale alias would compile against a re-vendored interface and then be refused at
runtime, logged by BEST-EFFORT and otherwise silent -- which is the failure mode
#155 is about."
  (let ((declared (declared-requests))
        (aliases (aliased-requests)))
    (is (plusp (length aliases)) "the alias table was read: ~d entries"
        (length aliases))
    (is (plusp (hash-table-count declared)) "the protocol was read: ~d interfaces"
        (hash-table-count declared))
    (dolist (pair aliases)
      (let* ((interface (car pair))
             (request (cdr pair))
             (requests (gethash interface declared)))
        (is-true requests
                 "~a.~a is aliased and the pinned XML has no interface ~a"
                 interface request interface)
        (is-true (member request requests :test #'string=)
                 "~a.~a is aliased and not declared (the interface declares ~
                  ~{~a~^ ~})"
                 interface request requests)))))

(test every-request-on-an-interface-we-send-on-is-sent-or-explained
  "The census: thirteen known-unsent requests, and nothing else unaccounted for.

THE POPULATION IS COMPUTED TWICE and the two halves meet here: the interfaces come
from the alias table (the ones this program sends on), the requests from the pinned
XML (what river declares on each).  An interface the program never talks to is
absent from both, which is why this needs no line saying so."
  (let* ((declared (declared-requests))
         (aliases (aliased-requests))
         (sent (make-hash-table :test #'equal)))
    (dolist (pair aliases)
      (setf (gethash (cons (car pair) (cdr pair)) sent) t))
    (let ((unsent '()))
      (dolist (pair aliases)
        (let* ((interface (car pair))
               (requests (gethash interface declared)))
          (dolist (request requests)
            (unless (gethash (cons interface request) sent)
              (pushnew (cons interface request) unsent :test #'equal)))))
      (is (plusp (length unsent))
          "the census found unsent requests to account for: ~d" (length unsent))
      ;; 1. every unsent request is explained.
      (dolist (pair unsent)
        (is-true (unsent-reason (car pair) (cdr pair))
                 "~a.~a is declared, this program never sends it, and nothing ~
                  here says why.  Either send it or add the reason"
                 (car pair) (cdr pair)))
      ;; 2. no entry is for something we now send -- the list only shrinks.
      (dolist (entry *unsent-requests*)
        (let ((pair (cons (first entry) (second entry))))
          (is-false (gethash pair sent)
                    "~a.~a is listed as never sent and IS sent now.  Delete the ~
                     entry, and the reason with it"
                    (car pair) (cdr pair))
          ;; 3. and no entry is about a ghost.
          (let ((requests (gethash (car pair) declared)))
            (is-true requests
                     "~a.~a is listed as never sent, and the pinned XML has no ~
                      interface ~a" (car pair) (cdr pair) (car pair))
            (is-true (member (cdr pair) requests :test #'string=)
                     "~a.~a is listed as never sent, and the interface does not ~
                      declare ~a" (car pair) (cdr pair) (cdr pair))))))))

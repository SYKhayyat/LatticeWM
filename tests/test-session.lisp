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

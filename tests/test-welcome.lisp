;;;; tests/test-welcome.lisp --- The first screen, and the marker that makes
;;;; it first-only.
;;;;
;;;; The welcome page is deliberately shown once: a repeat on every start is a
;;;; screen a person cannot dismiss forever.  The marker's location and the
;;;; order in which it is written are the whole of the mechanism, and both are
;;;; state a test can arrange without a compositor.

(in-package #:latticewm:tests)
(in-suite welcome)

(defmacro with-a-fresh-state-directory ((directory) &body body)
  "Run BODY with XDG_STATE_HOME pointing at a new private directory.
The environment is process state, so it is restored whether BODY returns or
signals."
  (let ((old (gensym "OLD-STATE-HOME")))
    `(let* ((,directory (fresh-temporary-directory))
            (,old (uiop:getenv "XDG_STATE_HOME")))
       (sb-posix:setenv "XDG_STATE_HOME" (namestring ,directory) 1)
       (unwind-protect (progn ,@body)
         (if ,old
             (sb-posix:setenv "XDG_STATE_HOME" ,old 1)
             (sb-posix:unsetenv "XDG_STATE_HOME"))))))

(test the-marker-lives-under-the-state-directory
  (with-a-fresh-state-directory (directory)
    (is (equal (append (pathname-directory directory) '("latticewm"))
               (pathname-directory (r:welcome-marker)))
        "the marker is in the state directory's latticewm subdirectory, like
the saved layout")
    (is (string= "welcome-seen" (file-namestring (r:welcome-marker))))))

(test the-first-run-writes-the-marker-and-shows-the-page-once
  (with-a-fresh-state-directory (directory)
    (unwind-protect
         (let ((p:*welcome-on-first-run* t)
               (r::*wakeup-pending* nil))
           (r:stop-all-animations)
           (setf p:*help-visible* nil)
           (is (not (probe-file (r:welcome-marker)))
               "nothing has been shown yet")
           (is-true (r:maybe-show-welcome) "the first start answers that it showed it")
           (is-true (probe-file (r:welcome-marker))
                    "the marker is written before the overlay goes up")
           (is (equal "Welcome to LatticeWM" (car p:*help-visible*))
               "and the welcome page is the one shown")
           (is-true (r:animation-clock-running-p) "the page fades in like any other")
           (setf p:*help-visible* nil)
           (is (null (r:maybe-show-welcome))
               "a second start is silent")
           (is (null p:*help-visible*)
               "and does not put the page back up"))
      (r:stop-all-animations)
      (setf p:*help-visible* nil))))

(test the-option-suppresses-the-welcome-and-leaves-no-marker
  "Turning the welcome off must not record that it was shown: turning it back
on later should show it once, not find a marker that says it already did."
  (with-a-fresh-state-directory (directory)
    (let ((p:*welcome-on-first-run* nil))
      (is (null (r:maybe-show-welcome)))
      (is (not (probe-file (r:welcome-marker)))))))

;;;; tools/test.lisp --- Run the whole suite and exit non-zero on failure.
;;;;
;;;; THE LATTICE IS IN THIS RUN, and it was not.  `make test' loaded
;;;; "latticewm/tests" alone, so the flagship tier-3 extension — 1500 lines,
;;;; the entire proof that the extension story works — had no test executed by
;;;; the command everybody runs.  The headline check count covered the core
;;;; and said so nowhere.
;;;;
;;;; THE SUITE OWNS ITS STATE AND NOT THE DEVELOPER'S (#174).  State paths
;;;; (layout, log, scratchpad claims, tags) resolve $XDG_STATE_HOME at call
;;;; time, so an unredirected suite writes into the real
;;;; ~/.local/state/latticewm: the log grew with the suite's own output and
;;;; scratchpad-claims.lisp was rewritten.  The integration harness already
;;;; redirected it; this file did not, so the fix is the same one line here.
;;;; The property is about the run rather than about any function in it, so
;;;; the check is here too: the ambient state directory is snapshotted before
;;;; the redirect and compared after the suite.
(require :asdf)
(require :sb-posix)

;;; ------------------------------------------------- a state directory of our own

(defun ambient-state-directory ()
  "Where a real session keeps its files, read before we redirect anything."
  (merge-pathnames
   "latticewm/"
   (or (uiop:getenv-absolute-directory "XDG_STATE_HOME")
       (merge-pathnames ".local/state/" (user-homedir-pathname)))))

(defun snapshot-state-directory (dir)
  "A sorted (name size mtime) list for every file directly under DIR, or NIL
when DIR does not exist.  Sizes and write dates catch the log growing and the
claims file being rewritten; names alone would miss both."
  (when (probe-file dir)
    (sort (loop for path in (uiop:directory-files dir)
                collect (list (namestring (file-namestring path))
                              (with-open-file (in path :element-type '(unsigned-byte 8))
                                (file-length in))
                              (file-write-date path)))
          #'string< :key #'first)))

(defparameter *ambient-state-directory* (ambient-state-directory)
  "Where a real session keeps its files, resolved before the redirect so the
end-of-run check still looks at the developer's directory and not at ours.")

(defparameter *ambient-state-before* (snapshot-state-directory *ambient-state-directory*)
  "The ambient state directory as it was before the suite ran (#174).")

(defparameter *test-state-directory*
  (format nil "/tmp/latticewm-test-~d/" (sb-posix:getpid))
  "A directory of our own, so a developer's real session is neither read nor
written by the test suite.")

(ensure-directories-exist *test-state-directory*)
(sb-posix:setenv "XDG_STATE_HOME" *test-state-directory* 1)

;;; ------------------------------------------------- the suites

(defun extension-asds ()
  "Every extension .asd under extensions/, with its directory."
  (sort (loop for asd in (directory (merge-pathnames "extensions/*/*.asd"
                                                     *default-pathname-defaults*))
              collect (cons (pathname-name asd) (directory-namestring asd)))
        #'string< :key #'car))

;; The same registration tools/build.lisp does, repeated here because `make
;; test' does not run `make build' first on every path to this file.
(dolist (entry (extension-asds))
  (pushnew (cdr entry) asdf:*central-registry* :test #'equal))

(defun run-suites ()
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system "latticewm/tests")
    ;; The lattice suite depends on the core suite's fixtures, so it loads
    ;; second.  Absent lattice.asd this degrades to the core alone rather than
    ;; failing, because the core running without the lattice is gate 4's whole
    ;; point and a test harness that contradicted it would be lying.
    (if (asdf:find-system "lattice/tests" nil)
        (asdf:load-system "lattice/tests")
        (format t "~&note: lattice/tests not found; running the core suite only~%"))
    ;; And every promoted extension's suite, for the reason the lattice is here:
    ;; an extension whose tests nothing loads is an extension whose tests
    ;; nobody runs.  Each registers itself with RUN-ALL when it loads, so this
    ;; file needs no list of names to go stale.
    (dolist (entry (extension-asds))
      (let ((tests (concatenate 'string (car entry) "/tests")))
        (if (asdf:find-system tests nil)
            (asdf:load-system tests)
            (format t "~&note: ~a not found; its suite will not run~%" tests)))))
  (funcall (read-from-string "latticewm/tests:run-all")))

;;; ------------------------------------------------- the verdict

(defun state-changed-reasons (before after)
  "Every difference between two state-directory snapshots, as strings."
  (append
   (loop for (name size mtime) in after
         for old = (find name before :key #'first :test #'string=)
         when (null old)
           collect (format nil "~a appeared (~d bytes)" name size)
         when (and old (not (equal old (list name size mtime))))
           collect (format nil "~a changed: ~d/~d bytes/mtime -> ~d/~d"
                           name (second old) (third old) size mtime))
   (loop for (name) in before
         unless (find name after :key #'first :test #'string=)
           collect (format nil "~a was deleted" name))))

(let ((ok-and-n (multiple-value-list (run-suites))))
  (let* ((ok (first ok-and-n))
         (n (second ok-and-n))
         (ambient-dir *ambient-state-directory*)
         (leaks (state-changed-reasons
                 *ambient-state-before*
                 (snapshot-state-directory ambient-dir))))
    (when leaks
      (setf ok nil)
      (format t "~&~%======== SUITE HYGIENE ========~%~
                 the suite wrote into ~a:~%~
                 ~{  ~a~%~}"
              ambient-dir leaks))
    (ignore-errors
      (uiop:delete-directory-tree
       (uiop:ensure-directory-pathname *test-state-directory*)
       :validate t :if-does-not-exist :ignore))
    (format t "~&~%======== TESTS ========~%~d check~:p, ~:[FAIL~;PASS~]~%" n ok)
    (sb-ext:quit :unix-status (if ok 0 1))))

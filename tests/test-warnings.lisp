;;;; tests/test-warnings.lisp --- gate 1's own ruling, asked as a function.
;;;;
;;;; #173: gate 1 was red on a cold FASL cache and green on the next run with
;;;; no code change, because six ON-PACKAGE-VARIANCE warnings from compile-
;;;; then-load were treated as fatal when the cache was cold.  The fix makes
;;;; the gate's classifier (tools/warnings.lisp) say "benign" for the two
;;;; messages that mean "this file was compiled and loaded into one image" —
;;;; redefinitions and package variance — while a genuine warning stays fatal.
;;;;
;;;; The property is about which messages count, so it is asked of the
;;;; classifier directly: a package-at-variance condition and a real warning
;;;; go in, and the two rulings come out.

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; The classifier is a tool file loaded by the build script, not part of any
  ;; system, so the suite loads it from the project root the same way the build
  ;; does.
  (load (merge-pathnames "tools/warnings.lisp"
                         (or (asdf:system-source-directory "latticewm")
                             *default-pathname-defaults*))))

(in-package #:latticewm/tests)
(in-suite harness)

(test PACKAGE-VARIANCE-FROM-COMPILE-THEN-LOAD-IS-BENIGN
  "A package-at-variance warning is benign; a genuine warning is fatal (#173)."
  (let ((variance (make-condition 'sb-int:package-at-variance))
        (real (make-condition 'style-warning
                              :format-control "undefined function: SOME-TYPO"
                              :format-arguments nil)))
    (is (eq :variance (latticewm-tools/warnings:warning-kind variance)))
    (is-true (latticewm-tools/warnings:benign-warning-p variance)
             "package variance is compile-then-load, not a defect in the tree")
    (is (eq :real (latticewm-tools/warnings:warning-kind real)))
    (is-false (latticewm-tools/warnings:benign-warning-p real)
              "a genuine warning is still fatal")))

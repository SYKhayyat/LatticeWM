;;;; tools/warnings.lisp --- Which compiler conditions gate 1 calls benign (#173).
;;;;
;;;; Gate 1 (tools/build.lisp) exists to turn real warnings into a red build.
;;;; Two kinds of message it can see mean "this file was compiled and then
;;;; loaded into one image" rather than "something is wrong with the tree", and
;;;; both are artifacts of this harness rather than of the program:
;;;;
;;;;   REDEFINITION-WARNING  Compiling a file and then loading its fasl in the
;;;;                         same image defines every function twice.
;;;;
;;;;   PACKAGE-AT-VARIANCE   The DEFPACKAGE forms in src/package.lisp are
;;;;                         evaluated when that file is compiled and again
;;;;                         when its fasl is loaded.  Between the two, files
;;;;                         that depend on it add exports to those packages
;;;;                         (WL-INCLUDE :EXPORT T in the generated protocol
;;;;                         bindings, DEFCOMMAND exporting a command into its
;;;;                         home package, INSTALL-VOCABULARY for extensions),
;;;;                         so the second evaluation finds exports it did not
;;;;                         list and SBCL reports the variance.  A cold fasl
;;;;                         cache changes the compile/load interleaving, which
;;;;                         is why the same tree was red on the first run and
;;;;                         green on the next (#173).
;;;;
;;;; A genuine warning -- an undefined reference, an unused variable, a wrong
;;;; arity -- is neither, and stays fatal.  The decision is a function here so
;;;; tests/test-warnings.lisp can hand it one of each and assert the ruling.

(defpackage #:latticewm-tools/warnings
  (:use #:cl)
  (:export #:warning-kind #:benign-warning-p))

(in-package #:latticewm-tools/warnings)

(defun warning-kind (condition)
  "What kind of compiler CONDITION this is: :REDEFINITION, :VARIANCE or :REAL.

:REDEFINITION and :VARIANCE are benign artifacts of compile-then-load;
:REAL is a warning that means something in the tree is wrong."
  (cond
    ((typep condition 'sb-kernel:redefinition-warning) :redefinition)
    ((typep condition 'sb-int:package-at-variance) :variance)
    (t :real)))

(defun benign-warning-p (condition)
  "True when CONDITION is a harness artifact rather than a defect in the tree."
  (not (eq :real (warning-kind condition))))

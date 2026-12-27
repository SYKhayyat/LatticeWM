;;;; tests/test-vocabulary.lisp --- Making an extension's names typable.
;;;;
;;;; INSTALL-VOCABULARY was extracted from three drifted copies so every
;;;; extension gets the same ruling: names the target already speaks for stay
;;;; the user's, and the rest arrive.  The lattice's own suite exercises the
;;;; install through its vocabulary function; these ask the runtime surface
;;;; directly, including the two inputs the three copies disagreed about --
;;;; an inherited name and a package that is not there.

(in-package #:latticewm:tests)
(in-suite vocabulary)

(defvar *vocabulary-test-package-counter* 0
  "A serial number so a package name is unique within a run.")

(defun a-vocabulary-test-package (&optional (use '(:cl)))
  "A fresh package for one vocabulary test.

Unique per call by pid and a counter: two runs of the suite may overlap and a
package name left behind by an earlier failure must not make this one fail."
  (make-package (format nil "LATTICEWM-VOCABULARY-~d-~d"
                        (sb-posix:getpid)
                        (incf *vocabulary-test-package-counter*))
                :use use))

;;; ---------------------------------------------------------- package-named

(test package-named-accepts-every-designator-and-answers-nil-for-nothing
  (let ((cl (find-package :cl)))
    (is (eq cl (r::package-named cl)) "a package is itself")
    (is (eq cl (r::package-named "COMMON-LISP")) "a string is looked up by name")
    (is (eq cl (r::package-named :cl)) "and a symbol too")
    (is (null (r::package-named "A-PACKAGE-THAT-DOES-NOT-EXIST"))
        "no such package answers NIL rather than signalling")
    (is (null (r::package-named '#:a-package-that-does-not-exist))
        "including an uninterned symbol, which is what an extension writes")))

;;; ------------------------------------------------------ install-vocabulary

(test a-name-the-target-inherited-costs-that-name-and-not-the-vocabulary
  "An inherited name is still the target's meaning.  Source exports CAR
without using CL, so source's CAR and target's inherited CL:CAR are two
different symbols with the same name; the install must pin CL:CAR and carry on
with every other name, rather than abandoning the USE-PACKAGE partway."
  (let ((source (a-vocabulary-test-package '()))
        (target (a-vocabulary-test-package '(:cl))))
    (unwind-protect
         (progn
           (export (intern "CAR" source) source)
           (export (intern "A-FRESH-VOCABULARY-NAME" source) source)
           (is (eq target (r:install-vocabulary source :package target
                                                       :label "inherited-name")))
           (is (eq 'cl:car (find-symbol "CAR" target))
               "the target's own CL:CAR still means what it meant")
           (is (eq (find-symbol "A-FRESH-VOCABULARY-NAME" source)
                   (find-symbol "A-FRESH-VOCABULARY-NAME" target))
               "the fresh name arrived as the caller's very symbol")
           (is (eq :inherited
                   (nth-value 1 (find-symbol "A-FRESH-VOCABULARY-NAME" target)))
               "and it is inherited from the source, not copied"))
      (ignore-errors (delete-package target))
      (ignore-errors (delete-package source)))))

(test installing-into-a-package-that-is-not-there-is-a-log-line
  "An extension installing its vocabulary before its own package exists is a
load-order bug, and the ruling is a logged warning rather than a condition
that takes the session down."
  (let ((target (a-vocabulary-test-package '(:cl))))
    (unwind-protect
         (is (null (r:install-vocabulary '#:no-such-source-for-vocabulary-test
                                         :package target)))
      (ignore-errors (delete-package target))))
  (is (null (r:install-vocabulary (find-package :cl)
                                  :package "NO-SUCH-TARGET-FOR-VOCABULARY-TEST"))))

(test installing-the-same-vocabulary-twice-is-idempotent
  (let ((source (a-vocabulary-test-package '()))
        (target (a-vocabulary-test-package '(:cl))))
    (unwind-protect
         (progn
           (export (intern "A-REPEATABLE-NAME" source) source)
           (is (eq target (r:install-vocabulary source :package target)))
           (is (eq target (r:install-vocabulary source :package target))
               "loading an extension twice must not be an error")
           (is (eq (find-symbol "A-REPEATABLE-NAME" source)
                   (find-symbol "A-REPEATABLE-NAME" target))))
      (ignore-errors (delete-package target))
      (ignore-errors (delete-package source)))))

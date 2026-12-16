;;;; tests/test-coverage.lisp --- two questions about the policy surface that
;;;; nothing else asks: is every decision answered, and does the answer survive
;;;; being replaced while the session runs.
;;;;
;;;; THE FIRST IS TOTALITY.  The policy package declares around sixty generics,
;;;; each with a shipped method, and an extension answers them by subclassing.
;;;; Nothing in the build asks whether every *shipped* policy class answers
;;;; every *decision* — and a policy that answers all but one does not degrade,
;;;; it signals NO-APPLICABLE-METHOD in the middle of a frame, from a method
;;;; nobody is looking at.  The mixin that answers for layout and nothing else
;;;; is a real thing to write (doc/EXTENDING.org), so the question is not
;;;; hypothetical: it is the difference between "write the protocol you care
;;;; about" and "write it and find out at runtime which one you missed".
;;;;
;;;; The population is computed twice over.  A *decision generic* is one whose
;;;; methods dispatch on a policy protocol class — not every generic in the
;;;; package, because half of them are accessors on COMMAND or ARGUMENT-TYPE and
;;;; have nothing to do with policies.  A *shipped policy class* is any class in
;;;; the loaded image that is a subtype of POLICY, discovered by walking the
;;;; symbol table rather than by a list here, so an extension's policy is in the
;;;; population the moment it loads.
;;;;
;;;; THE SECOND IS REPLACEMENT.  "You attach to a live session, you evaluate a
;;;; DEFMETHOD, and the next frame is drawn by the method you just wrote" is the
;;;; thesis of the project, and test-surface.lisp proves it for a method.  It
;;;; says nothing about replacing the whole policy *object* — a different class,
;;;; different numbers — which is what loading a layout model, or evaluating
;;;; `(setf p:*policy* (make-instance 'my-policy))', actually does.  The claim
;;;; that has to hold is the one in the project's own words: no restart, no
;;;; window stolen, every window still placed, and the cursor still standing on
;;;; the same place.
;;;;
;;;; WHAT THIS FILE CANNOT SEE.  Totality at one argument.  A decision generic
;;;; that takes a container or a window as well can be answered for the policy
;;;; and still have no method for the container kind the user made — the lattice
;;;; tests and test-container.lisp cover that direction, for the kinds that
;;;; ship.  And "no restart" is a property of the *connection*: whether river
;;;; closed the window and re-opened it is the integration suite's question, not
;;;; this one's.

(in-package #:latticewm/tests)

(def-suite coverage :in model
  :description "Totality of the policy surface — every decision generic
answered by every shipped policy class — and what survives replacing the policy
object in a running session.")

(in-suite coverage)

;;; ------------------------------------------------------ the two populations

(defparameter *protocol-classes*
  '(p:layout-policy p:appearance-policy p:motion-policy
    p:structure-policy p:lifecycle-policy p:input-policy)
  "The six narrow protocols POLICY is made of.

Listed here and nowhere computed, because this is the *definition* of the
surface rather than a population: the six are a design decision (src/policy/
protocol.lisp argues each one), and a seventh would arrive with its own
paragraph there.  Everything downstream of this list is computed.")

(defun decision-generics ()
  "Every generic in the policy package that some method dispatches on a policy.

Sorted by name so a failure reads in the same order twice."
  (let ((found '()))
    (do-symbols (symbol (find-package '#:latticewm/policy))
      (when (and (eq (symbol-package symbol) (find-package '#:latticewm/policy))
                 (fboundp symbol)
                 (typep (fdefinition symbol) 'generic-function))
        (let ((generic (fdefinition symbol)))
          (when (some (lambda (method)
                        (let ((first (first (sb-mop:method-specializers method))))
                          (and (typep first 'class)
                               (some (lambda (protocol)
                                       (subtypep (class-name first) protocol))
                                     *protocol-classes*))))
                      (sb-mop:generic-function-methods generic))
            (push (cons symbol generic) found)))))
    (sort found #'string< :key (lambda (pair) (symbol-name (car pair))))))

(defun shipped-policy-classes ()
  "Every class in the image that is a policy, discovered rather than listed.

Three exclusions, each a different kind of 'not shipped':

  * The six protocol classes and POLICY itself, because they are the shape a
    policy is *made of*.  A test that required methods on them would be
    requiring the shipped answers to live on the wrong class — which is the
    mistake src/policy/conventional.lisp's docstring records (a user's method
    on CONVENTIONAL-POLICY must be able to CALL-NEXT-METHOD, so the defaults
    sit on the narrow protocols).

  * Classes a *suite* defined.  tests/test-lifecycle.lisp writes two policies
    to test against, and a suite's fixture going half-implemented is a fact
    about the fixture, not about the program.  Recognised by the package the
    symbol lives in rather than by a list of names: a tests package is one
    whose name ends in /TESTS, which is what ASDF's convention already
    produces for every suite in this tree.

  * Nothing else.  The lattice, the extensions and the worked examples are
    shipped policies and their classes are in the population the moment they
    load."
  (let ((abstract (cons 'p:policy *protocol-classes*))
        (found '()))
    (flet ((a-fixture-p (symbol)
             (let ((home (symbol-package symbol)))
               (and home
                    (let ((name (package-name home)))
                      (and (>= (length name) 6)
                           (string= "/TESTS" name
                                    :start2 (- (length name) 6))))))))
      (do-all-symbols (symbol)
        (let ((class (find-class symbol nil)))
          (when (and class
                     (typep class 'standard-class)
                     (subtypep (class-name class) 'p:policy)
                     (not (member (class-name class) abstract :test #'eq))
                     (not (a-fixture-p (class-name class))))
            (pushnew class found)))))
    (sort found #'string< :key #'class-name)))

(defun answering-methods (generic class)
  "The methods of GENERIC whose first specializer could serve CLASS."
  (remove-if-not (lambda (method)
                   (let ((first (first (sb-mop:method-specializers method))))
                     (and (typep first 'class)
                          (subtypep (class-name class) (class-name first)))))
                 (sb-mop:generic-function-methods generic)))

;;; ---------------------------------------------------------------- the tests

(test every-decision-generic-is-answered-by-every-shipped-policy-class
  "Totality, over both populations, with the two named in any failure.

It is a *subtype* test rather than a call, because a generic that takes a
window or a container cannot be called without inventing one, and inventing one
is how a totality test becomes a test of the fixture.  Subtype is what the
runtime asks too: the method that would be chosen for an instance of CLASS is
one whose specializer CLASS is a subtype of — for the argument the policy is."
  (let ((generics (decision-generics))
        (classes (shipped-policy-classes)))
    (is (> (length generics) 40)
        "the decision surface is the size doc/EXTENDING.org describes")
    (is (>= (length classes) 1) "there is a shipped policy class to ask about")
    (dolist (pair generics)
      (dolist (class classes)
        (is-true (answering-methods (cdr pair) class)
                 "~a has no method that answers ~a: a call on an instance of ~
                  that class signals NO-APPLICABLE-METHOD"
                 (symbol-name (car pair)) (class-name class))))))

(test a-policy-that-answers-nothing-signals-and-the-shape-is-checkable
  "The fence above is only worth anything if the property it measures can be
false.  An empty subclass of the protocols answers nothing, so the question
asked by the test above has a failing answer — which is what makes it a
measurement rather than a formality."
  (is-false (member (find 'p:conventional-policy (shipped-policy-classes)
                          :key #'class-name)
                    '(nil))
            "the shipped class is in the population")
  (let ((bare (defclass a-policy-that-answers-nothing
                  (p:layout-policy)
                ())))
    (declare (ignore bare))
    (let ((class (find-class 'a-policy-that-answers-nothing))
          (some-generic (cdr (first (decision-generics)))))
      (is-false (answering-methods some-generic class)
                "a class that answers nothing has no method for ~a"
                (symbol-name (first (first (decision-generics)))))
      ;; And it leaves the population the identity test walks, because it is
      ;; not a POLICY -- which is the other half of the property: a mixin of
      ;; one protocol is *not* a policy, and totality is required of policies.
      (is-false (find class (shipped-policy-classes))
                "a single-protocol mixin is not a policy"))))

;;; ------------------------------------------------------- replacing the policy

(defclass a-tall-policy (p:conventional-policy) ()
  (:documentation
   "The shipped policy with one answered differently: gaps of twenty pixels.

Written as a subclass rather than by redefining a method on
CONVENTIONAL-POLICY, for the reason test-lifecycle's header gives: an override
on the shipped class outlives the test that made it and every later suite then
dispatches through it."))

(defmethod p:gaps ((policy a-tall-policy) (container c:split))
  "Twenty pixels, which is not the shipped answer and is visible in the rects."
  20)

(test replacing-the-policy-object-keeps-every-window-and-the-place
  "The live-edit claim, at the scale of a whole policy: swap the object, lay out
again, and nothing the user cares about has moved except the thing the new
policy decides.

Three claims, and they fail separately: every window is still in the tree (a
policy is asked questions, not given windows); every window is still placed
exactly once (LAYOUT-NODE is re-asked, and a policy that answered a partial
children list would drop one); and the cursor is on the same *place* — the same
path, because a place is a path and not a rectangle."
  (let ((first-policy (policy))
        (second-policy (make-instance 'a-tall-policy))
        (world (conservation-world)))
    (let ((r:*world* world) (p:*policy* first-policy) (p:*seat* nil)
          (r:*server* nil))
      (p:on-window-open first-policy world (win "a"))
      (p:on-window-open first-policy world (win "b"))
      (p:on-window-open first-policy world (win "c"))
      (let* ((windows-before (sort (mapcar #'c:window-app-id
                                           (c:node-windows (c:world-root world)))
                                   #'string<))
             (place-before (c:world-cursor world))
             (widths-before (mapcar (lambda (entry) (c:rect-w (third entry)))
                                    (p:layout-node first-policy
                                                   (c:world-root world)
                                                   (c:make-rect 0 0 1000 800)))))
        ;; --- the swap, which is one SETF in a live session ---------------
        (setf p:*policy* second-policy)
        (is (eq second-policy (p:current-policy)) "the policy in force is the new one")
        (let* ((windows-after (sort (mapcar #'c:window-app-id
                                            (c:node-windows (c:world-root world)))
                                    #'string<))
               (place-after (c:world-cursor world))
               (placements (p:layout-node second-policy (c:world-root world)
                                          (c:make-rect 0 0 1000 800)))
               (widths-after (mapcar (lambda (entry) (c:rect-w (third entry)))
                                     placements)))
          (is (equal windows-before windows-after)
              "every window the tree held, it still holds")
          (is (equal place-before place-after)
              "and the cursor is on the same place: ~s" place-after)
          (is (= (length (c:node-windows (c:world-root world)))
                 (length (remove-duplicates (c:node-windows (c:world-root world))
                                            :test #'eq)))
              "no window is in the tree twice")
          ;; The new policy's answer actually reached the layout.  Without
          ;; this the test passes for a policy nobody consulted, which is the
          ;; failure mode of every "still works after the change" assertion.
          (is-true (not (equal widths-before widths-after))
                   "the new policy's gaps changed the geometry: ~s vs ~s"
                   widths-before widths-after)
          ;; Asked of a SPLIT, because GAPS is documented as a question about
          ;; what separates children and a stack has nothing between its tabs.
          (let ((split (find-if (lambda (node) (typep node 'c:split))
                                (mapcar #'first placements))))
            (is-true split "the tree has a split to ask about")
            (is (= 20 (p:gaps second-policy split))
                "and it changed the geometry to the value the subclass names"))
          (check-every-window-is-placed-once
           world placements "after replacing the policy")
          (check-focus-is-a-place second-policy world "after replacing the policy"))
        ;; --- and back again, which is a reload of the old configuration ---
        (setf p:*policy* first-policy)
        (is (equal place-before (c:world-cursor world))
            "swapping back leaves the cursor where it was, too")))))

(test a-policy-swap-reaches-the-frame-the-runtime-lays-out
  "The same claim one layer up: what RELAYOUT computes for the world changes
when the policy object does, without the world being rebuilt.

COMPUTE-LAYOUT is the function between the layout and the emitter, so this is
the arithmetic the next frame gets."
  (let ((first-policy (policy))
        (second-policy (make-instance 'a-tall-policy))
        (world (conservation-world)))
    (let ((r:*world* world) (p:*policy* first-policy) (p:*seat* nil)
          (r:*server* nil))
      (p:on-window-open first-policy world (win "a"))
      (p:on-window-open first-policy world (win "b"))
      (let* ((before (conservation-placements first-policy world))
             (widths-before (mapcar (lambda (entry) (c:rect-w (third entry)))
                                    before)))
        (setf p:*policy* second-policy)
        (let* ((after (conservation-placements second-policy world))
               (widths-after (mapcar (lambda (entry) (c:rect-w (third entry)))
                                     after)))
          (is (= (length before) (length after))
              "the same windows are laid out, one placement each")
          (is-true (not (equal widths-before widths-after))
                   "and the new policy's gaps are in the frame: ~s vs ~s"
                   widths-before widths-after))))))

(test a-window-opened-after-a-swap-is-answered-by-the-new-policy
  "A window that arrives AFTER the object changed is the case the swap tests
above cannot see: they open their windows first, so every window they lay out
was placed by the policy that has since been replaced.

This asks the two questions that makes different.  ON-WINDOW-OPEN is the new
policy's answer (so the window lands where the new layout says, not where the
old one would have), and LAYOUT-NODE places it (so a policy that answers
questions about windows it has seen and not about the one that just arrived is
caught).  The invariants are the conservation ones, because a window opened into
a world laid out by a different class is exactly the situation where a policy
hands back a children list that leaves it out."
  (let ((first-policy (policy))
        (second-policy (make-instance 'a-tall-policy))
        (world (conservation-world)))
    (let ((r:*world* world) (p:*policy* first-policy) (p:*seat* nil)
          (r:*server* nil))
      (p:on-window-open first-policy world (win "a"))
      (p:on-window-open first-policy world (win "b"))
      (setf p:*policy* second-policy)
      ;; The window the swap tests never had: it arrives after the change.
      (let ((late (win "late")))
        (p:on-window-open second-policy world late)
        (is-true (c:leaf-holding (c:world-root world) late)
                 "the window the new policy was asked to open is in the tree")
        (let ((placements (p:layout-node second-policy (c:world-root world)
                                         (c:make-rect 0 0 1000 800))))
          (is (= 1 (count late
                          (loop for placement in placements
                                for node = (first placement)
                                when (and (fourth placement)
                                          (typep node 'c:leaf))
                                  collect (c:leaf-window node))
                          :test #'eq))
              "and is placed exactly once, not zero times and not twice")
          (check-every-window-is-placed-once
           world placements "after a window arrived post-swap")
          (check-focus-is-a-place second-policy world
                                  "after a window arrived post-swap"))
        ;; The new policy's gap is in the frame of the window it was asked
        ;; about -- so this cannot pass with the old policy still answering.
        (let* ((split (find-if (lambda (node) (typep node 'c:split))
                               (mapcar #'first
                                       (p:layout-node second-policy
                                                      (c:world-root world)
                                                      (c:make-rect 0 0 1000 800)))))
               (rect (c:make-rect 0 0 1000 800)))
          (is-true split "the three windows share a split")
          (when split
            (let* ((children (p:layout-children second-policy split rect))
                   (spent (* (p:gaps second-policy split)
                             (1- (length children))))
                   (total (reduce #'+ children
                                  :key (lambda (entry)
                                         (* (c:rect-w (cdr entry))
                                            (c:rect-h (cdr entry)))))))
              (is (= (- (* 1000 800) (* spent 800)) total)
                  "and the gaps between them are the NEW policy's, not the old ~
                   one's: ~d children spending ~d" (length children) spent))))))))

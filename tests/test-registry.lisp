;;;; tests/test-registry.lisp --- the command registry, and every route into it.
;;;;
;;;; THE QUESTION THIS FILE ASKS IS ONE NO OTHER INSTRUMENT ASKS: *can a person
;;;; reach this command, and does everything that names a command name one that
;;;; exists?*
;;;;
;;;; The build has a great deal to say about the registry already.  Gate 2 says
;;;; every command is documented.  Gate 23 says every command is named by a test
;;;; or by a written reason it cannot be.  Gate 12 says a document may not name
;;;; an option that does not exist.  None of the three is the question a *user*
;;;; asks, which is the one this file asks twice, in both directions:
;;;;
;;;;   1. Every route into the registry names something the registry has.  A
;;;;      key bound to a command that was renamed is a silent no-op: the key
;;;;      still registers with river, so river eats the press and the window
;;;;      manager does nothing with it.  That is exactly the shape of the bug
;;;;      gate 8 exists for — ATTACH-OUTPUT listened for an event river never
;;;;      sends, for the life of the project, and every gate passed.
;;;;
;;;;   2. Every command has *some* route.  A command with no key, no empty-pane
;;;;      key, no gesture and no way to be asked its arguments at M-x is a
;;;;      function with a docstring and no caller: `focus-path' shipped that way
;;;;      (see *ROUTES-DEFERRED*).  Nothing could see it, because gate 23 asks
;;;;      whether a *test* names the command and a test is exactly the thing
;;;;      that can call it without a person being able to.
;;;;
;;;; BOTH POPULATIONS ARE COMPUTED.  The keymap is walked with a recursive
;;;; walker rather than a list of the keys this file remembers, the empty-pane
;;;; table and the gesture table are read out of their options, and the command
;;;; set is whatever the registry holds at run time.  A hand-written list here
;;;; would be the covered.mjs failure the last audit named: coverage that decays
;;;; without saying so.
;;;;
;;;; WHAT THIS FILE DOES NOT SEE.  It walks the *shipped* keymap, so a user's
;;;; configuration file — which binds keys at load time — is invisible to it,
;;;; and an extension that defines a command and never binds it will show up
;;;; here as unrouted, correctly, with no way to know it meant to be.  It also
;;;; says nothing about whether a route *works*: pressing Super+d is the
;;;; integration suite's question, and this one is only about there being
;;;; something at the other end of it.

(in-package #:latticewm/tests)

(def-suite registry :in model
  :description "The command registry and the routes into it: every key,
empty-pane character, pointer operation and gesture names a command that
exists, and every command has at least one route a person can take to it.")

(in-suite registry)

;;; --------------------------------------------------------------- the keymap

(defun shipped-keymap ()
  "A keymap with the shipped bindings in it.

Installed into a fresh map rather than read out of P:*KEYMAP*, because the
shipped map is installed by START and a test that read the global would be
asserting about whatever the last test left there."
  (let ((keymap (p:make-keymap :name "registry")))
    (p:install-default-keymap keymap)
    keymap))

(defun keymap-bindings (keymap &optional (prefix ""))
  "Every binding KEYMAP holds, submaps included, as (SPEC . TARGET) pairs.

SPEC is the whole chord — \"Super+Shift+question b\" for a key inside the help
submap — so a failure names the thing a person would actually press."
  (let ((found '()))
    (maphash (lambda (key target)
               (let ((spec (if (zerop (length prefix))
                               (p:key-to-string key)
                               (format nil "~a ~a" prefix (p:key-to-string key)))))
                 (if (typep target 'p:keymap)
                     (setf found (append found (keymap-bindings target spec)))
                     (push (cons spec target) found))))
             (p:keymap-entries keymap))
    (nreverse found)))

(defun target-command-name (target)
  "The command name a binding's TARGET names, or NIL when it names nothing.

A binding is a list whose first element is a command name; anything else is
the mistake this file exists to find, so it answers NIL rather than erroring
inside the assertion."
  (when (and (consp target) (stringp (first target)))
    (first target)))

;;; --------------------------------------------------------------- the routes

(defun empty-pane-commands ()
  "The commands the empty-pane spawn menu can run, from its own table."
  (mapcar #'cdr p:*empty-pane-keys*))

(defun gesture-commands ()
  "The commands the shipped gesture table names."
  (mapcar #'cdr p:*gestures*))

(defun routed-command-names ()
  "Every command name some route can reach, as a hash of name -> routes.

Four routes, and they are the four the program has: a key binding, the
empty-pane table, the touch-gesture table, and M-x — which is not a table but
a *question*: COMMAND-INTERACTIVE-P answers whether every required argument of
a command is one a person can be asked for.  A command that fails all four is
reachable only from Lisp or the control socket."
  (let ((routes (make-hash-table :test #'equal)))
    (flet ((add (name route)
             (when (and name (stringp name))
               (push route (gethash name routes)))))
      (dolist (binding (keymap-bindings (shipped-keymap)))
        (add (target-command-name (cdr binding)) (format nil "key ~a" (car binding))))
      (dolist (name (empty-pane-commands))
        (add name "an empty-pane key"))
      (dolist (name (gesture-commands))
        (add name "a touch gesture"))
      (dolist (command (p:all-commands))
        (when (p:command-interactive-p command)
          (add (p:command-name command) "M-x"))))
    routes))

(defparameter *routes-deferred*
  '(("focus-path"
     . "BY DESIGN, and the design is written down: src/policy/input.lisp's
*ARGUMENT-NAMING-CONVENTION* leaves PATH out of its table on purpose -- `a tree
path is a list of integers that nobody should be asked to type' -- so M-x
declines the command and no key binds it.  It is reachable from Lisp and from
the control socket (latticewm --eval), which are the two doors a tree path is
reasonable through.  The entry is the *record* of that decision rather than a
hole: it is what lets a new command with no route fail while an old one that
was decided stays written down."))
  "Commands with no route a person can take, each with the reason it has none.

THE SHAPE IS GATE 16'S AND GATE 23'S, for their reasons: an entry that gains a
route fails, so the list can only shrink; an entry naming a command that does
not exist fails, so it cannot drift into naming ghosts; and a command with no
route and no entry fails, so a new dead command cannot arrive quietly.  Three
checks, and a hand-written list is safe here in a way it is not for the
population itself, because this is not a list of what is *covered* — the
population is computed — it is a list of what is knowingly *not*.")

;;; ---------------------------------------------------------------- the tests

(test every-key-in-the-shipped-keymap-names-a-command-that-exists
  "A key bound to a name the registry does not have is a key that does nothing.

It is worse than a missing binding, because the key *is* registered with river:
the compositor eats the press and hands it to a window manager that looks the
name up, finds nothing, logs a warning nobody reads and carries on.  The
shipped keymap is generated by crossing verbs with directions, so a verb that
gets renamed is a dozen dead keys and no failure anywhere."
  (let ((bindings (keymap-bindings (shipped-keymap))))
    (is (> (length bindings) 50)
        "the shipped keymap is more than a handful of bindings")
    (dolist (binding bindings)
      (let ((name (target-command-name (cdr binding))))
        (is-true name "~a names a command form, not ~s" (car binding) (cdr binding))
        (is-true (and name (p:find-command name))
                 "~a is bound to ~s, which is not a registered command"
                 (car binding) (cdr binding))))))

(test every-empty-pane-key-names-a-command-and-is-a-key-somebody-can-type
  "DESIGN D19's spawn menu: type a character in an empty pane, get a window.

Two ways for that to rot.  The name can stop being a command, and then the
keystroke is eaten by a menu with nothing behind it.  Or the character can stop
being printable, and then the entry is unreachable by definition — nothing in
either river protocol synthesises input, so the entry is only ever a keystroke
somebody actually pressed."
  (is (plusp (length p:*empty-pane-keys*)) "the shipped table is not empty")
  (dolist (entry p:*empty-pane-keys*)
    (destructuring-bind (character . name) entry
      (is-true (p:find-command name)
               "typing ~s spawns ~s, which is not a command" character name)
      (is-true (and (characterp character) (graphic-char-p character))
               "~s is in the empty-pane table but cannot be typed" character))))

(test every-gesture-in-the-shipped-table-names-a-command
  "The gesture table is the policy's and the hands are the runtime's, so a
rename lands here as a gesture that recognises and then runs nothing."
  (is (plusp (length p:*gestures*)) "the shipped table is not empty")
  (dolist (entry p:*gestures*)
    (let ((spec (car entry)) (name (cdr entry)))
      (is-true (p:find-command name)
               "the gesture ~s runs ~s, which is not a command" spec name))))

(test every-pointer-binding-is-an-operation-the-dragger-answers
  "A pointer binding names an *operation*, not a command, and the operation is
dispatched inside POINTER-DRAG-RECT with an ECASE — so a binding whose
operation is not one of them is not a missing feature, it is a signalled
condition on the first drag, caught by the boundary handler and logged as a
drag that did not move anything.

The population is the option itself, which users may set: an extension taught a
new operation by specialising POINTER-DRAG-RECT passes only if the answer is
real, which is what asking it with a rectangle is."
  (let ((policy (policy)) (world (c:make-world)))
    (is (plusp (length p:*pointer-bindings*)) "the shipped table is not empty")
    (dolist (entry p:*pointer-bindings*)
      (destructuring-bind (operation button modifiers) entry
        (is-true (integerp (p:pointer-button-code button))
                 "~s is a button the compositor has a code for"
                 button)
        ;; A modifier list is parsed by the same code a key spec is; an
        ;; unrecognised modifier name here would make the binding never fire,
        ;; which is the class of silence this file is about.
        (is-true (every (lambda (modifier) (p:parse-key (format nil "~a+x" modifier)))
                        modifiers)
                 "~s is a modifier the key parser knows" modifiers)
        (let ((rect (c:make-rect 10 20 100 60)))
          (is (c:rect-equal rect
                            (p:pointer-drag-rect policy world operation rect 0 0 nil))
              "~s is an operation POINTER-DRAG-RECT answers: a drag of nothing ~
               leaves the rectangle where it was" operation))))))

(test every-command-has-a-route-a-person-can-take
  "The other direction, and the one nothing asked before.

A command is reachable when it is bound to a key, listed in the empty-pane
table, listed in the gesture table, or M-x can ask for its arguments.  The
routes are grouped by command so the failure says which ones a person *could*
have found it by — the interesting half is not that a command has none, it is
which of the four a new one has."
  (let ((routes (routed-command-names))
        (commands (p:all-commands)))
    (is (> (length commands) 100) "the registry is the whole shipped surface")
    (dolist (command commands)
      (let ((name (p:command-name command)))
        (is-true (or (gethash name routes)
                     (assoc name *routes-deferred* :test #'string=))
                 "~a has no route: no key, no empty-pane key, no gesture, and ~
                  M-x cannot ask for its arguments ~s"
                 name (p:command-lambda-list command))))))

(test no-deferred-route-has-become-reachable
  "The list only shrinks.  An entry whose command has gained a route is a
stale excuse, and a list of stale excuses is how a fence stops being one —
gate 16's history, in its own words."
  (let ((routes (routed-command-names)))
    (dolist (entry *routes-deferred*)
      (is-false (gethash (car entry) routes)
                "~a is in *ROUTES-DEFERRED* and has a route (~{~a~^, ~}); ~
                 delete the entry, and the reason with it: ~a"
                (car entry) (gethash (car entry) routes) (cdr entry)))))

(test every-deferred-route-names-a-command-that-exists
  "A misspelt entry is a promise about a ghost, and a fence that passes while
naming a ghost is a fence checking nothing — the failure mode gate 23 lists as
its third check."
  (dolist (entry *routes-deferred*)
    (is-true (p:find-command (car entry))
             "~s is in *ROUTES-DEFERRED* and is not a command" (car entry))))

;;; ------------------------------------------------------------- the pointer
;;;
;;; THE ONE ROUTE THAT IS NOT A COMMAND.  A drag never reaches the registry:
;;; river sends op_delta, the runtime calls POINTER-DRAG-RECT with a *cumulative*
;;; delta, and the policy answers a rectangle.  Gate 23's question — is this
;;; command named by a test — cannot be asked of it, and until this file the
;;; only exercise it had was the integration suite plus whatever the lattice's
;;; own pointer code path happens to call.  Its docstring states the property
;;; that matters and the bug it was written against: apply the *total* motion to
;;; START, never the current rectangle plus the last step, because accumulating
;;; drifts worst exactly when the pointer runs off the screen and comes back.
;;;
;;; These are arithmetic over a rectangle and a world, so they need no
;;; compositor — which is the point: the one operation a person can only reach
;;; with a mouse is the one an instrument should be able to reach without one.

(defun a-drag-world ()
  "A one-screen world of a known size, for snapping to have edges to snap to."
  (conservation-world :width 1000 :height 800))

(test a-drag-moves-by-the-whole-delta-and-never-by-the-last-step
  "A cumulative delta applied twice is the same rectangle, not a shifted one."
  (let* ((policy (policy))
         (world (a-drag-world))
         (start (c:make-rect 100 100 300 200))
         (p:*pointer-snap* 0))
    (let ((once (p:pointer-drag-rect policy world :move start 40 30 nil))
          (twice (p:pointer-drag-rect policy world :move start 40 30 nil)))
      (is (c:rect-equal once twice) "the same delta gives the same rectangle")
      (is (= 140 (c:rect-x once)) "START moved right by the whole delta")
      (is (= 130 (c:rect-y once)) "and down by the whole delta")
      (is (= 300 (c:rect-w once)) "a move does not resize")
      (is (= 200 (c:rect-h once)) "in either axis"))))

(test a-drag-snaps-to-a-screen-edge-and-only-within-reach
  "The one piece of drag polish worth having: drop a window near an edge and it
lines up.  Both halves matter — inside the distance it snaps, outside it does
not — because a snap that always fires is a drag that cannot be aimed."
  (let* ((policy (policy))
         (world (a-drag-world))
         (start (c:make-rect 100 100 300 200))
         (p:*pointer-snap* 12))
    (is (= 0 (c:rect-x (p:pointer-drag-rect policy world :move start -95 0 nil)))
        "five pixels from the left edge snaps onto it")
    (is (= -60 (c:rect-x (p:pointer-drag-rect policy world :move start -160 0 nil)))
        "and sixty away does not")
    ;; The FAR edge snaps as well, which is the half that is easy to leave out:
    ;; dragging a window's right side up against the screen edge is as common as
    ;; dragging its left side.
    (is (= 1000 (c:rect-right
                 (p:pointer-drag-rect policy world :move start 590 0 nil)))
        "the right edge snaps too, measured from the far side of the window")
    (is (= 700 (c:rect-x (p:pointer-drag-rect policy world :move start 590 0 nil)))
        "and the window is placed so that edge lands on the screen's")))

(test a-resize-keeps-the-edge-that-is-not-being-dragged
  "Dragging an edge moves that edge.  The opposite one must not move: a resize
that walks the window across the screen is the classic result of resizing by
width alone."
  (let* ((policy (policy))
         (world (a-drag-world))
         (start (c:make-rect 100 100 300 200)))
    (let ((right (p:pointer-drag-rect policy world :resize start 50 40 '(:right :bottom))))
      (is (= 100 (c:rect-x right)) "the left edge stayed")
      (is (= 100 (c:rect-y right)) "and the top edge")
      (is (= 350 (c:rect-w right)) "the right edge moved by the delta")
      (is (= 240 (c:rect-h right)) "and the bottom edge"))
    (let ((left (p:pointer-drag-rect policy world :resize start -50 -40 '(:left :top))))
      (is (= 50 (c:rect-x left)) "the left edge moved")
      (is (= 60 (c:rect-y left)) "and the top edge")
      (is (= 350 (c:rect-w left)) "so the right edge stayed where it was")
      (is (= 240 (c:rect-h left)) "and the bottom edge"))))

(test a-drag-cannot-make-a-window-too-small-to-grab-back
  "The floor is a ruling and not a detail (see *POINTER-RESIZE-MINIMUM*): a
window dragged to nothing has no corner left to drag it back by."
  (let* ((policy (policy))
         (world (a-drag-world))
         (start (c:make-rect 100 100 300 200))
         (minimum p:*pointer-resize-minimum*))
    ;; Dragging the LEFT and TOP edges *inwards* is a positive delta on both:
    ;; the edge moves right and down, so the window shrinks.
    (let ((squashed (p:pointer-drag-rect policy world :resize start 5000 5000
                                        '(:left :top))))
      (is (= (car minimum) (c:rect-w squashed))
          "width stops at the option's floor: ~s" minimum)
      (is (= (cdr minimum) (c:rect-h squashed))
          "so does height")))
  ;; And the floor is the option's, not a literal: an extension that raises it
  ;; must see the new number, which is what makes this a check of the reader.
  (let* ((policy (policy))
         (world (a-drag-world))
         (start (c:make-rect 100 100 300 200))
         (p:*pointer-resize-minimum* '(400 . 300)))
    (let ((squashed (p:pointer-drag-rect policy world :resize start 5000 5000
                                        '(:left :top))))
      (is (= 400 (c:rect-w squashed))
          "the floor moved with the option")
      (is (= 300 (c:rect-h squashed))))))

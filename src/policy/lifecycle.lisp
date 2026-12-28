;;;; policy/lifecycle.lisp --- What a window is, and what happens to it.
;;;;
;;;; Every shipped answer LIFECYCLE-POLICY gives, in one file.  They are
;;;; separated from conventional.lisp only because that file is about
;;;; *geometry and motion* and this one is about *windows*, and mixing them
;;;; makes both harder to read.  Everything here is equally overridable.
;;;;
;;;; THEY USED TO BE IN TWO FILES AND THE SPLIT WAS NOT A SPLIT.
;;;; policy/defaults-lifecycle.lisp held SHOULD-FLOAT-P, DEFAULT-FLOAT-RECT,
;;;; WINDOW-CAPABILITIES and DECORATION-MODE, and said they were separated
;;;; "because one is about a window's properties and the other is about tree
;;;; surgery".  That is a topic sort wearing the motion split's clothes.
;;;;
;;;; The motion split is the real thing and is worth stating, because it is
;;;; the rule this file was pretending to follow: policy/motion.lisp is the
;;;; *algorithm* — the walk up the ancestor chain — and defines no methods at
;;;; all; policy/defaults-motion.lisp is the set of answers that walk asks the
;;;; shipped containers for.  A reader can predict which of the two holds a
;;;; thing without opening either, because the rule is about what kind of code
;;;; it is rather than what it is about.
;;;;
;;;; The two lifecycle files had no such rule.  Both were shipped methods on
;;;; LIFECYCLE-POLICY, both were things you override, and "properties" versus
;;;; "events" put WINDOW-RULE-FOR — whose whole job is setting a window's
;;;; properties — in the events file, which the properties file then needed a
;;;; comment to explain.  A decomposition that has to be narrated is one the
;;;; reader cannot derive.  So: one file, and the sections below are the sort.
;;;; Gate 18 is the check that a DEFAULTS- prefix means the motion split and
;;;; not this.

(in-package #:latticewm/policy)

(defun node-rect (world node)
  "The rectangle NODE occupied at the last relayout, or a sensible guess.

The layout is recomputed from scratch each time and cached on the world's
PROPS, so this is a lookup rather than a computation.  The fallback is the
first output, which is right during startup when no layout has happened yet
and is harmless afterwards."
  (or (loop for (placed nil rect nil) in (c:prop world :last-placements)
            when (eq placed node) return rect)
      (let ((output (first (c:world-outputs world))))
        (if output (c:output-rect output) (c:make-rect 0 0 1920 1080)))))

(defun place-node (policy world node path disposition &key direction)
  "Put NODE into the world at PATH according to DISPOSITION.

DISPOSITION is :FILL, :SPLIT or :STACK, as returned by SPAWN-TARGET.  Returns
the path NODE ended up at.  This is the one place that turns a spawn decision
into tree surgery, so a policy that invents a new disposition adds a clause
here — or, better, does its own surgery in ON-WINDOW-OPEN and never calls
this."
  (let* ((root (c:world-root world))
         (target (c:resolve-path root path)))
    (multiple-value-bind (new-root new-path)
        (cond
          ;; Nothing there, or a deliberately empty pane: it becomes the thing.
          ((or (null target)
               (and (typep target 'c:leaf) (c:leaf-empty-p target)))
           (c:tree-replace-at root path node))
          ((eq disposition :stack)
           (let ((parent (and path (c:resolve-path root (c:parent-path path)))))
             ;; NOT the root: the root's alternatives are *workspaces*, so
             ;; joining it would spawn a new workspace rather than a tab.  Only
             ;; a nested alternatives container is a tab bar to grow.  A pane
             ;; that is a top-level child (parent = root) is turned into a
             ;; tab-stack of its own, in place, as it was.
             (if (and parent (not (eq parent root))
                      (c:container-alternatives-p parent))
                 ;; The pane is already a tab: add a tab to its bar rather than
                 ;; nesting a stack inside the stack -- the same join-don't-nest
                 ;; rule TREE-SPLIT-AT applies to same-axis splits.
                 (let ((address (1+ (c:path-last path))))
                   (c:insert-child parent address node)
                   (setf (c:container-selection parent) address)
                   (values root (c:path-append (c:parent-path path) address)))
                 (let ((stack (c:make-stack (list target node) 1)))
                   (values (c:tree-replace-at root path stack)
                           (c:path-append path 1))))))
          (t
           (let ((axis (split-axis-for policy target (node-rect world target)))
                 (side (new-child-side policy target direction)))
             (c:tree-split-at root path node :axis axis :side side
                                             :join-p (split-join-predicate policy)))))
      (setf (c:world-root world) new-root)
      ;; Keep the cursor structurally valid: the node it named may have grown
      ;; children and become a split, so it now points at a container rather
      ;; than a place.  This is a *silent* repair, not REPAIR-CURSOR: every
      ;; caller decides focus for itself the instant PLACE-NODE returns (spawn
      ;; jumps to the new window when *FOCUS-NEW-WINDOWS*, restore jumps home),
      ;; so announcing the intermediate reshape here fired ON-FOCUS-CHANGE and
      ;; the :FOCUS-CHANGED hook a second time for a move that was the same
      ;; window at a deeper path -- a doubled hook and MRU churn on the hottest
      ;; path.  The caller's JUMP-CURSOR is the one and only announce.
      (setf (c:world-cursor world *seat*)
            (c:repair-path new-root (c:world-cursor world *seat*)))
      new-path)))

;;; ==================================================================
;;; WINDOW RULES — the declarative escape hatch
;;; ==================================================================
;;;
;;; A rule is a plist of overrides consulted once, when a window appears.  It
;;; exists for people who do not want to write methods; the method is still
;;; there underneath for people who do.
;;;
;;; UNKNOWN KEYS ARE REJECTED OUT LOUD, and that is not pedantry.  The plist
;;; used to be consulted for :FLOAT, :PATH and :FOCUS and *silently ignore
;;; everything else* — including :WORKSPACE, :FULLSCREEN and :BORDER-COLOR,
;;; which the generic's own docstring listed as recognised.  So a rule that
;;; named a documented key did nothing, and a rule with a typo in it —
;;; :FLOATING for :FLOAT — did nothing, with no error, no warning and no way to
;;; discover why.  For a configuration surface edited by hand in a language
;;; with no schema, unknown-key rejection is not optional.

(defparameter +window-rule-keys+
  '(:float :workspace :path :focus :fullscreen :minimize :snap :pin
    :border-color :border-width :decoration :capabilities :tags :label
    :priority)
  "Every key a window rule may set.  Anything else is a typo, said out loud.

:PRIORITY is the exception to \"set\": it is consumed for ordering by
WINDOW-RULE-FOR and never applied to the window, but it is a recognised key
so that a rule that names it is not complained about as a typo.")

(defun check-window-rule (rule window)
  "Complain about any key of RULE that means nothing, and return RULE.

Named in the complaint: the key, the window it was about, and the keys that do
exist — because the whole failure mode this prevents is somebody staring at a
rule that looks right."
  (loop for (key nil) on rule by #'cddr
        unless (member key +window-rule-keys+)
          do (logmsg :warn "window rule for ~a: ~s is not a rule key, so it ~
                            does nothing.~%  Known keys: ~{~s~^ ~}"
                     (name-of-window window)
                     key +window-rule-keys+))
  rule)

(define-option *window-rules* '()
  "Declarative per-window overrides, as a list of (MATCH . OVERRIDES).

MATCH is a plist selecting windows; OVERRIDES is a plist of what to do with
them.  The first rule that matches wins, so put the specific ones first.

    (setf *window-rules*
          '(((:app-id \"pavucontrol\")           :float t)
            ((:app-id \"firefox\")               :workspace 2)
            ((:title-contains \"Picture-in\")    :float t :border-color (1 0.4 0 1))
            ((:parent t)                         :float t)))

MATCH keys:

    :app-id           the app id, exactly, ignoring case
    :app-id-contains  a substring of it
    :title            the title, exactly, ignoring case
    :title-contains   a substring of it
    :app-id-glob      a ?/* pattern against it, case-insensitive
    :title-glob       a ?/* pattern against the title
    :parent-app-id    the app id of the window's parent, if it has one
    :parent           T for windows river reports as having a parent

A glob pattern is a whole-string match with ? for any one character and *
for any run, and ^ and $ pin the ends: \"^firefox-\" means *starts with
firefox-*, \"*YouTube*\" means *contains YouTube*, \"*terminal$\" means
*ends with terminal*.  A pattern with no anchor may match anywhere.

OVERRIDE keys are the ones in +WINDOW-RULE-KEYS+ — :float, :workspace,
:path, :focus, :fullscreen, :minimize, :snap, :pin, :border-color, :border-width,
:decoration, :capabilities, :tags and :label — plus :priority, which is not
an override at all: it orders the rules, higher first, with the list order
breaking ties.  Rules with no :priority are 0 and stay in list order, so the
line above reads exactly as it always has.

:LABEL IS WHAT THIS PROGRAM CALLS THE WINDOW when it has to name it -- in the
status line, on the drawn map, in a notification, in the tag and scratchpad
lists, and in a log line about it.  It is a name and not an address: two
windows may share one, and finding a window by name is what :TAGS is for.  See
WINDOW-NAME, which is the generic every one of those places asks.

This is the tier-0 half of window placement.  The tier-1 half is a method on
WINDOW-RULE-FOR, and the tier-2 half is a method on ON-WINDOW-OPEN; all three
are supported and this one requires no Lisp beyond a quoted list.")

(defun prepare-glob (pattern)
  "Canonicalise PATTERN for GLOB-MATCH-P: pin the ends it pins itself.

A ^ at the start demands the match begin at the start of the string, and a
$ at the end demands it end there; an end with no anchor is free, expressed
as an implicit wildcard.  So \"^firefox-\" means *starts with firefox-*,
\"*YouTube*\" means *contains YouTube*, and \"*terminal$\" means *ends with
terminal*.  Matching is case-insensitive, so this downcases once."
  (let* ((p (string-downcase pattern))
         (len (length p))
         (start (if (and (plusp len) (char= (char p 0) #\^)) 1 0))
         (end (if (and (plusp len) (char= (char p (1- len)) #\$)) (1- len) len))
         (core (subseq p start end)))
    (concatenate 'string
                 (if (plusp start) "" "*")
                 core
                 (if (= end len) "*" ""))))

(defun glob-match-p (pattern string)
  "True when STRING matches PATTERN, a whole-string glob.

* matches any run of characters, ? matches any single character, and every
other character matches itself, case-insensitively.  Memoised so a rule
cannot turn a long window title into exponential backtracking: the cost is
at most the product of the two lengths, whatever the pattern does."
  (let* ((pl (length pattern))
         (sl (length string))
         (memo (make-hash-table :test #'equal)))
    (labels ((match (pp ss)
               (multiple-value-bind (cached found) (gethash (cons pp ss) memo)
                 (if found
                     cached
                     (setf (gethash (cons pp ss) memo)
                           (cond
                             ((= pp pl) (= ss sl))
                             ((char= (char pattern pp) #\*)
                              (or (match (1+ pp) ss)
                                  (and (< ss sl) (match pp (1+ ss)))))
                             ((< ss sl)
                              (and (or (char= (char pattern pp) #\?)
                                       (char-equal (char pattern pp)
                                                   (char string ss)))
                                   (match (1+ pp) (1+ ss))))
                             (t nil)))))))
      (match 0 0))))

(defun window-rule-priority (rule)
  "The :PRIORITY of a rule's OVERRIDES, or 0 when it names none.

Higher numbers are consulted earlier, and rules with the same priority keep
their place in *WINDOW-RULES*, so a rule's position still breaks ties.  The
default of 0 puts every rule written before this key existed exactly where
it sits today."
  (or (getf rule :priority) 0))

(defun rule-overrides-without (rule key)
  "RULE with KEY removed from the plist, pairing intact."
  (loop for (k v) on rule by #'cddr
        unless (eq k key) append (list k v)))

(defun window-matches-rule-p (window match)
  "True when WINDOW satisfies every clause of MATCH."
  (loop for (key value) on match by #'cddr
        always (case key
                 (:app-id (and (c:window-app-id window)
                               (string-equal value (c:window-app-id window))))
                 (:app-id-contains
                  (and (c:window-app-id window)
                       (search value (c:window-app-id window) :test #'char-equal)
                       t))
                 (:title (and (c:window-title window)
                              (string-equal value (c:window-title window))))
                 (:title-contains
                  (and (c:window-title window)
                       (search value (c:window-title window) :test #'char-equal)
                       t))
                 (:app-id-glob
                  (and (c:window-app-id window)
                       (glob-match-p (prepare-glob value)
                                     (c:window-app-id window))))
                 (:title-glob
                  (and (c:window-title window)
                       (glob-match-p (prepare-glob value)
                                     (c:window-title window))))
                 (:parent-app-id
                  (let ((parent (c:window-parent-window window)))
                    (and parent (c:window-app-id parent)
                         (string-equal value (c:window-app-id parent)))))
                 (:parent (eq (and (c:window-parent-window window) t)
                              (and value t)))
                 (t (progn
                      (logmsg :warn "window rule: ~s is not a match key" key)
                      nil)))))

(defmethod window-rule-for ((policy lifecycle-policy) (window c:window))
  "The first rule in *WINDOW-RULES* whose match clause fits WINDOW.

Rules are consulted highest :PRIORITY first, then in list order — a rule's
position in the list is the tie-break, exactly as it was before :PRIORITY
existed, and a list with no priorities reads in the order it is written.

If no declarative rule answers, the :WINDOW-RULE hooks are asked -- first
non-NIL answer wins.  The table is what most people want and it is consulted
first; the hooks are how a module that stores rules some other way (methods,
say) gets into the same conversation without an :AROUND arms race."
  (or (loop for entry in (stable-sort (copy-list *window-rules*) #'>
                                      :key (lambda (entry)
                                             (window-rule-priority
                                              (rest entry))))
            when (and (consp entry) (window-matches-rule-p window (first entry)))
              return (check-window-rule (rule-overrides-without (rest entry)
                                                                :priority)
                                        window))
      (first (remove-if #'null
                        (guarded "window-rule hooks"
                          (run-hooks :window-rule window))))))

(defun apply-window-rule-appearance (rule window)
  "Put a rule's *appearance* overrides where the appearance generics find them.

On the window's PROPS rather than in slots, because a colour for one window is
exactly the kind of state DESIGN D20 predicted an extension would want and the
core has no business carrying permanently.  BORDER-COLOR and BORDER-WIDTH read
them back."
  (loop for (key value) on rule by #'cddr
        do (case key
             (:border-color (setf (c:prop window :border-color) value))
             (:border-width (setf (c:prop window :border-width) value))
             (:decoration (setf (c:prop window :decoration) value))
             (:capabilities (setf (c:prop window :capabilities) value))
             (:tags (setf (c:window-tags window)
                          (if (listp value) value (list value))))
             ;; #14: a rule may say WHERE, not only whether.  Stored on the props
             ;; because FLOAT-WINDOW-NOW is in the runtime and asks the same
             ;; question for a window opened by rule and one floated by a key.
             (:snap (setf (c:prop window :snap-place) value))
             (:pin (setf (c:window-pinned-p window) value))
             (:label (setf (c:prop window :label) value))))
  window)

;;; ==================================================================
;;; WHAT A WINDOW IS — floating, decoration, capabilities
;;; ==================================================================
;;;
;;; The questions asked *about* a window rather than about the tree.  A window
;;; rule overrides every one of them; APPLY-WINDOW-RULE-APPEARANCE above is
;;; what puts the override where these read it back.

(define-option *float-fixed-size-limit* '(900 . 700)
  "The largest a fixed-size window may be and still be floated for it.

A window that pins its minimum and maximum size to the same value is announcing
that it is a dialog — and that signal is right often enough to be the second
half of the shipped floating rule.  It is also *wrong* for a class of
application, which is why there is a limit here:

  * a number of GTK and Qt programs set fixed hints on their **main** window;
  * several set them transiently during startup, before the real size is known.

The user-visible result was a main application window arriving floating for no
reason the user could see and no diagnostic explaining the decision.  A
fixed-size window the size of the screen is not a dialog, and this is where
that gets said.  Set it to NIL to float every fixed-size window, or to
(0 . 0) to float none of them.")

(defmethod should-float-p ((policy lifecycle-policy) (window c:window))
  "Anything with a parent floats; a small fixed-size window floats; else tile.

River's spec says a window with a parent 'might be a dialog, file picker, or
similar', and that one signal covers the overwhelming majority of windows that
should not be tiled — without an application blacklist that goes stale.

A fixed-size hint is the second signal and catches the rest, *with a size
limit*.  Without one this over-floated: a program that pins its main window's
size, or pins it transiently during startup, arrived floating with nothing
anywhere to say why.  Every decision this method makes is now logged at
:DEBUG, naming the hint that caused it, because `why is this floating' had no
answer at all and is the first question anybody asks."
  (cond
    ((and *float-dialogs* (c:window-parent-window window))
     (logmsg :debug "~a floats: it has a parent, so river calls it a dialog"
             (name-of-window window))
     t)
    (t
     (multiple-value-bind (want-w want-h) (c:window-preferred-size window)
       (cond
         ((not (and want-w want-h)) nil)
         ((and *float-fixed-size-limit*
               (or (> want-w (car *float-fixed-size-limit*))
                   (> want-h (cdr *float-fixed-size-limit*))))
          (logmsg :debug "~a asked for a fixed ~dx~d, which is larger than ~
                          *float-fixed-size-limit* — tiling it"
                  (name-of-window window) want-w want-h)
          nil)
         (t
          (logmsg :debug "~a floats: it pinned itself to a fixed ~dx~d"
                  (name-of-window window) want-w want-h)
          t))))))

(defmethod default-float-rect ((policy lifecycle-policy) (window c:window)
                               (output c:output))
  "Honour the window's own preferred size when it pinned one, centred;
otherwise take a fraction of the output."
  (let ((area (c:output-rect output)))
    (multiple-value-bind (want-w want-h) (c:window-preferred-size window)
      (let ((w (or want-w (round (* (c:rect-w area) *float-fraction*))))
            (h (or want-h (round (* (c:rect-h area) *float-fraction*)))))
        (c:make-rect (+ (c:rect-x area) (floor (- (c:rect-w area) w) 2))
                     (+ (c:rect-y area) (floor (- (c:rect-h area) h) 2))
                     w h)))))

(defmethod window-capabilities ((policy lifecycle-policy) (window c:window))
  "Declare all four.  We honour all four, and fullscreen is free.

Returns a list of keywords drawn from :WINDOW-MENU, :MAXIMIZE, :FULLSCREEN and
:MINIMIZE — river's bitfield, in the keyword-list form the bindings use.
River draws client-side-decoration titlebar buttons from this, so declaring a
capability you do not honour produces a button that does nothing."
  (or (c:prop window :capabilities)
      (list :window-menu :maximize :fullscreen :minimize)))

(defmethod decoration-mode ((policy lifecycle-policy) (window c:window))
  "Server-side, which under river means our borders and no client titlebar.

A window rule's :DECORATION overrides it, which is what an application that
draws a titlebar you actually want — a browser with tabs in it — needs."
  (or (c:prop window :decoration) :ssd))

;;; ==================================================================
;;; WHAT HAPPENS TO IT — arriving, leaving, minimize, restore
;;; ==================================================================
;;;
;;; CONTAINER-LABEL and CONTAINER-ROLE are structure decisions and live in
;;; policy/structure.lisp; ON-KEY is an input decision and lives in
;;; policy/input.lisp.  They were once here, when this file was everything.

(defmethod on-window-open ((policy lifecycle-policy) world (window c:window))
  "Place a newly appeared window and, by default, focus it.

The float decision comes first and short-circuits everything: a floated window
is never in the tree, so there is no placement to make.  Returning NIL tells
the runtime that no tiled path exists.

Every documented rule key is honoured here, which took three of them from
`listed in the docstring' to `does something'."
  (let ((rule (guarded "window-rule-for" (window-rule-for policy window))))
    (apply-window-rule-appearance rule window)
    ;; A declarative rule wins over the computed guess, so that people who do
    ;; not want to write methods still get the escape hatch.  MEMBER rather
    ;; than GETF, so that an explicit (:float nil) can *stop* a window floating
    ;; that SHOULD-FLOAT-P would have floated — which is the whole reason to
    ;; write the rule for half the applications people write rules for.
    (setf (c:window-floating-p window)
          (if (member :float rule)
              (and (getf rule :float) t)
              (or (and (getf rule :snap) t)
                  (and (getf rule :pin) t)
                  (and (guarded "should-float-p" (should-float-p policy window))
                       t))))
    (when (getf rule :fullscreen)
      (setf (c:window-fullscreen-p window) t))
    ;; WHETHER THIS ARRIVAL TAKES THE CURSOR, decided once and recorded (#19).
    ;; Recorded because a window that floats never reaches the tiled branch
    ;; below -- ON-WINDOW-OPEN answers NIL for it and the runtime gives it a
    ;; rectangle -- and the float slot would otherwise be handed out by
    ;; FLOAT-WINDOW-NOW on its own judgement.  One decision, one place; the
    ;; runtime reads this prop rather than repeating the question.
    ;; A WINDOW RULED TO MINIMIZE OPENS PUT AWAY, FLOATING OR NOT (#301).  The
    ;; floating branch used to return before the :minimize override below, and
    ;; the runtime's FLOAT-WINDOW-NOW then focused it because FOCUS-ON-OPEN was
    ;; still true.  The rule says scratchpad, so it takes neither the cursor nor
    ;; the keyboard.
    (let ((take-focus (and (not (getf rule :minimize))
                           (if (member :focus rule)
                               (and (getf rule :focus) t)
                               (and *focus-new-windows*
                                    (may-take-focus-p policy world window))))))
      (setf (c:prop window :focus-on-open) take-focus))
    (cond
      ((c:window-floating-p window)
       (when (getf rule :minimize)
         (on-minimize policy world window))
       nil)
      (t
       (multiple-value-bind (path disposition) (spawn-target policy world window)
         ;; :WORKSPACE names a workspace by the number written on the key that
         ;; reaches it, so it counts from one like every other workspace in the
         ;; system.  Resolved before :PATH, which is absolute and wins.
         (let* ((rule-path (or (getf rule :path)
                               (workspace-rule-path world (getf rule :workspace))))
                ;; A :PATH is absolute and hand-typed, so it can name nothing.
                ;; Unlike the guarded calls around it this one reached surgery
                ;; and errored out of ON-WINDOW-OPEN -- losing the window over a
                ;; typo in a config.  Validate it and fall back to the computed
                ;; spawn target, saying so, exactly as an unknown rule key does.
                (path (cond ((null rule-path) path)
                            ((c:resolve-path (c:world-root world) rule-path)
                             rule-path)
                            (t (logmsg :warn "window rule for ~a: :path ~s names ~
                                             no place; using the default target."
                                       (name-of-window window) rule-path)
                               path)))
                (rule-placed (and rule-path
                                  (c:resolve-path (c:world-root world) rule-path)))
                (disposition (if rule-placed
                                 (if (c:empty-pane-p (c:resolve-path
                                                      (c:world-root world) path))
                                     :fill
                                     :split)
                                 disposition))
                (leaf (c:make-leaf window))
                (landed (place-node policy world leaf path disposition)))
           ;; A TARGET-HERE LATCH IS SPENT WHERE THE WINDOW ACTUALLY LANDED.
           ;; PLACE-NODE is the only place that knows that, and it runs after
           ;; SPAWN-TARGET answered; so the latch is decremented here rather
           ;; than guessed at in the policy.
           (when *spawn-target-used-p*
             (note-spawn-target-used landed))
           (when (getf rule :minimize)
             (on-minimize policy world window)
             (return-from on-window-open landed))
           (when (c:prop window :focus-on-open)
             (jump-cursor policy world landed))
           landed))))))

;;; ------------------------------------------------------- the user was here
;;;
;;; One timestamp and one function, because three call sites in the seat's event
;;; path fire the same hook and every one of them is also evidence of a user
;;; being present.  Focus stealing (#19) is the first reader: a window that
;;; arrives a second after a keystroke is not the same event as one that arrives
;;; after five minutes of silence, and the difference is worth recording once.
;;;
;;; Here rather than in hooks.lisp, which is where it belongs by subject: the
;;; compiler macro on RUN-HOOKS needs HOOK-ARGUMENTS at compile time, and a
;;; call from inside that file is one file too early for it.  The build gate
;;; found that, which is what it is for.

(defvar *last-user-activity* nil
  "When a key was pressed or the pointer moved, on GET-INTERNAL-REAL-TIME.

NIL before the first event of a session, which is deliberately different from
`a very long time ago': a window that appears before anybody has touched the
machine has not interrupted anything, and FOCUS-QUIET-P says so.")

(defun note-user-activity ()
  "Record that the user did something, and tell the :USER-ACTIVITY hooks.

The runtime calls this from the seat's event path; nothing else should, because
activity recorded by something that is not the user is not evidence of one."
  (setf *last-user-activity* (get-internal-real-time))
  (run-hooks :user-activity))

(defun focus-quiet-p (&optional (seconds *focus-quiet-seconds*))
  "True when nothing has been typed or clicked for SECONDS."
  (or (null *last-user-activity*)
      (>= (- (get-internal-real-time) *last-user-activity*)
          (* seconds internal-time-units-per-second))))

;;; ==================================================================
;;; FOCUS STEALING (#19)
;;; ==================================================================

(defun may-take-focus-p (policy world window)
  "May a newly opened WINDOW take the cursor?  See *FOCUS-STEAL-POLICY*.

Three pieces of evidence, asked in the order that decides most arrivals
fastest: is it the application you are using, is it a dialog of something on
screen, and -- failing both -- has the machine been quiet long enough that this
is probably what you asked for.

Deliberately *not* a rule engine.  Per-application exceptions are window rules,
which already exist, already win over this, and already have a syntax people
have seen: `(((:app-id \"slack\") :focus nil))'.

POLICY is here because a policy may answer differently -- a workspace-scoped
rule, an allowlist of applications, a second monitor that never takes focus --
and answering it by method is how every other placement question is answered."
  (declare (ignore policy))
  (let ((mode *focus-steal-policy*))
    (cond
      ((eq mode :never) nil)
      ((eq mode :always) t)
      (t ;; :SMART, and anything unrecognised behaves like the default
       (or (same-application-p world window)
           (dialog-p window)
           (focus-quiet-p))))))

(defun same-application-p (world window)
  "Is WINDOW the same application as the window the cursor is on?"
  (let* ((here (and world (c:world-focus-window world)))
         (app (c:window-app-id window)))
    (and here app (equal app (c:window-app-id here)))))

(defun dialog-p (window)
  "Did river report a parent for WINDOW?  Then it is a dialog of something.

The cheapest and strongest evidence there is: a file picker, a print dialog and
a preferences window all carry one, and none of them is an interruption -- they
are the answer to a click."
  (not (null (c:window-parent-window window))))

(defun workspace-rule-path (world number)
  "The path of workspace NUMBER, counting from one, growing the list to reach it.

NIL when NUMBER is not a number or the root is not a workspace container, which
is the honest answer for a rule naming a workspace in a policy that has none."
  (when (integerp number)
    (let ((stack (c:world-workspaces world))
          (index (max 0 (1- number))))
      (when stack
        ;; MAKE-WORKSPACE, not a bare leaf: a rule that reaches workspace 9
        ;; before it exists must grow the same kind of workspace the rest of
        ;; the system makes (a plane under the lattice, an empty pane under the
        ;; default), or it silently ignores *NEW-WORKSPACE* and the override.
        (loop while (<= (c:container-count stack) index)
              do (let ((new-index (c:container-count stack)))
                   (c:insert-child stack new-index
                                   (or (guarded "make-workspace"
                                         (make-workspace (current-policy) world
                                                         new-index))
                                       (c:make-leaf)))))
        (c:first-leaf-path (c:child-at stack index) (list index))))))

(defun workspace-node-p (world node)
  "T when NODE is one of the workspaces itself, not something inside one.

A workspace's contents are a container (a split under the default policy, a
plane under the lattice) and that container is what empties when its last
window closes.  Distinguishing the two is the whole of D19: a split that runs
dry is debris and must go, while the *workspace* running dry is a place you
can spawn into and must survive, in place, index unchanged."
  (let ((workspaces (c:world-workspaces world)))
    (and workspaces
         (loop for i below (c:container-count workspaces)
               thereis (eq node (c:child-at workspaces i))))))

(defun path-inside-p (path ancestor)
  "True when PATH is ANCESTOR itself or lies beneath it."
  (and ancestor
       (<= (length ancestor) (length path))
       (equal ancestor (subseq path 0 (length ancestor)))))

(defun remove-window-from-tree (policy world window)
  "Take WINDOW's pane out of the tree, keeping every workspace standing.

Returns the suggested focus path, or NIL when WINDOW was in no tree (it is a
float, or already gone).  The tree is left simplified: a workspace that loses
a window from a multi-pane split collapses that split, exactly as closing an
ordinary pane does.

The one case that is not a plain removal is a workspace whose whole content is
the window — and there the pane IS the workspace node.  Removing it by path
deletes the workspace, shifts every later index, and quietly kills the place
the user asked D19 to keep.  So that leaf is emptied in place instead: the
pane goes with the window's intention, but the workspace survives, unchanged,
ready to spawn into."
  (let* ((root (c:world-root world))
         (leaf (c:leaf-holding root window))
         (path (and leaf (c:node-path-to root leaf))))
    (when path
      (if (workspace-node-p world leaf)
          (progn
            (setf (c:leaf-window leaf) nil)
            ;; #319: the emptied leaf's path says nothing about where the
            ;; cursor is.  Repair from the cursor so a background close on
            ;; another workspace leaves the user standing where they were.
            (c:repair-path root (c:world-cursor world *seat*)))
          (multiple-value-bind (removed new-root suggested)
              (c:tree-remove-at root path
                                :simplify (lambda (node)
                                            (should-collapse-p policy node))
                                :focus-path (c:world-cursor world *seat*))
            (declare (ignore removed))
            (setf (c:world-root world) new-root)
            suggested)))))

(defmethod on-window-close ((policy lifecycle-policy) world (window c:window)
                            path)
  "Take the window's pane out with it, and let its sibling grow.

This is DESIGN D17's CLOSE.  The other half of D17 — CLEAR, which empties the
pane but leaves it standing, so that you are now *in* an empty pane — is a
separate command rather than a mode, because they are different intentions and
a mode would make you remember which one you were in."
  (let* ((root (c:world-root world))
         (cursor (c:world-cursor world *seat*))
         ;; #319: FOCUS-AFTER-REMOVE is the policy for where the cursor goes
         ;; when the *focused* window closes.  Closing a background window
         ;; must still repair the tree (the focused node may have been
         ;; renumbered by a collapse), but it must not move the cursor off the
         ;; pane the user is typing into.
         (closing-cursor (and path (path-inside-p cursor path))))
    (unless (and path (c:resolve-path root path))
      (return-from on-window-close cursor))
    (let ((suggested (remove-window-from-tree policy world window)))
      (when suggested
        (let ((landed (if closing-cursor
                          (focus-after-remove policy world path suggested)
                          suggested)))
          ;; THROUGH REPAIR-CURSOR, NOT INTO THE SLOT.  This is the commonest
          ;; focus change there is — close a window and the cursor lands
          ;; somewhere else — and writing the slot here skipped both halves of
          ;; the notification: ON-FOCUS-CHANGE, so :MRU never learned that the
          ;; place had moved, and the :FOCUS-CHANGED hook, which is documented
          ;; "run after the cursor moves" and did not.  REPAIR-CURSOR is exactly
          ;; REPAIR-PATH plus those two, and has been since it was written.
          (repair-cursor policy world landed))))))

(defmethod on-minimize ((policy lifecycle-policy) world (window c:window))
  "Take the window out of the tree entirely and put it on the scratchpad.

The stated requirement, honoured literally: *minimized windows leave the
tiling tree and the remaining windows retile without them*.  Minimize is not
'hide it somewhere', it is 'take it out of the layout'.  River is explicit
that this is entirely ours to define — the window manager is free to ignore
the request, hide the window, or do whatever else it chooses.

The path it came from is remembered on the window, so RESTORE can put it back
where it was if that place still exists."
  (let* ((root (c:world-root world))
         (leaf (c:leaf-holding root window))
         (path (and leaf (c:node-path-to root leaf))))
    (when path
      (setf (c:window-home-path window) path)
      (let ((suggested (remove-window-from-tree policy world window)))
        ;; THROUGH REPAIR-CURSOR, NOT INTO THE SLOT -- exactly as ON-WINDOW-CLOSE
        ;; does.  Writing WORLD-CURSOR directly skipped ON-FOCUS-CHANGE (so :MRU
        ;; never recorded the window we left) and the :FOCUS-CHANGED hook, which
        ;; made minimize/restore asymmetric: RESTORE announces, MINIMIZE did not,
        ;; and the minimize -> look-elsewhere -> restore flow restore exists to
        ;; serve corrupted the focus history it depends on.
        (when suggested
          (repair-cursor policy world suggested))))
    (setf (c:window-minimized-p window) t)
    (pushnew window (c:world-scratchpad world))
    window))

(defmethod on-restore ((policy lifecycle-policy) world (window c:window))
  "Bring a window back from the scratchpad.

To the slot it was minimized from when that slot still exists, and to the
cursor's pane otherwise.  Remembering the slot is worth the one accessor: the
common case is minimize-look-at-something-else-restore, and landing back where
you were is the difference between minimize being useful and being a way to
lose a window."
  (setf (c:world-scratchpad world) (remove window (c:world-scratchpad world))
        (c:window-minimized-p window) nil)
  ;; A FLOAT THAT WAS PUT AWAY COMES BACK A FLOAT (#213).  It is still on the
  ;; float list and it already has a place; building a leaf for it here put the
  ;; same window in the tree as well, so the emitter placed it as both a tile
  ;; and a float.  Clearing the scratchpad facts above is the whole restore.
  (when (c:window-floating-p window)
    (return-from on-restore window))
  (let* ((root (c:world-root world))
         (home (c:window-home-path window))
         (target (and home (c:resolve-path root home)))
         (leaf (c:make-leaf window)))
    (cond
      ;; The old slot survives and is empty: it is still yours.
      ((and target (typep target 'c:leaf) (c:leaf-empty-p target))
       (setf (c:world-root world) (c:tree-replace-at root home leaf))
       (jump-cursor policy world home))
      (t
       (let ((landed (place-node policy world leaf (c:world-cursor world *seat*)
                                 (if (let ((here (c:world-leaf-at
                                                  world (c:world-cursor world *seat*))))
                                       (and here (c:leaf-empty-p here)))
                                     :fill :split))))
         (jump-cursor policy world landed))))))

(defmethod key-unbound ((policy input-policy) world keysym)
  "Typing in an empty pane spawns something there.  DESIGN D19.

Returns the *name* of a command to run, or NIL — deliberately not running it,
because policy may not depend on the runtime and the command registry lives
there.  The runtime looks the name up and runs it.

Only fires when the cursor is on an empty pane; anywhere else an unbound key
is simply unbound, which is what you want, because otherwise every typo in
every application would launch a browser."
  (let ((leaf (c:world-leaf-at world)))
    (when (and leaf (c:leaf-empty-p leaf) (characterp keysym))
      (cdr (assoc (char-downcase keysym) *empty-pane-keys* :test #'eql)))))

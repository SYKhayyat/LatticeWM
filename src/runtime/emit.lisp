;;;; runtime/emit.lisp --- Turning a layout into protocol calls.
;;;;
;;;; This is the only file that knows both what the model means and what the
;;;; wire wants.  Policy says where things go; this decides which protocol
;;;; sequence each call belongs in, and never lets that distinction leak
;;;; upwards.
;;;;
;;;; THE SHAPE OF THE PROBLEM
;;;;
;;;; A layout produces two kinds of instruction at once, and river will not
;;;; accept them at the same time:
;;;;
;;;;   propose_dimensions, focus, capabilities   MANAGE sequence only
;;;;   set_position, borders, hide/show, order   rendering state
;;;;
;;;; So the layout is computed once, split into two piles, and each pile is
;;;; drained when its sequence comes round.  The manage pile is held on the
;;;; server object between sequences.
;;;;
;;;; EVERYTHING IS DIFFED.  River processes every request we send before it can
;;;; act on further input, and the spec has an `unresponsive' error it will use
;;;; if we are slow.  Re-sending a hundred unchanged positions on every
;;;; keystroke is a real cost for no benefit, so each property remembers what
;;;; was last sent for it.

(in-package #:latticewm/runtime)

(defun emitted (window property)
  "The last value sent for PROPERTY of WINDOW.

A TABLE PER WINDOW RATHER THAN ONE TABLE KEYED ON (WINDOW . PROPERTY).  The
pair had to be consed to ask a question — about ten allocations per window per
relayout in the steady state where the answer is `nothing changed' and nothing
is sent — which is the shape of pressure image.lisp shrinks
BYTES-CONSED-BETWEEN-GCS to 8 MB to defend against, on the grounds that a GC
pause during a keystroke is input latency, directly and visibly.  It also made
FORGET-WINDOW-STATE walk every key of a table it wanted one window's worth of."
  (let ((properties (gethash window (server-emitted *server*))))
    (if properties (gethash property properties :none) :none)))

(defun (setf emitted) (value window property)
  (let ((properties (or (gethash window (server-emitted *server*))
                        (setf (gethash window (server-emitted *server*))
                              (make-hash-table :test #'eq :size 8)))))
    (setf (gethash property properties) value)))

(defmacro when-changed ((window property value) &body body)
  "Run BODY only if VALUE differs from what was last sent for PROPERTY."
  (let ((v (gensym "VALUE")) (w (gensym "WINDOW")) (p (gensym "PROPERTY")))
    `(let ((,v ,value) (,w ,window) (,p ,property))
       (unless (equal ,v (emitted ,w ,p))
         (setf (emitted ,w ,p) ,v)
         ,@body))))

(defun forget-window-state (window)
  "Drop the diff cache for WINDOW.

Called when a window goes away, and when we deliberately want the next
relayout to re-send everything — after a hot reconnect, say."
  (remhash window (server-emitted *server*)))

(defun forget-emitted-property (window property)
  "Forget that PROPERTY was sent for WINDOW, so the next emit sends it again."
  (let ((properties (gethash window (server-emitted *server*))))
    (when properties (remhash property properties))))

;;; ------------------------------------------------------------ the layout

(defun output-contents (policy)
  "(OUTPUT NODE PREFIX) for every output, asking OUTPUT-CONTENT once each.

ONCE PER OUTPUT PER RELAYOUT, which it was not: SOLO-WINDOWS asked every output
what it was showing and then COMPUTE-LAYOUT asked all of them again, same
policy, same world, same outputs, five lines apart.  A method that walks a
workspace stack to answer paid for it twice, and a method with a side effect —
which is a mistake, but a findable one — had it twice per frame instead of
once.

Asking before either of them also makes the answer *consistent*: the second
call happened after P:*SOLO-WINDOWS* was set, so a policy whose OUTPUT-CONTENT
read it would have seen two different worlds within one relayout."
  (let ((out '()))
    (c:refresh-share-rects *world*)
    (dolist (output (all-outputs) (nreverse out))
      ;; A FOLLOWER IN A SHARED GROUP ASKS NOTHING AND DRAWS NOTHING (#96): the
      ;; leader lays the one plane out across the whole group, so an entry for
      ;; the follower would be the duplicate-node mistake this file diagnoses
      ;; three paragraphs down, arrived at deliberately.
      (unless (c:share-follower-p output)
        (multiple-value-bind (node prefix)
            (guarded "output-content" (p:output-content policy *world* output))
          (push (list output node prefix) out))))))

(defun compute-layout (&optional (policy (p:current-policy))
                                 (contents (output-contents policy)))
  "Lay the world out over the outputs and return the placements.

Multi-monitor is one model with one viewport per output (PLAN §fiat), so this
lays the same tree out on each output and lets the policy decide what each one
shows.  With a single output — which is every laptop — it is one call.

CONTENTS is what OUTPUT-CONTENTS answered, passed in by RELAYOUT so that the
question is asked once for the whole frame.  Defaulted so that a REPL can still
call this with no arguments, which is what it is exported for."
  (let ((root (c:world-root *world*)))
    (cond
      ;; No outputs yet: lay out over a nominal rectangle so the tree is in a
      ;; consistent state.  Nothing is drawn, because nothing is connected.
      ((null contents)
       (guarded "layout" (p:layout-node policy root (c:make-rect 0 0 1920 1080))))
      (t
       (let ((placed '())
             (shown '()))
         (dolist (entry contents (nreverse placed))
           (destructuring-bind (output node prefix) entry
             ;; SAID ONCE, AND ONLY WHEN IT HAPPENS.  Two outputs answering with
             ;; the same node is the mistake OUTPUT-CONTENT's docstring names:
             ;; every window is placed twice, the second placement wins, and the
             ;; layout collapses onto the last output while the model reports
             ;; that all is well.  It reached a real two-monitor desktop once,
             ;; through a door the fix for it did not cover, and the thing that
             ;; made it expensive is that nothing anywhere said a word.
             ;; ENSURE-WORKSPACES-FOR-OUTPUTS makes it unreachable for the
             ;; shipped policy; this is what an extension gets instead of a
             ;; black screen.  Since #96 the one honest way two outputs show
             ;; one node is a shared group, and that answer is *one* entry
             ;; built by OUTPUT-CONTENTS above -- a duplicate reaching here is
             ;; a group whose leader is not the one the layout was asked for.
             (when (and node (member node shown))
               (note-once :duplicate-output-content
                          "~a and another output are showing the same node, so ~
                           every window on it will be placed twice and the ~
                           second screen will be blank.  See OUTPUT-CONTENT."
                          (or (c:output-name output) "an output")))
             (push node shown)
             (when node
               ;; Paths come back relative to NODE; rebase them onto the root so
               ;; that a placement is addressable globally and the cursor can be
               ;; compared against it.
               (dolist (placement (guarded "layout"
                                    (p:layout-node policy node
                                                   (p:outer-rect policy output))))
                 (destructuring-bind (child path rect visible) placement
                   (push (list child (append prefix path) rect visible)
                         placed)))))))))))

(defun solo-windows (policy &optional (contents (output-contents policy)))
  "(OUTPUT . WINDOW) for every output whose workspace shows one window alone.

Computed once, before the layout, because the answer is needed *by* the layout
— OUTER-RECT drops the screen-edge gap and WINDOW-DIMENSIONS sizes the window
against a border that BORDER-WIDTH is about to say is zero — and again during
the emit, where the border is actually sent.  Two computations would be two
chances to disagree, and the disagreement's shape is a window sized for a
border it does not get.

The probe rectangle is the output's own, before the gap and the reserved space
come out of it.  It is a rectangle only so that LAYOUT-CHILDREN can be asked
which children it would place; a few pixels either way cannot change a count
that has to be exactly one."
  (let ((out '()))
    (dolist (entry contents (nreverse out))
      (destructuring-bind (output node prefix) entry
        (declare (ignore prefix))
        (when node
          (let ((window (guarded "solo-window"
                          (p:solo-window policy node (c:output-rect output)))))
            (when window (push (cons output window) out))))))))

(defun draw-overlays ()
  "Draw everything we render ourselves, and place it above the windows.

Runs at the end of a render sequence: an overlay is a wl_surface of ours
positioned by a river node, so it is rendering state like any other."
  (dolist (output (all-outputs))
    (guarded "echo area" (draw-echo-area *world* output)))
  (guarded "overlays" (run-hooks :draw-overlays)))

(defun index-placements (placements)
  "A node-to-rect hash, cached on the world for motion and pointer hit tests."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (placement placements table)
      (destructuring-bind (node path rect visible) placement
        (declare (ignore path visible))
        (setf (gethash node table) rect)))))

(defun check-window-uniqueness (&optional (world *world*))
  "Every window that appears in more than one leaf of WORLD's tree, as a list.

The tree invariant #163: a window lives in exactly one place.  Logs an :error
naming the windows when there are any, and answers the list either way so a
test can assert it is empty.  Run at :debug before every relayout -- after the
mutations that made the tree -- and called directly by the tests."
  (let ((dupes (and world (c:duplicate-windows (c:world-root world)))))
    (when dupes
      (logmsg :error "tree invariant: ~d window~:p in more than one leaf: ~{~s~^ ~}"
              (length dupes) dupes))
    dupes))

(defun relayout (&key (force nil))
  "Recompute the layout and emit everything that changed.

Called after every command that could have moved something.  It is safe to
call more than once — the diff makes a redundant call nearly free — so callers
should err towards calling it rather than reasoning about whether they must."
  (unless (and *server* *world*)
    (return-from relayout nil))
  ;; Called from outside any protocol sequence — which is what happens when you
  ;; evaluate (relayout) at a SWANK REPL, and is the single most likely thing
  ;; for anyone extending this to type.  Emitting here would violate the
  ;; sequence discipline on every request; instead, ask river for a manage
  ;; sequence and do the work when it arrives.
  ;;
  ;; This is what makes (setf *gaps* 8) (relayout) work from a REPL, which is
  ;; the whole live-development story and would otherwise have been a trap with
  ;; a good error message in it.
  ;; THE TREE INVARIANT, AT :DEBUG (#163).  Checked before the layout is
  ;; computed so a window in two leaves is named in the log rather than only
  ;; showing up as a wrong screen.
  (when (eq *log-level* :debug)
    (check-window-uniqueness *world*))
  (when (null w:*sequence*)
    (when force (clrhash (server-emitted *server*)))
    (mark-dirty)
    (request-manage)
    (return-from relayout :deferred))
  (when force
    (clrhash (server-emitted *server*)))
  ;; EVERY OUTPUT NEEDS A WORKSPACE OF ITS OWN, AND THIS IS THE PLACE THAT
  ;; CANNOT BE FORGOTTEN.  It used to be asked only when an output appeared, so
  ;; anything that replaced the workspace stack afterwards — a restored layout
  ;; is the one that bit — left two monitors sharing one workspace, which draws
  ;; every window twice and blacks out the second screen.  Asserting it here
  ;; means no door into the workspace stack has to remember, because there is
  ;; no way to reach a screen except through this function.  Idempotent, and a
  ;; LENGTH and a comparison in the case where nothing is wrong, which is every
  ;; call but a handful in the life of a session.
  (guarded "workspaces for outputs" (p:ensure-workspaces-for-outputs *world*))
  ;; SET BEFORE THE LAYOUT AND LEFT STANDING, exactly like the two PROPs below.
  ;; BORDER-WIDTH is asked once by WINDOW-DIMENSIONS on the way down and once by
  ;; EMIT-BORDERS on the way out and the two have to agree; so does anything
  ;; that asks afterwards, which is why this is not a binding that unwinds.
  ;; It has to precede COMPUTE-LAYOUT because the layout is one of its readers.
  ;; See P:*SOLO-WINDOWS*.
  (let* ((policy (p:current-policy))
         ;; What each output is showing, asked once for the whole frame rather
         ;; than once here and once again inside COMPUTE-LAYOUT.
         (contents (output-contents policy))
         (placements (progn (setf p:*solo-windows* (solo-windows policy contents))
                            (compute-layout policy contents))))
    (setf (c:prop *world* :last-placements) placements
          (c:prop *world* :rect-index) (index-placements placements))
    ;; Split the work.  The manage pile waits for the next manage sequence.
    (setf (server-pending-dimensions *server*)
          (collect-dimension-work policy placements))
    ;; RENDER-ORDER IS ASKED ONCE, DOWN IN EMIT-RENDER-ORDER, ABOUT THE WHOLE
    ;; RENDER LIST.  It used to be asked here, about the tree placements alone,
    ;; and the floats were appended unconditionally afterwards — so a policy
    ;; that put a float below a tiled window was overruled by the caller and
    ;; looked like a broken generic.  Emitting position and borders in render
    ;; order bought nothing; only the place_above chain cares.
    (emit-rendering-state policy placements)
    (draw-overlays)
    (run-hooks :layout-changed)
    placements))

(defun collect-dimension-work (policy placements)
  "The window-management half of the layout: what size each window should be.

Returned as a list of (WINDOW WIDTH HEIGHT) rather than sent, because
propose_dimensions is manage-sequence-only and a relayout can happen at any
time."
  (let ((out '()))
    (dolist (placement placements (nreverse out))
      (destructuring-bind (node path rect visible) placement
        (declare (ignore path))
        (when (and visible (typep node 'c:leaf) (c:leaf-window node))
          (let ((window (c:leaf-window node)))
            (when (and (c:window-live-p window)
                       (not (c:window-minimized-p window))
                       (not (c:window-fullscreen-p window)))
              (multiple-value-bind (width height)
                  (guarded "window-dimensions"
                    (p:window-dimensions policy node rect))
                (when (and width height)
                  (push (list window (max 1 width) (max 1 height)) out))))))))))

(defun emit-window-management-state ()
  "Reconcile every window's management state with the model.  Manage only.

WHY THIS EXISTS RATHER THAN EACH COMMAND SENDING ITS OWN REQUESTS.  Floating,
minimizing and fullscreening all change window-management state, which is legal
only inside a manage sequence.  A command invoked from a *key binding* is
already inside one; the same command invoked from a REPL is not.  So a
command that sent its own requests worked when typed and failed when evaluated
— which is precisely backwards, since the REPL is the development interface.

Instead the commands change the model and this reconciles it, from the one
place that is always in the right sequence.  It is the same rule the file
header states: policy says where things go, the runtime decides which sequence
that turns into.  Diffed, so the common case sends nothing."
  (do-windows (window)
    (let ((proxy (c:window-proxy window)))
      (when (and proxy (c:window-live-p window))
        ;; Tiled edges: a floating window is adjacent to nothing, so clients
        ;; stop suppressing their rounded corners and shadows.
        (when-changed (window :tiled (not (c:window-floating-p window)))
          (best-effort "set_tiled"
            (w:window-set-tiled proxy (if (c:window-floating-p window)
                                          w:+edges-none+
                                          w:+edges-all+))))
        ;; Fullscreen.  Cheap in both directions: river ignores clip boxes and
        ;; draws no borders while fullscreen, so there is no relayout either
        ;; way.
        (when-changed (window :fullscreen (c:window-fullscreen-p window))
          (if (c:window-fullscreen-p window)
              ;; THE WINDOW'S OUTPUT, NOT THE CURSOR'S.  This read
              ;; CURRENT-OUTPUT, which is the output the *cursor* is on, so
              ;; fullscreening a window on the second monitor while the
              ;; cursor was on the first put it fullscreen on the first.
              ;; OUTPUT-OF-WINDOW exists, is exported, and was called by
              ;; nothing -- which is how a bug this visible survived: the
              ;; right answer was written, published, and never reached.
              ;;
              ;; CURRENT-OUTPUT remains the fallback for a window whose rect
              ;; overlaps no output at all, which is what a window that has
              ;; never been placed looks like.
              (best-effort "fullscreen"
                (let ((output (or (output-of-window window) (current-output))))
                  (if (and output (c:output-proxy output))
                      (progn
                        (w:window-fullscreen proxy (c:output-proxy output))
                        (w:window-inform-fullscreen proxy))
                      ;; NO OUTPUT TO SEND IT TO (#208).  WHEN-CHANGED HAS
                      ;; ALREADY RECORDED :FULLSCREEN AS SENT, SO THE NEXT
                      ;; MANAGE SEQUENCE -- WHEN AN OUTPUT RETURNS -- WOULD
                      ;; COMPARE EQUAL AND NEVER SEND THE REQUEST.  Forget the
                      ;; innocent record instead, so the request is retried
                      ;; the moment there is somewhere to send it.
                      (forget-emitted-property window :fullscreen))))
              (progn
                (best-effort "fullscreen"
                  (w:window-exit-fullscreen proxy)
                  (w:window-inform-not-fullscreen proxy))
                ;; RIVER SAYS POSITION AND DIMENSIONS ARE UNDEFINED AFTER
                ;; EXIT_FULLSCREEN until the manager proposes and positions
                ;; the window.  While fullscreen, our normal emit still ran
                ;; and left the diff table holding pre-fullscreen values, so
                ;; on exit every same-value comparison skipped the
                ;; requests and the window stayed at whatever geometry the
                ;; compositor chose (#27).  Forget those properties so the
                ;; relayout and dimension work now running in this same manage
                ;; sequence send them again.  Borders and clip were ignored
                ;; while fullscreen too, so they are resent as well.
                (dolist (property '(:dimensions :position :borders :clip))
                  (forget-emitted-property window property)))))))))

(defun close-window-later (window)
  "Ask river to close WINDOW at the next manage sequence.

Not now, because now is almost never legal.  river_window_v1.close is
window-management state, and every caller is a command running from a key
binding -- which is outside any sequence.  Sending it there is a
SEQUENCE-VIOLATION, which GUARDED turns into a log line and a window that does
not close.

That is what Super+q did on every machine from the first day: seven refusals
in the log of the first bare-metal session that pressed it, and nothing on
screen to say why."
  (when (and *server* window (c:window-proxy window))
    (pushnew window (server-pending-closes *server*))
    (request-manage)
    t))

(defun emit-pending-closes ()
  "Drain the windows waiting to be closed.  Manage sequence only."
  (let ((work (server-pending-closes *server*)))
    (setf (server-pending-closes *server*) '())
    (dolist (window work)
      (when (c:window-proxy window)
        (best-effort "close" (w:window-close (c:window-proxy window)))))))

(defun emit-dimension-work ()
  "Drain the pending propose_dimensions work.  Manage sequence only."
  (let ((work (server-pending-dimensions *server*)))
    (setf (server-pending-dimensions *server*) '())
    (dolist (entry work)
      (destructuring-bind (window width height) entry
        ;; The same boundary as the position, and the same reason: a very wide
        ;; cell is geometry, and the request carries an int (#91).
        (let ((width (w:clamp-int32 width))
              (height (w:clamp-int32 height)))
          (when (c:window-proxy window)
            (when-changed (window :dimensions (list width height))
              (best-effort "propose_dimensions"
                (w:window-propose-dimensions (c:window-proxy window)
                                             width height)))))))))

;;; ------------------------------------------------------- rendering state

(defun emit-rendering-state (policy placements)
  "Position, order, borders, visibility and clipping for everything.

Note the ordering pass at the end: river says the initial position of a node in
the render list is *undefined*, so a node nobody ordered can be drawn anywhere
in the stack.  Every visible node has to be ordered explicitly, every time its
set changes, or overlapping windows flicker between frames."
  (let ((cursor (c:world-cursor *world*))
        (shown '()))
    (dolist (placement placements)
      (destructuring-bind (node path rect visible) placement
        (when (typep node 'c:leaf)
          (let ((window (c:leaf-window node)))
            (when (and window (c:window-proxy window) (c:window-live-p window))
              (cond
                ((and visible (not (c:window-minimized-p window)))
                 (push placement shown)
                 (emit-window-visible policy window node path rect cursor))
                (t
                 (when-changed (window :shown nil)
                   (best-effort "hide" (w:window-hide (c:window-proxy window)))))))))))
    ;; The floats come back as placements rather than being appended by the
    ;; caller, so that RENDER-ORDER is handed the whole render list and its
    ;; answer is the whole answer.
    (let ((render-list (append (nreverse shown) (emit-floats policy))))
      (hide-unplaced-windows render-list)
      (emit-render-order policy render-list))))

(defun hide-unplaced-windows (render-list)
  "Hide every live window the layout did not place at all.

WITHOUT THIS, `NOT PLACED' AND `PLACED AND INVISIBLE' MEAN DIFFERENT THINGS TO
RIVER, AND ONLY ONE OF THEM IS HANDLED ABOVE.  The loop in EMIT-RENDERING-STATE
walks *placements*, so it can only hide a window the layout mentioned and marked
invisible.  A window the layout never mentions is not hidden by it — it is
simply not spoken about, and river goes on drawing it exactly where it was.

Two ordinary things produce a window the layout never mentions, and both were
broken:

  * *Minimize.*  The shipped ON-MINIMIZE takes the window out of the tree
    entirely, which is the stated requirement — `minimized windows leave the
    tiling tree and the remaining windows retile without them'.  So the next
    layout has nothing to say about it.  MINIMIZE-WINDOW's own comment claimed
    `the emitter hides everything it did not place', which is what this function
    is named after and what was not true until it existed.

  * *Every workspace you are not on.*  OUTPUT-CONTENT returns the workspace the
    output is showing, so COMPUTE-LAYOUT lays out that subtree and no other.
    The windows on workspace 1 are not invisible placements when you are on
    workspace 2; they are absent.

Both are invisible to a unit test, because a unit test asks the model what it
thinks rather than asking river what it was told, and the model was right both
times.  The integration suite found them by reading the diff table — which is
the record of what actually went out on the wire — after a real minimize and a
real workspace switch.

*UNPLACED WINDOWS ARE EXEMPT.*  A window river has announced but which has not
reached PLACE-UNPLACED-WINDOWS yet is not a window that should be hidden; it is
a window nobody has decided about, and hiding it would make every new window
flash.  Diffed like everything else here, so the common case — nothing to hide —
is one walk of a list that is almost always short."
  ;; BOTH SIDES OF THE TEST ARE TABLES.  The *UNPLACED* side used to be a
  ;; MEMBER call inside a walk of every window, which is quadratic in the one
  ;; state where it hurts: a session that has just started, when every window
  ;; river has announced and nobody has decided about yet is on it at once.
  ;; Measured against the list on the same walk it is a set built once (#92).
  (let ((placed (make-hash-table :test #'eq))
        (undecided (make-hash-table :test #'eq)))
    (dolist (placement render-list)
      (let ((node (first placement)))
        (when (typep node 'c:leaf)
          (let ((window (c:leaf-window node)))
            (when window (setf (gethash window placed) t))))))
    (dolist (window *unplaced*)
      (setf (gethash window undecided) t))
    (do-windows (window)
      (let ((proxy (c:window-proxy window)))
        (when (and proxy
                   (c:window-live-p window)
                   (not (gethash window placed))
                   (not (gethash window undecided)))
          (when-changed (window :shown nil)
            (best-effort "hide" (w:window-hide proxy))))))))

(defun leaf-focus-state (path cursor)
  "What kind of focus the pane at PATH has: T, :CURSOR, or NIL.

Three states rather than two, and the third one is what a focused float costs.
Focus is a *place* (D18) and a float is deliberately not in the tree, so while a
float has the keyboard the cursor is still somewhere — and drawing that pane as
though it had the keyboard is a lie, while drawing it as though it were any
other pane loses the only indication of where dismissing the float returns you.

  T        this pane holds the cursor and the keyboard
  :CURSOR  this pane holds the cursor; a float has the keyboard
  NIL      neither

:CURSOR is truthy, so a policy method written against the old two-state
argument keeps behaving exactly as it did.  A method that wants the third
colour tests for the keyword."
  (cond ((not (c:path-equal path cursor)) nil)
        ((c:world-focused-float *world*) :cursor)
        (t t)))

(defun emit-window-visible (policy window node path rect cursor)
  "Show WINDOW at RECT, with the border and clip its policy asks for."
  (let* ((proxy (c:window-proxy window))
         (focusedp (leaf-focus-state path cursor))
         (placed (place-rect policy node rect window)))
    (setf (c:window-rect window) placed)
    (when-changed (window :shown t)
      (best-effort "show" (w:window-show proxy)))
    ;; CLAMPED AT THE WIRE, NOT IN THE MODEL (#91).  A layout may legitimately
    ;; place a pane past 2^31; the request cannot carry it, and a bignum reaching
    ;; the marshaller signals inside BEST-EFFORT -- one line per frame and a
    ;; window that has quietly stopped being placed.  The diff uses the clamped
    ;; values too, because the compositor cannot tell two coordinates out there
    ;; apart and resending them changes nothing.
    (let ((river-node (window-river-node window))
          (x (w:clamp-int32 (c:rect-x placed)))
          (y (w:clamp-int32 (c:rect-y placed))))
      (when river-node
        (when-changed (window :position (list x y))
          (best-effort "set_position"
            (w:node-set-position river-node x y)))))
    ;; Borders.  Also the only decoration a focused *empty* pane could have —
    ;; but an empty pane has no window, so the cursor there is drawn by the
    ;; overlay instead; see runtime/cursor.lisp.
    (emit-borders policy window node focusedp)
    ;; Content clipping: the viewport edge, rendered by the compositor.
    (let ((clip (guarded "clip-rect" (p:clip-rect policy node placed))))
      (when-changed (window :clip (and clip (list (c:rect-x clip) (c:rect-y clip)
                                                  (c:rect-w clip) (c:rect-h clip))))
        (best-effort "set_content_clip_box"
          (if clip
              (w:window-set-content-clip-box
               proxy
               (w:clamp-int32 (- (c:rect-x clip) (c:rect-x placed)))
               (w:clamp-int32 (- (c:rect-y clip) (c:rect-y placed)))
               (w:clamp-int32 (c:rect-w clip))
               (w:clamp-int32 (c:rect-h clip)))
              ;; A clip box covering everything is how you turn clipping off.
              (w:window-set-content-clip-box proxy 0 0
                                             (w:clamp-int32 (c:rect-w placed))
                                             (w:clamp-int32 (c:rect-h placed)))))))))

(defun emit-borders (policy window node focusedp)
  "Ask the policy for WINDOW's border and send it, diffed, premultiplied.

ONE FUNCTION, CALLED FROM BOTH PLACES, and that is the point.  The tiled path
and the floating path each had their own copy of this, they disagreed about
which predicate meant `focused', and one of them did not premultiply.  Two
copies of a decision are two chances to get it wrong and one of them will."
  (let ((proxy (c:window-proxy window)))
    (when proxy
      (let ((width (guarded "border-width" (p:border-width policy node focusedp))))
        (multiple-value-bind (r g b a)
            (guarded "border-color" (p:border-color policy node focusedp))
          (when (and width r)
            (when-changed (window :borders (list width r g b a))
              (multiple-value-bind (wire-r wire-g wire-b wire-a)
                  (w:premultiplied-rgba r g b (or a 1.0))
                (best-effort "set_borders"
                  (w:window-set-borders proxy w:+edges-all+ width
                                        wire-r wire-g wire-b wire-a))))))))))

(defun window-focused-p (window)
  "True when WINDOW is the one the keyboard is talking to.

THE ONE PREDICATE, because there were two and they disagreed exactly where it
mattered.  CURRENT-WINDOW is *the cursor's* window; FOCUSED-WINDOW is the one
with keyboard focus; they differ precisely when a floating window is focused —
and the float-drawing path asked CURRENT-WINDOW, so a focused float was drawn
with the unfocused border.  The single case the distinction exists for was the
single case that got it wrong, for the second time.

Every call site that means \"is this the window the user is typing into\" asks
this and nothing else."
  (and window (eq window (focused-window))))

(defun place-rect (policy node rect window)
  "Where WINDOW actually goes inside the RECT it was assigned.

River's propose_dimensions is advisory, and the spec calls out terminal
emulators that quantise to their cell size, so a window frequently comes back
smaller than its pane.  GRAVITY decides where the shortfall goes; the shipped
answer is to centre it."
  (let ((width (c:window-width window))
        (height (c:window-height window)))
    (if (and (plusp width) (plusp height)
             (or (< width (c:rect-w rect)) (< height (c:rect-h rect))))
        (or (guarded "gravity" (p:gravity policy node rect width height)) rect)
        rect)))

(defun emit-floats (policy)
  "Position the floating windows, and return them as placements.

They are not in the tree, so they are not in the layout; they are placed from
their own rectangles, and an *anchored* float is offset by wherever its anchor
node ended up — which is what makes 'a floating window inside a window' travel
with the window it belongs to.

RETURNING PLACEMENTS IS WHAT MAKES P:RENDER-ORDER MEAN ANYTHING FOR FLOATS.
This used to return nothing and the caller appended the floats to the end of
the render list itself, above every tiled window, unconditionally — so the one
generic whose whole job is to order the render list was consulted about the
tiled half and overruled about the other.  A policy that wanted a float below a
tiled window wrote a method, watched nothing happen, and had every reason to
think the generic was broken rather than the caller.  The float's node is
FLOAT-LEAF, the same node every appearance generic is already handed for it, so
a RENDER-ORDER method sees floats and tiles in one vocabulary."
  (let ((out '()))
    (dolist (float (c:world-floats *world*) (nreverse out))
      (let* ((window (c:float-window float))
             (proxy (and window (c:window-proxy window))))
        (when (and proxy (c:window-live-p window))
          (if (c:window-minimized-p window)
              (when-changed (window :shown nil)
                (best-effort "hide" (w:window-hide proxy)))
              (let ((placed (c:float-placed-rect float (c:prop *world* :rect-index))))
                ;; AN ANCHORED FLOAT WHOSE ANCHOR IS NOT PLACED HAS NO PLACE.  It
                ;; used to fall back to its own rectangle as though that were
                ;; screen coordinates, which drew a picture-in-picture at
                ;; wherever its offset landed when its host cell went away -- and
                ;; drew a float anchored in *another workspace* on this one,
                ;; because the render index is this relayout's placements and
                ;; nothing else.  Hidden is the honest answer.
                (if (null placed)
                    (when-changed (window :shown nil)
                      (best-effort "hide" (w:window-hide proxy)))
                    (progn
                      (setf (c:window-rect window) placed)
                      (when-changed (window :shown t)
                        (best-effort "show" (w:window-show proxy)))
                      ;; Queue unconditionally and let EMIT-DIMENSION-WORK diff
                      ;; it at *drain* time, exactly where tiled work is diffed
                      ;; (on the :DIMENSIONS key).  Diffing here at *queue* time
                      ;; recorded the new size as sent the instant it was pushed
                      ;; -- but a render sequence does not drain the queue, and
                      ;; the next relayout overwrites it with tiled-only work
                      ;; (COLLECT-DIMENSION-WORK), discarding this entry while
                      ;; the diff still said "sent."  The float then stuck at the
                      ;; wrong size until something unrelated moved it.
                      ;; Re-pushing every relayout is cheap and self-heals: the
                      ;; drain-time diff still sends each size at most once.
                      (push (list window (c:rect-w placed) (c:rect-h placed))
                            (server-pending-dimensions *server*))
                      (let ((river-node (window-river-node window)))
                        (when river-node
                          (when-changed (window :position (list (c:rect-x placed)
                                                                (c:rect-y placed)))
                            (best-effort "set_position"
                              (w:node-set-position river-node (c:rect-x placed)
                                                   (c:rect-y placed))))))
                      ;; The float's own leaf, kept on the float record rather
                      ;; than made fresh each time: BORDER-COLOR is handed a
                      ;; node, and a node that is a different object on every
                      ;; relayout cannot carry a prop, cannot be compared, and
                      ;; cannot be the thing a window-rule hung a colour on.
                      (emit-borders policy window (float-leaf float)
                                    (window-focused-p window))
                      ;; The same shape a tree placement has: (NODE PATH RECT
                      ;; VISIBLE).  PATH is NIL because a float is deliberately
                      ;; not in the tree, which is exactly what a RENDER-ORDER
                      ;; method wanting to know `is this a float' can test.
                      (push (list (float-leaf float) nil placed t) out))))))))))

(defun float-leaf (float)
  "The LEAF standing for FLOAT, made once and kept.

A floating window is deliberately not in the tree, but every appearance generic
takes a *node* — so the float needs one to be asked about.  Making a throwaway
(C:MAKE-LEAF WINDOW) at each call site meant the node identity changed on every
relayout, which quietly cost the float every per-node facility the rest of the
system has: props, labels, and any rule that identified it."
  (or (c:float-node float)
      (setf (c:float-node float) (c:make-leaf (c:float-window float)))))

(defun emit-render-order (policy placements)
  "Order every visible window, bottom to top, however P:RENDER-ORDER says.

River leaves the initial render position undefined, so this cannot be skipped
for windows we have not moved.  It can, however, be skipped when the *sequence*
has not changed, which is the common case.

PLACEMENTS IS THE WHOLE RENDER LIST — tiled placements and floats together —
and the generic is asked once, about all of it.  It used to be asked in
RELAYOUT about the tree alone, with the floats appended here afterwards, which
made P:RENDER-ORDER's own documented contract (`tiled nodes in layout order,
then floats, then overlays') something the caller enforced rather than
something the method decided.  The shipped method still says exactly that, so
nothing moves on screen; what changed is that a method saying otherwise is now
obeyed."
  (let* ((ordered (or (guarded "render-order" (p:render-order policy placements))
                      placements))
         (order (loop for placement in ordered
                      for node = (first placement)
                      for window = (and (typep node 'c:leaf) (c:leaf-window node))
                      when (and window (c:window-live-p window)
                                (not (c:window-minimized-p window)))
                        collect window)))
    ;; EQUAL on a list of objects compares them with EQL, which is identity —
    ;; exactly the comparison wanted, and it makes the common case (nothing
    ;; changed order) one list walk rather than N protocol messages.
    ;; The signature keeps ORDER itself: it is a list this function just made
    ;; and nothing else holds a reference to, so the copy that used to be taken
    ;; here was one cons per visible window per relayout buying nothing (#92).
    (unless (equal order (c:prop *world* :render-signature))
      (setf (c:prop *world* :render-signature) order)
      (let ((previous nil))
        (dolist (window order)
          (let ((node (window-river-node window)))
            (when node
              (best-effort "render order"
                (if previous
                    (w:node-place-above node previous)
                    (w:node-place-bottom node)))
              (setf previous node))))))))

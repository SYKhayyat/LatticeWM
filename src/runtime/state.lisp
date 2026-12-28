;;;; runtime/state.lisp --- Persistence, keyed on river's window identifiers.
;;;;
;;;; river_window_v1.identifier is up to 32 printable ASCII bytes, unique, and
;;;; *never reused*.  Sent once at window creation.  That is what lets a layout
;;;; survive the window manager being restarted while the session keeps
;;;; running: serialise identifier-to-location on the way out, match on the way
;;;; back in.
;;;;
;;;; NOTE THE LIMIT, because it decides how much this is worth.  Identifiers
;;;; are per-window and are not reused, so they survive a window manager
;;;; hot-swap — which is the case that matters, since that is the development
;;;; loop and the crash-recovery path — but *not* a reboot, because after a
;;;; reboot the windows are different windows.  Restoring a layout across a
;;;; reboot is a different feature (spawn rules) and is not this.

(in-package #:latticewm/runtime)

(defun state-file ()
  "Where the layout is saved: $XDG_STATE_HOME/latticewm/state.lisp."
  (merge-pathnames
   "latticewm/state.lisp"
   (or (uiop:getenv-absolute-directory "XDG_STATE_HOME")
       (merge-pathnames ".local/state/" (user-homedir-pathname)))))

(defvar *save-timer* nil)

(defparameter +state-version+ 2
  "The layout file format version.

Bumped when the shape changes.  LOAD-STATE refuses anything else rather than
guessing, because a half-understood layout file is worse than none: it puts
windows somewhere plausible and wrong, which is much harder to notice than an
empty desktop.

*Adding a key is not a shape change.*  The file is a plist read with GETF, so
a reader that does not know :OUTPUTS ignores it and a reader that does gets NIL
from a file written before it existed.  Bumping for that would throw away
everybody's layout once to protect against nothing.")

;;; ------------------------------------------------- serialization, as a protocol
;;;
;;; SERIALIZE-NODE WAS A TYPECASE AND THE LATTICE PAID FOR IT.  A GRID matched
;;; no clause, so it fell to the `unknown' branch: the plane, the viewport, the
;;; column widths and every name a user had given a cell were dropped on every
;;; restart, and what came back was a flat split of whatever windows had been
;;; in it.  The flagship extension could not survive the thing persistence
;;; exists for.
;;;
;;; So it is two generics.  A container kind writes itself and reads itself
;;; back, the core knows only that a node has a *tag* and a plist, and the
;;; `unknown' branch goes back to meaning what it says: a kind that is genuinely
;;; not loaded right now.
;;;
;;; THEY ARE DECLARED IN model/node.lisp, with the other seventeen members of
;;; the container protocol, and only their methods are here.  Declaring them
;;; beside the file format put two obligations of an advertised protocol in a
;;; package that protocol's document could not see — and the two whose failure
;;; mode is silent data loss on restart, at that.  The file format is a runtime
;;; concern and stays here; the contract is not.

(defun serialize-children (node)
  "Every child of NODE, serialized, in container order.

Through the container protocol, so a sparse coordinate-addressed kind is walked
correctly by a function that has never heard of coordinates."
  (when (c:container-p node)
    (loop for address in (c:container-addresses node)
          for child = (c:child-at node address)
          when child collect (serialize-node child))))

(defun deserialize-children (plist index)
  "The :CHILDREN of PLIST, rebuilt."
  (mapcar (lambda (child) (read-node child index)) (getf plist :children)))

(defun read-node (form index)
  "Rebuild a node from FORM.  The entry point; DESERIALIZE-NODE is the protocol.

A malformed form is an empty pane rather than an error: a state file is
untrusted input the moment somebody edits it by hand, and the whole point of
the file is to be readable enough to edit."
  (if (and (consp form) (keywordp (first form)))
      (or (guarded "deserialize"
            (deserialize-node (first form) (rest form) index))
          (c:make-leaf))
      (c:make-leaf)))

(defmethod serialize-node ((node c:leaf))
  ;; :EXTRA is written only when an extension has something to say, so a session
  ;; without extensions writes the same file it always did (#39).
  (let ((extra (c:node-extra-facts node)))
    (append (list :leaf :window (let ((window (c:leaf-window node)))
                                  (and window (c:window-identifier window)))
                  :label (c:node-label node))
            (when extra (list :extra extra)))))

(defmethod deserialize-node ((tag (eql :leaf)) plist index)
  (let* ((identifier (getf plist :window))
         (leaf (c:make-leaf (and identifier (gethash identifier index)))))
    (setf (c:node-label leaf) (getf plist :label))
    (c:restore-node-extra-facts leaf (getf plist :extra) index)
    leaf))

(defmethod serialize-node ((node c:split))
  (list :split :axis (c:split-axis node)
               :weights (copy-list (c:weights node))
               :label (c:node-label node)
               :children (serialize-children node)))

(defmethod deserialize-node ((tag (eql :split)) plist index)
  (let ((children (deserialize-children plist index)))
    (if children
        (let ((split (c:make-split (or (getf plist :axis) :horizontal) children
                                   (let ((weights (getf plist :weights)))
                                     (when (= (length weights) (length children))
                                       weights)))))
          (setf (c:node-label split) (getf plist :label))
          split)
        (c:make-leaf))))

(defmethod serialize-node ((node c:stack))
  (list :stack :selected (c:container-selection node)
               :label (c:node-label node)
               :children (serialize-children node)))

(defmethod deserialize-node ((tag (eql :stack)) plist index)
  (let* ((children (deserialize-children plist index))
         (stack (if children
                    (c:make-stack children (or (getf plist :selected) 0))
                    (c:make-stack (list (c:make-leaf)) 0))))
    (setf (c:node-label stack) (getf plist :label))
    stack))

(defmethod serialize-node ((node c:node))
  "A kind with no method of its own: record what it was and what was in it.

So a reload degrades to the contents rather than losing them, and so a human
reading the file can see what happened rather than finding windows missing."
  (list :unknown :type (string (type-of node))
                 :label (c:node-label node)
                 :children (serialize-children node)))

(defmethod deserialize-node ((tag t) plist index)
  "A kind this image does not have a method for.  Keep the windows.

This is the forward-compatibility path and it fires for two different reasons
that want the same answer: a tag from an extension that is not loaded right
now, and a tag from a newer version of one that is.  Both mean `somebody else
knows what this shape was'; neither means `throw the windows away'."
  (declare (ignore tag))
  (let ((children (deserialize-children plist index)))
    (cond ((null children) (c:make-leaf))
          ((null (rest children)) (first children))
          (t (c:make-split :horizontal children)))))

;;; ------------------------------------------------ what is not in the tree
;;;
;;; A WINDOW'S OWN STATE IS NOT THE TREE'S STATE, and putting it in the tree is
;;; how the feature that most needed it was the feature that lost it.
;;;
;;; runtime/tags.lisp opens by arguing that a dead slot in a *persisted* state
;;; file is worse than one in memory, because it becomes de-facto API.
;;; WINDOW-TAGS had never been in that file.  Neither had :SCRATCHPAD — and a
;;; named scratchpad is a *minimized* window, which is out of the tree by
;;; construction, so no amount of care in SERIALIZE-NODE could have reached it.
;;; Put a terminal away under the name `music', restart the window manager, and
;;; it came back as an anonymous window in the tree: the name gone, the putting
;;; away undone, and the one command for getting it back keyed on the name.
;;;
;;; So this is a second section of the file, on the same identifiers, for the
;;; facts that belong to a window rather than to a place.  Adding a key is not
;;; a shape change — see +STATE-VERSION+ — so an older reader ignores it and a
;;; newer reader gets NIL from a file written before it existed.

(defun window-facts (&optional (windows (all-windows)))
  "Per-window state that is not in the tree, keyed by river identifier.

Only windows that have some.  The common case is none, and a file full of empty
rows is a file nobody reads.

WINDOWS is a parameter, defaulted, rather than a call to ALL-WINDOWS in the
body: everything else in this file can be unit-tested and this could not have
been, which for a persistence path is the wrong way round."
  (loop for window in windows
        for identifier = (c:window-identifier window)
        for tags = (c:window-tags window)
        for scratchpad = (c:prop window :scratchpad)
        for minimized = (c:window-minimized-p window)
        for floating = (c:window-floating-p window)
        for fullscreen = (c:window-fullscreen-p window)
        for pinned = (c:window-pinned-p window)
        for float = (c:float-of-window *world* window)
        for float-rect = (and float (serialize-rect (c:float-rect float)))
        for anchor-path = (and float (float-anchor-path (c:float-anchor float)))
        when (and identifier (or tags scratchpad minimized floating fullscreen pinned))
          collect (list identifier
                        :tags (copy-list tags)
                        :scratchpad scratchpad
                        :minimized minimized
                        ;; #25: the disposition is state too, and it was not
                        ;; being written.  A window left floating at shutdown
                        ;; came back as a tile, in the tree, at a place it had
                        ;; never been -- the file described the tree faithfully
                        ;; and the tree no longer mentioned it.
                        :floating floating
                        :fullscreen fullscreen
                        :float-rect float-rect
                        ;; #151: where the float was pinned, as a path.  The
                        ;; *rectangle* above is an offset from this node's
                        ;; rectangle for an anchored float, so a file without
                        ;; this key does not describe a float in the wrong
                        ;; place -- it describes one whose place means nothing.
                        :anchor-path anchor-path
                        :pinned pinned)))

(defun serialize-rect (rect)
  "RECT as a plist, so that a saved layout can be read back.

A RECT OBJECT CANNOT BE READ, WHICH WAS A BUG IN PLAIN SIGHT (#151).  C:RECT is
a DEFSTRUCT with an explicit constructor, which suppresses the default one, and
`#S(...)' is only readable through a default constructor.  So the state file
printed

    :FLOAT-RECT #S(LATTICEWM/CORE:RECT :X 14 :Y 9 :W 200 :H 150)

and READ-STATE-FORM answered :UNREADABLE -- *for the whole file*, not for the
row.  A session with a floating window in it therefore saved a layout that
discarded itself: the version gate kept it as `.corrupt', the next session
started from the configuration, and nothing said so beyond a log line about a
file the reader could not make a form out of.  #25 wrote the float rect down so
that a float would come back, and the file it wrote could not be loaded.

A plist is three characters longer and is read by the same READ that reads the
rest of the file."
  (list :x (c:rect-x rect) :y (c:rect-y rect)
        :w (c:rect-w rect) :h (c:rect-h rect)))

(defun read-rect (form)
  "The rectangle FORM describes, or NIL if it describes none.

Accepts the plist SERIALIZE-RECT writes and, defensively, a RECT object -- some
other writer of a state file may have had one to hand, and a file that says what
it means should be read.  Anything else is NIL, which RESTORE-A-FLOAT answers
with the default float size rather than with a guess."
  (typecase form
    (c:rect form)
    (cons (when (and (integerp (getf form :x)) (integerp (getf form :y))
                     (integerp (getf form :w)) (integerp (getf form :h)))
            (c:make-rect (getf form :x) (getf form :y)
                         (getf form :w) (getf form :h))))
    (t nil)))

(defun float-anchor-path (anchor)
  "Where ANCHOR sits in the layout: a path, :ROOT, or NIL for no anchor.

THE PRESENCE OF THE KEY IS THE ANSWER (#151), so its value has to distinguish
three things rather than two.  A path is a list and the root's path is the empty
one, which the reader cannot tell from NIL — and NIL is already taken, by `this
float is pinned to the output'.  :ROOT is written literally because it is three
characters, a keyword, and unambiguous to anybody reading the file by hand."
  (when anchor
    (or (c:node-path-to (c:world-root *world*) anchor) :root)))

(defun restore-a-float (world window rect &optional anchor-path)
  "Put WINDOW back on the float list at RECT, or at the default float size.

Called from RESTORE-WINDOW-FACTS, which is why it does not do the tree surgery
FLOAT-AWAY-FROM-TREE does: a window that was floating when the layout was saved
was never in the restored tree in the first place, so there is nothing to take
it out of.  RECT is what it looked like; a file written before #25 has none, and
the default float rectangle is the honest answer then -- the alternative is a
float at 0,0 the size of nothing.

ANCHOR-PATH is where the float hung in the *saved* tree (#151) and is
deliberately not resolved here: RESTORE-WINDOW-FACTS runs before LOAD-STATE
installs the restored tree, so there is nothing yet to resolve it against.  It
is returned with the window -- as (WINDOW . ANCHOR-PATH) -- and
RESTORE-FLOAT-ANCHORS answers it once the tree is in place."
  (let ((rect (or (read-rect rect) (c:make-default-float-rect 100 100))))
    (setf (c:window-floating-p window) t)
    (unless (c:float-of-window world window)
      (push (make-instance 'c:floating-window :window window :rect rect)
            (c:world-floats world)))
    (and anchor-path (cons window anchor-path))))

(defun restore-window-facts (world saved index)
  "Put SAVED per-window state back onto the live windows in INDEX.

Tags are unioned rather than assigned: the window is already open, so a window
rule may have tagged it since it did, and the file describes the world as it was
a moment ago rather than as it must be.

Minimizing goes through ON-MINIMIZE like every other minimize, so a policy that
keeps its own scratchpad sees it happen.  It runs *before* LOAD-STATE re-places
the windows the restored tree did not mention, which is what keeps a window that
was deliberately put away from reappearing on screen.

A row that is not a list, or names an identifier no live window has, is skipped
rather than signalled: a state file is untrusted input the moment somebody edits
it by hand, which is the same ruling READ-NODE makes three functions up."
  (let ((anchored '()))
    (dolist (row (proper-list-value saved))
      (when (consp row)
        ;; PER ROW, not around the whole loop: the DESTRUCTURING-BIND signals
        ;; on an odd-length plist tail or a key it does not expect -- both
        ;; reachable the moment somebody hand-edits the file -- and a single bad
        ;; row caught only by the outer LOAD-STATE guard abandoned the *entire*
        ;; restore, not just that row.  The docstring promises the row is
        ;; skipped; this keeps that promise for a malformed list, not only for a
        ;; non-list.
        (guarded "restore-window-fact"
          (destructuring-bind (identifier &key tags scratchpad minimized
                                            floating fullscreen float-rect
                                            anchor-path pinned) row
            (let ((window (gethash identifier index)))
              (when window
                ;; Reversed, so that a window with no tags yet comes back with
                ;; them in the order they were given.  WINDOW-TAG-NAMES
                ;; documents that order and the tag prompt lists them in it.
                ;;
                ;; NORMALIZED, because the file is read as text: a tag typed at
                ;; a prompt is stored as an uninterned symbol and prints as
                ;; `#:MAIL', which the reader makes a *new* uninterned symbol
                ;; each time it appears.  The tag in :TAGS and the same name in
                ;; :SCRATCHPAD would otherwise be two symbols that only look
                ;; alike, and SCRATCHPAD-SHOW would find nothing.
                (dolist (tag (reverse tags))
                  (pushnew (normalize-tag tag) (c:window-tags window)
                           :test #'tag-name=))
                (when scratchpad
                  (setf (c:prop window :scratchpad) (normalize-tag scratchpad)))
                ;; Disposition before minimization, so that a window put away
                ;; floating comes back with both facts in the order ON-MINIMIZE
                ;; would have seen them.
                (when (and floating (not (c:window-minimized-p window)))
                  (guarded "restore float"
                    (let ((anchored-float (restore-a-float world window float-rect
                                                           anchor-path)))
                      (when anchored-float
                        (push anchored-float anchored)))))
                (when fullscreen
                  (setf (c:window-fullscreen-p window) t))
                (when pinned
                  (setf (c:window-pinned-p window) t))
                (when (and minimized (not (c:window-minimized-p window)))
                  (guarded "restore minimized"
                    (p:on-minimize (p:current-policy) world window)))))))))
    (nreverse anchored)))

(defun restore-float-anchors (world root anchored)
  "Re-point each restored float's anchor into ROOT, the tree just installed.

THE OFFSETS LOOK ABSOLUTE UNTIL THEY ARE RESOLVED (#151).  An anchored float's
rectangle is an offset from its anchor's, so it is stored that way and it means
nothing without the anchor: 14,9 from the top-left of a pane is a sensible
picture-in-picture position and is a float stuffed into the corner of the screen
if the pane is forgotten.  That is the whole bug -- the float came back *visible*
and in the wrong relation to everything it was tied to, which reads as a
placement mistake rather than as a missing field.

A PATH THAT NO LONGER EXISTS IS NOT A PLACE.  The pane may have been closed
while this program was not running, and the honest answer then is the default
float rectangle: the saved offset has no base to be relative to, and guessing
one is how a window ends up somewhere nobody chose.  The float keeps its window
and its floating disposition; it loses only the pin.

:ROOT, written by FLOAT-ANCHOR-PATH, is the empty path spelled in a way the
reader can tell from `no anchor'."
  (dolist (entry anchored)
    (let* ((window (car entry))
           (anchor-path (cdr entry))
           (float (c:float-of-window world window))
           (anchor (and float
                        ;; :ROOT is the sentinel FLOAT-ANCHOR-PATH writes for a
                        ;; float pinned to the root node (whose empty path is
                        ;; indistinguishable from NIL).  RESOLVE-PATH walks a
                        ;; list of addresses, so hand it the root node here
                        ;; instead of the keyword.
                        (if (eq anchor-path :root)
                            root
                            (c:resolve-path root anchor-path)))))
      (when float
        (cond
          (anchor
           (setf (c:float-anchor float) anchor))
          (t
           (setf (c:float-anchor float) nil
                 (c:float-rect float) (c:make-default-float-rect 100 100))
           (logmsg :info "float for ~a was anchored to a pane that is gone; unpinned it"
                   (c:window-identifier window))))))
    t)) 

(defun output-workspaces ()
  "Which workspace each output is showing, by output name.

Saved separately from the tree because it is not part of the tree: the
workspace stack knows which of its children is selected, and the *output*
knows which one it is displaying, and on one monitor those look like the same
fact right up until they disagree."
  (loop for output in (c:world-outputs *world*)
        for name = (c:output-name output)
        for index = (c:prop output :workspace)
        when (and name index) collect (cons name index)))

(defun output-shares ()
  "The shared workspace groups among the current outputs, by output name.

Each group is a list of names with the leader first, which is the order
INSTALL-SHARE needs to rebuild the plane.  Without this the state file could
not tell two outputs sharing one workspace from a pair deliberately on one
index, and the first relayout after a restore moved the follower away (#295)."
  (let ((seen '())
        (groups '()))
    (dolist (output (c:world-outputs *world*))
      (let ((group (c:output-share-group output)))
        (when (and group (not (member group seen :test #'eq)))
          (push group seen)
          (let ((names (remove nil (mapcar #'c:output-name group))))
            (when (>= (length names) 2)
              (push names groups))))))
    (nreverse groups)))

(defun restore-output-workspaces (saved)
  "Point each output back at the workspace it was showing.

Then the safety net, which is the part that matters: *if the workspace the
cursor is on is not on a screen anywhere, put it on one.*

Without it, restarting while on workspace 3 of a single-monitor session
restored the cursor to workspace 3 and left the output showing workspace 1 —
which is a black screen, a status line confidently reporting [3/3], and every
key doing something invisible.  Nothing about it looks like a workspace
problem, which is what makes it worth a paragraph."
  (let ((outputs (c:world-outputs *world*))
        (stack (c:world-workspaces *world*))
        ;; Validate every saved entry before touching an output: a malformed
        ;; section must mean "nothing useful to restore", not a signal after
        ;; the tree has already been installed.
        (entries (loop for entry in (proper-list-value saved)
                       when (and (consp entry)
                                 (stringp (car entry))
                                 (integerp (cdr entry)))
                         collect entry)))
    (when (and stack outputs)
      (dolist (output outputs)
        (let ((index (cdr (assoc (c:output-name output) entries :test #'equal))))
          (when (and index (< -1 index (c:container-count stack)))
            (setf (c:prop output :workspace) index))))
      (let ((wanted (first (c:world-cursor *world*))))
        (when (and (integerp wanted)
                   (< -1 wanted (c:container-count stack))
                   (notany (lambda (output)
                             (eql wanted (c:prop output :workspace)))
                           outputs))
          (setf (c:prop (first outputs) :workspace) wanted
                (c:container-selection stack) wanted)
          (logmsg :debug "no output was showing workspace ~d; ~a is now"
                  (1+ wanted) (or (c:output-name (first outputs)) "the output")))))))

(defun restore-output-shares (saved)
  "Rebuild the shared workspace groups SAVED by OUTPUT-SHARES.

The groups are matched by output name, leader first.  A group whose screens
are not all here is restored with the members that are, as long as two remain;
anything malformed in the file is ignored rather than signalled."
  (let ((outputs (c:world-outputs *world*))
        (stack (c:world-workspaces *world*)))
    (when (and outputs stack)
      (dolist (entry (proper-list-value saved))
        (let ((names (proper-list-value entry)))
          (when (and names (every #'stringp names))
            (let ((group (loop for name in names
                               for output = (find name outputs
                                                  :key #'c:output-name
                                                  :test #'string-equal)
                               when output collect output)))
              (when (>= (length group) 2)
                (let ((index (c:prop (first group) :workspace)))
                  (when (and (integerp index)
                             (< -1 index (c:container-count stack)))
                    (install-share group)))))))))))

;;; ------------------------------------------------------------ writing it out
;;;
;;; A SAVE THAT FAILS MUST NOT DESTROY THE SAVE BEFORE IT.  This wrote the file
;;; with :IF-EXISTS :SUPERSEDE, which truncates it before the first byte: a full
;;; disk, a signal, a compositor that exits halfway through FORMAT, and the
;;; layout that was on screen a moment ago is not merely unsaved but *gone*,
;;; replaced by a fragment LOAD-STATE refuses.  The failure mode of the one
;;; thing whose only job is surviving a crash was to lose the data during the
;;; crash.
;;;
;;; So the write goes to a sibling temporary and is renamed into place.  RENAME
;;; is atomic on a POSIX filesystem and both names are in the same directory, so
;;; the state file a reader can see is always either the old complete one or the
;;; new complete one.  The temporary is finished and FSYNCed before the rename,
;;; because ordering is not durability: without the sync the rename can reach
;;; the disk before the bytes it points at, and a power cut leaves the *name* of
;;; a file whose contents are a hole.

(defvar *temporary-file-lock* (bt:make-lock "latticewm-temporary-file"))
(defvar *temporary-file-sequence* 0
  "The next number for a temporary replacement file in this process.")

(defun temporary-state-path (path)
  "PATH with a unique temporary suffix, in the same directory.

Same directory because RENAME is only atomic within a filesystem.  The pid
keeps two window managers apart and the sequence keeps two writers in this
process apart: a pid-only name let two threads saving the same file through
each other's temporary (#39)."
  (let ((sequence (bt:with-lock-held (*temporary-file-lock*)
                    (incf *temporary-file-sequence*))))
    (make-pathname :type (format nil "tmp.~d.~d" (sb-posix:getpid) sequence)
                   :defaults path)))

(defun sync-file (stream)
  "Push STREAM's bytes to the disk, not merely to the kernel."
  (finish-output stream)
  (sb-posix:fsync (sb-sys:fd-stream-fd stream)))

(defun sync-directory (path)
  "FSYNC the directory holding PATH, so the rename itself survives a crash.

Best effort, and deliberately not an error: the rename has already happened and
the data is already there, so what is left to lose is only the *name* across a
power cut.  Filesystems that refuse to open a directory for fsync exist, and
turning their refusal into a failed save would be the original bug with a better
reason."
  (let ((directory (directory-namestring path)))
    (handler-case
        (let ((descriptor
                (sb-posix:open (if (string= directory "") "." directory)
                               (logior sb-posix:o-rdonly
                                       sb-posix:o-directory))))
          (unwind-protect (sb-posix:fsync descriptor)
            (sb-posix:close descriptor)))
      (error (condition)
        (logmsg :debug "could not sync the directory of ~a: ~a" path condition)
        nil))))

(defun call-with-replacement-file (path write)
  "Write PATH through a temporary, replacing PATH only when WRITE succeeds.

WRITE is called with the stream.  If it signals, or the rename fails, PATH is
untouched and the temporary is removed; the condition propagates, and the caller
that must not fail -- SAVE-STATE, under GUARDED -- turns it into a log line.

A parameter rather than a macro because the thing worth testing is exactly the
window in the middle: what PATH contains while WRITE is running."
  (let ((temporary (temporary-state-path path))
        (replaced nil))
    (unwind-protect
         (progn
           (with-open-file (out temporary
                                :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create)
             (funcall write out)
             (sync-file out))
           (rename-file temporary path)
           (setf replaced t)
           (sync-directory path))
      (unless replaced
        (ignore-errors (delete-file temporary))))))

(defun save-state (&optional (path (state-file)))
  "Write the layout out.  Never signals; a failure to save is not fatal.

OUR OWN CODE, GUARDED DELIBERATELY.  This runs from the event loop's idle
moment and from EMERGENCY-SHUTDOWN, which is the path where the program has
already lost; a full disk here must produce a log line and a session that
keeps running rather than an unhandled condition on the way out the door.
The docstring's first sentence is the contract every caller relies on.

THE FILE IS REPLACED, NOT OVERWRITTEN.  See the section comment above: a failed
write now costs the change it was carrying, not the layout that was on screen."
  (guarded "save-state"
    (ensure-directories-exist path)
    (call-with-replacement-file
     path
     (lambda (out)
       (let ((*print-readably* nil) (*print-pretty* t)
             (*package* (find-package :keyword)))
         (format out ";;;; LatticeWM saved layout.  Written automatically.~%~
                      ;;;; Keyed on river window identifiers, which survive a~%~
                      ;;;; window manager restart but not a reboot.~%~%")
         (write (list :version +state-version+
                      :cursor (c:world-cursor *world*)
                      :outputs (output-workspaces)
                      :shares (output-shares)
                      :windows (window-facts)
                      :root (serialize-node (c:world-root *world*)))
                :stream out)
         (terpri out))))
    (logmsg :debug "saved layout to ~a" path)
    path))

;;; ------------------------------------------------- replay expectation (#172)
;;;
;;; A replay log records the commands; it does not, on its own, say what the
;;; session looked like when the commands finished.  This is the snapshot
;;; written beside a recorded log at shutdown (and readable by replay's
;;; --expect mode): a small plist of the policy class name, the cursor path,
;;; and every managed window's app-id, title, rectangle and disposition.
;;;
;;; WHY NOT SAVE-STATE'S FILE.  That file is keyed on river window identifiers,
;;; which are unique per session and therefore useless when a replay opens new
;;; clients in a new session; it also stores the tree rather than the laid-out
;;; rectangles.  The expectation describes what the screen ENDED IN, in terms
;;; that a fresh replay can compare: names and pixels.  The saved layout still
;;; answers the separate question `what tree was saved'.

(defun replay-snapshot-file (&optional log)
  "The state snapshot that belongs beside LOG, or NIL when there is no log."
  (let ((log (or log (p:resolved-log-file))))
    (when log
      (pathname (concatenate 'string (namestring (pathname log))
                             ".state.lisp")))))

(defun replay-expect-path (log value)
  "The snapshot path an EXPECT environment VALUE asks for, or NIL for none.

NIL and the empty string mean no snapshot was asked for (#292): the Makefile
exports an empty EXPECT on every replay, and an empty string is non-NIL in
Common Lisp.  The words \"1\", \"-\" and \"--expect\" ask for the default
snapshot beside LOG; anything else is a path."
  (cond ((null value) nil)
        ((string= value "") nil)
        ((member value '("1" "-" "--expect") :test #'string=)
         (replay-snapshot-file log))
        (t value)))

(defun replay-window-row (window)
  "WINDOW as one comparable row of the replay expectation."
  (let ((rect (c:window-rect window)))
    (list :app-id (or (c:window-app-id window) "")
          :title (or (c:window-title window) "")
          :rect (and rect (serialize-rect rect))
          :floating (and (c:window-floating-p window) t)
          :fullscreen (and (c:window-fullscreen-p window) t)
          :minimized (and (c:window-minimized-p window) t))))

(defun replay-row-key (row)
  "Sort key for ROW: names first, then geometry and disposition."
  (let ((rect (getf row :rect)))
    (list (getf row :app-id) (getf row :title)
          (or (getf rect :x) -1) (or (getf rect :y) -1)
          (or (getf rect :w) -1) (or (getf rect :h) -1)
          (if (getf row :floating) 1 0)
          (if (getf row :fullscreen) 1 0)
          (if (getf row :minimized) 1 0))))

(defun replay-row-less-p (a b)
  "Total order over replay rows, so two snapshots compare independently of
hash iteration order."
  (labels ((compare (x y)
             (cond ((and (stringp x) (stringp y))
                    (cond ((string< x y) -1)
                          ((string> x y) 1)
                          (t 0)))
                   ((equal x y) 0)
                   ((null x) -1)
                   ((null y) 1)
                   ((< x y) -1)
                   (t 1))))
    (loop for x in (replay-row-key a)
          for y in (replay-row-key b)
          for order = (compare x y)
          when (plusp order) return nil
          when (minusp order) return t
          finally (return nil))))

(defun replay-policy-name ()
  "The current policy's class name as a readable string."
  (let ((name (class-name (class-of (p:current-policy)))))
    (if (symbol-package name)
        (format nil "~a:~a" (package-name (symbol-package name))
                (symbol-name name))
        (symbol-name name))))

(defun replay-snapshot-form (&optional (windows (all-windows)))
  "The current session's replay expectation, as a readable plist."
  (list :version 1
        :policy (replay-policy-name)
        :cursor (copy-list (c:world-cursor *world*))
        :windows (sort (mapcar #'replay-window-row windows)
                       #'replay-row-less-p)))

(defun read-replay-snapshot (path)
  "The snapshot in PATH, or :UNREADABLE if it cannot be read."
  (handler-case
      (with-open-file (in path :direction :input :external-format :utf-8)
        (let ((*package* (find-package :cl-user))
              (*read-eval* nil))
          (let ((form (read in nil nil)))
            (if (and (consp form) (eql 1 (getf form :version)))
                form
                :unreadable))))
    (error () :unreadable)))

(defun write-replay-snapshot (path &optional (windows (all-windows)))
  "Write the current session's expectation to PATH, replacing it atomically."
  (ensure-directories-exist path)
  (call-with-replacement-file
   path
   (lambda (out)
     (let ((*print-readably* nil) (*print-pretty* t)
           (*package* (find-package :cl-user)))
       (write (replay-snapshot-form windows) :stream out)
       (terpri out))))
  (logmsg :debug "saved replay snapshot to ~a" path)
  path)

(defun save-replay-snapshot (&optional (path (replay-snapshot-file)))
  "Write the replay snapshot beside the session log, when there is one.

Never signals, for the same reason SAVE-STATE never does: shutdown is the
worst moment to lose a session over an unwritable diagnostics file."
  (when path
    (guarded "save-replay-snapshot" (write-replay-snapshot path)))
  path)

(defun snapshot-policy-symbol (name)
  "Resolve NAME, as REPLAY-POLICY-NAME writes it, or NIL when this image lacks it."
  (when (stringp name)
    (let* ((double (search "::" name))
           (single (and (not double) (position #\: name :from-end t)))
           (split (or double single)))
      (if split
          (let* ((package (find-package (subseq name 0 split)))
                 (symbol-name (subseq name (+ split (if double 2 1)))))
            (and package (find-symbol symbol-name package)))
          (find-symbol name :latticewm/runtime)))))

(defun replay-window-key (row)
  "The identity two sessions can compare: app-id and title."
  (list (getf row :app-id) (getf row :title)))

(defun replay-row-state (row)
  "The part of a row compared once its identity is matched."
  (list (getf row :rect) (getf row :floating)
        (getf row :fullscreen) (getf row :minimized)))

(defun replay-snapshot-differences (expected actual)
  "Compare two replay snapshots; answer (values DIFFERENCES NOTES).

Each difference is a sentence naming what did not match: the policy class, the
cursor path, a missing or unexpected window, or a window's rectangle or
disposition.  A policy class this image does not have is a NOTE rather than a
difference: a replay can be run without the extension that supplied a policy,
and the snapshot still says everything else about the session."
  (let ((differences '()) (notes '())
        (expected-policy (getf expected :policy))
        (actual-policy (getf actual :policy)))
    (flet ((differ (control &rest arguments)
             (push (apply #'format nil control arguments) differences)))
      (cond
        ((not (stringp expected-policy))
         (differ "the snapshot does not name a policy class"))
        ((string= expected-policy actual-policy))
        ((null (snapshot-policy-symbol expected-policy))
         (push (format nil "policy class ~a is not present in this image; ~
                            policy comparison skipped"
                       expected-policy)
               notes))
        (t (differ "policy: expected ~a, got ~a" expected-policy actual-policy)))
      (unless (equal (getf expected :cursor) (getf actual :cursor))
        (differ "cursor: expected ~s, got ~s"
                (getf expected :cursor) (getf actual :cursor)))
      (flet ((group (rows)
               (let ((table (make-hash-table :test #'equal))
                     (keys '()))
                 (dolist (row rows)
                   (let ((key (replay-window-key row)))
                     (unless (nth-value 1 (gethash key table))
                       (push key keys))
                     (push row (gethash key table))))
                 (values table (sort keys (lambda (a b)
                                            (replay-row-less-p
                                             (list :app-id (first a) :title (second a))
                                             (list :app-id (first b) :title (second b)))))))))
        (multiple-value-bind (expected-table expected-keys)
            (group (getf expected :windows))
          (multiple-value-bind (actual-table actual-keys)
              (group (getf actual :windows))
            (flet ((rows (table key)
                     (sort (copy-list (gethash key table)) #'replay-row-less-p))
                   (label (key)
                     (format nil "~a ~s" (first key) (second key))))
              (dolist (key expected-keys)
                (let ((wanted (rows expected-table key))
                      (found (rows actual-table key)))
                  (cond
                    ((> (length wanted) (length found))
                     (differ "missing window: ~a (expected ~d, got ~d)"
                             (label key) (length wanted) (length found)))
                    ((< (length wanted) (length found))
                     (differ "unexpected window: ~a (expected ~d, got ~d)"
                             (label key) (length wanted) (length found))))
                  (loop for want in wanted
                        for got in found
                        when (not (equal (replay-row-state want)
                                         (replay-row-state got)))
                          do (differ "window ~a: expected ~s, got ~s"
                                     (label key)
                                     (replay-row-state want)
                                     (replay-row-state got)))))
              (dolist (key actual-keys)
                (unless (gethash key expected-table)
                  (differ "unexpected window: ~a (not in the snapshot)"
                          (label key)))))))))
    (values (nreverse differences) (nreverse notes))))

(defun keep-unreadable-state (path version)
  "Rename PATH out of the way before the running program overwrites it.
Returns where it went, or NIL if it could not be moved.

THE NAME SAYS WHICH KIND OF UNREADABLE IT WAS.  A version this build does not
know is kept as `.lisp.v<n>', because what you want back is \"the one from the
newer build\"; a file the reader could not make a form out of at all is kept as
`.lisp.corrupt', because there is no version to name it by.  Both are kept for
the same reason, which is the paragraph below.

THE VERSION GATE DESTROYED THE FILE IT REFUSED.  LOAD-STATE saw a version it
did not recognise, logged, and returned NIL — correctly, because a
half-understood layout is worse than none.  Then MAIN called MARK-DIRTY,
*LAST-SAVE* was still 0, and the first pass of the event loop wrote over it
with :IF-EXISTS :SUPERSEDE.

Rolling *forward* you lose the layout once and the docstring on +STATE-VERSION+
anticipates it.  Rolling *back* — test a build, hit a bug, reinstall the
packaged version — the newer file is gone before you can go back to the build
that wrote it.  And this is a format the documentation invites people to hand
edit, so silently truncating it on version skew punishes its own affordance.

The name carries the version the file claimed rather than a timestamp, because
what you want back is \"the one from the newer build\" and not \"the one from
Tuesday\".  An existing backup of the same version is left alone: the second
downgrade would otherwise overwrite what the first one saved, which is this
bug again one layer out."
  (let ((backup (make-pathname
                 :type (if (integerp version)
                           (format nil "lisp.v~d" version)
                           "lisp.corrupt")
                 :defaults path)))
    (handler-case
        (cond ((probe-file backup) backup)
              (t (rename-file path backup) backup))
      (error (condition)
        (logmsg :warn "could not keep a copy of ~a: ~a" path condition)
        nil))))

(defun proper-list-value (value)
  "VALUE when it is a proper list, otherwise NIL.

A dotted list satisfies LISTP but not the DOLIST / LENGTH / ASSOC operations
applied to saved sections, and a hand-edited file can contain one.  The length
call is what detects the improper tail; the handler turns that signal into the
answer the caller needs."
  (and (listp value)
       (handler-case (progn (length value) value)
         (error () nil))))

(defun read-data-form (path)
  "Read one form from PATH with *READ-EVAL* NIL, or NIL if it cannot be read.

The safe reader for extension data files.  A file the documentation invites
people to hand-edit is untrusted input; `#.' in it is a way to run code, not a
way to write a layout or a session."
  (ignore-errors
    (with-open-file (in path :direction :input)
      (let ((*read-eval* nil)
            (*package* (find-package :keyword)))
        (read in nil nil)))))

(defun read-data-forms (path)
  "Read every form from PATH with *READ-EVAL* NIL, or NIL if it cannot be read.

Stops at the first unreadable form, like READ-DATA-FORM: a truncated manifest
is kept invalid rather than half-interpreted."
  (ignore-errors
    (with-open-file (in path :direction :input)
      (let ((*read-eval* nil)
            (*package* (find-package :keyword)))
        (loop for form = (read in nil nil)
              while form
              collect form)))))

(defun read-state-form (path)
  "The form in PATH, or :UNREADABLE if there is not one.

*READ-EVAL* IS NIL, as in EVALUATE-FOR-IPC and for the same reason: this is a
file the documentation invites people to hand-edit, so `#.' in it is a way to
run code, not a way to write a layout.  A file that uses one is kept as corrupt
rather than executed.

One value and no condition, because the caller has nothing useful to do with a
reader's error: the caller that matters is MAIN at startup, with no terminal to
show it on, and its next step is the same for every kind of unreadable."
  (handler-case
      (with-open-file (in path :direction :input)
        (let ((*package* (find-package :keyword))
              (*read-eval* nil))
          (read in nil nil)))
    (error () :unreadable)))

(defun load-state (&optional (path (state-file)))
  "Restore a layout, matching windows by identifier.

Windows in the file that are not present now are dropped, and windows present
now that are not in the file keep whatever place they already have.  Both are
normal: the file describes the world as it was a moment ago, not as it must
be.

A FILE THAT CANNOT BE READ IS KEPT, NOT OVERWRITTEN.  The version gate already
knew this (`keep-unreadable-state' has the whole argument); a file the *reader*
rejected -- a truncated write, a hand edit half finished, a disk error -- went
through the same NIL answer and stayed where the first debounced save then
replaced it.  The one copy of a layout that a crashed write left behind was
deleted by the program that failed to read it."
  (guarded "load-state"
    (unless (probe-file path) (return-from load-state nil))
    (let ((form (read-state-form path)))
      (let ((plist (proper-list-value form)))
        (unless (and plist
                     (evenp (length plist))
                     (eql +state-version+ (getf plist :version)))
          (let* ((claimed (and plist (evenp (length plist))
                               (getf plist :version)))
                 (kept (keep-unreadable-state path claimed)))
            (if (eq form :unreadable)
                (logmsg :warn "ignoring ~a: it could not be read~@[ (kept a copy at ~a)~]"
                        path kept)
                (logmsg :warn "ignoring ~a: version ~s, expected ~d~@[ (kept a copy at ~a)~]"
                        path claimed +state-version+ kept)))
          (return-from load-state nil))
      ;; Validate every section before installing anything.  A malformed saved
      ;; section used to signal inside the restore after the tree was already
      ;; installed, and the outer GUARDED swallowed it -- leaving a half
      ;; restored world with no undo baseline, no :layout-restored hook, and no
      ;; redraw.
      (let* ((saved-windows (proper-list-value (getf form :windows)))
             (saved-cursor (proper-list-value (getf form :cursor)))
             (saved-outputs (proper-list-value (getf form :outputs)))
             (index (make-hash-table :test #'equal)))
        (dolist (window (all-windows))
          (when (c:window-identifier window)
            (setf (gethash (c:window-identifier window) index) window)))
        ;; Before the tree, because it decides which windows the tree is
        ;; allowed to re-place: a window that was on a named scratchpad is
        ;; minimized again here, and the loop below skips minimized windows.
        (let ((anchored (restore-window-facts *world* saved-windows index)))
        (let ((root (read-node (getf form :root) index)))
          ;; Anything we are managing that the file did not mention has to go
          ;; somewhere, or it would be invisible and unreachable.
          (let ((restored (c:node-windows root)))
            (setf (c:world-root *world*) root
                  (c:world-cursor *world*)
                  (or (guarded "restore cursor"
                        (c:repair-path root saved-cursor))
                      (c:repair-path root nil)))
            (dolist (window (all-windows))
              (unless (or (member window restored)
                          ;; A WINDOW WITH A FLOAT RECORD IS ALREADY PLACED; a
                          ;; floating window the file did not list has none,
                          ;; and ON-WINDOW-OPEN alone left it hidden (#299).
                          (and (c:window-floating-p window)
                               (c:float-of-window *world* window))
                          (c:window-minimized-p window))
                (place-unlisted-window (p:current-policy) *world* window))))
          ;; After the tree is installed, because this is what a path is
          ;; resolved against (#151).
          (guarded "restore float anchors"
            (restore-float-anchors *world* root anchored))
          (guarded "restore output workspaces"
            (restore-output-workspaces saved-outputs))
          ;; After the workspaces, so the leader's restored index is the one
          ;; the group takes (#295).  Adding :SHARES is not a shape change:
          ;; an older file answers NIL and simply has no groups to restore.
          (guarded "restore output shares"
            (restore-output-shares (getf form :shares)))
          ;; The restored tree replaced whatever the configuration file built,
          ;; so a policy that requires a shape gets its chance here.  See the
          ;; hook's own documentation for the failure this exists for.
          ;; The restored tree is where undo starts from, not something to
          ;; walk back past: the alternative is that the first Super+z after
          ;; login throws away the layout you just got back.
          (reset-undo-baseline "restored layout")
          (run-hooks :layout-restored)
          (logmsg :info "restored layout from ~a" path)
          (mark-dirty)
          t)))))))

(p:define-option *save-interval-seconds* 5
  "How long the layout may sit changed before it is written out.

Not zero, because a layout change happens a hundred times a second while a
resize key is held and a hundred file writes would be absurd.  Not large,
because everything between the last write and a crash is lost.  Five seconds is
the point where the writes are invisible and the loss is a shrug.

NIL saves only at a clean shutdown, which is what this program used to do —
SAVE-STATE-SOON existed, was documented, and was called from nowhere at all, so
any crash, any kill -9 and any compositor exit lost the session layout.")

(defvar *last-save* 0
  "Internal-real-time of the last write, for the interval.")

(defun save-state-soon ()
  "Note that the layout has changed and should be written before long.

Debounced: this marks the world and the event loop does the write at its next
idle moment, at most once per *SAVE-INTERVAL-SECONDS*.

MARK-DIRTY calls this, which is the whole fix.  A window manager that saves
only at a clean shutdown loses the layout on exactly the paths where you most
want it back — and given a debugger hook that used to exit rather than unwind,
the crash path was reachable and had no save on it at all.

Does nothing when the session is not allowed to save its layout (#202):
leaving the world unmarked means nothing downstream believes a save is owed."
  (when (and *layout-saving-enabled* *world*)
    (setf (c:prop *world* :needs-save) t))
  nil)

(defun save-state-if-needed (&key force)
  "Write the state out if it has changed and enough time has passed.

Does nothing when the session is not allowed to save its layout (#202).

A NIL *SAVE-INTERVAL-SECONDS* DISABLES THE DEBOUNCED AUTOMATIC SAVE (#340):
there is no interval in which a save may happen, so only :FORCE or the saves on
the way out write the file.  It used to read as (null interval) and save on
every idle pass of the event loop."
  (when (and *layout-saving-enabled* *world* (c:prop *world* :needs-save))
    (let ((now (get-internal-real-time))
          (interval (and *save-interval-seconds*
                         (* *save-interval-seconds*
                            internal-time-units-per-second))))
      (when (or force
                (and interval (>= (- now *last-save*) interval)))
        (setf (c:prop *world* :needs-save) nil
              *last-save* now)
        (save-state)))))

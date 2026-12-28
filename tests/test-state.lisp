;;;; tests/test-state.lisp --- The file whose failure mode is losing the layout.
;;;;
;;;; #88 IS TWO BUGS WITH ONE SUBJECT.  SAVE-STATE opened the state file with
;;;; :IF-EXISTS :SUPERSEDE, so it truncated the file before writing a byte: the
;;;; write that was supposed to survive a crash was the write that destroyed the
;;;; previous save when it crashed.  And LOAD-STATE, which knew enough to keep a
;;;; file from a version it did not recognise, let a file the *reader* could not
;;;; parse sit there — where the first debounced save replaced it.  A truncated
;;;; write left exactly one recoverable copy, and the program deleted it.
;;;;
;;;; Both halves are testable without a compositor, which is why this file
;;;; exists rather than a paragraph in the integration run: the interesting
;;;; moment is inside the write, and only a test can stand there.

(in-package #:latticewm/tests)
(in-suite state)

;;; ------------------------------------------------------------------ fixtures

(defvar *state-scratch-count* 0
  "Makes each scratch directory distinct within a run of this file.")

(defmacro with-state-file ((path) &body body)
  "Run BODY with PATH naming a state file in an empty private directory.

The directory is removed on the way out, so a failing check does not leave a
layout in /tmp that a later run then reads.  Every check here writes real files,
because the subject is the filesystem: a fixture that stubbed the stream would
be testing the fixture."
  (let ((directory (gensym "STATE-DIRECTORY-")))
    `(let* ((,directory
              (uiop:ensure-directory-pathname
               (format nil "/tmp/latticewm-test-state-~d-~d/"
                       (sb-posix:getpid) (incf *state-scratch-count*))))
            (,path (merge-pathnames "state.lisp" ,directory)))
       (ensure-directories-exist ,path)
       (unwind-protect (progn ,@body)
         (ignore-errors
           (uiop:delete-directory-tree ,directory :validate t
                                       :if-does-not-exist :ignore))))))

(defun write-text (path text)
  "Replace PATH's contents with TEXT."
  (with-open-file (out path :direction :output :if-exists :supersede
                            :if-does-not-exist :create)
    (write-string text out)))

(defun read-text (path)
  "PATH's contents, as a string."
  (with-open-file (in path :direction :input)
    (let ((text (make-string (file-length in))))
      (read-sequence text in)
      text)))

(defun directory-files (path)
  "The file names in PATH's directory, sorted."
  (sort (mapcar #'file-namestring
                (directory (merge-pathnames "*.*"
                                            (uiop:pathname-directory-pathname path))))
        #'string<))

;;; ------------------------------------------------- the write that replaces

(test the-file-is-not-touched-until-the-replacement-is-complete
  "THE BUG IN ONE CHECK, ASSERTED FROM INSIDE THE WRITE.

SAVE-STATE opened the shipped file with :IF-EXISTS :SUPERSEDE, which truncates it
immediately, so at this moment the old layout was already gone and a crash,
signal or full disk left a fragment in its place.  The fix writes a sibling and
renames it, so at every instant the path names a complete file.

Only a check that runs *during* the write can tell those two implementations
apart, which is why this calls the mechanism rather than looking for a temp file
afterwards."
  (with-state-file (path)
    (write-text path "the old layout")
    (r::call-with-replacement-file
     path
     (lambda (out)
       (write-string "the new layout" out)
       (is (equal "the old layout" (read-text path))
           "mid-write, the path still names the previous save")))
    (is (equal "the new layout" (read-text path))
        "and the new one once the write returned")))

(test a-write-that-fails-leaves-the-last-good-file-alone
  "The half of #88 that needed no crash: a condition in the writer, and the
layout that was on screen is still there when the condition is handled."
  (with-state-file (path)
    (write-text path "the old layout")
    (is (eq :failed
            (handler-case
                (progn
                  (r::call-with-replacement-file
                   path
                   (lambda (out)
                     (write-string "half a layout" out)
                     (finish-output out)
                     (error "disk full")))
                  :wrote)
              (error () :failed))))
    (is (equal "the old layout" (read-text path))
        "the previous save is intact")
    (is (equal '("state.lisp") (directory-files path))
        "and the temporary was cleaned up, so the next save starts clean")))

(test the-temporary-is-a-sibling
  "RENAME is only atomic within a filesystem, so a temporary in $TMPDIR would
be the bug again with extra steps.  The check is the directory, not the name."
  (with-state-file (path)
    (is (equal (uiop:pathname-directory-pathname path)
               (uiop:pathname-directory-pathname (r::temporary-state-path path))))))

(test temporary-state-paths-are-unique-within-a-process
  "A pid-only temporary name let two threads saving the same file through each
other's temporary (#39).  Two calls in one process are already two different
files, while both stay in the target's directory for the atomic rename."
  (with-state-file (path)
    (let ((first (r:temporary-state-path path))
          (second (r:temporary-state-path path)))
      (is (not (equal first second))
          "two calls give two names: ~a and ~a" first second)
      (is (equal (uiop:pathname-directory-pathname path)
                 (uiop:pathname-directory-pathname first))
          "and both remain siblings of the target")
      (is (not (equal (file-namestring first) (file-namestring second)))))))

(test concurrent-replacements-use-distinct-temporaries
  "Four threads replacing one file at once must each write their own temporary.
With a shared temporary they overwrite and rename each other's bytes; the final
file can be a mix or a writer can lose its temporary mid-save.  Every write
here is a complete payload, so the final file must be exactly one of them."
  (with-state-file (path)
    (let* ((count 4)
           (go (bt:make-semaphore))
           (errors '())
           (error-lock (bt:make-lock "state-test-errors"))
           (payloads (loop for i below count
                           collect (format nil "writer-~d ~a~%"
                                           i
                                           (make-string 128
                                                        :initial-element
                                                        (code-char (+ 65 i))))))
           (threads (loop for payload in payloads
                          collect (let ((payload payload))
                                    (bt:make-thread
                                     (lambda ()
                                       (bt:wait-on-semaphore go)
                                       (handler-case
                                           (dotimes (n 8)
                                             (r::call-with-replacement-file
                                              path
                                              (lambda (out)
                                                (write-string payload out)
                                                (finish-output out)
                                                (sleep 0.001))))
                                         (error (condition)
                                           (bt:with-lock-held (error-lock)
                                             (push condition errors))))))))))
      (dotimes (i count) (bt:signal-semaphore go))
      (dolist (thread threads) (bt:join-thread thread))
      (is (null errors) "no writer failed: ~s" errors)
      (is (member (read-text path) payloads :test #'equal)
          "the file is one complete payload, not a mixture")
      (is (equal '("state.lisp") (directory-files path))
          "and no temporary was left behind"))))

(test save-state-round-trips-and-leaves-no-temporary
  "The ordinary path, after the rewrite: one file, no debris, still readable."
  (with-state-file (path)
    (let ((r::*world* (fresh-world)))
      (is (probe-file (r:save-state path)))
      (is (equal '("state.lisp") (directory-files path)))
      (let ((form (r::read-state-form path)))
        (is (consp form))
        (is (eql r::+state-version+ (getf form :version)))
        (is (getf form :root) "with a tree in it")))))

;;; ---------------------------------------- the read that refused, and deleted

(test a-truncated-state-file-is-kept-instead-of-clobbered
  "THE DATA-LOSS HALF OF #88.

LOAD-STATE answered NIL for a file it could not read — correctly — and left it
at the live path, where the first debounced save replaced it.  A crashed write
leaves exactly one copy of a layout, and the program that could not read that
copy deleted it.  Now the unreadable file is moved aside, byte for byte, and the
save that follows writes a new one without touching it."
  (with-state-file (path)
    (let ((fragment "(:version 2 :root (:stack")
          (kept (make-pathname :type "lisp.corrupt" :defaults path)))
      (write-text path fragment)
      (is (null (r:load-state path)) "an unreadable file is not a layout")
      (is (probe-file kept) "it is kept under `.lisp.corrupt'")
      (is (equal fragment (read-text kept)) "with its bytes untouched")
      (is (not (probe-file path)) "and no longer at the live path")
      ;; The next save is the thing that used to destroy it.
      (let ((r::*world* (fresh-world)))
        (r:save-state path))
      (is (probe-file path) "the next save writes a fresh file")
      (is (equal fragment (read-text kept))
          "and the copy kept from the failed read is still there"))))

(test a-file-the-reader-rejects-is-not-evaluated
  "A hand-editable file in a state directory is untrusted input: `#.' in it was
a way to run code at startup.  It is now a read failure like any other — kept,
not executed — which is the same ruling EVALUATE-FOR-IPC makes for the socket."
  (with-state-file (path)
    (write-text path "(:version 2 :root #.(progn :executed))")
    (is (null (r:load-state path)))
    (is (probe-file (make-pathname :type "lisp.corrupt" :defaults path)))))

(test a-file-from-a-newer-build-is-kept-under-its-version
  "The behaviour that was already right, pinned here because the same function
now serves two kinds of unreadable: the version suffix must not have been
replaced by `.corrupt' while making room for it."
  (with-state-file (path)
    (write-text path "(:version 99 :root (:leaf))")
    (is (null (r:load-state path)))
    (is (probe-file (make-pathname :type "lisp.v99" :defaults path)))
    (is (not (probe-file (make-pathname :type "lisp.corrupt" :defaults path))))))

;;; ---------------------------------- the save a flag refused (#202)

(test a-session-that-may-not-save-leaves-the-saved-layout-alone
  "THE BUG IN ONE CHECK (#202): --no-restore started from an empty layout and
its exits wrote that trial layout over the saved one.  With layout saving
disabled, the debounced save, the shutdown save and the emergency save all
leave a file that was already there byte for byte alone."
  (with-state-file (scratch)
    (let* ((home (uiop:pathname-directory-pathname scratch))
           (old (uiop:getenv "XDG_STATE_HOME")))
      (unwind-protect
           (progn
             (sb-posix:setenv "XDG_STATE_HOME" (namestring home) 1)
             (let ((layout (r:state-file))
                   (r::*layout-saving-enabled* nil)
                   (r::*world* (fresh-world))
                   (r::*shutdown-run* nil)
                   ;; No hooks and no log: this checks which SAVES were
                   ;; skipped, not what a test image's shutdown hooks do.
                   (p:*hooks* (make-hash-table :test #'eq))
                   (p:*log-file* nil))
               (ensure-directories-exist layout)
               (write-text layout "the layout the user kept")
               (setf (c:prop r::*world* :needs-save) t)
               (r::save-state-if-needed :force t)
               (is (equal "the layout the user kept" (read-text layout))
                   "the event loop's debounced save wrote nothing")
               (setf (c:prop r::*world* :needs-save) nil)
               (r:save-state-soon)
               (is (null (c:prop r::*world* :needs-save))
                   "nothing is left marked as owing a save")
               (r::run-shutdown-once)
               (is (equal "the layout the user kept" (read-text layout))
                   "the shutdown save wrote nothing")
               (r::emergency-shutdown)
               (is (equal "the layout the user kept" (read-text layout))
                   "the emergency save wrote nothing")
               ;; And the gate is the flag, not a broken save: with saving
               ;; allowed the same call replaces the file.
               (let ((r::*layout-saving-enabled* t))
                 (setf (c:prop r::*world* :needs-save) t)
                 (r::save-state-if-needed :force t)
                 (is (not (equal "the layout the user kept" (read-text layout)))
                     "with saving enabled the same call writes the layout"))))
        (if old
            (sb-posix:setenv "XDG_STATE_HOME" old 1)
            (sb-posix:unsetenv "XDG_STATE_HOME"))))))

(test a-start-that-never-restored-does-not-save-over-the-layout
  "#287: a session REFUSED by river (or one that fails on the protocol
version) returns from START before LOAD-STATE.  Its unwind-protect still runs
RUN-SHUTDOWN-ONCE, and that must not write the fresh one-empty-pane world over
the layout the previous session left in the state file."
  (with-state-file (scratch-path)
    (let* ((home (uiop:pathname-directory-pathname scratch-path))
           (old (uiop:getenv "XDG_STATE_HOME")))
      (unwind-protect
           (progn
             (sb-posix:setenv "XDG_STATE_HOME" (namestring home) 1)
             (let ((layout (r:state-file))
                   (r::*layout-saving-enabled* t)
                   (r::*world* (fresh-world))
                   (r::*shutdown-run* nil)
                   (r::*session-restored* nil)
                   (p:*hooks* (make-hash-table :test #'eq))
                   (p:*log-file* nil))
               (ensure-directories-exist layout)
               (write-text layout "the layout the user kept")
               (r::run-shutdown-once)
               (is (equal "the layout the user kept" (read-text layout))
                   "a failed start leaves the saved layout byte-for-byte alone")
               (r::emergency-shutdown)
               (is (equal "the layout the user kept" (read-text layout))
                   "and the emergency save does too")
               (let ((r::*shutdown-run* nil)
                     (r::*session-restored* t))
                 (r::run-shutdown-once)
                 (is (not (equal "the layout the user kept" (read-text layout)))
                     "a restored session still saves on the way out"))))
        (if old
            (sb-posix:setenv "XDG_STATE_HOME" old 1)
            (sb-posix:unsetenv "XDG_STATE_HOME"))))))

;;; ---------------------------------- a float whose place is an offset (#151)

(defun state-server-holding (windows)
  "A server object whose window table holds WINDOWS, for ALL-WINDOWS.

RESTORE-WINDOW-FACTS matches rows to live windows through that table, so a test
of restoring has to put the windows where the runtime would have put them."
  (let ((server (make-instance 'r::server))
        (table (make-hash-table :test #'eq)))
    (dolist (window windows)
      (setf (gethash (c:window-identifier window) table) window))
    (setf (r::server-windows server) table)
    server))

(defun a-floating-pip (world identifier anchor rect)
  "WINDOW for IDENTIFIER, floating on WORLD at RECT, anchored to ANCHOR."
  (let ((window (win identifier)))
    (setf (c:window-identifier window) identifier
          (c:window-floating-p window) t)
    (push (make-instance 'c:floating-window :window window :rect rect
                         :anchor anchor)
          (c:world-floats world))
    window))

(test a-saved-float-remembers-the-pane-it-hangs-on
  "THE RECTANGLE IS AN OFFSET, SO THE FILE HAS TO CARRY THE BASE (#151).

An anchored float's rectangle is stored relative to its anchor's -- that is what
ANCHOR-FLOAT re-expresses it to, and what keeps it still when the pane moves.
SAVE-STATE wrote the rectangle and not the anchor, so a restart kept 14,9 and
lost `from this pane': the float came back *visible*, at the top-left corner of
the screen, which reads as a placement bug rather than as a missing field.

The anchor is written as a path for the reason #149 gives for snapshots: a node
object does not survive being written to a file any more than it survives being
copied into a snapshot."
  (with-state-file (path)
    (let* ((world (fresh-world))
           (pane (c:current-workspace world))
           (window (a-floating-pip world "pip" pane (c:make-rect 14 9 200 150))))
      (let ((r::*world* world)
            (r:*server* (state-server-holding (list window))))
        (r:save-state path))
      (let* ((form (r::read-state-form path))
             (row (find "pip" (getf form :windows) :key #'first :test #'equal)))
        (is-true row "the floating window is in the file")
        (is (equal (list (first (c:world-cursor world)))
                   (getf (rest row) :anchor-path))
            "with the path of the pane it hangs on, not only its own rectangle")
        ;; THE FILE THIS TEST FOUND UNREADABLE (#151).  C:RECT has an explicit
        ;; constructor, so a RECT object prints as `#S(...)' and reads back as
        ;; an error -- for the entire file.  A layout saved with a float in it
        ;; was therefore discarded on the next start, and `confirm that floats
        ;; persist' (#25) had been confirming the row, not the round trip.
        (is (integerp (getf (getf (rest row) :float-rect) :x))
            "and a rectangle that READ can make a form of"))
      ;; And a restart, which is the point of writing any of it down.
      (let* ((new-world (fresh-world))
             (again (win "pip"))
             (r::*world* new-world)
             (r:*server* (state-server-holding (list again))))
        (setf (c:window-identifier again) "pip")
        (is-true (r:load-state path) "the layout came back")
        (let* ((float (c:float-of-window new-world again))
               (expected (c:resolve-path (c:world-root new-world)
                                         (list (first (c:world-cursor world))))))
          (is-true float "the float came back as a float")
          (is (eq expected (c:float-anchor float))
              "hanging on the pane at the same path, in the restored tree")
          (is (eq expected (c:resolve-path (c:world-root new-world)
                                           (list (first (c:world-cursor new-world)))))
              "which is the restored workspace")
          (let ((rect (c:float-rect float)))
            (is (= 14 (c:rect-x rect)) "the offset that was written")
            (is (= 9 (c:rect-y rect)))
            (is (= 200 (c:rect-w rect)))
            (is (= 150 (c:rect-h rect)))))))))

(test a-float-whose-pane-is-gone-comes-back-unpinned-and-not-at-the-corner
  "AN OFFSET WITH NO BASE IS NOT A RECTANGLE (#151).

The pane a float hung on may have been closed while the program was not
running, so the path in the file may resolve to nothing.  Keeping the rectangle
then places the float at 14,9 in *screen* coordinates -- a window stuffed into
the top-left corner at a size nobody chose -- which is worse than saying so.  It
comes back floating, unpinned, at the default float size, and the log says why.

Written by editing the file, because that is how the case arises: an
unresolvable path is what a hand edit or a closed pane leaves behind."
  (with-state-file (path)
    (let* ((world (fresh-world))
           (pane (c:current-workspace world))
           (window (a-floating-pip world "pip" pane (c:make-rect 14 9 200 150))))
      (let ((r::*world* world)
            (r:*server* (state-server-holding (list window))))
        (r:save-state path))
      ;; Rewrite the anchor path to one the tree does not have.
      (let* ((form (r::read-state-form path))
             (rows (getf form :windows))
             (row (find "pip" rows :key #'first :test #'equal)))
        (setf (getf (rest row) :anchor-path) '(0 7 7))
        (let ((*package* (find-package :keyword))
              (*print-readably* nil))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write form :stream out))))
      (let* ((new-world (fresh-world))
             (again (win "pip"))
             (r::*world* new-world)
             (r:*server* (state-server-holding (list again)))
             (p:*log-level* nil))
        (setf (c:window-identifier again) "pip")
        (is-true (r:load-state path))
        (let ((float (c:float-of-window new-world again)))
          (is-true float "still a float")
          (is-false (c:float-anchor float) "and no longer pinned to nothing")
          (let ((rect (c:float-rect float))
                (default (c:make-default-float-rect 100 100)))
            (is (= (c:rect-x default) (c:rect-x rect))
                "at the default float rectangle, not at a base-less offset")
            (is (= (c:rect-y default) (c:rect-y rect)))
            (is (= (c:rect-w default) (c:rect-w rect)))
            (is (= (c:rect-h default) (c:rect-h rect)))))))))

;;; --------------------------------------- the seam the core promises (#131)

(test the-core-answers-extra-facts-for-a-node-it-knows-nothing-extra-about
  "NODE-EXTRA-FACTS is documented as `NIL by default' and STORE-NODE-EXTRA-FACTS
as `the default does nothing'.  Neither default existed: only the tabs extension
defined a method, so a session with no extension loaded reached SERIALIZE-NODE,
found no applicable method, and never wrote a layout at all (#131).

The check is on a container rather than a leaf on purpose -- an image with the
tabs extension loaded has a LEAF method, and a check that only works in a bare
image would stop testing the thing it was written for."
  (let ((split (c:make-split :horizontal (list (c:make-leaf) (c:make-leaf))
                             '(1 1))))
    (is (null (c:node-extra-facts split))
        "the core knows nothing extra about a node, and says so")
    (is (null (c:restore-node-extra-facts split '(:tabs ("a" "b")) 0))
        "and facts from a file it cannot use are ignored, not an error")))

;;; ----------------------------------- safe data files for extensions

(defvar *read-eval-marker* nil)

(test extension-data-readers-refuse-read-eval
  "A layout, journal, session or respawn file is hand-editable input, so the
shared extension reader must bind *READ-EVAL* NIL the same way the core state
reader does.  Without that, opening a hand-edited file can run code inside the
window manager."
  (with-state-file (path)
    (let ((*read-eval-marker* nil))
      (with-open-file (out path :direction :output :if-exists :supersede)
        (write-string "#.(progn (setf latticewm/tests::*read-eval-marker* :ran) :ok)" out))
      (is (null (r:read-data-form path)) "a form using #. is refused")
      (is (null *read-eval-marker*) "and its payload never ran")))
  (with-state-file (path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string "(:version 1) #.(error \"boom\")" out))
    (is (null (r:read-data-forms path))
        "a later unreadable form makes the whole manifest unreadable")))

(test data-subdirectory-stays-one-directory-deep
  "DATA-SUBDIRECTORY must return <data>/NAME/, not <data>/NAME/NAME/ from
merging the relative directory twice."
  (with-state-file (path)
    (let* ((root (uiop:pathname-directory-pathname path))
           (old (uiop:getenv "LATTICEWM_DATA")))
      (unwind-protect
           (progn
             (sb-posix:setenv "LATTICEWM_DATA" (namestring root) 1)
             (let ((dir (r:data-subdirectory "layouts")))
               (is (equal (namestring (merge-pathnames "layouts/" root))
                          (namestring dir)))
               (is (probe-file dir))))
        (if old
            (sb-posix:setenv "LATTICEWM_DATA" old 1)
            (sb-posix:unsetenv "LATTICEWM_DATA"))))))

(test data-file-helper-keeps-user-names-inside-their-directory
  "MAKE-PATHNAME accepts `../evil' and `a/b' as a :NAME component, which would
let a named layout or journal escape its data directory.  The shared helper
rejects every such name before it reaches the filesystem."
  (with-state-file (path)
    (let ((directory (uiop:pathname-directory-pathname path)))
      (dolist (bad '("" "." ".." "../evil" "a/b" "a\\b" "*.lisp" "a?b" "a:b"))
        (is-false (r:valid-data-name-p bad) "~s is not a plain file name" bad)
        (is (null (r:data-file directory bad))
            "and data-file refuses it rather than joining it"))
      (dolist (good '("work" "notes-2026" "a.b" "x y"))
        (is-true (r:valid-data-name-p good) "~s is a plain file name" good)
        (is (equal (namestring (merge-pathnames
                                (make-pathname :name good :type "lisp")
                                directory))
                   (namestring (r:data-file directory good)))
            "and stays directly inside the directory")))))

(test malformed-state-sections-do-not-leave-a-half-restored-world
  "A hand-edited state file can make any section the wrong shape.  The restore
must validate every section and still commit the layout, not signal after
installing the tree and let the outer guard swallow the rest."
  (with-state-file (path)
    (let* ((world (fresh-world))
           (output (make-instance 'c:output :name "DP-1")))
      (setf (c:world-outputs world) (list output)
            (c:prop output :workspace) nil)
      (let ((*package* (find-package :keyword))
            (*print-readably* nil))
        (with-open-file (out path :direction :output :if-exists :supersede
                                  :if-does-not-exist :create)
          (write (list :version r::+state-version+
                       :root '(:stack :selected 0 :children ((:leaf :window nil)))
                       :cursor "not-a-path"
                       :outputs 42
                       :windows "not-a-list")
                 :stream out)))
      (let ((r::*world* world)
            (r:*server* (state-server-holding '()))
            (p:*log-level* nil))
        (setf (c:prop world :needs-save) nil)
        (is-true (r:load-state path)
                 "the layout is restored despite malformed sections")
        (is-true (typep (c:world-root world) 'c:node)
                 "with a tree installed")
        (is (listp (c:world-cursor world))
            "and a valid cursor path")
        (is (eql 0 (c:prop output :workspace))
            "the safety net still puts the cursor workspace on an output")
        (is-true (c:prop world :needs-save)
                 "and the layout is marked for saving")))))

(test a-root-anchored-float-round-trips-through-the-state-file
  "FLOAT-ANCHOR-PATH writes :ROOT for a float anchored to the root node, because
the root's empty path is indistinguishable from NIL.  RESTORE-FLOAT-ANCHORS
passed that keyword straight to RESOLVE-PATH, which tries to walk it as a list
of addresses, signals, and is swallowed by the surrounding GUARDED at that
entry — leaving the float unanchored and abandoning every anchor after it."
  (with-state-file (path)
    (let* ((world (fresh-world))
           (root (c:world-root world))
           (workspace (c:child-at root 0))
           (root-pip (a-floating-pip world "rootpip" root
                                     (c:make-rect 20 10 240 160)))
           (pane-pip (a-floating-pip world "panepip" workspace
                                     (c:make-rect 14 9 200 150))))
      (let ((r::*world* world)
            (r:*server* (state-server-holding (list root-pip pane-pip))))
        (r:save-state path))
      (let* ((form (r::read-state-form path))
             (row (find "rootpip" (getf form :windows) :key #'first :test #'equal)))
        (is-true row "the root-anchored float is in the file")
        (is (eq :root (getf (rest row) :anchor-path))
            "and its anchor is written as the :ROOT sentinel"))
      (let* ((new-world (fresh-world))
             (again-root (win "rootpip"))
             (again-pane (win "panepip"))
             (r::*world* new-world)
             (r:*server* nil))
        ;; The identifiers before the server: STATE-SERVER-HOLDING keys its
        ;; window table on them, and built first both windows still had NIL,
        ;; so the table collapsed to one entry and the other float was lost.
        (setf (c:window-identifier again-root) "rootpip"
              (c:window-identifier again-pane) "panepip"
              r:*server* (state-server-holding (list again-root again-pane)))
        (is-true (r:load-state path) "the layout came back")
        (let ((root-float (c:float-of-window new-world again-root))
              (pane-float (c:float-of-window new-world again-pane))
              (new-root (c:world-root new-world)))
          (is-true root-float "the root-anchored float came back as a float")
          (is (eq new-root (c:float-anchor root-float))
              "still anchored to the root node")
          (is (equal (list 20 10 240 160)
                     (let ((rect (c:float-rect root-float)))
                       (list (c:rect-x rect) (c:rect-y rect)
                             (c:rect-w rect) (c:rect-h rect))))
              "with its offset rectangle intact, not reset to the default")
          (is-true pane-float "the second float came back as a float")
          (is (eq (c:child-at new-root 0) (c:float-anchor pane-float))
              "and the anchor restoration did not stop at the first entry"))))))

(test an-unlisted-live-float-gets-a-float-record-on-load-state
  "#299: LOAD-STATE called P:ON-WINDOW-OPEN for a live window the file did not
list and discarded the NIL a floating window returns, without the
FLOAT-WINDOW-NOW half the runtime placement path uses.  The window was marked
floating but had no float record, so nothing ever emitted it."
  (with-state-file (path)
    ;; Save a layout with only the tiled window A in it.
    (let* ((source (fresh-world))
           (a (win "a")))
      (setf (c:window-identifier a) "a")
      (p:on-window-open (policy) source a)
      (let ((r::*world* source)
            (r:*server* (state-server-holding (list a))))
        (r:save-state path)))
    ;; Now A and an unlisted dialog are live, and the dialog's rule floats it.
    (let* ((world (fresh-world))
           (a (win "a"))
           (dialog (win "dialog"))
           (output (make-instance 'c:output :name "DP-1"))
           (p:*policy* (policy))
           (p:*window-rules* '(((:app-id "dialog") :float t)))
           (p:*seat* nil)
           (p:*echo-message* nil)
           (p:*log-level* nil)
           (r::*world* world))
      (setf (c:window-identifier a) "a"
            (c:window-identifier dialog) "dialog"
            (c:window-parent-window dialog) a
            (c:world-outputs world) (list output)
            (c:prop output :workspace) 0)
      (let ((r:*server* (state-server-holding (list a dialog))))
        (is-true (r:load-state path) "the saved layout came back")
        (is-true (c:float-of-window world dialog)
                 "the unlisted floating window got a float record")
        (is-true (c:window-floating-p dialog)
                 "and stays marked floating")))))

(test a-shared-workspace-is-saved-and-restored
  "#295: the state file recorded only output workspace indices, so two screens
sharing one plane came back as two strangers on one index and the first
relayout moved the follower to an empty workspace."
  (with-state-file (path)
    (multiple-value-bind (world left right) (two-output-world)
      (declare (ignore right))
      (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil)
            (p:*echo-message* nil))
        (setf (c:world-cursor world) '(0))
        (r:share-workspace :right)
        (is-true (c:output-share-group left))
        (r:save-state path)))
    (let ((form (r::read-state-form path)))
      (is (equal '(("left" "right")) (getf form :shares))
          "the shared group is written alongside the outputs"))
    (multiple-value-bind (world left right) (two-output-world)
      (declare (ignore left))
      (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil)
            (p:*echo-message* nil))
        (setf (c:world-cursor world) '(0))
        (let ((form (r::read-state-form path)))
          (r::restore-output-workspaces (getf form :outputs))
          (r::restore-output-shares (getf form :shares))
          (p:ensure-workspaces-for-outputs world)
          (is-true (c:share-siblings-p (first (c:world-outputs world)) right)
                   "the two screens are one shared group again")
          (is (= 0 (c:prop (first (c:world-outputs world)) :workspace)
                 (c:prop right :workspace))
              "and both still show the shared plane, not an empty workspace")
          (is (= 1 (length (r::output-contents p:*policy*)))
              "one plane, one layout entry"))))))

(test a-failed-start-runs-no-shutdown-hooks-and-writes-no-snapshot
  "#337: a start that never reached the restore is not a session.  Its cleanup
must not run :SHUTDOWN hooks (which never had a :STARTUP to pair with) and must
not write the replay snapshot of its fresh empty world over the diagnostics
file beside the shared default log.  The snapshot also obeys the same
--no-save/--no-restore gate as save-state."
  (with-state-file (scratch)
    (let* ((directory (uiop:pathname-directory-pathname scratch))
           (log (merge-pathnames "session.log" directory))
           (snapshot (r::replay-snapshot-file log))
           (calls 0)
           (r::*shutdown-run* nil)
           (r::*session-restored* nil)
           (r::*layout-saving-enabled* t)
           (r::*world* (fresh-world))
           (p:*hooks* (make-hash-table :test #'eq))
           (p:*log-file* log)
           (p:*log-level* nil))
      (p:add-hook :shutdown (lambda () (incf calls)))
      (r::run-shutdown-once)
      (is (zerop calls)
          "a start that never became a session runs no :shutdown hooks")
      (is (not (probe-file snapshot))
          "and writes no replay snapshot over the previous session's")
      (r::emergency-shutdown)
      (is (zerop calls)
          "the emergency path does not run them for a non-session either")
      (is (not (probe-file snapshot)))
      ;; A restored session still does both on the way out.
      (let ((r::*shutdown-run* nil)
            (r::*session-restored* t))
        (r::run-shutdown-once)
        (is (= 1 calls) "a real session still runs its :shutdown hooks")
        (is (probe-file snapshot) "and still writes its replay snapshot"))
      ;; --no-save / --no-restore: no snapshot either.
      (let ((other-log (merge-pathnames "nosave.log" directory))
            (r::*shutdown-run* nil)
            (r::*session-restored* t)
            (r::*layout-saving-enabled* nil)
            (p:*log-file* (merge-pathnames "nosave.log" directory)))
        (r::run-shutdown-once)
        (is (not (probe-file (r::replay-snapshot-file other-log)))
            "a session that may not save writes no replay snapshot either")))))

(test nil-save-interval-saves-only-at-shutdown
  "#340: the option's docstring says NIL saves only at a clean shutdown, but
SAVE-STATE-IF-NEEDED treated the missing interval as `always due' and wrote the
layout on every idle pass.  NIL must disable the debounced save; :FORCE and a
real interval keep their behaviour."
  (with-state-file (scratch)
    (let* ((home (uiop:pathname-directory-pathname scratch))
           (old (uiop:getenv "XDG_STATE_HOME")))
      (unwind-protect
           (progn
             (sb-posix:setenv "XDG_STATE_HOME" (namestring home) 1)
             (let ((layout (r:state-file))
                   (r::*layout-saving-enabled* t)
                   (r::*save-interval-seconds* nil)
                   (r::*world* (fresh-world))
                   (r::*last-save* 0)
                   (p:*log-file* nil))
               (ensure-directories-exist layout)
               (write-text layout "the layout before the change")
               (setf (c:prop r::*world* :needs-save) t)
               (r::save-state-if-needed)
               (is (equal "the layout before the change" (read-text layout))
                   "with no interval the debounced save writes nothing")
               (is-true (c:prop r::*world* :needs-save)
                        "and leaves the change marked as owing a save")
               (r::save-state-if-needed :force t)
               (is (not (equal "the layout before the change"
                               (read-text layout)))
                   "an explicit :FORCE still writes")
               (let ((written (read-text layout))
                     (r::*save-interval-seconds* 60)
                     (r::*last-save* (get-internal-real-time)))
                 (setf (c:prop r::*world* :needs-save) t)
                 (r::save-state-if-needed)
                 (is-true (c:prop r::*world* :needs-save)
                          "a non-NIL interval still debounces inside the interval")
                 (is (equal written (read-text layout))))))
        (if old
            (sb-posix:setenv "XDG_STATE_HOME" old 1)
            (sb-posix:unsetenv "XDG_STATE_HOME"))))))

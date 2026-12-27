;;;; tests/test-outputs.lisp --- Monitors (#8).
;;;;
;;;; Most of what the issue asked for was already true, and the reason is the
;;;; model: one stack of workspaces and one viewport per output.  A number
;;;; means the same workspace on every screen because there is one stack, and
;;;; "mirror" in the sense people mean it is impossible for a Wayland client
;;;; (#96, #125).  What was missing was the verb for `this workspace belongs
;;;; over there' and the report that says which screen shows what -- and these
;;;; are those, checked with no compositor, because an output is a rectangle
;;;; and a name.

(in-package #:latticewm/tests)
(in-suite outputs)

(defmacro with-two-screens (&body body)
  "A world with two monitors side by side and the cursor on the left one."
  (let ((world (gensym "WORLD")) (left (gensym "LEFT")) (right (gensym "RIGHT")))
    `(multiple-value-bind (,world ,left ,right) (two-output-world)
       (let ((r:*world* ,world) (p:*policy* (policy)) (p:*seat* nil)
             (p:*echo-message* nil))
         (setf (c:world-cursor ,world) '(0 0))
         ,@body))))

;;; ---------------------------------------------------------- moving a workspace

(test moving-a-workspace-puts-it-on-the-other-screen
  "The workspace moves whole -- a workspace is one node of one tree, so there
is nothing to take apart -- and the screen it left trades for what the other
one was showing."
  (with-two-screens
    (r:workspace 2)
    (let ((here (r::cursor-output)))
      (is (= 1 (r:move-workspace-to-output :right))
          "workspace two (index one) is the one that moved")
      (is (= 1 (c:prop (second (c:world-outputs r:*world*)) :workspace))
          "the right-hand screen is showing it now")
      (is (= 0 (c:prop (first (c:world-outputs r:*world*)) :workspace))
          "and the screen it left traded for workspace one, rather than going
blank -- SHOW-WORKSPACE-ON's answer, which is the whole of the command")
      (is (eq here (r::cursor-output))
          "without :follow the keyboard stays where it was"))))

(test moving-a-workspace-with-follow-takes-the-keyboard-along
  (with-two-screens
    (r:workspace 2)
    (r:move-workspace-to-output :right :follow t)
    (is (eq (second (c:world-outputs r:*world*)) (r::cursor-output))
        "the cursor crossed the seam with the work it was in")))

(test moving-a-workspace-needs-a-screen-that-way
  (with-two-screens
    (is (null (r:move-workspace-to-output :left))
        "there is nothing to the left, and the answer is not a moved workspace")
    (is (search "no screen" (p:current-message)))
    (is (null (r:move-workspace-to-output :nowhere)))
    (is (= 0 (c:prop (first (c:world-outputs r:*world*)) :workspace))
        "nothing moved")))

(test every-screen-still-shows-a-workspace-afterwards
  "The invariant #96 protects: two outputs may show one index only while they
are one shared group.  A move is a trade, so it cannot break that."
  (with-two-screens
    (r:move-workspace-to-output :right)
    (let ((indices (mapcar (lambda (output) (c:prop output :workspace))
                           (c:world-outputs r:*world*))))
      (is (= 2 (length indices)))
      (is (= 2 (length (remove-duplicates indices)))
          "no two screens on one workspace"))))

;;; ---------------------------------------------------------------- the report

(test list-outputs-says-what-each-screen-is-showing
  (with-two-screens
    (r:workspace 2)
    (let ((r::*help-visible* nil))
      (is (= 2 (length (r:list-outputs))))
      (is (consp r::*help-visible*) "the page is up")
      (let ((rows (cdr r::*help-visible*))
            (text nil))
        (is (= 2 (length rows)))
        (setf text (format nil "~s" rows))
        (is (search "left" text))
        (is (search "right" text))
        (is (search "1000x800" text) "the size of each screen")
        (is (search "workspace 2" text) "and what it is showing")
        (is (search "*" (caar rows))
            "the cursor's screen is marked")))))

(test list-outputs-with-no-screens-says-so
  (let ((r:*world* (c:make-world)) (p:*policy* (policy)) (p:*echo-message* nil))
    (let ((r::*help-visible* nil))
      (is (null (r:list-outputs)))
      (is (null r::*help-visible*) "no page for no monitors")
      (is (search "no outputs" (p:current-message))))))

(test a-shared-pair-is-named-in-the-report
  "The report is where somebody looks when two monitors are behaving as one, so
it has to say so -- and it says it with the name of the other member."
  (with-two-screens
    (r:share-workspace :right)
    (let* ((r::*help-visible* nil)
           (rows (cdr (progn (r:list-outputs) r::*help-visible*))))
      (is (find-if (lambda (row) (search "sharing with" (cdr row))) rows)
          "one of the rows says the screens are one plane"))))

(test the-output-commands-exist
  (is-true (p:find-command "move-workspace-to-output"))
  (is-true (p:find-command "list-outputs"))
  (is-true (p:find-command "share-workspace"))
  (is-true (p:find-command "unshare-workspace"))
  (is-true (p:find-command "focus-output")))

;;; ------------------------------------------------- announcing a new monitor
;;;
;;; #210 and #211.  An output object is made with a placeholder 1920x1080
;;; rectangle, and the facts that make it usable -- its name, its size, its
;;; position -- arrive in separate events that race the manage sequence that
;;; would announce it.  These drive ANNOUNCE-NEW-OUTPUTS, the real path the
;;; manage sequence calls, with no compositor.

(defvar *announced-outputs-for-test* '()
  "Outputs handed to :OUTPUT-ADDED by the announcement checks.")

(defun record-output-added-for-test (output)
  (push output *announced-outputs-for-test*))

(test a-monitor-is-not-announced-on-the-placeholder-rectangle
  "The class default rect is 1920x1080, so a positive-size test was always
true and the hook could fire between the name and :DIMENSIONS with the
placeholder size at the default origin.  Only what river reported counts."
  (let* ((world (c:make-world))
         (output (make-instance 'c:output :name "HDMI-A-1"))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*echo-message* nil)
         (p:*log-level* nil)
         (r::*unannounced-outputs* (list (cons output 0)))
         (r::*session-starting* t)
         (r::*wm-thread* nil)
         (r::*wm-thread-queue* '())
         (*announced-outputs-for-test* '()))
    (setf (c:world-outputs world) (list output))
    (p:add-hook :output-added 'record-output-added-for-test)
    (unwind-protect
         (progn
           (r::announce-new-outputs)
           (is (null *announced-outputs-for-test*)
               "the default 1920x1080 is not a size river reported")
           (r::note-output-dimensions output 2560 1440)
           (is (null *announced-outputs-for-test*)
               "nor is the default origin a position river reported")
           (r::note-output-position output 1920 0)
           (setf r::*unannounced-outputs* (list (cons output 0)))
           (r::announce-new-outputs)
           (is (equal (list output) *announced-outputs-for-test*)
               "once both events arrived the hook fired")
           (is (= 2560 (c:rect-w (c:output-rect output)))
               "and it was handed the real size, not the placeholder")
           (is (= 1920 (c:rect-x (c:output-rect output)))
               "and the real origin"))
      (p:remove-hook :output-added 'record-output-added-for-test))))

(test an-unknowable-output-asks-for-another-manage-sequence
  "Re-queuing an output is only a retry if something asks for the next manage
sequence.  On an idle desktop nothing else does, so the attempt count never
reached the cap and the warning was never logged."
  (let* ((world (c:make-world))
         (output (make-instance 'c:output))
         (r:*world* world)
         (p:*policy* (policy))
         (p:*log-level* nil)
         (r::*unannounced-outputs* (list (cons output 0)))
         (r::*session-starting* t)
         (r::*wm-thread* nil)
         (r::*wm-thread-queue* '()))
    (setf (c:world-outputs world) (list output))
    (r::announce-new-outputs)
    (is (= 1 (cdr (assoc output r::*unannounced-outputs*)))
        "the output is still waiting, one attempt further on")
    (is (= 1 (length r::*wm-thread-queue*))
        "and the next attempt was scheduled by asking for a manage sequence")))

;;; ---------------------------------------- crossing keeps the stack in step

(test crossing-to-another-screen-selects-that-workspace
  "The cursor is one place in one model, and that place names a workspace as its
first address.  The workspace stack's SELECTED slot is a second copy of the same
fact, and walking off the edge of one monitor used to move the cursor and leave
the copy naming the workspace that was left behind -- so the echo line gave the
wrong number and the next/new-workspace verbs stepped from the old one."
  (with-two-screens
    (setf (c:world-root r:*world*)
          (c:make-stack (list (c:make-split :horizontal (list (leaf-with "a")))
                              (c:make-split :horizontal (list (leaf-with "b"))))
                        0)
          (c:world-cursor r:*world*) '(0 0)
          p:*motion-crosses-outputs* t)
    (r:focus :right)
    (is (equal '(1 0) (c:world-cursor r:*world*))
        "walking off the right edge arrived on the other screen's workspace")
    (is (= 1 (c:container-selection (c:world-workspaces r:*world*)))
        "and the workspace stack's selection followed the cursor")))

(test focus-output-selects-the-workspace-it-lands-on
  "FOCUS-OUTPUT jumps to the workspace the other screen is displaying, and it
used to move the cursor without updating the workspace stack's selection."
  (with-two-screens
    (setf (c:world-root r:*world*)
          (c:make-stack (list (c:make-split :horizontal (list (leaf-with "a")))
                              (c:make-split :horizontal (list (leaf-with "b"))))
                        0)
          (c:world-cursor r:*world*) '(0 0))
    (r:focus-output :right)
    (is (equal '(1 0) (c:world-cursor r:*world*)))
    (is (= 1 (c:container-selection (c:world-workspaces r:*world*)))
        "the stack selection is the workspace the cursor now occupies")))

;;; --------------------------------- insertion keeps outputs on their workspace

(test unplugging-an-output-releases-a-fullscreen-window-on-it
  "#298: river treats the window as if exit_fullscreen were requested when the
output it was fullscreen on goes away.  The model has to agree, or the window
keeps WINDOW-FULLSCREEN-P true, dimension work skips it for ever, and the
recorded :FULLSCREEN diff sends no exit request."
  (with-two-screens
    (let* ((world r:*world*)
           (right (second (c:world-outputs world)))
           (window (win "full"))
           (server (make-instance 'r::server))
           (r:*server* server)
           (p:*log-level* nil)
           (r::*unannounced-outputs* '())
           (r::*wm-thread-queue* '()))
      (setf (gethash window (r::server-windows server)) window
            (c:window-fullscreen-p window) t
            (c:window-rect window) (c:make-rect 1200 50 400 300))
      ;; What a previous manage sequence had recorded while fullscreen.
      (setf (r::emitted window :fullscreen) t
            (r::emitted window :dimensions) '(800 600))
      (r::detach-output right nil)
      (is (null (c:window-fullscreen-p window))
          "the model no longer calls the rehomed window fullscreen")
      (is (eq :none (r::emitted window :fullscreen))
          "the :FULLSCREEN diff is forgotten so exit_fullscreen can be sent")
      (is (eq :none (r::emitted window :dimensions))
          "and stale dimensions are forgotten so new ones are proposed"))))

(test new-workspace-in-the-middle-keeps-outputs-and-pins-on-their-workspace
  "Workspace indices are raw stack positions, and INSERT-CHILD in the middle
renumbers every later position.  Output :WORKSPACE props and *WORKSPACE-PINS*
keys are positions too: leaving them alone makes the other screen silently jump
to the new workspace (and trade away the old one) and a pin point at the wrong
workspace."
  (with-two-screens
    (let ((r:*workspace-pins* '((2 . "right")))
          (left (first (c:world-outputs r:*world*)))
          (right (second (c:world-outputs r:*world*))))
      (setf (c:world-root r:*world*)
            (c:make-stack (list (c:make-split :horizontal (list (leaf-with "a")))
                                (c:make-split :horizontal (list (leaf-with "b")))
                                (c:make-split :horizontal (list (leaf-with "c"))))
                          0)
            (c:prop left :workspace) 0
            (c:prop right :workspace) 1
            (c:world-cursor r:*world*) '(0 0))
      (let ((old-second (c:child-at (c:world-workspaces r:*world*) 1)))
        (r:new-workspace)
        (is (= 4 (c:container-count (c:world-workspaces r:*world*)))
            "the stack gained one workspace")
        (is (= 1 (c:prop left :workspace))
            "the cursor's screen shows the newly created workspace")
        (is (= 2 (c:prop right :workspace))
            "the other screen's index shifted with the workspace it was showing")
        (is (eq old-second (c:child-at (c:world-workspaces r:*world*)
                                       (c:prop right :workspace)))
            "so it still displays the same workspace node, not the new one")
        (is (equal '((3 . "right")) r:*workspace-pins*)
            "and the pin now names the renumbered workspace")))))

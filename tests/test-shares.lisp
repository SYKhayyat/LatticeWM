;;;; tests/test-shares.lisp --- One plane across two monitors (#96).
;;;;
;;;; The feature is the one place in this program where a *display* question
;;;; and a *model* question meet: a shared group draws one workspace, laid out
;;;; over the union of its monitors, and every member but the leader draws
;;;; nothing.  Those are the two halves worth pinning, and they are checkable
;;;; with no compositor at all -- an output is a rectangle and a name, and the
;;;; layout is a function of the world.
;;;;
;;;; Two rulings under test, both decided rather than discovered:
;;;;
;;;;   * A FOLLOWER ASKS NOTHING.  Its :WORKSPACE is the group's, but it
;;;;     produces no layout entry, because two entries for one plane is the
;;;;     duplicate-node collapse that ENSURE-WORKSPACES-FOR-OUTPUTS exists to
;;;;     prevent -- arrived at on purpose by a feature instead of by accident
;;;;     through a restore.
;;;;
;;;;   * THE INVARIANT STILL HOLDS AROUND THE GROUP.  Two outputs may share one
;;;;     index only while they are in one group; a third screen that lands on
;;;;     the same index without joining is still moved off it.  The exception is
;;;;     narrow on purpose, and the last test is what keeps it narrow.

(in-package #:latticewm/tests)
(in-suite shares)

;;; ------------------------------------------------------------------ fixtures

;;; -------------------------------------------------------------------- tests

(test the-union-of-two-monitors-is-the-rectangle-around-both
  "The geometry the whole feature rests on, checked on its own because
RECT-UNION is the only place a group's area comes from."
  (let ((left (c:make-rect 0 0 1000 800))
        (right (c:make-rect 1000 0 1000 800)))
    (is (c:rect-equal (c:rect-union (list left right))
                      (c:make-rect 0 0 2000 800))
        "a row of two is twice as wide and the same height")
    (is (c:rect-equal (c:rect-union (list right (c:make-rect 0 200 1920 1080)))
                      (c:make-rect 0 0 2000 1280))
        "monitors need not share an edge, and the union still contains both")
    (is (null (c:rect-union '()))
        "no rectangles is no rectangle, rather than one of no size")
    (is (c:rect-equal (c:rect-union (list left (c:make-rect 0 0 0 0))) left)
        "and an empty rectangle cannot drag the union back to the origin")))

(test sharing-lays-one-workspace-out-across-both-monitors
  "Before sharing there are two layout entries; after it there is one, and its
rectangle is the union.  That single entry is what stops the duplicate-node
collapse."
  (multiple-value-bind (world left right) (two-output-world)
    (declare (ignore right))
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil)
          (p:*echo-message* nil))
      (is (= 2 (length (r::output-contents p:*policy*)))
          "two monitors, two workspaces, two entries")
      (r:share-workspace :right)
      (is (= 1 (length (r::output-contents p:*policy*)))
          "one plane, one entry")
      (is (c:rect-equal (c:output-share-rect left)
                        (c:make-rect 0 0 2000 800))
          "the leader presents the union of the group")
      (is-true (c:share-follower-p (second (c:world-outputs world)))
               "and the other screen is a follower, not a second copy")
      (is (> (c:rect-w (p:outer-rect p:*policy* left)) 1900)
          "so the gaps go round the arrangement, not round each monitor in it"))))

(test a-group-grows-past-two-screens
  "A key that only ever reached two screens would be a demo rather than a
feature: the neighbour you are already sharing with is exactly the one a
`next screen that way' search finds, so the search excludes it."
  (multiple-value-bind (world left middle right) (three-output-world)
    (declare (ignore middle))
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil))
      (r:share-workspace :right)
      (is (eq (c:output-share-group left) (c:output-share-group middle))
          "the middle screen joined the one on the left")
      (is (= 2 (length (r::output-contents p:*policy*)))
          "one entry for the pair, one for the screen that is not in it")
      (r:share-workspace :right)
      (is (= 1 (length (r::output-contents p:*policy*)))
          "and the third joins the same plane")
      (is (c:rect-equal (c:output-share-rect left)
                        (c:make-rect 0 0 3000 800))
          "all three, one rectangle")
      (is-true (c:share-follower-p middle))
      (is-true (c:share-follower-p right)))))

(test unsharing-gives-this-screen-a-workspace-of-its-own
  "The other half of the key, and the half that has to be right: a screen left
on the group's index with no group to justify it is the collapse."
  (multiple-value-bind (world left right) (two-output-world)
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil))
      (r:share-workspace :right)
      (r:unshare-workspace)
      (is (= 2 (length (r::output-contents p:*policy*)))
          "two planes again")
      (is (null (c:output-share-rect left)) "the leader presents itself again")
      (is (null (c:share-follower-p right)) "and the follower is a screen again")
      (is (/= (c:prop left :workspace) (c:prop right :workspace))
          "on a workspace of its own, not the group's"))))

(test unsharing-stops-one-screen-and-leaves-the-group-alone
  "With three screens, giving one back is not the same as dissolving the
group -- and the two that remain keep the plane they were sharing."
  (multiple-value-bind (world left middle right) (three-output-world)
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil))
      (r:share-workspace :right)
      (r:share-workspace :right)
      (is (= 1 (length (r::output-contents p:*policy*))) "three, one plane")
      ;; The cursor is on the group's workspace, whose output is the leader.
      (r:unshare-workspace)
      (is (= 2 (length (r::output-contents p:*policy*)))
          "one screen left, two still sharing")
      (let ((group (c:output-share-group middle)))
        (is (member right group :test #'eq) "the middle and the right keep it")
        (is (not (member left group :test #'eq)) "and the left is out")))))

(test the-invariant-moves-a-stranger-off-a-shared-workspace
  "THE EXCEPTION IS ONE GROUP WIDE.  Two outputs may share an index because
they are one plane; a third arriving on that index without joining is still
the collapse, and the invariant is what has to catch it."
  (multiple-value-bind (world left middle right) (three-output-world)
    (declare (ignore left))
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil))
      (r:share-workspace :right)                ; left + middle share
      ;; A third screen handed the group's index without joining.
      (setf (c:prop right :workspace) (c:prop middle :workspace))
      (p:ensure-workspaces-for-outputs world)
      (is (/= (c:prop right :workspace) (c:prop middle :workspace))
          "the stranger was moved off the shared plane")
      (is (= (c:prop left :workspace) (c:prop middle :workspace))
          "and the group itself was left alone"))))

(test list-shared-names-the-screens-showing-the-plane
  "The command the other two are found by.  The empty case is the one every
user meets first, and it must say so."
  (multiple-value-bind (world left right) (two-output-world)
    (declare (ignore right))
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil)
          (r::*help-visible* nil) (p:*echo-message* nil))
      (is (stringp (r:list-shared)) "nothing shared: it says so in the echo area")
      (is (null r::*help-visible*) "and there is no page")
      (r:share-workspace :right)
      (is-true (r:list-shared) "with a group, a page")
      (let ((page (format nil "~s" r::*help-visible*)))
        (is-true (search "left" page) "naming one screen")
        (is-true (search "right" page) "and the other")
        (is-true (search "1" page) "and the workspace they share")))))

;;; ------------------------------------------- switching workspace while sharing
;;;
;;; #126.  A shared group is one plane, so a workspace switch is a switch of the
;;; group and never of one screen in it.  Left unhandled, the leader went on
;;; presenting the union of both rectangles -- laid out for its own plane --
;;; while the follower, which presents nothing by design, showed a workspace
;;; nobody could see.  Four checks, one per way the question can arrive.

(test asking-a-follower-to-switch-switches-the-group
  "A follower is not a screen you switch: it draws nothing, so the request goes
to the leader and every member takes the new index."
  (multiple-value-bind (world left middle right) (three-output-world)
    (declare (ignore middle))
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil))
      (r:share-workspace :right)                ; left leads, middle follows
      (is (/= 0 (c:prop right :workspace)) "the third screen is elsewhere")
      (let ((wanted (c:prop right :workspace))
            (follower (second (c:world-outputs world))))
        (r::show-workspace-on follower wanted)
        (is (= wanted (c:prop left :workspace)) "the leader moved to it")
        (is (= wanted (c:prop follower :workspace)) "and the follower with it")
        (is (= 2 (length (r::output-contents p:*policy*)))
            "one entry for the pair, one for the screen that is not in it")
        (is (c:rect-equal (c:output-share-rect left)
                          (c:make-rect 0 0 2000 800))
            "drawn across both screens, not one")
        (is (null (c:output-share-rect follower)) "and the follower draws nothing")))))

(test switching-a-leader-takes-its-group-along
  "The other direction, and the one that used to blank a screen: the leader
moves, and the follower moves with it rather than being left on a plane no
screen is showing."
  (multiple-value-bind (world left middle right) (three-output-world)
    (declare (ignore middle))
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil))
      (r:share-workspace :right)
      (let ((wanted (c:prop right :workspace))
            (follower (second (c:world-outputs world))))
        (r::show-workspace-on left wanted)
        (is (= wanted (c:prop follower :workspace))
            "the follower went with the leader")
        (is (= 2 (length (r::output-contents p:*policy*)))
            "still one plane, still one entry for it")
        ;; and the screen that lost the plane to the trade kept one.
        (is (integerp (c:prop right :workspace))
            "the third screen was given something in trade")
        (is (not (eql (c:prop right :workspace) wanted))
            "something other than the plane it just handed over")))))

(test switching-onto-a-shared-plane-trades-with-the-group
  "A target held by a shared pair is held by the pair: the trade gives the
whole group the old plane instead of pulling one member out of it."
  (multiple-value-bind (world left middle right) (three-output-world)
    (declare (ignore middle))
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil))
      (r:share-workspace :right)                ; left + middle share
      (let ((shared (c:prop left :workspace))
            (follower (second (c:world-outputs world)))
            (elsewhere (c:prop right :workspace)))
        (r::show-workspace-on right shared)      ; the third screen asks for it
        (is (= shared (c:prop right :workspace)) "it got what it asked for")
        (is (= elsewhere (c:prop left :workspace))
            "the group took the plane the third screen was showing")
        (is (= elsewhere (c:prop follower :workspace))
            "both members, together, as one plane")
        (is (= 2 (length (r::output-contents p:*policy*)))
            "the group and the third screen, two entries")))))

(test the-invariant-repairs-siblings-that-have-drifted-apart
  "The belt to SHOW-WORKSPACE-ON's braces: a property written directly -- by a
state file, an extension, or a bug -- is repaired by the leader's answer on the
next layout."
  (multiple-value-bind (world left middle right) (three-output-world)
    (declare (ignore right))
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil))
      (r:share-workspace :right)
      (let ((follower (second (c:world-outputs world))))
        (setf (c:prop follower :workspace) 2)   ; drift, behind the command
        (p:ensure-workspaces-for-outputs world)
        (is (= (c:prop left :workspace) (c:prop follower :workspace))
            "the group is one plane again")
        (is (c:rect-equal (c:output-share-rect left)
                          (c:make-rect 0 0 2000 800))
            "and the leader still draws both screens")
        (is (= 2 (length (r::output-contents p:*policy*)))
            "the follower is not a screen of its own, and the third one is")))))

;;; ------------------------------------------------------- unplugging a member
;;;
;;; #212.  DETACH-OUTPUT removed the monitor from WORLD-OUTPUTS and left the
;;; :SHARE-GROUP list on every member still naming it.  A survivor of a dead
;;; leader was then classified a follower with no leader to draw the plane,
;;; and a survivor leader took its union over a rectangle that was gone.

(defun detach-for-test (output)
  "Call DETACH-OUTPUT for OUTPUT with the smallest server state it needs."
  (r::detach-output output nil))

(test unplugging-a-shared-leader-re-leads-the-surviving-screen
  "The leader goes; the member still present is no longer a follower of it."
  (multiple-value-bind (world left middle right) (three-output-world)
    (declare (ignore right))
    (let ((r:*world* world)
          (r:*server* (make-instance 'r::server))
          (p:*policy* (policy))
          (p:*seat* nil)
          (p:*echo-message* nil)
          (p:*log-level* nil)
          (p:*debug-on-error* nil)
          (r::*unannounced-outputs* '()))
      (r:share-workspace :right)              ; left leads, middle follows
      (is (= 2 (length (r::output-contents p:*policy*)))
          "the pair draws one plane, and the screen that did not join its own")
      (detach-for-test left)
      (is (null (c:output-share-group left))
          "the unplugged output has no group to follow")
      (is (null (c:output-share-group middle))
          "a group of one is dissolved, not a follower of a dead leader")
      (is (null (c:share-follower-p middle))
          "the surviving screen presents its own screen")
      (is (null (c:output-share-rect middle)))
      (is (= 2 (length (r::output-contents p:*policy*)))
          "the survivor has a layout entry, beside the screen that was alone"))))

(test unplugging-a-shared-follower-shrinks-the-union
  "A follower goes; the leader's rectangle no longer reaches the dead monitor."
  (multiple-value-bind (world left middle right) (three-output-world)
    (let ((r:*world* world)
          (r:*server* (make-instance 'r::server))
          (p:*policy* (policy))
          (p:*seat* nil)
          (p:*echo-message* nil)
          (p:*log-level* nil)
          (p:*debug-on-error* nil)
          (r::*unannounced-outputs* '()))
      (r:share-workspace :right)
      (r:share-workspace :right)
      (is (c:rect-equal (c:output-share-rect left)
                        (c:make-rect 0 0 3000 800))
          "three screens in one union")
      (detach-for-test right)
      (is (null (member right (c:output-share-group left)))
          "the dead output is out of the group")
      (is (c:rect-equal (c:output-share-rect left)
                        (c:make-rect 0 0 2000 800))
          "the union is recomputed from the outputs still plugged in")
      (is-true (c:share-follower-p middle)
               "and the other follower is still one")
      (is (= 1 (length (r::output-contents p:*policy*)))
          "one plane still"))))

(test the-next-screen-past-a-shared-plane-is-the-one-after-it
  "A shared sibling displays the same workspace, so it is not a screen `that
way' for crossing, FOCUS-OUTPUT or SEND-TO-OUTPUT (#286).  From the shared
pair the nearest screen showing a different workspace is the third one."
  (multiple-value-bind (world left middle right) (three-output-world)
    (let ((r:*world* world) (p:*policy* (policy)) (p:*seat* nil)
          (p:*echo-message* nil) (p:*motion-crosses-outputs* t))
      (setf (c:world-cursor world) (list 0))
      (r:share-workspace :right)
      (is (= 0 (c:prop left :workspace)))
      (is (= 0 (c:prop middle :workspace)))
      (is (= 2 (c:prop right :workspace)))
      (is (eq right (p:output-in-direction world left :right))
          "the shared sibling straight ahead is skipped")
      (is (eq right (r::resolve-output :right))
          "send-to-output :right targets the third screen, not the sibling")
      (let ((landed (p:move-cursor (policy) world :right)))
        (is (consp landed))
        (is (= 2 (first landed))
            "walking off the right edge of the shared plane reaches workspace 3")
        (is (= 2 (first (c:world-cursor world)))))
      (setf (c:world-cursor world) (list 0))
      (r:focus-output :right)
      (is (= 2 (first (c:world-cursor world)))
          "and focus-output lands on that same screen's workspace"))))

(test unplugging-a-screen-the-cursor-is-not-on-keeps-the-cursor-visible
  "The cursor is in workspace 1 on the left screen; the right screen is on
workspace 2 and is unplugged.  Adopting workspace 2 onto the left screen would
hide the workspace the cursor is in (#291)."
  (multiple-value-bind (world left right) (two-output-world)
    (let ((r:*world* world)
          (r:*server* (make-instance 'r::server))
          (p:*policy* (policy))
          (p:*seat* nil)
          (p:*echo-message* nil)
          (p:*log-level* nil)
          (p:*debug-on-error* nil)
          (r::*unannounced-outputs* '()))
      (setf (c:world-cursor world) (list 0))
      (is (= 0 (c:prop left :workspace)))
      (is (= 1 (c:prop right :workspace)))
      (detach-for-test right)
      (is (= 0 (c:prop left :workspace))
          "the surviving screen keeps showing the cursor's workspace")
      (is (= 0 (first (c:world-cursor world)))
          "and the cursor is still in a workspace that is displayed"))))

(test unplugging-the-screen-the-cursor-is-on-still-adopts-its-workspace
  "The other direction still holds: the cursor's own workspace is the orphan,
so the surviving screen takes it."
  (multiple-value-bind (world left right) (two-output-world)
    (let ((r:*world* world)
          (r:*server* (make-instance 'r::server))
          (p:*policy* (policy))
          (p:*seat* nil)
          (p:*echo-message* nil)
          (p:*log-level* nil)
          (p:*debug-on-error* nil)
          (r::*unannounced-outputs* '()))
      (setf (c:world-cursor world) (list 1))
      (is (= 1 (c:prop right :workspace)))
      (detach-for-test right)
      (is (= 1 (c:prop left :workspace))
          "the surviving screen shows the workspace the cursor is in")
      (is (= 1 (first (c:world-cursor world)))))))

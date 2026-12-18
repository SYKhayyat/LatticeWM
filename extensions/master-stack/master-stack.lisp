;;;; master-stack/master-stack.lisp --- The layout, and the composition.
;;;;
;;;; The example's two methods are unchanged in substance: LAYOUT-CHILDREN
;;;; imposes master-and-stack on every SPLIT, STEP-ADDRESS makes motion follow
;;;; the drawing rather than the split's stored axis.  What changed is where
;;;; they live: on a MIXIN over POLICY, composed over whatever is installed,
;;;; instead of on a subclass of CONVENTIONAL-POLICY that replaces it.
;;;;
;;;; WHY THE CHANGE.  (setf *policy* (make-instance 'my-policy)) discards the
;;;; policy the user -- or the lattice, or a previous extension -- had
;;;; installed, silently, and the only clue is somebody else's behaviour
;;;; stopping.  EXTENDING.org's contract for a module with state is explicit:
;;;; mixin first in the superclass list, CHANGE-CLASS rather than
;;;; MAKE-INSTANCE, composed class interned under a derived name so enabling
;;;; twice finds it, disable back to the saved class rather than a fresh
;;;; default.

(in-package #:master-stack)

;;; ------------------------------------------------------------- the mixin

(defclass master-stack-mixin (p:policy)
  ((ratio :initarg :ratio :initform 3/5 :accessor master-ratio
          :documentation "Fraction of the split's width the master column gets.")
   (masters :initarg :masters :initform 1 :accessor master-count
            :documentation "How many panes share the master column."))
  (:documentation
   "One large pane on the left, the rest stacked beside it."))

(defun enabled-p ()
  "True when the current policy answers as master-and-stack."
  (typep (p:current-policy) 'master-stack-mixin))

;;; ------------------------------------------------------------ the methods

(defun master-stack-rects (policy node rect count)
  "COUNT rectangles dividing RECT into master column and stack column.

The geometry half of the layout, separated from the tree walk so that the
flattened layout below and the ordinary LAYOUT-CHILDREN answer share one
definition of where the master column ends and the stack column begins."
  (cond
    ((zerop count) '())
    ;; One pane takes everything; the general case would give it the master
    ;; fraction and leave the rest of the screen blank.
    ((= count 1) (list rect))
    (t
     (let* ((masters (min (master-count policy) (1- count)))
            (gap (p:gaps policy node))
            (split-x (+ (c:rect-x rect)
                        (round (* (c:rect-w rect) (master-ratio policy)))))
            (master-rect (c:make-rect (c:rect-x rect) (c:rect-y rect)
                                      (- split-x (c:rect-x rect) (round gap 2))
                                      (c:rect-h rect)))
            (stack-rect (c:make-rect (+ split-x (round gap 2)) (c:rect-y rect)
                                     (- (c:rect-right rect) split-x (round gap 2))
                                     (c:rect-h rect))))
       (append
        (c:divide-rect master-rect :vertical
                       (make-list masters :initial-element 1) :gap gap)
        (c:divide-rect stack-rect :vertical
                       (make-list (- count masters) :initial-element 1)
                       :gap gap))))))

(defun flatten-split-panes (split path)
  "Every pane of SPLIT's split subtree, in order, as (NODE . PATH).

A split child that is itself a split is flattened through rather than treated
as one pane (#164).  The tree is not modified; the paths are the leaves' own
paths so placements still name the real nodes.  A non-split container (a
stack, say) is one pane: its own layout decides which of its tabs is shown."
  (let ((panes '()))
    (loop for address in (c:container-addresses split)
          for child = (c:child-at split address)
          when child
            do (let ((child-path (append path (list address))))
                 (if (typep child 'c:split)
                     (dolist (pane (flatten-split-panes child child-path))
                       (push pane panes))
                     (push (cons child child-path) panes))))
    (nreverse panes)))

(defmethod p:layout-children ((policy master-stack-mixin) (split c:split) rect)
  "Ignore the split's own axis and weights; impose master-and-stack instead.

The split is untouched -- this decides only where its children are drawn.  A
nested split is flattened by LAYOUT-NODE below, so this method answers the
direct-child case and the flattened walk shares MASTER-STACK-RECTS with it."
  (let* ((addresses (c:container-addresses split))
         (rects (master-stack-rects policy split rect (length addresses))))
    (mapcar #'cons addresses rects)))

(defmethod p:layout-node ((policy master-stack-mixin) node rect)
  "Walk NODE, flattening nested splits into ONE master column and ONE stack.

WHY THIS IS A LAYOUT-NODE METHOD RATHER THAN ANOTHER LAYOUT-CHILDREN CASE.
The core walk hands a direct child its rectangle and asks that child's own
LAYOUT-CHILDREN to divide it; a nested split would then run master-and-stack
again inside the stack column, producing a spiral of three columns instead of
one master and one stack (#164).  Flattening means the *whole split subtree*
is apportioned once, in leaf order, while the tree itself stays exactly as it
was -- disabling the mixin restores the original split layout untouched."
  (let ((out '()))
    (labels ((walk (node path rect visible)
               (push (list node path rect visible) out)
               (when (c:container-p node)
                 (cond
                   ((and visible (typep node 'c:split))
                    (let* ((panes (flatten-split-panes node path))
                           (rects (master-stack-rects policy node rect
                                                      (length panes))))
                      (dolist (pane panes)
                        (walk (car pane) (cdr pane) (pop rects)
                              (and visible (p:visible-p policy (car pane)))))))
                   (t
                    (let* ((placed (if visible
                                       (p:layout-children policy node rect)
                                       '()))
                           (seen '()))
                      (dolist (entry placed)
                        (destructuring-bind (address . child-rect) entry
                          (push address seen)
                          (let ((child (c:child-at node address)))
                            (when child
                              (walk child (c:path-append path address)
                                    child-rect
                                    (and visible (p:visible-p policy child)))))))
                      (dolist (address (c:container-addresses node))
                        (unless (member address seen)
                          (let ((child (c:child-at node address)))
                            (when child
                              (walk child (c:path-append path address)
                                    (c:make-rect 0 0 0 0) nil)))))))))))
      (walk node '() rect t))
    (nreverse out)))

(defmethod p:step-address ((policy master-stack-mixin) (split c:split)
                           address direction)
  "Motion follows the DRAWN arrangement, not the split's stored axis.

Left and Right cross between master and stack; Up and Down move within one.
Getting this wrong is the difference between a layout that works and one that
looks right and navigates wrongly."
  (let ((n (c:container-count split))
        (masters (min (master-count policy)
                      (max 0 (1- (c:container-count split))))))
    (if (< n 2)
        nil
        (case direction
          (:right (when (< address masters) masters))
          (:left (when (>= address masters) (1- masters)))
          (:down (let ((next (1+ address)))
                   (when (and (< next n)
                              (eq (< address masters) (< next masters)))
                     next)))
          (:up (let ((previous (1- address)))
                 (when (and (>= previous 0)
                            (eq (< address masters) (< previous masters)))
                   previous)))))))

;;; ------------------------------------------------------------ the commands

(r:defcommand master-wider (&optional (amount 1/20))
  "Give the master column more of the width."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (when (enabled-p)
    (setf (master-ratio (p:current-policy))
          (max 1/10 (min 9/10 (+ (master-ratio (p:current-policy)) amount))))
    (r:relayout)))

(r:defcommand master-narrower (&optional (amount 1/20))
  "Give the master column less of the width."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (master-wider (- amount)))

(r:defcommand more-masters (&optional (by 1))
  "Move a pane from the stack into the master column."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (when (enabled-p)
    (setf (master-count (p:current-policy))
          (max 1 (+ (master-count (p:current-policy)) by)))
    (r:relayout)))

(r:defcommand fewer-masters (&optional (by 1))
  "Move a pane from the master column into the stack."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (more-masters (- by)))

;;; ------------------------------------------------------- enable / disable

(defun composed-class-name (base)
  "The name under which the composition of MASTER-STACK-MIXIN over BASE lives.

Interned under a derived name so enabling twice finds the same class instead
of minting a second and emptying every generic function's dispatch cache --
which CLOS permits and no window manager survives."
  (intern (format nil "MASTER-STACK-OVER-~a" (class-name base))
          '#:master-stack))

(defun class-for-supers (supers)
  "The composed class whose direct superclasses are SUPERS, interned once.

Normal enable is the two-element case -- MASTER-STACK-MIXIN over BASE -- and
keeps the historical name MASTER-STACK-OVER-<BASE>; the general case is used
only when stripping another mixin leaves more than one superclass."
  (let ((supers (remove-duplicates supers :test #'eq :from-end t)))
    (cond
      ((null supers) (find-class 'p:conventional-policy))
      ((null (rest supers)) (first supers))
      ((and (= 2 (length supers))
            (eq (first supers) (find-class 'master-stack-mixin)))
       (closer-mop:ensure-class (composed-class-name (second supers))
                                :direct-superclasses supers))
      (t
       (closer-mop:ensure-class
        (intern (format nil "MASTER-STACK-OVER-~{~a~^-~}"
                        (mapcar #'class-name supers))
                '#:master-stack)
        :direct-superclasses supers)))))

(defun strip-master-stack (class)
  "CLASS with MASTER-STACK-MIXIN removed, keeping every other mixin in place.

Disabling master-stack must not resurrect a mixin that was disabled after it
was enabled: a saved previous class would still carry floating-only after
floating-only was switched off (#156), so removal works on the class that is
actually installed now."
  (if (not (subtypep class 'master-stack-mixin))
      class
      (let ((stripped
              (loop for super in (closer-mop:class-direct-superclasses class)
                    unless (eq super (find-class 'master-stack-mixin))
                      collect (if (subtypep super 'master-stack-mixin)
                                  (strip-master-stack super)
                                  super))))
        (setf stripped (remove-duplicates stripped :test #'eq :from-end t))
        (class-for-supers stripped))))

(defun enable ()
  "Compose master-and-stack over the currently installed policy, live.

CHANGE-CLASS, not MAKE-INSTANCE, so a policy carrying state comes through the
switch still carrying it; the mixin first in the superclass list, so these
methods win and CALL-NEXT-METHOD reaches whatever was underneath.  Enabling
twice is a value check, not an error and not an accumulation."
  (let* ((policy (p:current-policy))
         (base (class-of policy)))
    (unless (typep policy 'master-stack-mixin)
      (change-class policy
                    (class-for-supers (list (find-class 'master-stack-mixin)
                                            base))))
    (values)))

(defun disable ()
  "Remove ONLY the master-stack mixin from the installed class, live.

The object comes through the switch, and any other mixin composed with it
stays composed whether it was enabled before or after master-stack."
  (let ((policy (p:current-policy)))
    (when (typep policy 'master-stack-mixin)
      (change-class policy (strip-master-stack (class-of policy)))))
  (values))

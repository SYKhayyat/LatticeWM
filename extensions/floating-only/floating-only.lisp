;;;; floating-only/floating-only.lisp --- Where does a new window go?  Nowhere.

(in-package #:floating-only)

;;; ================================================== the mixin, and its class

(defclass floating-only-mixin (p:policy)
  ()
  (:documentation
   "The no-layout policy, as a MIXIN composed over whatever is installed.

Every question placement asks, this mixin answers the same way: nothing
tiles.  It says so through SHOULD-FLOAT-P -- the shipped escape hatch a
declarative :float rule uses for one application at a time, answered here for
every window unconditionally -- rather than by reimplementing placement,
because ON-WINDOW-OPEN already knows what to do with a floated window (never
enter the tree) and reimplementing THAT would be the mistake the surface
exists to make unnecessary.

It is a mixin rather than a subclass (#156) so that enabling it composes with
master-stack, the lattice, or anything else already installed, and disabling
it removes ONLY this mixin -- in either order."))

(defclass floating-only-policy (floating-only-mixin p:conventional-policy)
  ()
  (:documentation
   "The shipped composition: floating-only over a conventional policy."))

(defmethod p:should-float-p ((policy floating-only-mixin) (window c:window))
  (declare (ignore window))
  ;; Yes.  That is the whole policy.
  t)

;;; =============================================================== plumbing

(defvar *composed-classes* (make-hash-table :test #'equal)
  "Direct-superclass list -> the class composed from it, so enabling twice
finds the same class instead of minting a second and emptying every generic
function's dispatch cache.")

(defun class-for-supers (supers)
  "The class whose direct superclasses are SUPERS, interned under a derived name."
  (let ((supers (remove-duplicates supers :test #'eq :from-end t)))
    (cond
      ((null supers) (find-class 'p:conventional-policy))
      ((null (rest supers)) (first supers))
      (t
       (or (gethash supers *composed-classes*)
           (setf (gethash supers *composed-classes*)
                 (if (equal (mapcar #'class-name supers)
                            (list 'floating-only-mixin
                                  'latticewm/policy:conventional-policy))
                     (find-class 'floating-only-policy)
                     (closer-mop:ensure-class
                      (intern (format nil "FLOATING-ONLY-OVER-~{~a~^-~}"
                                      (mapcar (lambda (class)
                                                (or (class-name class) 'anonymous))
                                              supers))
                              '#:floating-only)
                      :direct-superclasses supers))))))))

(defun strip-floating-only (class)
  "CLASS with FLOATING-ONLY-MIXIN removed, keeping every other mixin in place.

Walks the direct superclasses: the mixin itself is dropped, a superclass that
inherits it through another composition is stripped recursively, and anything
else is kept.  So removing floating-only from master-stack-over-floating-only
leaves master-stack composed over what was underneath, and removing it from
floating-only-over-master-stack leaves master-stack untouched (#156)."
  (if (not (subtypep class 'floating-only-mixin))
      class
      (let ((stripped
              (loop for super in (closer-mop:class-direct-superclasses class)
                    unless (eq super (find-class 'floating-only-mixin))
                      collect (if (subtypep super 'floating-only-mixin)
                                  (strip-floating-only super)
                                  super))))
        ;; A stripped subclass may collapse to a superclass already listed
        ;; (floating-only-policy's direct list is the motivating case).
        (setf stripped (remove-duplicates stripped :test #'eq :from-end t))
        (if (equal stripped (closer-mop:class-direct-superclasses class))
            class
            (class-for-supers stripped)))))

(defun enabled-p ()
  "True while the current policy carries the floating-only mixin."
  (typep (p:current-policy) 'floating-only-mixin))

(defun enable ()
  "Compose floating-only over whatever policy is installed.

CHANGE-CLASS rather than replacing *POLICY*, so anything the previous instance
was carrying -- a master-stack mixin, the lattice, a user's state -- stays
carried.  Enabling twice is a no-op, not an accumulation."
  (let ((policy (p:current-policy)))
    (unless (typep policy 'floating-only-mixin)
      (change-class policy
                    (class-for-supers (list (find-class 'floating-only-mixin)
                                            (class-of policy))))))
  t)

(defun disable ()
  "Remove ONLY the floating-only mixin, whatever else is composed with it.

Idempotent, and order-independent: disabling floating-only after master-stack
keeps master-stack, and disabling it first also leaves master-stack intact."
  (let ((policy (p:current-policy)))
    (when (typep policy 'floating-only-mixin)
      (change-class policy (strip-floating-only (class-of policy)))))
  t)

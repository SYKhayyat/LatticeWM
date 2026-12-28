;;;; declared-sessions/declared-sessions.lisp --- What should be open, said out loud.

(in-package #:declared-sessions)

(defvar *pending-arrivals* '()
  "Windows this module is waiting for, as (APP-ID . PATH) pairs, most
recently declared first.  Each answers placement through :WINDOW-RULE with
a :PATH override -- the pane was built before the window existed, and this
is how the window finds it.")

;;; ============================================================ lifecycle

(defvar *enabled* nil
  "True while the declared-sessions module is enabled.

Loading only defines functions and commands; the :WINDOW-RULE and :WINDOW-OPENED
hooks are installed by ENABLE and removed by DISABLE, and LOAD-SESSION refuses
while the module is off, so loading is invisible until enabled.")

(defun enabled-p ()
  "True while the declared-sessions module is enabled."
  *enabled*)

(defun enable ()
  "Turn declared sessions on: install the two hooks arrivals need.  Idempotent."
  (unless *enabled*
    (setf *enabled* t)
    (p:add-hook :window-rule 'rule-hook-bridge)
    (p:add-hook :window-opened 'fill-arrived-window))
  t)

(defun disable ()
  "Turn declared sessions off: remove both hooks and forget pending arrivals."
  (when *enabled*
    (setf *enabled* nil
          *pending-arrivals* '())
    (p:remove-hook :window-rule 'rule-hook-bridge)
    (p:remove-hook :window-opened 'fill-arrived-window))
  t)

;;; ================================================================ state

(defvar *sessions-directories* nil
  "Where session manifests live, or NIL for <data directory>/sessions/.
Bound by tests; the default is computed from the data directories.")

(defun pending-arrivals ()
  "What the module is still waiting for."
  (copy-list *pending-arrivals*))

;;; ============================================================= manifests

(defun sessions-directory ()
  "The directory manifests are read from: the override, or sessions/ under
the first data directory that has one."
  (or *sessions-directories* (r:data-subdirectory "sessions")))

(defun session-file (name)
  "The file session NAME is declared in, or NIL if it is unsafe or nowhere."
  (r:data-file (sessions-directory) name))

(defun all-session-names ()
  "Every declared session name, sorted."
  (let ((dir (sessions-directory)))
    (when dir
      (sort (mapcar #'pathname-name
                    (directory (merge-pathnames "*.lisp" dir)))
            #'string<))))

;;; ============================================================ interpreter

(defun ensure-workspace (number)
  "The node at workspace NUMBER (counting from one), growing the workspace
list to reach it exactly as the WORKSPACE command does."
  (let ((stack (c:world-workspaces r:*world*))
        (index (1- (max 1 number))))
    (loop while (<= (c:container-count stack) index)
          do (let ((next (c:container-count stack)))
               (c:insert-child stack next
                               (or (p:make-workspace (p:current-policy)
                                                     r:*world* next)
                                   (c:make-leaf)))))
    (c:child-at stack index)))

(defun guess-app-id (command)
  "The application id a command's window will probably announce: the first
word.  A guess, because app-ids are the application's own admission --
override per app with (:as \"real-id\") where they differ."
  (first (uiop:split-string (string-trim " " command))))

(defun workspace-form-p (form)
  "Is FORM a workspace declaration?"
  (and (consp form)
       (symbolp (first form))
       (string= (symbol-name (first form)) "WORKSPACE")))

;;; ===================================================== any kind, one DSL
;;;
;;; A manifest child may be :SPLIT, :APP -- or ANY serialized node form the
;;; image understands: (:LEAF ...), (:STACK ...), the lattice's
;;; (:LATTICE/GRID :CELLS ((0 0 ...) ...) ...), a kind from an extension not
;;; loaded yet.  The core's deserializer already knows every kind and degrades
;;; gracefully for the ones it does not; this module's job is only to keep its
;;; own two pieces of sugar working ANYWHERE inside such a form, which is what
;;; the placeholder walk below does.

(defvar *placeholder-prefix* "␟app:"
  "Marks leaves that stand in for a declared :APP while the structure is
being built.  Chosen to be something no human label would start with.")

(defun tagged-p (form name)
  "Is FORM a serialized node tagged NAME (case-insensitive)?"
  (and (consp form)
       (symbolp (first form))
       (string= (symbol-name (first form)) name)))

(defun lattice-cell-triple-p (entry)
  "Is ENTRY a lattice grid cell written as an (X Y CHILD) triple?"
  (and (consp entry)
       (= 3 (length entry))
       (realp (first entry))
       (realp (second entry))))

(defun serialized-child-p (form)
  "Is FORM a serialized child form (a keyword-tagged node or :APP sugar)?"
  (and (consp form) (keywordp (first form))))

(defun child-form-list-p (value)
  "Is VALUE a list of serialized child forms?"
  (and (consp value) (every #'serialized-child-p value)))

(defun substitute-apps (form path)
  "Replace every (:APP ...) anywhere inside serialized FORM with an empty
leaf, registering each arrival at the PATH it will occupy.

Walks every child-bearing shape the shipped kinds serialize: :CHILDREN
(split, stack and the core's generic fallback), :COLUMNS (the
scrolling-columns strip) and :CELLS both as a lattice grid's (X Y CHILD)
triples -- addressed by the cell cons, which is what the grid's hash table
is keyed by -- and as the grid extension's plain list of child forms,
addressed by position.  Anything else passes through untouched -- kinds
this module has never heard of keep their own internals their own."
  (labels ((walk-children (children at)
             (let ((out '()) (i 0))
               (dolist (child children (nreverse out))
                 (push (substitute-apps child (append at (list i))) out)
                 (incf i))))
           (walk-cells (cells at)
             (let ((out '()) (i 0))
               (dolist (entry cells (nreverse out))
                 (if (lattice-cell-triple-p entry)
                     (destructuring-bind (x y child) entry
                       (push (list x y
                                   (substitute-apps
                                    child (append at (list (cons x y)))))
                             out))
                     (progn
                       (push (substitute-apps entry (append at (list i))) out)
                       (incf i)))))))
    (cond
      ((atom form) form)
      ((tagged-p form "APP")
       (destructuring-bind (command &key ((:as declared-id)))
           (rest form)
         (let ((id (or declared-id (guess-app-id command))))
           (push (cons id (copy-list path)) *pending-arrivals*)
           (r:logmsg :info "session: waiting for ~a at ~s" id path)))
       `(:leaf))
      ((tagged-p form "SPLIT")
       (destructuring-bind (axis . children) (rest form)
         `(:split ,axis
                  ,@(walk-children children path))))
      (t
       ;; A serialized form of some real kind: rebuild its plist, walking
       ;; every place a child can hide.
       (let ((new-plist
              (loop for (key value) on (rest form) by #'cddr
                    append (list key
                                 (cond
                                   ((eq key :cells) (walk-cells value path))
                                   ((and (member key '(:children :columns))
                                         (child-form-list-p value))
                                    (walk-children value path))
                                   (t value))))))
         `(,(first form) ,@new-plist))))))

(defun build-node (spec &optional (path '(0)))
  "Turn a manifest form into tree structure, registering arrivals.

:SPLIT and :APP are this module's sugar.  Any OTHER keyword-tagged form is
passed verbatim to the core's DESERIALIZE-NODE -- which knows every node
kind this image has (leaf, split, stack, the lattice's grids with their
cells, viewport and column widths, kinds from extensions) and degrades
gracefully for kinds it does not.  Declarative Lisp reaches as far as the
container protocol does, because they are the same mechanism."
  (case (first spec)
    (:split
     (destructuring-bind (axis . children) (rest spec)
       (c:make-split axis
                     (loop for child in children
                           for i from 0
                           collect (build-node
                                    child (append path (list i))))
                     nil)))
    (:app
     (destructuring-bind (command &key ((:as declared-id))) (rest spec)
       (let ((leaf (c:make-leaf))
             (id (or declared-id (guess-app-id command))))
         (push (cons id (copy-list path)) *pending-arrivals*)
         (r:logmsg :info "session: waiting for ~a at ~s" id path)
         leaf)))
    (t
     ;; Everything else: a serialized form of some real kind.
     (r:deserialize-node (first spec)
                         (rest (substitute-apps spec path))
                         (make-hash-table :test #'equal)))))

(defun leaf-path-of-window (window)
  "The absolute path of the leaf showing WINDOW, or NIL when it has none."
  (let* ((root (and r:*world* (c:world-root r:*world*)))
         (leaf (and root (c:leaf-holding root window))))
    (and leaf (c:node-path-to root leaf))))

(defun synthetic-unplaced-window-p (window)
  "True for a window no compositor announced: no proxy and no disposition.

A hook-only unit test builds one and fires :WINDOW-OPENED by hand.  A real
window that floated or was minimized has a proxy or one of those dispositions,
and has not filled any pane's promise (#333)."
  (and (null (c:window-proxy window))
       (not (c:window-floating-p window))
       (not (c:window-minimized-p window))))

(defun fill-arrived-window (window)
  "Retire the arrival a window has just filled.

Called from :WINDOW-OPENED.  The placement itself already happened -- the
rule answered :PATH while the window was being managed -- so all that is
left is to stop promising the pane to the next window of the same kind.

A window another module's :WINDOW-RULE placed somewhere else has not filled
THIS promise: retiring it here would orphan the pane still waiting for its
own arrival (#327).  Nor has a window that is floating or minimized: it is
out of the tree and filled no pane (#333)."
  (let* ((app-id (c:window-app-id window))
         (entry (assoc app-id *pending-arrivals* :test #'equal))
         (path (and entry (cdr entry)))
         (actual (leaf-path-of-window window)))
    ;; Remove ONE matching arrival per arriving window: two terminals were
    ;; declared, two arrivals exist, each window consumes its own.
    (when (and entry
               (or (equal actual path)
                   ;; A synthetic window that was never placed (a unit test of
                   ;; this hook) has no path to compare; keep the old app-id
                   ;; rule for it only.  A placed window consumes this promise
                   ;; only if it landed at it.
                   (and (null actual) (synthetic-unplaced-window-p window))))
      (setf *pending-arrivals* (remove entry *pending-arrivals*)))))

(defun rule-hook-bridge (window)
  "Answer :WINDOW-RULE with the path of the pane waiting for this window."
  (let ((path (cdr (assoc (c:window-app-id window)
                          *pending-arrivals* :test #'equal))))
    (when path
      (list :path (copy-list path)))))

;;; ======================================================= the interpreter

(defun interpret-workspace-form (form name)
  "Interpret one (:workspace NUMBER . CHILDREN) declaration."
  (destructuring-bind (number &body children) (rest form)
    (let* ((index (1- (max 1 number)))
           (stack (c:world-workspaces r:*world*))
           ;; The shorthand is exactly (SPLIT :HORIZONTAL child...): the
           ;; keyword and explicit axis, not an unqualified SPLIT symbol --
           ;; manifests read in the KEYWORD package, and a cons of the
           ;; extension's own symbol matched neither BUILD-NODE's case nor
           ;; SPAWN-APPS's.
           (spec (if (= 1 (length children))
                     (first children)
                     (list* :split :horizontal children))))
      ;; Grow the workspace list first, exactly as the WORKSPACE command
      ;; would, so the declaration may name any number.
      (ensure-workspace (max 1 number))
      (when (< index (c:container-count stack))
        (let ((existing (c:child-at stack index)))
          (cond
            ;; Never drop live windows for a declaration.
            ((plusp (length (c:node-windows existing)))
             (r:logmsg :warn "session ~a: workspace ~d is occupied; left alone"
                       name number))
            (t
             ;; Build the skeleton BEFORE spawning, so a fast application
             ;; cannot arrive before its pane.
             (c:remove-child stack index)
             (c:insert-child stack index
                             (build-node spec (list index)))
             (spawn-apps spec))))))))

(defvar *spawn-function* nil
  "How :APP commands are run, or NIL for R:SPAWN.

A function of one argument, the argv list.  NIL means the real thing --
detached, output discarded.  Bound by tests, which must not open actual
windows on the user's desktop just because a manifest says (app \"foot\").")

(defun spawn-apps (spec)
  "Spawn every :APP in SPEC.  The command string splits on spaces, which is
what the manifest promised.

Walks the same child-bearing shapes SUBSTITUTE-APPS does -- split
children, :children and :columns lists, and :cells either as lattice
(x y child) triples or as a plain list of child forms -- so an :app that
got a pane inside a serialized container is actually launched."
  (when (consp spec)
    (cond
      ((tagged-p spec "APP")
       (let ((argv (uiop:split-string (string-trim " " (second spec)))))
         (if *spawn-function*
             (funcall *spawn-function* argv)
             (apply #'r:spawn argv))))
      ((tagged-p spec "SPLIT")
       (mapc #'spawn-apps (cddr spec)))
      (t
       (loop for (key value) on (rest spec) by #'cddr
             do (cond
                  ((eq key :cells)
                   (dolist (entry value)
                     (if (lattice-cell-triple-p entry)
                         (spawn-apps (third entry))
                         (spawn-apps entry))))
                  ((and (member key '(:children :columns))
                        (child-form-list-p value))
                   (dolist (child value) (spawn-apps child)))))))))

(defun read-manifest (file)
  "Read every form from FILE, or NIL if it cannot be read."
  (r:read-data-forms file))

(defun load-session (name)
  "Build the arrangement declared in session NAME.

Workspaces are grown and their contents replaced with the declared skeleton;
applications are spawned; windows that arrive are placed by their pending
:path rules.  A workspace that already holds windows is left alone -- the
declaration describes what SHOULD be open, not permission to drop what IS.
Returns the session name, or NIL if there is no such file or it cannot be
read."
  (unless *enabled*
    (r:notify "declared-sessions is not enabled")
    (return-from load-session nil))
  (let ((file (session-file name)))
    (cond
      ((null file) nil)
      ((not (probe-file file))
       (r:notify "no session named ~a" name)
       nil)
      (t
       ;; LET*, not LET: VALID's initializer reads FORMS, and a plain LET
       ;; evaluates every initializer outside the scope of its own
       ;; bindings -- which is exactly how this function once compiled with
       ;; FORMS unbound on every path.
       (let* ((forms (read-manifest file))
              ;; Every top-level form must be a workspace declaration.
              ;; READ cannot be trusted to reject a truncated manifest --
              ;; with errors suppressed, an unclosed parenthesis is
              ;; silently closed at end of file -- so validity is checked
              ;; here, structurally, against what the interpreter
              ;; understands.
              (valid (and forms
                          (every #'workspace-form-p forms))))
         (unless valid
           (r:notify "~a is not readable as a session" name)
           (return-from load-session nil))
         ;; Hooks were installed by ENABLE; each is a no-op while nothing is
         ;; pending, and arrivals may appear seconds from now.
         (dolist (form forms)
           (interpret-workspace-form form name))
         (r:mark-dirty)
         name)))))

(p:define-argument-type :session-name "session: "
  :documentation "A declared session, with completion over the manifests."
  :candidates (all-session-names))

(r:defcommand (load-session-command "load-session") (name)
  "Build the arrangement declared in session NAME."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :session-name)
  (load-session name))

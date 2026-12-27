;;;; tests/test-shortcuts.lisp --- The keyboard, both directions (#11).
;;;;
;;;; #11 asks for shortcuts that work while an application has the keyboard.
;;;; They always did -- a key registered with river goes to the window manager
;;;; and not to the focused client, which is what `global' means there -- so
;;;; what is tested here is the claim that makes that true (only the keys the
;;;; policy names are registered) and the half that was missing: handing the
;;;; keyboard back, with one way back registered.

(in-package #:latticewm/tests)
(in-suite shortcuts)

(defmacro with-the-keys-restored (&body body)
  "Run BODY and put the keyboard state back afterwards.
The suspension flag is process state, so a suite that leaves it set makes every
later suite's key test a lie."
  `(unwind-protect
        (progn (p:take-keys-back) ,@body)
     (p:take-keys-back)))

(defclass fake-xkb-binding ()
  ((hooks :initform nil :accessor fake-xkb-binding-hooks)
   (data :initarg :data :reader fake-xkb-binding-data)))

(defmethod wl:wl-proxy-hooks ((binding fake-xkb-binding))
  (fake-xkb-binding-hooks binding))

(defmethod (setf wl:wl-proxy-hooks) (hooks (binding fake-xkb-binding))
  (setf (fake-xkb-binding-hooks binding) hooks))

(defmacro with-a-keymap (&body body)
  "Run BODY over a keymap that exists.

The shipped keymap is installed by START, not by the tests, so a test that
merely reads P:*KEYMAP* would be asserting about an empty table.  This installs
the shipped map -- dozens of chords -- and names the way back."
  `(let ((p:*keymap* (p:make-keymap)))
     (p:install-default-keymap p:*keymap*)
     (p:define-key p:*keymap* (suspension-chord) '("resume-keys"))
     ,@body))

(defun suspension-chord ()
  "The chord the window manager keeps for itself while suspended, as a spec."
  (p:key-to-string (p:way-back-key)))

(test the-way-back-is-a-chord-and-not-a-bare-key
  "A bare Escape would be a way back that also stops you pressing Escape in the
application you handed the keyboard to."
  (let ((spec (suspension-chord)))
    (is-true (search "escape" spec :test #'char-equal) "named for what it is")
    (is-true (search "Super" spec) "and a modifier, which is the whole point")))

(test suspending-leaves-exactly-one-key-registered
  "This is the mechanism: `stop taking keys' has to mean river is told about
none of them.  Ignoring a press would not do -- river hands a registered key to
the window manager and never to the window."
  (with-the-keys-restored
    (with-a-keymap
      (let ((before (p:bindable-keys)))
        (is (> (length before) 20) "the keymap registers its chords, as it always did")
        (p:give-keys-away)
        (is-true (p:keys-suspended-p))
        (let ((after (p:bindable-keys)))
          (is (= 1 (length after)) "one key left: the way back")
          (is (equal (p:way-back-key) (caar after))
              "and it is the one the report names"))
        (p:take-keys-back)
        (is (not (p:keys-suspended-p)))
        (is (equal before (p:bindable-keys))
            "and resuming is the same set coming back, key for key")))))

(test a-suspended-window-manager-does-not-act-on-a-chord
  "The compositor-side disabling is not instant, so the handler refuses too: a
command that ran while the user had been promised the application has the
keyboard is a surprise that loses work."
  (with-the-keys-restored
    (with-a-keymap
      (p:give-keys-away)
      (is (null (r::handle-key (p:kbd "Super+Return")))
          "a chord that is bound does nothing while suspended")
      (is (null (r::handle-key (p:kbd "Super+Shift+Left")))))))

(test the-way-back-still-works-while-suspended
  (with-the-keys-restored
    (with-a-keymap
      (p:give-keys-away)
      (is-true (r::handle-key (p:way-back-key))
               "it is handled, and handling it resumes")
      (is (not (p:keys-suspended-p))))))

(test the-report-lists-what-the-window-manager-takes
  (with-the-keys-restored
    (with-a-keymap
      (let ((rows (r:shortcut-rows)))
        (is (< 20 (length rows)))
        (is-true (every (lambda (row) (stringp (car row))) rows))
        (is-true (every (lambda (row) (stringp (cdr row))) rows)
                 "and every row says what the key does")
        (is-true (some (lambda (row) (plusp (length (cdr row)))) rows)
                 "at least one of them has a description, not an empty cell")))))

(test a-shortcut-row-says-what-the-key-does-not-just-its-name
  (with-a-keymap
    (is-true (plusp (length (r:shortcut-summary "focus"))))
    (is (string= "a chord prefix (more keys follow)"
                 (r:shortcut-summary (p:make-keymap)))
        "a prefix is named as a prefix, because pressing it alone does nothing")))

(test the-report-is-a-page-and-says-so-when-suspended
  (with-the-keys-restored
    (with-a-keymap
      (r:global-shortcuts)
      (is (string= "global shortcuts" (car p:*help-visible*)))
      (is (< 1 (length (cdr p:*help-visible*))))
      (p:give-keys-away)
      (r:global-shortcuts)
      (is (string= "global shortcuts (suspended)" (car p:*help-visible*)))
      (setf p:*help-visible* nil))))

(test suspending-twice-says-where-the-way-back-is-instead-of-doing-nothing
  (with-the-keys-restored
    (p:give-keys-away)
    (let ((message (r:suspend-keys)))
      (is-true (search "already suspended" message))
      (is-true (search (suspension-chord) message)))))

(test the-three-commands-exist
  (dolist (name '("global-shortcuts" "suspend-keys" "resume-keys"
                  "keys-suspended"))
    (is-true (p:find-command name) name)))

(test starting-suspended-is-an-option-and-not-only-a-command
  "The declarative half.  A kiosk or a games console wants the keyboard given
away from the first second, and there is no key to press for that."
  (let ((row (find :start-suspended (p:all-options)
                   :key (lambda (row) (first row)))))
    (is-true row "the option is in the table a config file writes to")
    (is (null (third row)) "and off by default")))
(test changing-the-modifier-moves-the-generated-defaults
  "Issue #252: the default bindings are generated from *MODIFIER*, so setting
it in init.lisp (or live, before a reload) and regenerating must put them on
the new modifier and leave none behind on the old one."
  (let ((p:*modifier* :super)
        (keymap (p:make-keymap :name "modifier-move"))
        (p::*warn-on-rebinding* nil))
    (p:install-default-keymap keymap)
    (is (equal '("terminal") (p:lookup-key keymap (p:kbd "Super+Return")))
        "the shipped default is on Super")
    (let ((p:*modifier* :alt))
      (p:install-default-keymap keymap)
      (is (equal '("terminal") (p:lookup-key keymap (p:kbd "Alt+Return")))
          "a config-file modifier moves the default keymap")
      (is (equal '("split" :horizontal)
                 (p:lookup-key keymap (p:kbd "Alt+d")))
          "and the whole generated map with it")
      (is (null (p:lookup-key keymap (p:kbd "Super+Return")))
          "nothing is left behind on the old modifier")
      (is (null (p:lookup-key keymap (p:kbd "Super+d")))
          "including the rest of the old grid"))))

(test user-bindings-still-win-when-the-modifier-changes
  "The generated defaults never take a key the user bound themselves, and a
reinstall for a new *MODIFIER* does not delete the user's own bindings."
  (let ((p:*modifier* :super)
        (keymap (p:make-keymap :name "modifier-user"))
        (p::*warn-on-rebinding* nil))
    (p:install-default-keymap keymap)
    (p:define-key keymap "Super+q" '("my-close"))
    (p:define-key keymap "Alt+s" '("my-split"))
    (let ((p:*modifier* :alt))
      (p:install-default-keymap keymap)
      (is (equal '("my-close") (p:lookup-key keymap (p:kbd "Super+q")))
          "the user's own binding on the old modifier is kept, not swept away")
      (is (equal '("my-split") (p:lookup-key keymap (p:kbd "Alt+s")))
          "the user's own binding on the new modifier beats the default")
      (is (equal '("terminal") (p:lookup-key keymap (p:kbd "Alt+Return")))
          "and the unclaimed defaults still move"))))

(test a-shortcut-row-is-one-line-even-when-the-docstring-is-long
  "A full docstring in a table row is a wall, not a listing: the first line
of the command's documentation is what the report shows."
  (let ((command (p:find-command "focus")))
    (is-true command)
    (let ((line (r:shortcut-first-line command)))
      (is (stringp line))
      (is (plusp (length line)))
      (is (not (search (string #\Newline) line))
          "the first line, not the first paragraph")))
  (is (string= "" (r:shortcut-first-line nil))
      "a command that was never found has no line rather than signalling"))

(test leaving-a-submap-cancels-the-eaten-key-request
  "Issue #303: an ensure_next_key_eaten request must be cancelled when the
pending keymap goes away without a key press, or the next ordinary keystroke
is eaten by the compositor."
  (let* ((server (make-instance 'r::server :display nil))
         (seat (make-instance 'r::seat :proxy nil))
         (ensured 0)
         (cancelled 0)
         (saved '()))
    (setf (r::server-seats server) (list seat)
          (r::server-default-seat server) seat
          (r::seat-bindings-seat seat) :fake-bindings-seat
          (r::server-bindings server) :fake-bindings)
    (setf p:*log-level* nil
          p:*policy* (policy)
          p:*help-visible* nil
          r::*prompt* nil
          p:*pending-keymap* (p:make-keymap :name "chord"))
    (labels ((stub (name replacement)
               (push (cons name (symbol-function name)) saved)
               (setf (symbol-function name) replacement)))
      (unwind-protect
           (progn
             (stub 'w:bindings-get-xkb-binding
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     nil))
             (stub 'w:bindings-seat-ensure-next-key-eaten
                   (lambda (bindings-seat)
                     (declare (ignore bindings-seat))
                     (incf ensured)
                     nil))
             (stub 'w:bindings-seat-cancel-ensure-next-key-eaten
                   (lambda (bindings-seat)
                     (declare (ignore bindings-seat))
                     (incf cancelled)
                     nil))
             (let ((r:*server* server)
                   (r:*world* (c:make-world)))
               (r::arm-capture)
               (is (plusp ensured) "the pending submap asked for its next key")
               (setf p:*pending-keymap* nil)
               (r::arm-capture)
               (is (= 1 cancelled)
                   "and leaving the submap without a key cancelled the request")
               (r::arm-capture)
               (is (= 1 cancelled)
                   "the cancel is sent once, not on every later sequence")))
        (dolist (pair saved)
          (setf (symbol-function (car pair)) (cdr pair)))))))

(test the-help-chord-is-shift-slash-as-river-delivers-it
  "Issue #304: river delivers Shift+slash as the unshifted keysym `slash' with
Shift still in the modifier set, so that is the binding the shipped keymap must
register, not the shifted keysym `question'."
  (with-a-keymap
    (let ((p:*pending-keymap* nil)
          (p:*help-visible* nil)
          (r::*prompt* nil))
      (is-true (typep (p:lookup-key p:*keymap* (p:kbd "super+shift+slash"))
                      'p:keymap)
               "Shift+Super+slash is the help submap")
      (is-true (r::handle-key (cons #x2f '(:shift :mod4)))
               "and pressing it opens the submap")
      (is-true (typep p:*pending-keymap* 'p:keymap)
               "the help submap is now pending"))))

(test resuming-keys-re-enables-the-bindings-suspending-disabled
  "Issue #306: suspend-keys disables the ordinary bindings and enables only
the way back; resume-keys must enable the surviving objects again, not only
the ones it creates."
  (with-the-keys-restored
    (let* ((server (make-instance 'r::server :display nil))
           (seat (make-instance 'r::seat :proxy nil))
           (bindings-table (make-hash-table :test #'equal))
           (enabled (make-hash-table :test #'eq))
           (saved '()))
      (setf (r::server-seats server) (list seat)
            (r::server-default-seat server) seat
            (r::server-bindings server) :fake-bindings)
      (setf p:*log-level* nil
            p:*policy* (policy)
            p:*keymap* (p:make-keymap)
            p:*pending-keymap* nil)
      (labels ((stub (name replacement)
                 (push (cons name (symbol-function name)) saved)
                 (setf (symbol-function name) replacement)))
        (unwind-protect
             (progn
               (stub 'w:bindings-get-xkb-binding
                     (lambda (bindings proxy keysym modifiers)
                       (declare (ignore bindings proxy))
                       (let ((key (cons keysym modifiers)))
                         (or (gethash key bindings-table)
                             (setf (gethash key bindings-table)
                                   (make-instance 'fake-xkb-binding
                                                  :data (list keysym modifiers)))))))
               (stub 'w:binding-enable
                     (lambda (binding)
                       (setf (gethash binding enabled) t)))
               (stub 'w:binding-disable
                     (lambda (binding)
                       (setf (gethash binding enabled) nil)))
               (let ((r:*server* server))
                 (p:install-default-keymap p:*keymap*)
                 (r::register-bindings seat)
                 (is (> (hash-table-count bindings-table) 20)
                     "the shipped map registered its chords")
                 (p:give-keys-away)
                 (r::register-bindings seat)
                 (let ((way-back (gethash (p:way-back-key) bindings-table)))
                   (is-true way-back)
                   (is-true (gethash way-back enabled)
                            "the way back is enabled while suspended"))
                 (p:take-keys-back)
                 (r::register-bindings seat)
                 (dolist (entry (p:bindable-keys))
                   (let ((binding (gethash (car entry) bindings-table)))
                     (is-true binding)
                     (is-true (gethash binding enabled)
                              "~a is enabled again after resuming"
                              (p:key-to-string (car entry)))))))
          (dolist (pair saved)
            (setf (symbol-function (car pair)) (cdr pair))))))))

(test a-second-seat-gets-its-own-armed-capture-bindings
  "Issue #307: a prompt or submap must read keys from every seat, so arm-capture
has to create and enable capture bindings on each seat and ask each seat's
bindings object for the eaten key."
  (let* ((server (make-instance 'r::server :display nil))
         (first (make-instance 'r::seat :proxy :proxy-1))
         (second (make-instance 'r::seat :proxy :proxy-2))
         (enabled (make-hash-table :test #'eq))
         (ensured '())
         (saved '()))
    (setf (r::server-seats server) (list first second)
          (r::server-default-seat server) first
          (r::seat-bindings-seat first) :bindings-1
          (r::seat-bindings-seat second) :bindings-2
          (r::server-bindings server) :fake-bindings)
    (setf p:*log-level* nil
          p:*policy* (policy)
          p:*help-visible* nil
          r::*prompt* nil
          p:*pending-keymap* (p:make-keymap :name "chord"))
    (labels ((stub (name replacement)
               (push (cons name (symbol-function name)) saved)
               (setf (symbol-function name) replacement)))
      (unwind-protect
           (progn
             (stub 'w:bindings-get-xkb-binding
                   (lambda (bindings proxy keysym modifiers)
                     (declare (ignore bindings))
                     (make-instance 'fake-xkb-binding
                                    :data (list proxy keysym modifiers))))
             (stub 'w:binding-enable
                   (lambda (binding)
                     (setf (gethash binding enabled) t)))
             (stub 'w:binding-disable
                   (lambda (binding)
                     (setf (gethash binding enabled) nil)))
             (stub 'w:bindings-seat-ensure-next-key-eaten
                   (lambda (bindings-seat)
                     (push bindings-seat ensured)
                     nil))
             (stub 'w:bindings-seat-cancel-ensure-next-key-eaten
                   (lambda (bindings-seat)
                     (declare (ignore bindings-seat))
                     nil))
             (let ((r:*server* server)
                   (r:*world* (c:make-world)))
               (r::arm-capture)
               (let ((second-bindings (c:prop second :capture-bindings)))
                 (is-true second-bindings
                          "the second seat has capture bindings at all")
                 (is-true (c:prop second :capture-armed)
                          "and they are armed for the prompt or submap")
                 (is-true (every (lambda (entry) (gethash (cdr entry) enabled))
                                 second-bindings)
                          "and every one of them was enabled"))
               (is-true (member :bindings-2 ensured :test #'equal)
                        "the eaten-key request went to the second seat too")))
        (dolist (pair saved)
          (setf (symbol-function (car pair)) (cdr pair)))))))

(test the-advertised-way-back-resumes-with-the-shipped-keymap
  "Issue #309: suspend-keys says Super+Escape resumes the keys, but the shipped
keymap binds no such chord; pressing the way-back key while suspended must run
resume-keys itself rather than look for a binding that is not there."
  (with-the-keys-restored
    (let ((p:*keymap* (p:make-keymap))
          (p:*pending-keymap* nil)
          (p:*help-visible* nil)
          (r::*prompt* nil)
          (p:*echo-message* nil))
      (p:install-default-keymap p:*keymap*)
      (is (null (p:lookup-key p:*keymap* (p:way-back-key)))
          "the shipped map has no binding for the way-back chord")
      (p:give-keys-away)
      (is-true (r::handle-key (p:way-back-key))
               "pressing the advertised chord is handled")
      (is-false (p:keys-suspended-p)
                "and it takes the keyboard back"))))

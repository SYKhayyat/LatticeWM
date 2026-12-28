;;;; command-journal/command-journal.lisp --- Storage discipline over one door.

(in-package #:command-journal)

;;; ================================================================ state

(defvar *enabled* nil "True while the recording wrapper is installed.")

(defvar *recording* nil "True while a journal is being written.")

(defvar *journal* '()
  "The entries so far, most recent LAST, as (COMMAND-NAME . ARGUMENTS).")

(defvar *excluded-commands* '("start-journal" "stop-journal" "clear-journal"
                              "replay-journal" "load-journal"
                              "save-journal-as")
  "The journal's own verbs, which a recording looks straight through.

Replaying a recording is not part of what the recording did.  What used to be
here as well -- UNDO, REDO, REPEAT, RUN-COMMAND-BY-NAME and the lattice's zoom
and pan verbs -- is P:*VIEW-COMMANDS* now (#5), because that distinction is a
fact about the *program* rather than about this extension: a recorder is not the
only thing that wants to know which commands change what you are looking at
rather than what is there.  This list keeps the verbs that are about recording
itself, which nothing outside this file can know about.")

(defvar *journals-directory* nil
  "Where saved journals are written, or NIL for <data directory>/journals/.
Bound by tests; left alone by everybody else.")

(defun enabled-p () "True when the recording wrapper is installed." *enabled*)

(defun require-enabled (what)
  "Say so and answer NIL when the module is off."
  (cond ((not *enabled*)
         (r:notify "~a is not enabled" what)
         nil)
        (t t)))

(defun journal-entry-count ()
  "How many commands the journal holds."
  (length *journal*))

;;; ============================================================ the wrapper

(defun record-command (command arguments thunk)
  "Append the command to the journal, then run the rest of the chain.

Recording happens BEFORE the thunk, not after: a command that errors or is
vetoed still happened as an INTENT, and the journal is a record of what you
asked for -- but see *EXCLUDED-COMMANDS*, which is where the verbs that
must never be journaled are named once rather than special-cased here."
  (when (and *recording*
             (not (member (p:command-name command) *excluded-commands*
                          :test #'string=))
             ;; A LOOK, NOT A MOVE (#5).  Shared with anything else that needs
             ;; the distinction, and extended through an option rather than by
             ;; editing this file.
             (not (p:view-command-p (p:command-name command))))
    (setf *journal*
          (append *journal* (list (cons (p:command-name command)
                                        (copy-list arguments))))))
  (funcall thunk))

(defun enable ()
  "Install the recorder.  Idempotent by identity."
  (p:add-command-wrapper #'record-command)
  (setf *enabled* t)
  nil)

(defun disable ()
  "Uninstall the recorder.  The journal itself survives; DISABLE is not
permission to lose what was recorded."
  (p:remove-command-wrapper #'record-command)
  (setf *enabled* nil
        ;; A recording session belongs to the enabled lifetime that started
        ;; it; leaving the flag set made START-JOURNAL lie while disabled and
        ;; made a later ENABLE silently resume the old journal (#326).
        *recording* nil)
  nil)

;;; ============================================================== commands

(r:defcommand start-journal ()
  "Begin recording every state-changing command into the journal.

A journal in progress keeps its entries: START twice is one journal with
more in it, not two journals."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (unless (require-enabled "command-journal")
    (return-from start-journal nil))
  (cond (*recording* (r:notify "already recording") nil)
        (t (setf *recording* t) t)))

(r:defcommand stop-journal ()
  "Stop recording.  The entries stay until cleared or saved-and-cleared."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (unless (require-enabled "command-journal")
    (return-from stop-journal nil))
  (cond ((not *recording*) (r:notify "not recording") nil)
        (t (setf *recording* nil) t)))

(r:defcommand clear-journal ()
  "Forget every recorded entry.  Saved journals are files; they stay."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (setf *journal* '())
  nil)

(defun journals-directory ()
  "Where saved journals live, like layouts do: the first data directory
with a journals/ subdirectory we can write."
  (or *journals-directory* (r:data-subdirectory "journals")))

(defun journal-file (name)
  "The file journal NAME is kept in, or NIL if it is unsafe or nowhere."
  (r:data-file (journals-directory) name))

(defun all-journal-names ()
  "Every saved journal name, sorted."
  (let ((dir (journals-directory)))
    (when dir
      (sort (mapcar #'pathname-name
                    (directory (merge-pathnames "*.lisp" dir)))
            #'string<))))

(r:defcommand save-journal-as (name)
  "Write the journal to file NAME, keeping it in memory as well."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :name)
  (let ((file (journal-file name)))
    (cond
      ((not (r:valid-data-name-p name))
       (r:notify "~s is not a safe journal name" name) nil)
      ((null file) (r:notify "nowhere to save journals") nil)
      (t (ensure-directories-exist file)
         ;; Replaced, not truncated: saving over the journal after an hour of
         ;; work must not be able to cost both the old one and the new one.
         (r:call-with-replacement-file
          file
          (lambda (out)
            (let ((*package* (find-package :keyword)))
              (write (list :version 1 :entries *journal*) :stream out))))
         (r:logmsg :info "saved journal ~a (~d entr~:@p)"
                   name (length *journal*))
         name))))

(r:defcommand load-journal (name)
  "Replace the in-memory journal with saved journal NAME's entries."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :journal-name)
  (let ((file (journal-file name)))
    (cond
      ((or (null file) (not (probe-file file)))
       (r:notify "no journal named ~a" name)
       nil)
      (t (let ((form (r:read-data-form file)))
           (cond
             ((and (consp form) (getf form :entries))
              (setf *journal* (copy-list (getf form :entries)))
              name)
             (t (r:notify "~a is not readable as a journal" name)
                nil)))))))

(p:define-argument-type :journal-name "journal: "
  :documentation "A saved journal, with completion over the files."
  :candidates (all-journal-names))

(defun replay-entry (entry)
  "Run one journaled entry through the ordinary command path.

RUN-COMMAND, not the command function directly: wrappers are other
extensions' doors too, and a replay that bypasses them replays something
other than what happened."
  (guarded-run (car entry) (cdr entry)))

(defun guarded-run (name arguments)
  "RUN-COMMAND that reports success instead of stopping the replay.

T means the command was found and returned normally; NIL means it was
unknown or signalled.  The command's own return value cannot be the
success flag: SPAWN returns NIL after it has launched, and so do many
focus and move verbs, so testing the value reported every such entry as
failed.  *DEBUG-ON-ERROR* is bound so the policy's GUARDED boundary lets
an error reach the HANDLER-CASE here instead of logging it and
answering NIL."
  (and (p:find-command name)
       (handler-case
           (let ((p:*debug-on-error* t))
             (apply #'p:run-command name arguments)
             t)
         (error () nil))))

(r:defcommand replay-journal ()
  "Run every journaled command, in order, through the ordinary path.

Into THIS session -- into a fresh one tomorrow after loading the journal it
saved.  An entry that fails is reported and skipped, because a journal is a
list of intentions and the world they meet has moved on."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (let ((total (length *journal*)) (failed 0))
    (dolist (entry *journal*)
      (unless (guarded-run (car entry) (cdr entry))
        (incf failed)))
    (cond
      ((zerop total) (r:notify "journal is empty"))
      ((zerop failed) (r:notify "replayed ~d command~:p" total))
      (t (r:notify "replayed ~d of ~d; ~d failed" (- total failed) total failed)))
    (values total failed)))

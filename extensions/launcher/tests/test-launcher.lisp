;;;; tests/test-launcher.lisp --- Everything you can start must be testable
;;;; with nothing to start.

(defpackage #:launcher/tests
  (:use #:cl #:fiveam)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime)
                    (#:t* #:latticewm/tests)
                    (#:l #:launcher))
  (:export #:run-all))

(in-package #:launcher/tests)

(def-suite launcher :description "The launcher extension.")
(in-suite launcher)

(t*:register-extension-suite "LAUNCHER/TESTS" "LAUNCHER")

(defun run-all ()
  "Run the LAUNCHER suite (called through RUN-ALL's registry walk)."
  (let ((results (run 'launcher)))
    (explain! results)
    (values (results-status results) (length results))))

(defmacro with-launcher (&body body)
  `(let ((l::*enabled* t)
         (l:*actions* '())
         (l:*extra-sources* '())
         (l:*enable-desktop-source* t)
         (l:*enable-path-source* t)
         (l:*desktop-directories* nil)
         (r:*world* (c:make-world))
         (p:*policy* (make-instance 'p:conventional-policy)))
     ,@body))

(defun a-desktop-file (directory name &key (exec "firefox") (terminal nil)
                                         (type "Application") (hidden nil))
  "Write a minimal .desktop file under DIRECTORY and return its path."
  (let ((path (merge-pathnames (format nil "~a.desktop" name)
                               (uiop:ensure-directory-pathname directory))))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (format out "[Desktop Entry]~%Type=~a~%Name=~a~%Exec=~a~%"
              type name exec)
      (when terminal (format out "Terminal=true~%"))
      (when hidden (format out "Hidden=true~%")))
    path))

;;; ============================================================== scoring

(test subsequence-matching-is-fuzzy-and-cased
  "Three letters find a name long before the word is finished: that is what
makes a launcher a launcher instead of a menu."
  (with-launcher
    (is-true (l:fuzzy-score "ffx" "firefox"))
    (is-true (l:fuzzy-score "gtw" "Git-Tab-Widget")
             "word starts join the subsequence")
    (is-true (l:fuzzy-score "FIREF" "firefox") "case does not matter")
    (is-false (l:fuzzy-score "xft" "firefox") "order matters")
    (is-false (l:fuzzy-score "firefoxo" "firefox")
              "a pattern cannot outgrow its string")))

(test word-starts-and-runs-score-higher
  "Ranking is a score, not a length: the match that starts a word beats the
one in the middle of a word, and consecutive letters beat scattered ones."
  (with-launcher
    (is (> (l:fuzzy-score "wget" "wget") (l:fuzzy-score "wget" "awget"))
        "a name that begins with the pattern beats one that buries it")
    (is (> (l:fuzzy-score "fo" "foot") (l:fuzzy-score "fo" "falkon"))
        "consecutive letters beat the same letters scattered")))

(test rank-records-orders-best-first-and-ties-alphabetically
  (let ((records (mapcar (lambda (title) (list :title title))
                         '("firefox" "falkon" "foot" "emacs"))))
    (is (equal '("foot" "falkon" "firefox")
               (mapcar (lambda (r) (getf r :title))
                       (l:rank-records records "fo")))
        "the consecutive match wins; the rest keep their order")
    (let ((again (mapcar (lambda (r) (getf r :title))
                         (l:rank-records records "fo"))))
      (is (equal '("foot" "falkon" "firefox") again)
          "and it is stable: the same keystrokes give the same list"))))

;;; ====================================================== desktop entries

(test desktop-entries-are-read-and-understood
  (with-launcher
    (let* ((dir (t*:fresh-temporary-directory "lp-desktop"))
           (l:*desktop-directories* (list dir)))
      (a-desktop-file dir "firefox" :exec "firefox --new-window")
      (a-desktop-file dir "hidden-thing" :hidden t :exec "weird")
      (a-desktop-file dir "a-link" :type "Link" :exec "weird")
      (a-desktop-file dir "noterm" :terminal t :exec "tmux")
      (let ((records (l:desktop-entry-records)))
        (is (= 2 (length records)) "two offered, two hidden kinds skipped")
        (is-true (find "firefox" records :key (lambda (r) (getf r :title))
                                   :test #'string=))
        (is-true (find "noterm" records :key (lambda (r) (getf r :title))
                                  :test #'string=)
                 "Terminal=true entries come through")
        ;; And how the records spawn.
        (let ((spawned '()))
          (let ((l:*spawn-function* (lambda (argv) (push argv spawned))))
            (funcall (getf (find "firefox" records
                                 :key (lambda (r) (getf r :title))
                                 :test #'string=) :action))
            (is (equal '("firefox" "--new-window") (first spawned))
                "the Exec becomes an argv list, not a string"))))
      ;; %f is stripped, because there is no file to pass.
      (is (equal '("gimp") (l:exec-argv (l:strip-field-codes "gimp %f")))))))

(test exec-argv-quotes-group-and-backslash-escapes
  "The one shell-free way to split a command line."
  (with-launcher
    (is (equal '("foot") (l:exec-argv "foot")))
    (is (equal '("echo" "hello world") (l:exec-argv "echo \"hello world\"")))
    (is (equal '("echo" "a b") (l:exec-argv "echo a\\ b")))
    (is (equal '("weirdurl") (l:exec-argv (l:strip-field-codes "weird%Uurl")))
        "a field code vanishes rather than becoming an argument")))

(test broken-desktop-files-are-skipped-not-fatal
  (with-launcher
    (let* ((dir (t*:fresh-temporary-directory "lp-desktop"))
           (l:*desktop-directories* (list dir))
           (path (merge-pathnames "empty.desktop"
                                  (uiop:ensure-directory-pathname dir))))
      (with-open-file (out path :direction :output) (write-string "" out))
      (is (null (l:parse-desktop-entry path)))
      (is (equal '() (l:desktop-entry-records)) "one bad file, zero broken"))
    (is (null (l:parse-desktop-entry "/nonexistent/file.desktop"))
        "and a missing file answers NIL")))

;;; ================================================================ path

(defun write-a-program (directory name)
  "Create NAME in DIRECTORY, executable."
  (let ((path (merge-pathnames name (uiop:ensure-directory-pathname directory))))
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string "#!/bin/sh" out))
    (sb-posix:chmod (namestring path) #o755)
    path))

(test path-entry-records-finds-executables-not-anything-else
  "A file on the path that is not executable is a file, not a program."
  (with-launcher
    (let* ((dir (t*:fresh-temporary-directory "lp-path"))
           (l:*path-directories* (list dir)))
      (write-a-program dir "runme")
      (with-open-file (out (merge-pathnames "plain" dir) :direction :output)
        (write-string "not a program" out))
      (let ((records (l:path-entry-records)))
        (is (null (find "plain" records :key (lambda (r) (getf r :title))
                                    :test #'string=)))
        (is-true (find "runme" records :key (lambda (r) (getf r :title))
                                   :test #'string=))))))

(test path-records-spawn-by-name
  (with-launcher
    (let* ((dir (t*:fresh-temporary-directory "lp-path"))
           (l:*path-directories* (list dir))
           (spawned '()))
      (write-a-program dir "runme")
      (let ((l:*spawn-function* (lambda (argv) (push argv spawned))))
        (funcall (getf (find "runme" (l:path-entry-records)
                             :key (lambda (r) (getf r :title))
                             :test #'string=) :action))
        (is (equal '("runme") (first spawned)))))))

(test spawn-argv-goes-through-the-command-seam
  "A launcher action launches through RUN-COMMAND, so command wrappers --
projects' directory binding and auto-respawn's recorder -- see it (#330)."
  (with-launcher
    (let ((seen '()))
      (let ((p:*command-wrappers*
             (list (lambda (command arguments thunk)
                     (declare (ignore thunk))
                     (push (list (p:command-name command) arguments) seen)))))
        (l:define-source "probe"
          (lambda ()
            (list (l:a-record "probe" "probe"
                              (lambda () (l:spawn-argv '("foot")))))))
        (is (equal "probe" (l:run-entry (l:entry-by-title "probe"))))
        (is (equal '(("spawn" ("foot"))) seen)
            "the action reached SPAWN through the wrapper chain")))))

(test launcher-captures-the-spawn-directory-for-the-prompt-callback
  "The prompt callback runs after the command returned, so the spawn directory
in force when LAUNCHER opened is captured and bound again for the action
(#330)."
  (with-launcher
    (let ((captured :unset)
          (directory (uiop:ensure-directory-pathname
                      (t*:fresh-temporary-directory "lp-project"))))
      (l:define-action "probe-dir" "record the directory"
        (lambda () (setf captured r:*spawn-directory*)))
      (let ((r:*spawn-directory* directory))
        (is-true (p:run-command "launcher")))
      (is-true r::*prompt* "the launcher prompt is open")
      ;; The command has returned, so the wrapper's binding is gone; the
      ;; callback is delivered later with no project in force.
      (r::end-prompt "probe-dir")
      (is (equal directory captured)
          "the callback restored the directory captured at prompt time"))))

;;; =============================================================== actions

(test actions-are-records-run-through-run-entry
  (with-launcher
    (l:define-action "notes" "Open today's notes" (lambda () :opened))
    (let ((record (l:entry-by-title "notes")))
      (is-true record)
      (is (equal "notes" (l:run-entry record))
          "RUN-ENTRY answers the title it ran"))
    (is-true (l:remove-action "notes"))
    (is-false (l:remove-action "notes") "removing it twice says so")))

(test defining-an-action-twice-replaces-it
  (with-launcher
    (let ((ran nil))
      (l:define-action "notes" "first" (lambda () :first))
      (l:define-action "notes" "second" (lambda () (setf ran :second)))
      (is (= 1 (length (l:actions))) "one action, not two")
      (l:run-entry (l:entry-by-title "notes"))
      (is (eq :second ran) "and the later definition is the one that ran"))))

(test a-failing-action-is-reported-and-the-session-lives
  (with-launcher
    (l:define-action "boom" "Fails on purpose" (lambda () (error "kaboom")))
    (let ((p:*echo-message* nil))
      (is (null (l:run-entry (l:entry-by-title "boom"))) "it reports, returns NIL")
      (is-true (search "kaboom" (car p:*echo-message*))))))

;;; =========================================================== calculator

(test calculate-answers-arithmetic
  (with-launcher
    (is (equal "4" (l:calculate "2+2")))
    (is (equal "7" (l:calculate "1 + 2 * 3")) "precedence")
    (is (equal "9" (l:calculate "(1+2)*3")) "parentheses")
    (is (equal "3" (l:calculate " 6 / 2 ")) "spaces")
    (is (equal "-1" (l:calculate "1-2")))
    (is (equal "8" (l:calculate "2^3")))
    (is (equal "1.5" (l:calculate "3/2")))
    (is (null (l:calculate "1/0")) "division by zero")
    (is (null (l:calculate "firefox")) "a name is not arithmetic")
    (is (null (l:calculate "")))
    (is (null (l:calculate "2+()))")) "unbalanced parentheses")))

(test calculator-records-answer-during-candidate-collection
  (with-launcher
    (let ((record (l:calculator-record "2+2")))
      (is-true record)
      (is (equal "4" (getf record :title))))))

;;; ============================================================== the list

(test candidates-answer-best-first-and-honour-the-limit
  (with-launcher
    (let ((l:*enable-path-source* nil) (l:*enable-desktop-source* t)
          (l:*limit* 10)
          (l:*desktop-directories*
           (list (let ((dir (t*:fresh-temporary-directory "lp-cands")))
                   (a-desktop-file dir "firefox" :exec "firefox")
                   (a-desktop-file dir "foot" :exec "foot")
                   dir))))
      (l:define-action "copy" "Copy" (lambda () :copied))
      (let ((titles (mapcar (lambda (r) (getf r :title))
                            (l:candidates "fo"))))
        (is (equal '("foot" "firefox") titles)
            "candidates are ranked, not listed")))))

;;; ============================================================= the prompt

(test launcher-prompts-and-runs-what-you-pick
  "The one-key door: the prompt opens with candidates that follow the input,
and the callback runs the record the chosen title names."
  (with-launcher
    (let ((ran nil) (r::*prompt* nil) (r::*completions* nil)
          ;; The machine's own programs are not this test's subject and
          ;; would fill the bounded list before the action got a look in.
          (l:*enable-path-source* nil) (l:*enable-desktop-source* nil))
      (l:define-action "note" "a note" (lambda () (setf ran :yes)))
      (l:launcher)
      (is-true r::*prompt* "a prompt is up")
      (is (functionp r::*completions*) "candidates are a function of the input")
      (let ((titles (funcall r::*completions* "2+2")))
        (is-true (find "4" titles :test #'string=)
                 "live candidates: the answer exists once the sum does")
        (is-true (find "note" (funcall r::*completions* "") :test #'string=)
                 "and the actions are there when nothing has been typed"))
      ;; Driving the callback by hand, exactly as Return does.
      (let ((callback r::*prompt-callback*))
        (setf r::*prompt* nil)
        (funcall callback "note"))
      (is (eq :yes ran) "the chosen record ran"))))

(test enable-disable-keeps-sources-and-round-trips
  "Loading launcher is invisible until ENABLE, ENABLE/DISABLE round-trips
idempotently, and DISABLE no longer discards the user's extra sources (#170)."
  (let ((l::*enabled* nil)
        (l:*extra-sources* '())
        (l:*actions* '()))
    (is-false (l:enabled-p))
    (is-false (l:launch "nothing") "disabled: launching refuses")
    (l:define-source "mine" (lambda () '()))
    (l:enable)
    (l:enable)
    (is-true (l:enabled-p))
    (is (= 1 (length l:*extra-sources*)) "the source is there")
    (l:disable)
    (is-false (l:enabled-p))
    (is (= 1 (length l:*extra-sources*))
        "disable keeps the user's extra sources")
    (l:enable)
    (is-true (l:enabled-p) "enabling a second time after disable works")
    (is (= 1 (length l:*extra-sources*)) "and they are still there")
    (l:disable)))

(test disabled-sources-are-disabled-for-entries-and-launch
  "SOURCE-ENABLED-P used to be asked only by CANDIDATES (#262): ENTRIES,
ENTRY-BY-TITLE and LAUNCH still read desktop files and scanned $PATH even when
those sources were bound to NIL, so a switched-off source could supply the
record LAUNCH ran."
  (with-launcher
    (let* ((desktop-dir (t*:fresh-temporary-directory "lp-disabled-desktop"))
           (path-dir (t*:fresh-temporary-directory "lp-disabled-path"))
           (l:*desktop-directories* (list desktop-dir))
           (l:*path-directories* (list path-dir))
           (l:*enable-desktop-source* nil)
           (l:*enable-path-source* nil)
           (spawned '())
           (l:*spawn-function* (lambda (argv) (push argv spawned))))
      (a-desktop-file desktop-dir "firefox" :exec "firefox")
      (write-a-program path-dir "secretprog")
      (l:define-action "notes" "a note" (lambda () :noted))
      (let ((titles (mapcar (lambda (record) (getf record :title))
                            (l:entries))))
        (is-true (find "notes" titles :test #'string=)
                 "an enabled source still contributes")
        (is-false (find "firefox" titles :test #'string=)
                  "a disabled desktop source contributes nothing to ENTRIES")
        (is-false (find "secretprog" titles :test #'string=)
                  "a disabled path source contributes nothing to ENTRIES"))
      (is-false (l:entry-by-title "firefox"))
      (is-false (l:entry-by-title "secretprog"))
      (is-false (l:launch "firefox")
                "LAUNCH does not run a record from a disabled desktop source")
      (is-false (l:launch "secretprog")
                "LAUNCH does not run a record from a disabled path source")
      (is (null spawned) "nothing was spawned from the disabled sources"))))

(test the-launcher-entry-candidates-are-a-list-not-a-function
  "THE REGRESSION TEST FOR the candidate-function arity family in the launcher.

DEFINE-ARGUMENT-TYPE already wraps the candidate form in a thunk, so a
\":candidates (lambda () ...)\" makes the thunk return a function which
COMPLETION-LIST then calls with the input string -- a program-error swallowed
into an empty prompt.  The form must evaluate to the list of titles."
  (with-launcher
    (let ((l:*enable-desktop-source* nil)
          (l:*enable-path-source* nil))
      (l:define-action "note" "a note" (lambda () nil))
      (let ((candidates (funcall (p:argument-type-candidates
                                  (p:argument-type :launcher-entry)))))
        (is (listp candidates))
        (is (not (functionp candidates)))
        (is-true (find "note" candidates :test #'string=)
                 "the action's title is offered: ~s" candidates)))))

;;; =========================================== replaceable scoring generics

(defclass matches-every-title () ()
  (:documentation "A pattern object that FUZZY-SCORE has been taught to answer."))

(defmethod l:fuzzy-score ((pattern matches-every-title) (string string))
  "A replacement score: the shorter the title, the better."
  (- 100 (length string)))

(test fuzzy-score-and-rank-records-are-generic-functions
  "The scoring and ranking are published as generics with docstrings, so a
user replaces them with methods instead of redefining the module's functions."
  (is-true (typep (fdefinition 'l:fuzzy-score) 'generic-function))
  (is-true (typep (fdefinition 'l:rank-records) 'generic-function))
  (is-true (stringp (documentation 'l:fuzzy-score 'function)))
  (is-true (plusp (length (documentation 'l:fuzzy-score 'function))))
  (is-true (stringp (documentation 'l:rank-records 'function)))
  (is-true (plusp (length (documentation 'l:rank-records 'function))))
  (let ((records (mapcar (lambda (title) (list :title title))
                         '("beta" "a" "gamma"))))
    (is (equal '("a" "beta" "gamma")
               (mapcar (lambda (record) (getf record :title))
                       (l:rank-records records (make-instance 'matches-every-title))))
        "a method on FUZZY-SCORE changes the ranking without editing the file")))

;;; ======================================================= the default key

(test the-default-key-is-free-in-the-shipped-keymap
  (let ((keymap (p:make-keymap :name "shipped-for-launcher-test")))
    (p:install-default-keymap keymap)
    (is (null (p:lookup-key keymap (p:kbd l:*key*)))
        "the launcher's default key, ~a, is not already bound by the shipped keymap"
        l:*key*)))

(test enable-binds-a-free-key-and-disable-restores-the-keymap
  (let* ((p:*keymap* (p:make-keymap :name "launcher-key-test"))
         (p:*warn-on-rebinding* nil)
         (l::*enabled* nil)
         (l::*bound-key* nil)
         (l:*actions* '())
         (l:*extra-sources* '())
         (l:*key* "Super+r"))
    (is (null (p:lookup-key p:*keymap* (p:kbd "Super+r"))))
    (l:enable)
    (is-true (l:enabled-p))
    (is (equal '("launcher") (p:lookup-key p:*keymap* (p:kbd "Super+r")))
        "enabling binds the default key to the launcher command")
    (l:disable)
    (is (null (p:lookup-key p:*keymap* (p:kbd "Super+r")))
        "disabling removes the key it bound, leaving the keymap as it was")
    ;; A key the user already owns is not stolen.
    (p:define-key p:*keymap* "Super+r" '("help"))
    (l:enable)
    (is (equal '("help") (p:lookup-key p:*keymap* (p:kbd "Super+r")))
        "an occupied key keeps its meaning")
    (l:disable)
    (is (equal '("help") (p:lookup-key p:*keymap* (p:kbd "Super+r")))
        "and disabling leaves the user's own binding alone")))

(test disable-leaves-a-key-the-user-rebound-after-enable-alone
  "#280: DISABLE only removes the binding ENABLE installed. A key the user
rebound to something else after ENABLE keeps the user's binding."
  (let* ((p:*keymap* (p:make-keymap :name "launcher-rebind-test"))
         (p:*warn-on-rebinding* nil)
         (l::*enabled* nil)
         (l::*bound-key* nil)
         (l:*actions* '())
         (l:*extra-sources* '())
         (l:*key* "Super+r"))
    (l:enable)
    (is (equal '("launcher") (p:lookup-key p:*keymap* (p:kbd "Super+r")))
        "ENABLE bound the key to the launcher")
    (p:define-key p:*keymap* "Super+r" '("help"))
    (l:disable)
    (is (equal '("help") (p:lookup-key p:*keymap* (p:kbd "Super+r")))
        "DISABLE leaves the user's later binding where it was")
    (is (null l::*bound-key*)
        "and forgets the key it no longer owns")
    (l:disable)
    (is (equal '("help") (p:lookup-key p:*keymap* (p:kbd "Super+r")))
        "a second DISABLE still leaves the user's binding alone")))

;;; ============================================================== frecency

(test a-capped-frecency-bonus-is-additive-and-the-doc-says-so
  "#281: the cap is on the number of uses, not on the bonus's size relative
to the match. Twenty remembered uses add 40 points at the default weight and
can outrank an exact match, and the docstring states that real guarantee."
  (let ((l:*frecency* t)
        (l:*frecency-weight* 2)
        (l::*frecency-loaded* t)
        (l::*frecency-table* (list (cons "test:falkon" 100)))
        (records (mapcar (lambda (title) (list :title title :source "test"))
                         '("foot" "falkon"))))
    (let ((falkon (find "falkon" records
                        :key (lambda (record) (getf record :title))
                        :test #'string=)))
      (is (= 40 (l::frecency-bonus falkon))
          "the bonus stops at twenty uses' worth: 20 * 2 = 40 points")
      (is (equal '("falkon" "foot")
                 (mapcar (lambda (record) (getf record :title))
                         (l:rank-records records "fo")))
          "a 40-point additive bonus does outrank the better match"))
    (let ((doc (documentation 'l:*frecency-weight* 'variable)))
      (is-true doc "the option still has a docstring")
      (is (null (search "cannot outrank an exact match" doc))
          "the docstring no longer promises something the bonus cannot keep")
      (is (search "40" doc)
          "it states the real default cap")
      (is (search "add" (string-downcase doc))
          "and that the bonus is added to the fuzzy score"))))

(test frecency-is-off-by-default-and-never-touches-state
  (with-launcher
    (let ((l:*frecency* nil)
          (l:*frecency-file*
            (merge-pathnames "never-written.sexp"
                             (t*:fresh-temporary-directory "lp-frecency"))))
      (let ((ran nil))
        (l:define-action "note" "a note" (lambda () (setf ran :ran)))
        (is (equal "note" (l:run-entry (l:entry-by-title "note")))
            "RUN-ENTRY answers the title it ran")
        (is (eq :ran ran) "and the action itself ran"))
      (is (null (probe-file l:*frecency-file*))
          "with frecency off, running an entry writes no state file")
      (is (= 0 (l:frecency-count (list :title "note" :source "action")))
          "and nothing is remembered"))))

(test frecency-rewards-repeated-use-and-persists-under-xdg-state-home
  (let* ((dir (t*:fresh-temporary-directory "lp-frecency"))
         (home (namestring (uiop:pathname-directory-pathname dir)))
         (old (uiop:getenv "XDG_STATE_HOME")))
    (unwind-protect
         (progn
           (sb-posix:setenv "XDG_STATE_HOME" home 1)
           (with-launcher
             (let ((l:*frecency* t)
                   (l:*frecency-file* nil)
                   (l::*frecency-table* '())
                   (l::*frecency-loaded* nil)
                   (records (mapcar (lambda (title)
                                      (list :title title :source "test"))
                                    '("firefox" "falkon" "foot"))))
               (is (search home (namestring (l:frecency-file)))
                   "the state file is under $XDG_STATE_HOME")
               (is (search "launcher-frecency.sexp"
                           (namestring (l:frecency-file))))
               (is (equal '("foot" "falkon" "firefox")
                          (mapcar (lambda (record) (getf record :title))
                                  (l:rank-records records "fo")))
                   "before use, ranking is the match score alone")
               (let ((firefox (find "firefox" records
                                    :key (lambda (record) (getf record :title))
                                    :test #'string=)))
                 (dotimes (i 4) (l:note-use firefox))
                 (is (= 4 (l:frecency-count firefox)))
                 (is (equal '("firefox" "foot" "falkon")
                            (mapcar (lambda (record) (getf record :title))
                                    (l:rank-records records "fo")))
                     "four remembered uses put firefox first"))
               ;; A fresh image reads the same counts back from disk.
               (setf l::*frecency-table* '() l::*frecency-loaded* nil)
               (is (= 4 (l:frecency-count
                         (list :title "firefox" :source "test"))))
               (is (probe-file (l:frecency-file))))))
      (if old
          (sb-posix:setenv "XDG_STATE_HOME" old 1)
          (sb-posix:unsetenv "XDG_STATE_HOME")))))

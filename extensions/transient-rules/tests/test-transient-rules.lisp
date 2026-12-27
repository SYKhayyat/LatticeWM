;;;; tests/test-transient-rules.lisp --- Once means once.

(defpackage #:transient-rules/tests
  (:use #:cl #:fiveam)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime)
                    (#:t* #:latticewm/tests)
                    (#:tr #:transient-rules))
  (:export #:run-all))

(in-package #:transient-rules/tests)

(def-suite transient-rules :description "One-shot window rules.")
(in-suite transient-rules)

(t*:register-extension-suite "TRANSIENT-RULES/TESTS" "TRANSIENT-RULES")

(defun run-all ()
  "Run the TRANSIENT-RULES suite (called through RUN-ALL's registry walk)."
  (let ((results (run 'transient-rules)))
    (explain! results)
    (values (results-status results) (length results))))

(defmacro with-queue (&body body)
  `(let ((tr::*queue* '())
         (tr::*enabled* t)
         (r:*world* (c:make-world))
         (p:*policy* (make-instance 'p:conventional-policy)))
     ,@body))

;;; ================================================================ tests

(test the-rule-fires-exactly-once
  "The whole feature: first matching window gets the overrides, second is an
ordinary window, queue is empty.  The entry is consumed by the consult that
placement itself makes, so the test opens the window rather than asking
WINDOW-RULE-FOR first -- asking first would BE the consumption."
  (with-queue
    (tr:add-rule "installer" :float t)
    (let ((first (make-instance 'c:window :app-id "installer")))
      (p:on-window-open p:*policy* r:*world* first)
      (is-true (c:window-floating-p first))
      (is (= 0 (length tr::*queue*)) "consumed by the first placement"))
    (let ((second (make-instance 'c:window :app-id "installer")))
      (is-false (p:window-rule-for p:*policy* second)
                "the entry was consumed")
      (p:on-window-open p:*policy* r:*world* second)
      (is-false (c:window-floating-p second)
                "and the second window tiles like anything else"))))

(test non-matching-windows-leave-the-queue-alone
  "An entry waits for ITS window; other windows pass through and the rule
stays armed."
  (with-queue
    (tr:add-rule "installer" :float t)
    (let ((other (make-instance 'c:window :app-id "firefox")))
      (is-false (p:window-rule-for p:*policy* other))
      (is (= 1 (length tr::*queue*)) "still armed")))
  ;; A function match fires on its own predicate.
  (with-queue
    (tr:add-rule (lambda (win) (equal "big" (c:window-app-id win))) :float t)
    (let ((small (make-instance 'c:window :app-id "small"))
          (big (make-instance 'c:window :app-id "big")))
      (is-false (p:window-rule-for p:*policy* small))
      (is (= 1 (length tr::*queue*)))
      (is (equal '(:float t) (p:window-rule-for p:*policy* big)))
      (is (= 0 (length tr::*queue*))))))

(test first-match-wins-and-consumption-is-per-entry
  "Two waiting rules, both matching one window: only the first fires, and the
second stays for the NEXT window."
  (with-queue
    (tr:add-rule "dialog" :workspace 3)
    (tr:add-rule "dialog" :float t)
    (let ((first (make-instance 'c:window :app-id "dialog")))
      ;; Placement consumes one entry per window; ask for the overrides the way
      ;; placement does, once, and check which one came back.
      (is (equal '(:float t)
                 (p:window-rule-for p:*policy* first))
          "most recently added wins -- PUSH order")
      (is (= 1 (length tr::*queue*)) "the other stays armed"))))

(test clear-disarms-everything
  (with-queue
    (tr:add-rule "a" :float t)
    (tr:add-rule "b" :float t)
    (tr:clear-rules)
    (is (= 0 (length tr::*queue*)))
    (let ((win (make-instance 'c:window :app-id "a")))
      (is-false (p:window-rule-for p:*policy* win)))))

(test a-workspace-rule-places-without-stealing-focus
  (with-queue
    (open-windows 2)
    (setf (c:world-cursor r:*world*) '(0 1))
    (let ((before (c:world-cursor r:*world*)))
      (tr:add-rule "thunderbird" :workspace 3 :focus nil)
      (p:on-window-open p:*policy* r:*world*
                        (make-instance 'c:window :app-id "thunderbird"))
      (is (<= 3 (c:container-count (c:world-root r:*world*)))
          "the workspace was created -- workspaces count from one")
      (is (c:path-equal before (c:world-cursor r:*world*))
          "and focus was not stolen"))))

(defun open-windows (n &optional (world r:*world*))
  (dotimes (i n)
    (p:on-window-open p:*policy* world
                      (make-instance 'c:window
                                     :app-id (format nil "app~d" i)))))

;;; ------------------------------------------------------ reachability

(test the-module-installs-its-vocabulary-through-the-runtime
  "Same check as buffers' (#121): no second copy of the installer, and the
names are reachable from the user package without a prefix."
  (is (null (find-symbol "INSTALL-VOCABULARY" '#:transient-rules)))
  (is (eq 'tr:float-next
          (find-symbol "FLOAT-NEXT" (find-package '#:latticewm/user)))))

(test enable-disable-round-trip-and-double-enable
  "Loading transient-rules is invisible until ENABLE: an armed rule does not
fire while disabled, DISABLE clears what was waiting, and enabling twice is
safe."
  (let ((tr::*queue* '())
        (tr::*enabled* nil)
        (r:*world* (c:make-world))
        (p:*policy* (make-instance 'p:conventional-policy)))
    (is-false (tr:enabled-p))
    (tr:add-rule "installer" :float t)
    (let ((win (make-instance 'c:window :app-id "installer")))
      (is-false (p:window-rule-for p:*policy* win)
                "disabled: the rule does not fire")
      (is (= 1 (length tr::*queue*)) "and stays armed")
      (tr:enable)
      (tr:enable)
      (is-true (tr:enabled-p))
      (is (equal '(:float t) (p:window-rule-for p:*policy* win))
          "enabled: the rule fires once")
      (is (= 0 (length tr::*queue*)) "and is consumed"))
    (tr:disable)
    (is-false (tr:enabled-p))
    (tr:add-rule "x" :float t)
    (tr:disable)
    (is (= 0 (length tr::*queue*)) "disable disarms waiting rules")
    (tr:enable)
    (is-true (tr:enabled-p) "enabling a second time after disable works")
    (tr:disable)))

(test the-readme-names-the-registered-clear-command
  "The Commands line told the reader M-x clear-rules, but the extension
registers clear-transient-rules -- clear-rules is only the Lisp function
behind it (#255)."
  (let ((readme (t*:read-project-file "extensions/transient-rules/README.org"))
        (command (r:find-command "clear-transient-rules")))
    (is-true command "M-x clear-transient-rules finds a command")
    (is (eq 'tr:clear-transient-rules (r:command-symbol command)))
    (is-true (search "=clear-transient-rules=" readme)
             "the README names the registered command")
    (is-false (search "=clear-rules=" readme)
              "and no longer tells the reader a name M-x cannot find")))

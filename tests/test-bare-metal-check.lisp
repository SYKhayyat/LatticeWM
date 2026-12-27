;;;; tests/test-bare-metal-check.lisp --- The guided bare-metal run (#196, #204).
;;;;
;;;; tools/bare-metal-check is the one script the owner starts from a real TTY
;;;; to walk doc/BARE-METAL-TESTING.org and the two hardware issues.  The
;;;; properties that make it usable are textual and checkable without a screen:
;;;; it uses the existing tools, it always has an escape and a timeout, it asks
;;;; a y/n/skip question rather than pretending to have seen pixels, it never
;;;; escalates privileges, and the document it implements points at it with the
;;;; stale Session 3 wording gone.

(in-package #:latticewm/tests)

(def-suite bare-metal :in model
  :description "The guided bare-metal checklist script and the document it
runs: tool reuse, safety, prompts, results file and the Session 3 wording.")

(in-suite bare-metal)

(defun bare-metal-script ()
  (read-project-file "tools/bare-metal-check"))

(defun bare-metal-doc ()
  (read-project-file "doc/BARE-METAL-TESTING.org"))

(test the-guided-run-exists-and-uses-the-existing-tools
  (let ((script (bare-metal-script)))
    (is (eql 0 (search "#!/usr/bin/env python3" script))
        "the script is executable via its python3 shebang")
    (dolist (tool '("lattice-go" "uinput-drive.py" "session-check.py"
                    "hardware-check.lisp"))
      (is (search tool script)
          "bare-metal-check should use the existing tool ~a" tool))))

(test the-guided-run-is-safe-to-start-from-a-tty
  (let ((script (bare-metal-script)))
    (is (search "not inside a desktop" script)
        "it refuses to start inside a desktop session")
    (is (search "isatty" script)
        "it refuses to start without a real terminal")
    (is (search "Ctrl+Alt+F" script)
        "it prints the exact Ctrl+Alt+F return key")
    (is (search "Shift+Super+Escape" script)
        "it offers the WM escape")
    (is (search "timeout" script)
        "every session has a hard timeout")
    (is (search "SIGINT" script)
        "Ctrl+C is caught so the session is stopped safely")
    (is (null (search "sudo " script))
        "it never invokes sudo (or another escalation command) silently")
    (is (null (search "pkexec " script))
        "it never invokes pkexec")
    (is (null (search "doas " script))
        "it never invokes doas")))

(test the-guided-run-asks-y-n-skip-with-exact-instructions
  (let ((script (bare-metal-script)))
    (is (search "[y]es/pass" script))
    (is (search "[n]o/finding" script))
    (is (search "[s]kip" script))
    (is (search "DO: " script)
        "every human question prints an exact instruction")
    (is (search "bare-metal-check-%s.txt" script)
        "one timestamped results file is written")
    (is (search "SUMMARY  PASS=" script)
        "the results file ends with a summary")
    (dolist (session '("Session 1" "Session 2" "Session 3" "Session 4"
                       "Session 5" "watchdog"))
      (is (search session script)
          "the checklist walks through ~a" session))))

(test the-watchdog-and-vt-return-are-covered
  (let ((script (bare-metal-script)))
    (is (search "did not answer 3 times in a row" script)
        "the lattice-go watchdog's three-failed-ping path is exercised")
    (is (search "SIGSTOP" script)
        "the watchdog test simulates a wedged WM by freezing our own process")
    (is (search "chvt" script))
    (is (search "Ctrl+Alt+F" script))
    (is (search "active_vt" script)
        "it checks whether the VT actually came back")))

(test the-hardware-check-events-are-checked
  (let ((script (bare-metal-script)))
    (dolist (event '("INPUT   announced" "INPUT   removed" "LAYOUT"
                     "OUTPUT  appeared" "OUTPUT  removed"))
      (is (search event script)
          "it checks the hardware-check.lisp event ~s" event))))

(test the-document-points-at-the-guided-run-and-has-no-stale-session-3-text
  (let ((doc (bare-metal-doc)))
    (is (search "tools/bare-metal-check" doc)
        "the bare-metal document points at the one script to run")
    (is (search "One guided run" doc)
        "the document explains how to run it")
    (is (null (search "Load-only today" doc))
        "the stale Session 3 load-only wording is gone")
    (is (null (search "have no disable" doc))
        "the stale claim that seven extensions have no disable is gone")
    (is (search "Enable/disable (23)" doc)
        "all 23 extensions are listed for Session 3")
    (dolist (name '("buffers" "declared-sessions" "grid" "kbd-overview"
                    "scrolling-columns" "session-dump" "transient-rules"))
      (is (search (format nil "| ~a " name) doc)
          "the formerly load-only ~a is in the Session 3 table" name))))

(test ctrl-c-stops-the-whole-run-274
  (let ((script (bare-metal-script)))
    (is (search "class RunAborted" script)
        "Ctrl+C has its own abort signal, not a skipped answer")
    (is (search "raise RunAborted" script)
        "a prompt aborts the run when Ctrl+C is pressed")
    (is (null (search "except (EOFError, KeyboardInterrupt)" script))
        "Ctrl+C at a prompt is no longer swallowed as a skip")
    (is (search "INTERRUPTED[\"seen\"]" script)
        "the SIGINT seen by run_until is remembered for main")
    (is (search "exit_code = 130" script)
        "an interrupted run exits 130")
    (is (search "remaining questions and sessions skipped" script)
        "the interview and the remaining sessions are skipped")))

(test extension-forms-are-readable-before-the-package-exists-275
  (let ((script (bare-metal-script)))
    (is (null (search "%s:enable" script))
        "the enable form never names the extension's package at read time")
    (is (null (search "%s:disable" script))
        "the disable form never names the extension's package at read time")
    (is (search "(find-symbol \"%s\"" script)
        "the package's symbol is found when the form runs")
    (is (search "load-extension \"%s\") %s" script)
        "load-extension is evaluated before the symbol lookup")))

(test the-session-stays-up-for-the-owner-276
  (let ((script (bare-metal-script)))
    (is (search "def guide_owner" script)
        "the session is held open while the owner does the checklist")
    (is (search "BARE-METAL-CHECK %s [%d/%d]" script)
        "each manual checklist item is shown on screen with notify")
    (is (search "SESSION1_CHECKLIST" script))
    (is (search "SESSION2_CHECKLIST" script))
    (is (search "SESSION4_CHECKLIST" script))
    (is (null (search "if pair_group == \"layout\"" script))
        "every Session 4 pair dwells, not only the layout pairs")
    (is (search "Shift+Super+Escape to quit the WM when you are done" script)
        "the owner is told how to end the held session")))

(test the-wm-log-check-searches-the-text-the-wm-writes-277
  (let ((script (bare-metal-script)))
    (is (null (search "log has no :INVARIANT entry" script))
        "the vacuous :INVARIANT log check is gone")
    (is (search "log has no live invariant violation" script))
    (is (search "text.count(\"live invariant broken\")" script))
    (is (search "text.count(\"tree invariant\")" script))))

(test the-guided-run-selftest-passes
  (let ((python (find-if (lambda (name)
                           (eql 0 (ignore-errors
                                   (nth-value 2 (uiop:run-program
                                                 (list name "--version")
                                                 :ignore-error-status t)))))
                         '("python3" "python"))))
    (if (null python)
        (is-true t "python3 is not on PATH; offline python selftest skipped")
        (multiple-value-bind (output error code)
            (uiop:run-program
             (list python
                   (namestring (merge-pathnames "tools/bare-metal-check"
                                                (asdf:system-source-directory
                                                 "latticewm")))
                   "--selftest")
             :output :string :error-output :string :ignore-error-status t)
          (declare (ignore error))
          (is (zerop code) "bare-metal-check --selftest exited ~d" code)
          (is (search "selftest: ok" output)
              "the offline selftest prints its verdict: ~a" output)))))

(test session-check-selftest-sees-a-live-invariant-entry-294
  "The offline selftest now includes an :INVARIANT journal entry; it fails the
assertion if the check looks the printed :KIND key up in the wrong case."
  (let ((python (find-if (lambda (name)
                           (eql 0 (ignore-errors
                                   (nth-value 2 (uiop:run-program
                                                 (list name "--version")
                                                 :ignore-error-status t)))))
                         '("python3" "python"))))
    (if (null python)
        (is-true t "python3 is not on PATH; session-check selftest skipped")
        (multiple-value-bind (output error code)
            (uiop:run-program
             (list python
                   (namestring (merge-pathnames "tools/session-check.py"
                                                (asdf:system-source-directory
                                                 "latticewm")))
                   "--selftest")
             :output :string :error-output :string :ignore-error-status t)
          (is (zerop code)
              "session-check.py --selftest exited ~d: ~a ~a" code output error)
          (is (search "selftest: parser ok" output)
              "the offline selftest prints its verdict: ~a" output)))))

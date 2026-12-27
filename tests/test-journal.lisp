;;;; tests/test-journal.lisp --- The flight recorder, and the invariants it checks.
;;;;
;;;; The journal is what a bare-metal session reads after a slow step or a
;;;; "that went wrong" instead of guessing: a bounded ring of command, sequence
;;;; and overlay entries with timings, plus a live check of the core invariants
;;;; after every action.  Everything except the ring's presence in a real
;;;; session is constructible, so it is checked here.

(in-package #:latticewm/tests)
(in-suite journal)

(test the-journal-is-a-bounded-ring-of-readabl-entries
  "Newest first, trimmed to the limit, and each entry carries its fields."
  (let ((r::*journal* '())
        (r::*journal-seq* 0)
        (r::*journal-limit* 3))
    (r::journal-record :command "one" :seconds 0.001)
    (r::journal-record :sequence "manage sequence" :seconds 0.02
                       :detail '(:timeout nil))
    (r::journal-record :overlay "echo" :seconds 0.0005
                       :detail '(:damage :all :ops 4))
    (r::journal-record :command "four" :seconds 0.003)
    (let ((entries (r:journal)))
      (is (= 3 (length entries)) "the oldest entry fell off a three-entry ring")
      (is (equal '("four" "echo" "manage sequence")
                 (mapcar (lambda (e) (getf e :label)) entries)))
      (is (equal '(:command :overlay :sequence)
                 (mapcar (lambda (e) (getf e :kind)) entries)))
      (is (> (getf (first entries) :seq) (getf (second entries) :seq))
          "the newest entry has the highest sequence number")
      (is (numberp (getf (first entries) :ms)))
      (is (= 3 (round (getf (first entries) :ms)))
          "seconds are reported as milliseconds")
      (is (equal :all (getf (getf (second entries) :detail) :damage))))))

(test clearing-the-journal-empties-it-without-restarting-numbers
  (let ((r::*journal* '()) (r::*journal-seq* 0))
    (r::journal-record :command "a" :seconds 0)
    (r:journal-clear)
    (is (null (r:journal)))
    (r::journal-record :command "b" :seconds 0)
    (is (> (getf (first (r:journal)) :seq) 1))))

(test live-invariants-name-a-window-in-two-leaves
  "The same rule tools/sequences.lisp checks after every step, asked live."
  (let* ((world (c:make-world))
         (window (win "foot"))
         (tree (c:make-stack
                (list (c:make-split :horizontal
                                    (list (c:make-leaf window)
                                          (c:make-leaf window)))))))
    (setf (c:world-root world) tree
          (c:world-cursor world) '(0 0))
    (let ((r:*world* world) (p:*policy* (policy)) (r:*server* nil)
          (p:*seat* nil))
      (let ((violations (r::live-invariant-violations)))
        (is (find :one-leaf violations :key #'car)
            "one window in two leaves is reported: ~s" violations)
        (is (not (find :cursor-on-leaf violations :key #'car))
            "the cursor does name a leaf, so that rule holds")))))

(test live-invariants-name-a-window-nobody-placed
  (let* ((world (c:make-world))
         (window (win "ghost"))
         (server (make-instance 'r:server)))
    (setf (gethash :proxy (r::server-windows server)) window)
    (let ((r:*world* world) (p:*policy* (policy)) (r:*server* server)
          (p:*seat* nil))
      (let ((violations (r::live-invariant-violations)))
        (is (find :window-placed violations :key #'car)
            "a window in no leaf, float or scratchpad is reported: ~s"
            violations)))))

(test a-clean-action-writes-nothing-and-a-broken-one-writes-an-entry
  "The journal stays quiet while the invariants hold; a violation becomes one
:INVARIANT entry naming the rule, plus a log warning."
  (let* ((world (c:make-world))
         (r:*world* world)
         (p:*policy* (policy))
         (r:*server* nil)
         (p:*seat* nil)
         (r::*journal* '())
         (r::*paint-faults* '())
         (r::*paint-fault-count* 0)
         (r::*journal-seen-fault-count* 0))
    (r::journal-after-command)
    (is (null (r:journal)) "a good world records nothing at all")
    ;; One window in two leaves, as above.
    (setf (c:world-root world)
          (c:make-stack
           (list (c:make-split :horizontal
                               (list (c:make-leaf (win "x"))
                                     (c:make-leaf (win "x")))))))
    (let ((the-window (c:leaf-window
                       (c:resolve-path (c:world-root world) '(0 0)))))
      (setf (c:leaf-window
             (c:resolve-path (c:world-root world) '(0 1)))
            the-window))
    (setf (c:world-cursor world) '(0 0))
    (r::journal-after-command)
    (let ((entry (first (r:journal))))
      (is (eq :invariant (getf entry :kind)))
      (is (search "ONE-LEAF" (string-upcase (getf entry :label)))))))

(test a-new-damage-fault-becomes-one-invariant-entry-not-one-per-frame
  "The monotonic fault count is what the live check compares, so a fault that
repeats every frame is one entry and not a flood."
  (let* ((world (c:make-world))
         (r:*world* world)
         (p:*policy* (policy))
         (r:*server* nil)
         (p:*seat* nil)
         (r::*journal* '())
         (r::*paint-faults* '())
         (r::*paint-fault-count* 0)
         (r::*journal-seen-fault-count* 0))
    (r::note-paint-fault "cursor" :cursor (list (c:make-rect 0 0 10 10)))
    (r::journal-after-command)
    (r::journal-after-command)
    (let ((invariants (remove-if-not (lambda (e) (eq :invariant (getf e :kind)))
                                     (r:journal))))
      (is (= 1 (length invariants))
          "one entry for the first fault seen, none for the second check")
      (is (search "DAMAGE" (string-upcase (getf (first invariants) :label))))
      (is (= 1 (length (getf (getf (first invariants) :detail) :violations)))))))

(test the-command-observer-is-handed-name-args-source-and-timing
  "RUN-COMMAND's observer seam: one plist per command, no matter the door it
came through."
  (p:defcommand journal-probe-command (&optional (value :none))
    "Exists so the command observer has something to observe."
    value)
  (let* ((seen '())
         (p:*command-observed-function* (lambda (observed) (push observed seen)))
         (p:*command-source* '(:key "j")))
    (is (eq :arg (p:run-command "journal-probe-command" :arg)))
    (let ((observed (first seen)))
      (is (string= "journal-probe-command" (getf observed :name)))
      (is (equal '(:arg) (getf observed :args)))
      (is (equal '(:key "j") (getf observed :source)))
      (is (numberp (getf observed :elapsed)))
      (is (eql 0 (getf observed :depth)))
      (is (member :before observed) "the plist carries a cursor key before")
      (is (member :after observed) "and after"))))

(test the-runtime-installed-the-command-observer
  (is (eq 'r::journal-note-command p:*command-observed-function*))
  (is (fboundp 'r::journal-note-command)))

(defun call-commit-without-compositor (overlay)
  "Commit OVERLAY with the wl_surface requests it would send stubbed out.

The requests are the compositor's half of a commit; the timing and journal
bookkeeping around them is ordinary Lisp and runs for real.  The wire
functions are restored even when the commit signals."
  (let ((wire '(wl:wl-surface.attach
                wl:wl-surface.damage-buffer
                wl:wl-surface.commit
                r::overlay-request-frame))
        (saved '()))
    (unwind-protect
         (progn
           (dolist (name wire)
             (push (cons name (symbol-function name)) saved)
             (setf (symbol-function name)
                   (lambda (&rest arguments)
                     (declare (ignore arguments))
                     nil)))
           (r::overlay-commit overlay))
      (dolist (pair saved)
        (setf (symbol-function (car pair)) (cdr pair))))))

(test an-overlay-entry-measures-from-its-drawing-not-from-its-commit
  "The journal's :OVERLAY :MS used to start inside OVERLAY-COMMIT, after the
drawer had already done its work: a help screen that had just spent 136 ms
putting text into its canvas was recorded as 0.0 ms.  ENSURE-OVERLAY stamps the
start when it hands out the canvas and OVERLAY-COMMIT records from that stamp.

The whole helper chain runs here -- ENSURE-OVERLAY (against a fake server and
a preloaded canvas pool, so no compositor is needed), the drawer's work
simulated by back-dating the stamp, then OVERLAY-COMMIT -- so reverting either
half of the fix fails this test."
  (let ((r::*journal* '())
        (r::*journal-seq* 0))
    (with-canvases ((first-canvas 8 8) (second-canvas 8 8))
      (let* ((overlay (make-instance 'r:overlay :kind :test :name "help"))
             (server (make-instance 'r:server)))
        (setf (r::server-compositor server) :test-compositor
              (r::server-shm server) :test-shm
              (r::server-manager server) :test-manager
              (r::overlay-surface overlay) :test-surface
              (r::overlay-canvases overlay) (list first-canvas second-canvas))
        (let ((r:*server* server)
              (before (get-internal-real-time)))
          (let ((canvas (r::ensure-overlay overlay 8 8)))
            (is (eq canvas first-canvas)
                "ensure-overlay hands out a canvas from the pool")
            (is (and (r::overlay-draw-started overlay)
                     (>= (r::overlay-draw-started overlay) before))
                "ensure-overlay stamps the frame's start on the way in"))
          ;; The drawer's work: pretend it spent a quarter second painting.
          (setf (r::overlay-draw-started overlay)
                (- (get-internal-real-time)
                   (round internal-time-units-per-second 4)))
          (call-commit-without-compositor overlay)
          (let ((entry (first (r:journal))))
            (is (eq :overlay (getf entry :kind)))
            (is (string= "help" (getf entry :label)))
            (is (>= (getf entry :ms) 200)
                "the :overlay :ms covers drawing from the ensure-overlay ~
                 stamp, not only the commit at its end"))
          (is (null (r::overlay-draw-started overlay))
              "a commit consumes the draw stamp")
          ;; The next frame has not drawn yet; it must not be charged for the
          ;; frame before it.
          (call-commit-without-compositor overlay)
          (is (< (getf (first (r:journal)) :ms) 50)
              "a commit with no draw stamp falls back to the commit time"))))))

(test hiding-an-overlay-drops-its-draw-stamp
  "A frame that ended in a hide must not be charged to the next one."
  (let ((overlay (make-instance 'r:overlay :kind :test :name "hidden")))
    (setf (r::overlay-draw-started overlay)
          (- (get-internal-real-time)
             (round internal-time-units-per-second 4)))
    (r:overlay-hide overlay)
    (is (null (r::overlay-draw-started overlay))
        "a hide clears the draw stamp so the next frame cannot be charged ~
         for time since it")))

;;;; tests/test-wire.lisp --- What the protocol can carry.
;;;;
;;;; #91: Wayland's `int' is 32 bits and the layout is not.  A bignum reaching
;;;; wayflan's marshaller signals a type error; at the emit boundary that lands
;;;; inside BEST-EFFORT, so the failure is a log line per frame and a window the
;;;; desktop has quietly stopped placing.
;;;;
;;;; Two checks, because the fix has two halves: the value saturates, and the
;;;; call site records what it saturates to (the emitter's diff table is what
;;;; the next frame is judged against, so a clamped send with an unclamped key
;;;; would resend forever).

(in-package #:latticewm/tests)
(in-suite wire)

(test an-int-beyond-the-wire-s-range-saturates
  "The helper itself.  The interesting values are the two edges and what lies
just past them, not a round number in the middle."
  (is (= 0 (w:clamp-int32 0)))
  (is (= 1234 (w:clamp-int32 1234)))
  (is (= -1 (w:clamp-int32 -1)))
  (is (= w::+int32-max+ (w:clamp-int32 w::+int32-max+))
      "the largest int is representable")
  (is (= w::+int32-min+ (w:clamp-int32 w::+int32-min+)))
  (is (= w::+int32-max+ (w:clamp-int32 (1+ w::+int32-max+)))
      "one past the largest saturates")
  (is (= w::+int32-min+ (w:clamp-int32 (1- w::+int32-min+))))
  (is (= w::+int32-max+ (w:clamp-int32 (expt 2 40)))
      "a coordinate from a far-out plane")
  (is (= w::+int32-min+ (w:clamp-int32 (- (expt 2 40))))))

(test an-emitted-position-is-clamped-before-it-is-sent
  "The call site, not only the helper.  The emitter's diff table is what the
next frame compares against, so the recorded position has to be the clamped
one: otherwise a window parked past the edge is resent every frame forever,
which is the log spam this fix exists to remove.

The request itself is not the subject here — a sentinel node makes it fail
inside BEST-EFFORT, the way a compositor that cannot place the window would."
  (let* ((server (make-instance 'r::server))
         (r:*server* server)
         (p:*log-level* nil)
         (window (win "far"))
         (node (c:make-leaf window))
         (placed (c:make-rect (expt 2 40) 7 100 100)))
    (setf (gethash window (r::server-nodes server)) :sentinel)
    (r::emit-window-visible (policy) window node '(0) placed nil)
    (is (equal (list w::+int32-max+ 7) (r::emitted window :position))
        "what the emitter recorded sending is the clamped position")))

(test an-emitted-dimension-is-clamped-before-it-is-sent
  "Same boundary, other request: a very wide cell is geometry too."
  (let* ((server (make-instance 'r::server))
         (r:*server* server)
         (p:*log-level* nil)
         (window (win "wide")))
    (setf (c:window-proxy window) :sentinel
          (r::server-pending-dimensions server)
          (list (list window (expt 2 40) 10)))
    (r::emit-dimension-work)
    (is (equal (list w::+int32-max+ 10) (r::emitted window :dimensions))
        "what the emitter recorded sending is the clamped size")))

(test exiting-fullscreen-forgets-the-properties-river-ignored
  "EXIT_FULLSCREEN leaves position and dimensions undefined until the manager
sends propose_dimensions and set_position again, and borders and clip boxes
were ignored while fullscreen.  The diff table still held their pre-fullscreen
values, so on the way out every same-value check skipped the requests and the
window stayed with whatever geometry the compositor had (#27).  Emitting the
exit must clear those four cached facts so the relayout and dimension drain in
the same manage sequence send them again."
  (let* ((server (make-instance 'r::server))
         (r:*server* server)
         (p:*log-level* nil)
         (window (win "was-fullscreen")))
    (setf (c:window-proxy window) :sentinel
          (c:window-fullscreen-p window) nil)
    (setf (gethash window (r::server-windows server)) window)
    ;; The state just before exit_fullscreen is sent: fullscreen was true and
    ;; every normal property had been emitted at least once.
    (setf (r::emitted window :fullscreen) t)
    (dolist (property '(:dimensions :position :borders :clip))
      (setf (r::emitted window property) :old))
    (r::emit-window-management-state)
    (is (null (r::emitted window :fullscreen))
        "the exit itself was recorded")
    (dolist (property '(:dimensions :position :borders :clip))
      (is (eq :none (r::emitted window property))
          "~a is forgotten so the next emit sends it again" property))))

(test a-fullscreen-request-with-no-output-is-retried-not-recorded-as-sent
  "WHEN-CHANGED records a fullscreen request before its body runs, so with no
output to send it to the diff table said :FULLSCREEN T while river was never
told (#208).  When an output returned, the diff compared equal and the request
was lost.  The property must be forgotten when there was nowhere to send it."
  (let* ((server (make-instance 'r::server))
         (r:*server* server)
         (p:*log-level* nil)
         (world (c:make-world))
         (r:*world* world)
         (window (win "no-output-yet")))
    (setf (c:window-proxy window) :sentinel
          (c:window-fullscreen-p window) t)
    (setf (gethash window (r::server-windows server)) window)
    (r::emit-window-management-state)
    (is (eq :none (r::emitted window :fullscreen))
        "the unsent request is not remembered as sent")))

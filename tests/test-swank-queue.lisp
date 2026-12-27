;;;; tests/test-swank-queue.lisp --- The queue every off-thread caller uses.
;;;;
;;;; SWANK itself is opt-in and network-facing, so it is not started here.
;;;; What is worth testing without a REPL is the mechanism that makes any
;;;; off-thread caller safe: CALL-IN-WM-THREAD appends a thunk and wakes the
;;;; loop, DRAIN-WM-QUEUE runs them in the order they were queued, and one that
;;;; signals does not take the ones behind it down with it.

(in-package #:latticewm/tests)
(in-suite swank-queue)

(test queued-thunks-run-in-queue-order-and-one-failure-does-not-stop-the-rest
  (let ((r::*wm-thread-queue* '())
        (r::*wakeup-pending* nil)
        (r:*world* nil)
        (p:*debug-on-error* nil)
        (ran '()))
    (is (eq t (r:call-in-wm-thread (lambda () (push 1 ran))))
        "queueing answers T even when there is no loop to wake")
    (r:call-in-wm-thread (lambda () (push 2 ran)))
    (r:call-in-wm-thread (lambda () (push 3 ran) (error "deliberate failure")))
    (r:call-in-wm-thread (lambda () (push 4 ran)))
    (is (= 4 (length r::*wm-thread-queue*)) "all four are waiting")
    (r::drain-wm-queue)
    (is (equal '(4 3 2 1) ran)
        "FIFO, and the failing thunk's error was caught so the fourth still ran")
    (is (null r::*wm-thread-queue*) "and the queue is empty afterwards")
    (is-true r::*wakeup-pending* "and the loop was asked to wake")))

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

(test layer-shell-set-default-is-manage-only
  "#317: river_layer_shell_output_v1.set_default modifies window management
state and may only be sent in a manage sequence.  Its wrapper was classified
:ANY, so a key-bound command or an extension callback -- both of which run
outside every sequence -- marshalled it, and river's answer to that is
sequence_order, which kills the connection.  The wrapper must refuse with a
sequence-violation before writing anything, the way every other manage-only
request does."
  ;; REQUEST-SEQUENCE-CLASS is keyed on the generated wrapper, which is what
  ;; the alias calls and what CHECK-SEQUENCE reports.
  (is (eq :manage
          (w:request-sequence-class
           (find-symbol "RIVER-LAYER-SHELL-OUTPUT-V1.SET-DEFAULT"
                        '#:latticewm/wire)))
      "the wrapper the alias calls is classified as a manage-only request")
  (flet ((caught (sequence)
           ;; HANDLER-CASE rather than HANDLER-BIND: CERROR'S "Send it anyway"
           ;; restart must not be taken, and nothing may reach the marshaller.
           (let ((w::*enforce-sequence* t)
                 (w:*sequence* sequence))
             (handler-case (progn (w:layer-output-set-default :not-a-proxy) nil)
               (w:sequence-violation (condition) condition)
               (error (condition) condition)))))
    (let ((outside (caught nil)))
      (is (typep outside 'w:sequence-violation)
          "outside a sequence the request is refused, not sent")
      (when (typep outside 'w:sequence-violation)
        ;; The wrapper reports the generated request it stands for, which is
        ;; the aliased request under its protocol name.
        (is (string= "RIVER-LAYER-SHELL-OUTPUT-V1.SET-DEFAULT"
                     (symbol-name (w:sequence-violation-request outside))))
        (is (eq :manage (w:sequence-violation-required outside)))
        (is (null (w:sequence-violation-actual outside)))))
    (let ((in-render (caught :render)))
      (is (typep in-render 'w:sequence-violation)
          "a render sequence does not permit window-management state")
      (when (typep in-render 'w:sequence-violation)
        (is (eq :render (w:sequence-violation-actual in-render)))))))

(defun %protocol-interface-name (text interface-hit)
  "The name attribute of the <interface> tag at INTERFACE-HIT."
  (let ((start (+ interface-hit (length "<interface name=\""))))
    (subseq text start (position #\" text :start start))))

(defun %stated-manage-only-requests (file)
  "Every request in FILE whose description says it may only be sent in a
manage sequence, as <INTERFACE>.<REQUEST> wrapper symbol names."
  (let* ((text (with-open-file (in file :external-format :utf-8)
                 (let ((string (make-string (file-length in))))
                   (read-sequence string in)
                   string)))
         (out '()))
    (loop for hit = (search "<request name=\"" text)
          then (search "<request name=\"" text :start2 (1+ hit))
          while hit
          do (let* ((start (+ hit (length "<request name=\"")))
                    (name (subseq text start (position #\" text :start start)))
                    (tag-end (position #\> text :start start))
                    (close (search "</request>" text :start2 tag-end))
                    (body (subseq text tag-end close))
                    (interface-hit (search "<interface name=\"" text :end2 hit :from-end t)))
               (when (and interface-hit
                          ;; The XML wraps its prose across lines, so compare
                          ;; with all whitespace removed.
                          (search "mayonlybemadeaspartofamanagesequence"
                                  (remove-if (lambda (char) (member char '(#\Space #\Newline #\Tab #\Return)))
                                             body)))
                 (push (format nil "~a.~a"
                               (string-upcase
                                (substitute #\- #\_
                                            (%protocol-interface-name text interface-hit)))
                               (string-upcase (substitute #\- #\_ name)))
                       out))))
    out))

(test every-layer-shell-request-stated-manage-only-is-classified-so
  "The other half of the same rule: the protocol's own words are read, so the
next request in a layer shell interface that says it modifies window management
state has to be in the manage-only table.  Before #317 this test fails on
RIVER-LAYER-SHELL-OUTPUT-V1.SET-DEFAULT, which the protocol text at
river-layer-shell-v1.xml:121-122 classifies and the table omitted."
  (let* ((directory (merge-pathnames "src/protocol/"
                                     (asdf:system-source-directory "latticewm")))
         (files (directory (merge-pathnames "river-layer-shell*.xml" directory))))
    (is (not (null files)) "the vendored layer shell protocol is found")
    (dolist (file files)
      (let ((requests (%stated-manage-only-requests file)))
        (is (not (null requests))
            "~a states at least one manage-only request" (file-namestring file))
        (dolist (name requests)
          (is (eq :manage (w:request-sequence-class
                           (find-symbol name '#:latticewm/wire)))
              "~a is stated manage-only in ~a" name (file-namestring file)))))))

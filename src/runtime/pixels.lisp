;;;; runtime/pixels.lisp --- Asking the compositor for a picture of a window.
;;;;
;;;; This program draws only what it draws.  The echo area, the overlays, the
;;;; deck's boxes and titles: all of it is our own wl_shm canvases.  What it has
;;;; never been able to draw is a *window* -- somebody else's surface, whose
;;;; pixels live in the compositor's memory and nowhere else (#130).
;;;;
;;;; The standard extensions for that arrived in wayland-protocols as three
;;;; protocols that chain:
;;;;
;;;;   ext-foreign-toplevel-list-v1          the compositor names its toplevels
;;;;   ext-image-capture-source-v1           a handle becomes a capture source
;;;;   ext-image-copy-capture-v1             copy a source into a buffer we own
;;;;
;;;; and the order matters twice: a session is made FROM a source, and a source
;;;; is made FROM a handle.
;;;;
;;;; ONE COPY PER REQUEST.  This is the whole reason the thing is affordable.
;;;; The older alternative (wlr-screencopy) is a frame per frame; a thumbnail
;;;; that costs a video feed is a thumbnail nobody should ship.  Here the
;;;; compositor copies one frame into a buffer we hand it and otherwise does
;;;; nothing at all, so the cost of a deck of thumbnails is the cost of a
;;;; screenshot, taken when somebody looked.
;;;;
;;;; NOTHING IN HERE RUNS ON ITS OWN.  There is no timer, no refresh loop and no
;;;; cache behind the user's back: CAPTURE-WINDOW is called from a drawing path,
;;;; answers (or answers NIL), and the pixels are as old as the look.  A stale
;;;; picture of a window is the honest picture of a window, because the window
;;;; may well have changed in the meantime and this program is not watching it.
;;;;
;;;; A MISSING GLOBAL IS AN ORDINARY STATE.  Every entry point answers NIL when
;;;; the compositor does not offer these protocols, because "your compositor
;;;; does not support this" is information and a crash is not.  The floor this
;;;; project supports is a river without them.

(in-package #:latticewm/runtime)

;;; ------------------------------------------------------------- the handles

;;; The compositor's names for its windows are NOT our names for its windows.
;;; A river handle arrives on river_window_manager_v1 and is ours; an
;;; ext_foreign_toplevel_handle_v1 arrives on a separate list and is a stranger.
;;; The only thing the two have in common is what they say about themselves, so
;;; the match is by app-id and then by title -- and an ambiguous match answers
;;; NIL rather than picking one, because a thumbnail of the wrong window is
;;; worse than no thumbnail at all.

(defstruct toplevel
  "What one EXT_FOREIGN_TOPLEVEL_HANDLE_V1 says about itself."
  handle
  app-id
  title
  identifier
  (closed nil))

(defun toplevel-list (server)
  (server-toplevels server))

(defun forget-toplevel (server handle)
  (setf (server-toplevels server)
        (delete handle (server-toplevels server) :key #'toplevel-handle)))

(defun match-toplevel (server app-id title)
  "The one toplevel whose APP-ID (or, failing that, TITLE) matches, or NIL.

APP-ID first: two windows of one application share it, so a title is only
consulted when the app-id match is ambiguous, and only an unambiguous answer is
returned.  A window with neither is not matched at all."
  (let ((open (remove-if #'toplevel-closed (server-toplevels server))))
    (labels ((only (candidates)
               (and (= 1 (length candidates)) (first candidates))))
      (or (and app-id (only (remove app-id open
                                    :key #'toplevel-app-id :test-not #'string=)))
          (and title (only (remove title open
                                   :key #'toplevel-title :test-not #'string=)))))))

;;; ------------------------------------------------------------- the globals

(defun capture-global-p (interface)
  "T for the three interfaces this file binds, so BIND-GLOBALS stays a list."
  (member interface '("ext_foreign_toplevel_list_v1"
                      "ext_foreign_toplevel_image_capture_source_manager_v1"
                      "ext_image_copy_capture_manager_v1")
          :test #'string=))

(defun bind-capture-globals (server registry name interface version)
  "Bind the capture globals, in the order they depend on each other.

Answers T when INTERFACE was one of them.  Kept beside BIND-ONE-GLOBAL rather
than inside it so the interface names are in one readable list."
  (declare (ignore version))
  (cond
    ((string= interface "ext_foreign_toplevel_list_v1")
     (let ((list (wl:wl-registry.bind registry name
                                      'wp:ext-foreign-toplevel-list-v1 1)))
       (setf (server-toplevel-list server) list)
       (on-events (list "ext_foreign_toplevel_list_v1")
                  (:toplevel (adopt-toplevel server (first arguments)))
                  (:finished (setf (server-toplevel-list server) nil))
                  (t nil))
       t))
    ((string= interface "ext_foreign_toplevel_image_capture_source_manager_v1")
     (setf (server-toplevel-capture-source-manager server)
           (wl:wl-registry.bind
            registry name
            'wp:ext-foreign-toplevel-image-capture-source-manager-v1 1))
     t)
    ((string= interface "ext_image_copy_capture_manager_v1")
     (setf (server-capture-manager server)
           (wl:wl-registry.bind registry name
                                'wp:ext-image-copy-capture-manager-v1 1))
     t)
    (t nil)))

(defun adopt-toplevel (server handle)
  "Start following one foreign toplevel handle."
  (let ((entry (make-toplevel :handle handle)))
    (push entry (server-toplevels server))
    (on-events (handle "ext_foreign_toplevel_handle_v1")
               (:app-id (setf (toplevel-app-id entry) (first arguments)))
               (:title (setf (toplevel-title entry) (first arguments)))
               (:identifier (setf (toplevel-identifier entry) (first arguments)))
               (:done nil)
               (:closed (progn
                          (setf (toplevel-closed entry) t)
                          (forget-toplevel server (toplevel-handle entry))))
               (t nil))
    entry))

(defun capture-available-p (&optional (server *server*))
  "T when this compositor can be asked for a window's pixels."
  (and server
       (server-capture-manager server)
       (server-toplevel-capture-source-manager server)))

;;; ------------------------------------------------------------ the buffer

(defstruct (pixels (:constructor %make-pixels) (:copier nil))
  "A captured frame: WIDTH x HEIGHT pixels in ARGB8888, one word each.

COPIED OUT OF THE SHARED MEMORY on the way in, deliberately.  The mapping is
the compositor's to read as well as ours, and a picture handed to a drawing
routine must not change under it when the next frame lands -- so the frame is
copied once, the mapping is dropped, and what the drawer holds is its own."
  width
  height
  (data nil))

(defun xrgb-to-argb (sap width height)
  "A vector of WIDTH x HEIGHT words from SAP, with the alpha byte made opaque.

A CAPTURE IS XRGB8888, where the top byte is undefined (in practice zero); the
canvas is ARGB8888 premultiplied, where a zero top byte is a fully transparent
pixel.  Copying the words as they arrive draws an invisible thumbnail, which is
the sort of thing that looks like a capture failure and is not one.  A
premultiplied opaque colour and an unpremultiplied one are the same bytes when
alpha is 255, so OR-ing the top byte in is the whole conversion."
  (let ((count (* width height))
        (out (make-array (* width height) :element-type '(unsigned-byte 32))))
    (dotimes (i count)
      (setf (aref out i)
            (logior #xff000000 (ldb (byte 24 0) (sb-sys:sap-ref-32 sap (* 4 i))))))
    out))

;;; ------------------------------------------------------------- the frame

(define-condition capture-off-thread (error)
  ((thread :initarg :thread :reader capture-off-thread-thread)
   (owner :initarg :owner :reader capture-off-thread-owner))
  (:report
   (lambda (condition stream)
     (format stream "window capture was called from ~a, and only the window ~
                     manager thread~@[ (~a)~] may send on the compositor ~
                     connection: two threads writing one protocol buffer ~
                     interleave two requests into one message."
             (or (ignore-errors (sb-thread:thread-name
                                 (capture-off-thread-thread condition)))
                 "a thread")
             (ignore-errors (sb-thread:thread-name
                             (capture-off-thread-owner condition))))))
  (:documentation
   "Signalled when window capture is asked for from the wrong thread.

A PROGRAM ERROR RATHER THAN A CAPTURE FAILURE.  The other outcomes of a capture
-- no protocol, no matching toplevel, a frame that never arrives -- are answers
and are reported as NIL or as a reason; this one is the caller having broken
the single-writer rule that the whole client rests on, and the only safe thing
to do with it is to say so before the buffer is written by two threads at once
and the connection is lost instead (#148)."))

(defparameter +wait-slice+ 0.005
  "How long to hold off between looks at the socket, in seconds.

WAYLAND'S ANSWER COMES IN A BURST, so five milliseconds is the difference
between noticing a frame immediately and noticing it on the next scheduled look;
it is also short enough that the deadline below is honoured to within it.")

(defun pump-until (display predicate &key (limit 2000) (seconds 2))
  "Dispatch events until PREDICATE answers T, LIMIT events have gone by, or
SECONDS have elapsed.

A LIMIT ALONE WAS NOT ENOUGH, and the integration harness proved it: the count
bounds how many events a wait may *consume*, and a wait for an event that never
arrives consumes none, so DISPATCH-ONE-EVENT sits in a blocking read forever.
That is the exact failure this file exists to prevent -- a decoration hanging
the window manager inside a drawing routine -- and it happened, twice, before
this line existed.

So the wait is a poll first: if nothing is waiting on the socket, the answer is
not this frame rather than wait.  The clock is a second belt for a
predicate that is being handed events and never satisfied."
  (let ((seen 0)
        (deadline (+ (get-internal-real-time)
                     (* seconds internal-time-units-per-second))))
    (loop until (funcall predicate)
          while (< seen limit)
          do (cond
               ;; A COMPOSITOR THAT IS SILENT MUST NOT BE WAITED ON FOREVER.
               ;; WL-DISPLAY-LISTEN is wayflan's own "is an event ready"
               ;; -- exported, and the only question that can be asked without
               ;; blocking -- so the loop re-checks PREDICATE and the deadline
               ;; instead of sitting in a read for an event that may never come.
               ((wl:wl-display-listen display)
                (dispatch-one-event display)
                (incf seen))
               ((< (get-internal-real-time) deadline) (sleep +wait-slice+))
               (t (return))))
    (funcall predicate)))

;;; ------------------------------------------------------------ async jobs

(defparameter +capture-timeout-seconds+ 2
  "How long an asynchronous capture may wait for the compositor.

The same deadline the synchronous PUMP-UNTIL uses, but enforced by a timer so
the window manager thread is free between capture events instead of sleeping
in 5 ms slices inside a drawing routine.")

(defstruct (capture-job (:constructor %make-capture-job))
  window server display toplevel callback
  source session frame pool buffer data size width height
  timer
  (state :waiting))

(defvar *capture-current* nil
  "The one capture job whose protocol requests are in flight, or NIL.

One at a time keeps the cleanup order (frame, session, source) simple and
prevents a deck of windows from opening a capture session per cell at once.
Later requests wait in *CAPTURE-QUEUE* and start as the previous one finishes.")

(defvar *capture-queue* '()
  "Async capture jobs waiting for *CAPTURE-CURRENT* to finish, oldest first.")

(defvar *sync-capture-active* nil
  "True while the synchronous CAPTURE-TOPLEVEL path is pumping events.

Used only by CAPTURE-REPORT and tests; drawing uses CAPTURE-WINDOW-ASYNC, so a
render frame never sleeps in PUMP-UNTIL or re-enters dispatch mid-draw.")

(declaim (ftype (function (t) t) remove-timer))

(defun reset-capture-jobs ()
  "Drop the capture jobs and their timeouts a previous session left (#341).

Called by START before a new session begins.  A job from an earlier session in
the same image holds compositor objects from a connection that no longer
exists, and its timeout timer would fire against the new server."
  (dolist (job (cons *capture-current* *capture-queue*))
    (when job
      (let ((timer (capture-job-timer job)))
        (when timer
          (remove-timer timer)
          (setf (capture-job-timer job) nil)))
      (setf (capture-job-state job) :finished)))
  (setf *capture-current* nil
        *capture-queue* '()
        *sync-capture-active* nil)
  nil)

(declaim (ftype (function () t) pump-capture-queue))
(declaim (ftype (function (t) t) start-capture-job))

(defun cleanup-capture-job (job)
  "Release every protocol object and mapping held by JOB."
  (let ((frame (capture-job-frame job))
        (session (capture-job-session job))
        (source (capture-job-source job))
        (data (capture-job-data job))
        (size (capture-job-size job))
        (buffer (capture-job-buffer job))
        (pool (capture-job-pool job)))
    (setf (capture-job-frame job) nil
          (capture-job-session job) nil
          (capture-job-source job) nil
          (capture-job-data job) nil
          (capture-job-buffer job) nil
          (capture-job-pool job) nil)
    (when frame (ignore-errors (wp:ext-image-copy-capture-frame-v1.destroy frame)))
    (when session (ignore-errors (wp:ext-image-copy-capture-session-v1.destroy session)))
    (when data (ignore-errors (sb-posix:munmap data size)))
    (when buffer (ignore-errors (wl:wl-buffer.destroy buffer)))
    (when pool (ignore-errors (wl:wl-shm-pool.destroy pool)))
    (when source (ignore-errors (wp:ext-image-capture-source-v1.destroy source)))))

(defun finish-capture-job (job result)
  "Finish JOB once: clean up, call its callback with RESULT, start the next."
  (unless (eq (capture-job-state job) :finished)
    (setf (capture-job-state job) :finished)
    (let ((timer (capture-job-timer job)))
      (when timer
        (remove-timer timer)
        (setf (capture-job-timer job) nil)))
    (cleanup-capture-job job)
    (when (eq *capture-current* job)
      (setf *capture-current* nil))
    (let ((callback (capture-job-callback job)))
      (when callback
        (guarded "capture callback" (funcall callback result))))
    (pump-capture-queue))
  result)

(defun begin-capture-frame (job)
  "The session said its size and finished: allocate and request the frame."
  (let* ((server (capture-job-server job))
         (width (capture-job-width job))
         (height (capture-job-height job)))
    (if (and (integerp width) (integerp height)
             (plusp width) (plusp height))
        (multiple-value-bind (pool buffer data size)
            (make-capture-buffer (server-shm server) width height)
          (setf (capture-job-pool job) pool
                (capture-job-buffer job) buffer
                (capture-job-data job) data
                (capture-job-size job) size)
          (if (null buffer)
              (finish-capture-job job nil)
              (handler-case
                  (let ((frame
                          (wp:ext-image-copy-capture-session-v1.create-frame
                           (capture-job-session job))))
                    (setf (capture-job-frame job) frame)
                    (on-events (frame "ext_image_copy_capture_frame_v1")
                               (:ready
                                (let ((pixels
                                        (and (capture-job-data job)
                                             (%make-pixels
                                              :width width :height height
                                              :data (xrgb-to-argb
                                                     (capture-job-data job)
                                                     width height)))))
                                  (finish-capture-job job pixels)))
                               (:failed (finish-capture-job job nil))
                               (t nil))
                    (wp:ext-image-copy-capture-frame-v1.attach-buffer frame buffer)
                    (wp:ext-image-copy-capture-frame-v1.damage-buffer
                     frame 0 0 width height)
                    (wp:ext-image-copy-capture-frame-v1.capture frame))
                (error (condition)
                  (logmsg :debug "capture frame could not start: ~a" condition)
                  (finish-capture-job job nil)))))
        (finish-capture-job job nil))))

(defun start-capture-job (job)
  "Send JOB's create-source/create-session requests.  T on success."
  (handler-case
      (let ((server (capture-job-server job))
            (toplevel (capture-job-toplevel job)))
        (setf (capture-job-source job)
              (wp:ext-foreign-toplevel-image-capture-source-manager-v1.create-source
               (server-toplevel-capture-source-manager server)
               (toplevel-handle toplevel)))
        (setf (capture-job-session job)
              (wp:ext-image-copy-capture-manager-v1.create-session
               (server-capture-manager server)
               (capture-job-source job) '()))
        (on-events ((capture-job-session job) "ext_image_copy_capture_session_v1")
                   (:buffer-size
                    (setf (capture-job-width job) (first arguments)
                          (capture-job-height job) (second arguments)))
                   (:done (begin-capture-frame job))
                   (:stopped (finish-capture-job job nil))
                   (t nil))
        (setf (capture-job-timer job)
              (add-timer (list :capture-timeout job) +capture-timeout-seconds+
                         (lambda () (finish-capture-job job nil))
                         :repeat nil))
        t)
    (error (condition)
      (logmsg :debug "capture could not start: ~a" condition)
      nil)))

(defun pump-capture-queue ()
  "Start the next queued job when no capture is in flight."
  (when (and (null *capture-current*) (not *sync-capture-active*))
    (loop while (and (null *capture-current*) *capture-queue*)
          do (let ((job (pop *capture-queue*)))
               (setf *capture-current* job)
               (unless (start-capture-job job)
                 (finish-capture-job job nil))))))

(defun capture-window-async (window &key (server *server*)
                                      (display (server-display *server*))
                                      callback)
  "Ask for WINDOW's picture without blocking; CALLBACK gets PIXELS or NIL.

Answers T when the request was accepted and queued, NIL when this compositor
cannot capture WINDOW at all (no capture protocols, no display, no matching
foreign toplevel).  The callback runs on the window manager thread once the
frame arrives, fails, or the capture timer expires, and is what lets the deck
draw without ever pumping the event loop inside a render sequence."
  (when (and server (capture-available-p server) window display)
    (let ((toplevel (match-toplevel server (c:window-app-id window)
                                    (c:window-title window))))
      (when toplevel
        (let ((job (%make-capture-job :window window :server server
                                      :display display :toplevel toplevel
                                      :callback callback)))
          (setf *capture-queue* (append *capture-queue* (list job)))
          (pump-capture-queue)
          t)))))

(defun capture-window (window &key (server *server*) (display (server-display *server*)))
  "A PIXELS of WINDOW's contents at the moment it was asked, or NIL.

NIL means no picture: the compositor does not offer the protocols, the window
has no foreign toplevel to match, the match was ambiguous, the frame failed, or
the compositor stopped answering.  Every one of those is a reason to draw the
deck's box instead, never a reason to signal -- a thumbnail is decoration and a
decoration that can take the session down is not worth having.

The one exception is CAPTURE-OFF-THREAD: a caller on the wrong thread is not a
capture that failed, it is two threads writing one protocol buffer, and the
session it takes down is not this thumbnail's (#148)."
  (when (and server (capture-available-p server) window display)
    (let* ((app-id (c:window-app-id window))
           (title (c:window-title window))
           (toplevel (match-toplevel server app-id title)))
      (when toplevel
        (capture-toplevel server display toplevel)))))

(defun capture-toplevel (server display toplevel)
  "The frame-copy sequence: source, session, size, buffer, frame, copy, read.

ONLY THE THREAD THAT OWNS THE CONNECTION, and this is not a formality (#148).
Wayflan keeps one circular output buffer per socket and serialises a request
into it before sending it; two threads doing that at once interleave their
writes, and what the compositor receives is a message boundary in the wrong
place.  The symptom is not a clean error: it is either an assertion inside
WAYFLAN.WIRE::CB-SHIFTOUT -- `more bytes consumed than the buffer holds', which
is what one thread's flush looks like to another -- or the compositor reading a
corrupted header and closing the connection with `invalid object 375'.

SO IT IS REFUSED HERE, WHERE THE PROTOCOL IS TOUCHED, rather than trusted to
every caller.  What found it was the integration harness calling
CAPTURE-REPORT from its own thread while the window manager thread was busy
drawing: thirteen requests written from the wrong side of the socket and one
torn buffer, in a run that then passed because a probe clamped the assertion."
  (unless (in-wm-thread-p)
    (error 'capture-off-thread
           :thread sb-thread:*current-thread*
           :owner *wm-thread*))
  ;; Synchronous pumping is for CAPTURE-REPORT and tests only now.  Never
  ;; recurse into it, and never pump while a protocol sequence is active --
  ;; nested dispatch inside a manage/render sequence is exactly the bug this
  ;; path used to have when a deck drew inside one.
  (when (or *sync-capture-active* w:*sequence*)
    (return-from capture-toplevel nil))
  (let ((source nil) (session nil) (frame nil) (pool nil) (buffer nil)
        (data nil) (size 0)
        (width 0) (height 0) (ready nil) (failed nil) (done nil)
        (result nil)
        (*sync-capture-active* t))
    (let ((captured
            (unwind-protect
                 (progn
                   (setf source
                         (wp:ext-foreign-toplevel-image-capture-source-manager-v1.create-source
                          (server-toplevel-capture-source-manager server)
                          (toplevel-handle toplevel)))
                   ;; THE OPTIONS ARGUMENT IS A BITFIELD, so wayflan wants a *list* of
                   ;; keywords and not the integer 0: `no options' is ().  The one bit
                   ;; is :PAINT-CURSORS, which a thumbnail does not want -- the deck
                   ;; draws the window, not whatever pointer happened to be over it.
                   (setf session (wp:ext-image-copy-capture-manager-v1.create-session
                                  (server-capture-manager server) source '()))
                   ;; THE SIZE COMES FROM THE COMPOSITOR, not from the window's own
                   ;; rectangle: the copy is of what is on screen, and a window that is
                   ;; partly off an output still captures at its full size.
                   (on-events (session "ext_image_copy_capture_session_v1")
                              (:buffer-size (setf width (first arguments)
                                                  height (second arguments)))
                              (:done (setf done t))
                              (:stopped (setf failed t))
                              (t nil))
                   (pump-until display (lambda () (or done failed)))
                   (when (and done (plusp width) (plusp height))
                     (multiple-value-setq (pool buffer data size)
                       (make-capture-buffer (server-shm server) width height))
                     (when buffer
                       (setf frame (wp:ext-image-copy-capture-session-v1.create-frame
                                    session))
                       (on-events (frame "ext_image_copy_capture_frame_v1")
                                  (:ready (setf ready t))
                                  (:failed (setf failed t))
                                  (t nil))
                       (wp:ext-image-copy-capture-frame-v1.attach-buffer frame buffer)
                       (wp:ext-image-copy-capture-frame-v1.damage-buffer
                        frame 0 0 width height)
                       (wp:ext-image-copy-capture-frame-v1.capture frame)
                       (pump-until display (lambda () (or ready failed)))
                       (when (and ready data)
                         (setf result (%make-pixels :width width :height height
                                                    :data (xrgb-to-argb data width height)))
                         (setf data nil))))
                   result)
              ;; The order that matters: the frame before the session that owns it, the
              ;; session before the source it was made from.
              (when frame (ignore-errors (wp:ext-image-copy-capture-frame-v1.destroy frame)))
              (when session (ignore-errors (wp:ext-image-copy-capture-session-v1.destroy session)))
              (when data (ignore-errors (sb-posix:munmap data size)))
              (when buffer (ignore-errors (wl:wl-buffer.destroy buffer)))
              (when pool (ignore-errors (wl:wl-shm-pool.destroy pool)))
              (when source (ignore-errors (wp:ext-image-capture-source-v1.destroy source))))))
      ;; Start anything queued while this capture was pumping, but answer with
      ;; this capture's pixels rather than with PUSH-CAPTURE-QUEUE's NIL.
      (pump-capture-queue)
      captured)))

(defun make-capture-buffer (shm width height)
  "An XRGB8888 wl_buffer of WIDTH x HEIGHT, its pool, its bytes and its size.

A SECOND USER OF THE SHM PATH, not a second implementation of it: the same
memfd, the same mmap, the same create-buffer request the canvases use.  What
differs is the format -- XRGB8888, the one every ext-image-copy-capture
compositor must support -- and that nothing ever draws into it.

Answers the mapping as well as the buffer, because the caller has to read the
pixels out before the memory goes away: the descriptor is closed after the pool
is made (exactly as the canvas path does), so a later reader would have nothing
to open."
  (let* ((stride (* width 4))
         (size (* stride height))
         (fd (make-shm-file size))
         (data nil)
         (pool nil)
         (buffer nil)
         (finished nil))
    (unwind-protect
         (progn
           (setf data (sb-posix:mmap nil size
                                     (logior sb-posix:prot-read sb-posix:prot-write)
                                     sb-posix:map-shared fd 0))
           (setf pool (wl:wl-shm.create-pool shm fd size))
           (setf buffer (wl:wl-shm-pool.create-buffer pool 0 width height
                                                      stride :xrgb8888))
           (ignore-errors (sb-posix:close fd))
           (setf fd -1 finished t)
           (values pool buffer data size))
      (unless finished
        (when buffer (ignore-errors (wl:wl-buffer.destroy buffer)))
        (when pool (ignore-errors (wl:wl-shm-pool.destroy pool)))
        (when data (ignore-errors (sb-posix:munmap data size))))
      (when (and (not finished) (>= fd 0)) (ignore-errors (sb-posix:close fd))))))

(defun pixels-checksum (pixels)
  "A cheap sum over the pixel words, for saying \"a frame arrived, and it is not
an empty one\" without printing eight million bytes."
  (let ((data (pixels-data pixels))
        (sum 0)
        (non-zero 0))
    (loop for word of-type (unsigned-byte 32) across data
          do (incf sum (ldb (byte 24 0) word))
             (when (plusp (ldb (byte 24 0) word)) (incf non-zero)))
    (values (logand #xffffffff sum) non-zero)))

(defun capture-report (&optional (name nil))
  "What this compositor can do about window pixels, as a plist.

The seam the command and the integration harness share: a command prints, a
test reads, and neither has to parse the other's prose."
  (let* ((server *server*)
         (world *world*)
         (toplevels (and server (remove-if #'toplevel-closed
                                           (server-toplevels server))))
         (window (cond ((null world) nil)
                       (name (find name (c:node-windows (c:world-root world))
                                   :key (lambda (w)
                                          (or (c:window-app-id w)
                                              (c:window-title w)))
                                   :test #'string=))
                       (t (and p:*seat* (seat-focused p:*seat*))))))
    (cond
      ((null server) (list :available nil :reason "no session"))
      ((null (server-capture-manager server))
       (list :available nil :reason "no ext-image-copy-capture-v1"
             :toplevels (length toplevels)))
      ((null (server-toplevel-capture-source-manager server))
       (list :available nil
             :reason "no ext-foreign-toplevel-image-capture-source-manager-v1"
             :toplevels (length toplevels)))
      ((null toplevels)
       (list :available nil :reason "no toplevels listed" :toplevels 0))
      ((null window)
       (list :available t :reason "no such window" :toplevels (length toplevels)))
      (t
       (let ((matched (match-toplevel server (c:window-app-id window)
                                      (c:window-title window)))
             (pixels (capture-window window :server server)))
         (list :available t
               :reason (if pixels nil "the frame did not arrive")
               :toplevels (length toplevels)
               :matched (and matched t)
               :app-id (c:window-app-id window)
               :width (and pixels (pixels-width pixels))
               :height (and pixels (pixels-height pixels))
               :checksum (and pixels (nth-value 0 (pixels-checksum pixels)))
               :non-zero (and pixels (nth-value 1 (pixels-checksum pixels)))
               :words (and pixels (length (pixels-data pixels)))))))))

(defcommand capture-probe (&optional (name nil))
  "Say whether this compositor can be asked for a window's pixels, and try once.

NAME is an app-id or a title.  With no name, the window with the keyboard is
used.

This is the diagnostic the protocol work is verified by, and it is deliberately
not a thumbnail: it reports whether the three globals are bound, how many
foreign toplevels the compositor listed, which of them matched, and -- when a
frame arrived -- its size and a checksum of the pixels.  The checksum is the
check that catches \"a frame arrived, and it is a black rectangle\"."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :string)
  (let ((report (capture-report name)))
    (cond
      ((not (getf report :available))
       (notify "no window pixels: ~a (~:d toplevel~:p listed)"
               (getf report :reason) (or (getf report :toplevels) 0)))
      ((getf report :reason)
       (notify "window pixels: ~a (~d toplevel~:p listed)"
               (getf report :reason) (getf report :toplevels 0)))
      (t
       (notify "captured ~a: ~dx~d, checksum ~x, ~d/~d words non-zero"
               (getf report :app-id)
               (getf report :width) (getf report :height)
               (getf report :checksum)
               (getf report :non-zero) (getf report :words))))))

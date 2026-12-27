;;;; tools/layer-shell-client/client.lisp --- A panel, as small as one can be.
;;;;
;;;; THE SMALLEST LAYER-SHELL CLIENT THAT MAKES THE COMPOSITOR COMPUTE AN
;;;; EXCLUSIVE ZONE.  Nothing here is part of the window manager; it is the
;;;; other half of the conversation src/runtime/layer.lisp has with river, and
;;;; it exists so that the integration suite can hold that conversation against
;;;; a compositor rather than against state the suite constructed.
;;;;
;;;; A wlr-layer-shell panel is five requests and one event:
;;;;
;;;;   1. wl_registry.bind wl_compositor, wl_shm and zwlr_layer_shell_v1.
;;;;   2. wl_compositor.create_surface.
;;;;   3. zwlr_layer_shell_v1.get_layer_surface(surface, output, layer,
;;;;      namespace).
;;;;   4. set_size, set_anchor, set_exclusive_zone, commit -- no buffer yet.
;;;;   5. zwlr_layer_surface_v1.configure arrives with the width and height the
;;;;      compositor decided; ack_configure, attach a buffer of that size and
;;;;      commit again.  NOW the surface is mapped, and now wlroots subtracts
;;;;      its exclusive zone from the output's usable area, which river sends
;;;;      to the window manager as non_exclusive_area.
;;;;
;;;; A BUFFER IS NOT OPTIONAL, and that is why this uses wl_shm rather than
;;;; just committing a surface: wlroots arranges only layer surfaces that are
;;;; mapped, and a layer surface is mapped only once a buffer has been
;;;; committed to it.  A panel with no buffer reserves nothing.
;;;;
;;;; THE CONNECTION IS ITS OWN.  The window manager's display belongs to the
;;;; window manager's thread; this one is pumped from the thread that runs the
;;;; integration suite, between `settle's.  Its events are dispatched with the
;;;; same tolerance the runtime's own loop has (see DISPATCH-CLIENT-EVENT):
;;;; an event wayflan cannot decode -- a newer wl_output enum it does not know
;;;; -- must not take the test client down, while a protocol error from the
;;;; compositor must surface rather than be swallowed.

(in-package #:latticewm/layer-shell-client)

(defstruct (layer-client (:constructor %make-layer-client (display namespace)))
  "The string the layer surface is named by in the compositor's logs."
  display
  namespace
  registry
  compositor
  shm
  layer-shell
  output
  wl-surface
  panel
  pool
  buffer
  (globals '())
  (configure-serial 0)
  (width 0)
  (height 0)
  (configured nil)
  (closed nil))

;;; ---------------------------------------------------------------- the socket

(defun dispatch-client-event (display)
  "Dispatch one event on DISPLAY, surviving anything malformed in it.

The same policy as the runtime's DISPATCH-ONE-EVENT and for the same reason:
a compositor newer than the bindings may say something they cannot decode --
wl_output advertises every mode it knows -- and skipping one event is safe
because wayflan has already drained the whole message off the socket.  A
protocol error is different: it is the compositor telling us a request was
wrong, and it has to reach whoever ran the section."
  (handler-case (wl:wl-display-dispatch-event display)
    (wl:wl-message-error (condition) (declare (ignore condition)) nil)
    (wl:wl-server-error (condition) (error condition))
    (error (condition) (declare (ignore condition)) nil)))

(defun client-roundtrip (client)
  "Block until the compositor has answered everything sent so far."
  (let ((display (layer-client-display client))
        (done nil))
    (let ((callback (wl:wl-display.sync display)))
      (push (lambda (event &rest arguments)
              (declare (ignore arguments))
              (when (eq event :done) (setf done t)))
            (wl:wl-proxy-hooks callback))
      (loop until done
            do (dispatch-client-event display))))
  client)

;;; -------------------------------------------------------------- opening

(defun open-layer-client (&key (namespace "latticewm-integration"))
  "Connect to the compositor on a display connection of our own.

Binds wl_compositor, wl_shm, wl_output and zwlr_layer_shell_v1 from the
registry, and returns a LAYER-CLIENT with nothing on screen yet -- see
LAYER-CLIENT-CREATE-PANEL.  Signals a plain error when the compositor does not
offer the layer shell, which is a compositor without wlroots' layer shell and
not something this client can talk around."
  (let* ((display (wl:wl-display-connect (or (uiop:getenv "WAYLAND_DISPLAY") "")))
         (client (%make-layer-client display namespace))
         (registry (wl:wl-display.get-registry display)))
    (setf (layer-client-registry client) registry)
    (push (wl:evlambda
            (:global (name interface version)
             (push (list name interface version) (layer-client-globals client)))
            (:global-remove (name) (progn name nil)))
          (wl:wl-proxy-hooks registry))
    (client-roundtrip client)
    (dolist (entry (reverse (layer-client-globals client)))
      (destructuring-bind (name interface version) entry
        (cond
          ((string= interface "wl_compositor")
           (setf (layer-client-compositor client)
                 (wl:wl-registry.bind registry name 'wl:wl-compositor
                                      (min version 4))))
          ((string= interface "wl_shm")
           (setf (layer-client-shm client)
                 (wl:wl-registry.bind registry name 'wl:wl-shm 1)))
          ;; The output is passed to get_layer_surface by name rather than
          ;; left NIL for the compositor to guess: there is one headless
          ;; output, and a panel that named none would still be the
          ;; compositor's choice rather than this test's.
          ((and (string= interface "wl_output")
                (null (layer-client-output client)))
           (setf (layer-client-output client)
                 (wl:wl-registry.bind registry name 'wl:wl-output
                                      (min version 4))))
          ((string= interface "zwlr_layer_shell_v1")
           (setf (layer-client-layer-shell client)
                 (wl:wl-registry.bind registry name 'zwlr-layer-shell-v1 1))))))
    (client-roundtrip client)
    (unless (layer-client-compositor client)
      (error "the compositor offers no wl_compositor"))
    (unless (layer-client-shm client)
      (error "the compositor offers no wl_shm"))
    (unless (layer-client-layer-shell client)
      (error "the compositor offers no zwlr_layer_shell_v1"))
    client))

;;; ------------------------------------------------------------- the surface

(defun make-client-shm-file (size)
  "An anonymous file of SIZE bytes in the runtime directory, unlinked at once."
  (let* ((directory (or (uiop:getenv "XDG_RUNTIME_DIR") "/tmp"))
         (template (format nil "~a/latticewm-layer-client-XXXXXX" directory)))
    (multiple-value-bind (fd path) (sb-posix:mkstemp template)
      (ignore-errors (sb-posix:unlink path))
      (let ((ok nil))
        (unwind-protect
             (progn (sb-posix:ftruncate fd size) (setf ok t) fd)
          (unless ok (ignore-errors (sb-posix:close fd))))))))

(defun layer-client-create-panel (client &key (height 40)
                                         (anchor '(:top :left :right))
                                         (exclusive-zone height)
                                         (layer :top)
                                         (keyboard-interactivity :none))
  "Make one layer surface on CLIENT and map it, and return CLIENT.

HEIGHT is the strip the panel wants, EXCLUSIVE-ZONE how much of the output it
asks the compositor to keep clear of windows (the top edge, because ANCHOR is
the top and both sides).  The width is left to the compositor (set_size's zero)
so that the strip spans whatever the output is.

ANCHOR is a keyword list and LAYER and KEYBOARD-INTERACTIVITY are keywords,
because that is how wayflan's bindings spell an enum: `edges' and every other
bitfield as a list of keywords, the plain ones as one.  A number here is a type
error inside the generated marshaller rather than a value (src/wire/wrappers.lisp
says so where its own enum vocabulary is defined)."
  (let* ((surface (wl:wl-compositor.create-surface
                   (layer-client-compositor client)))
         (panel (zwlr-layer-shell-v1.get-layer-surface
                 (layer-client-layer-shell client)
                 surface
                 (layer-client-output client)
                 layer
                 (layer-client-namespace client))))
    (setf (layer-client-wl-surface client) surface
          (layer-client-panel client) panel
          (layer-client-configured client) nil
          (layer-client-closed client) nil
          (layer-client-width client) 0
          (layer-client-height client) 0)
    (push (wl:evlambda
            (:configure (serial width height)
             (setf (layer-client-configure-serial client) serial
                   (layer-client-width client) width
                   (layer-client-height client) height
                   (layer-client-configured client) t))
            (:closed ()
             (setf (layer-client-closed client) t)))
          (wl:wl-proxy-hooks panel))
    (zwlr-layer-surface-v1.set-size panel 0 height)
    (zwlr-layer-surface-v1.set-anchor panel anchor)
    (zwlr-layer-surface-v1.set-exclusive-zone panel exclusive-zone)
    (zwlr-layer-surface-v1.set-keyboard-interactivity panel keyboard-interactivity)
    (wl:wl-surface.commit surface)
    ;; The first commit is with no buffer: the compositor answers with
    ;; configure, and only then is there a size to make the buffer.
    (client-roundtrip client)
    (unless (layer-client-configured client)
      (error "the layer surface was ~:[not configured~;closed by the compositor~]"
             (layer-client-closed client)))
    (let* ((width (max 1 (layer-client-width client)))
           (height (max 1 (layer-client-height client)))
           (stride (* width 4))
           (size (* stride height))
           (fd (make-client-shm-file size)))
      (zwlr-layer-surface-v1.ack-configure
       panel (layer-client-configure-serial client))
      (setf (layer-client-pool client)
            (wl:wl-shm.create-pool (layer-client-shm client) fd size))
      (ignore-errors (sb-posix:close fd))
      (setf (layer-client-buffer client)
            (wl:wl-shm-pool.create-buffer (layer-client-pool client) 0
                                          width height stride :argb8888))
      (wl:wl-surface.attach surface (layer-client-buffer client) 0 0)
      (wl:wl-surface.damage-buffer surface 0 0 width height)
      (wl:wl-surface.commit surface)
      (client-roundtrip client))
    client))

;;; -------------------------------------------------------------- hanging up

(defun close-layer-client (client)
  "Unmap CLIENT's panel and close its connection to the compositor.

The layer surface is destroyed first, which is what unmaps the wl_surface and
so gives the compositor's usable area back; the roundtrip after it makes sure
the compositor has processed the destroy before the socket goes away, because a
disconnect discards whatever is still sitting in the client's send buffer."
  (when (layer-client-panel client)
    (ignore-errors (zwlr-layer-surface-v1.destroy (layer-client-panel client)))
    (setf (layer-client-panel client) nil))
  (when (layer-client-wl-surface client)
    (ignore-errors (wl:wl-surface.destroy (layer-client-wl-surface client)))
    (setf (layer-client-wl-surface client) nil))
  (when (layer-client-buffer client)
    (ignore-errors (wl:wl-buffer.destroy (layer-client-buffer client)))
    (setf (layer-client-buffer client) nil))
  (when (layer-client-pool client)
    (ignore-errors (wl:wl-shm-pool.destroy (layer-client-pool client)))
    (setf (layer-client-pool client) nil))
  (ignore-errors (client-roundtrip client))
  (ignore-errors (wl:wl-display-disconnect (layer-client-display client)))
  t)

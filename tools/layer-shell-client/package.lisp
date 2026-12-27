;;;; tools/layer-shell-client/package.lisp --- The test client's one package.
;;;;
;;;; The layer-shell protocol is generated into this package, beside the client
;;;; that uses it, the same way src/package.lisp gives the window manager's
;;;; protocols their own packages before the runtime names them.

(defpackage #:latticewm/layer-shell-client
  (:use #:cl)
  (:local-nicknames (#:wl #:xyz.shunter.wayflan.client))
  ;; The core Wayland interfaces the generated layer-shell protocol refers to
  ;; by name: wl_surface is the surface the panel is made on and wl_output is
  ;; the output it is put on.  Imported rather than regenerated, for the
  ;; reason src/package.lisp gives for the same import: two incompatible
  ;; copies of one class is a bug waiting to be written.
  (:import-from #:xyz.shunter.wayflan.client
                #:wl-surface #:wl-output)
  (:export
   #:layer-client
   #:layer-client-p
   #:open-layer-client
   #:layer-client-create-panel
   #:close-layer-client
   #:layer-client-width
   #:layer-client-height
   #:layer-client-globals))

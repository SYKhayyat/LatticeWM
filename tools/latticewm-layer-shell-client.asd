;;;; tools/latticewm-layer-shell-client.asd --- The headless layer-shell client.
;;;;
;;;; A TEST FIXTURE AND NOT PART OF THE WINDOW MANAGER.  LatticeWM binds
;;;; river_layer_shell_v1 and reads river's non_exclusive_area, but nothing in
;;;; the integration suite ever made a layer surface, so the exclusive-zone
;;;; arithmetic -- the one thing a panel asks of a window manager -- was only
;;;; ever exercised by constructing the state the compositor would have sent.
;;;;
;;;; This system is the smallest Wayland client that speaks
;;;; wlr-layer-shell-unstable-v1: it connects on a second display connection,
;;;; binds wl_compositor, wl_shm and the layer shell, makes one surface with an
;;;; exclusive zone and hangs up.  tools/integration.lisp drives it and
;;;; asserts on what the *window manager* did about it.
;;;;
;;;; It lives in its own system, under tools/, because it is not the program:
;;;; the generated protocol bindings here are a client's and go through no
;;;; wire-layer wrapper (gate 22's discipline is about the window manager's
;;;; door to river), and the XML is not vendored into src/protocol/ because
;;;; tests/test-wire-census.lisp holds every XML in that directory to having a
;;;; wrapped request for each request it declares.

(asdf:defsystem "latticewm-layer-shell-client"
  :description "A headless layer-shell client: the integration suite's panel."
  :defsystem-depends-on ("wayflan-client")
  :depends-on ("wayflan-client" (:require "sb-posix"))
  :serial t
  :components
  ((:module "layer-shell-client"
    :serial t
    :components
    ((:file "package")
     (:module "protocol"
      :serial t
      :components
      ((:wayflan-client-impl "wlr-layer-shell-unstable-v1"
        :in-package "LATTICEWM/LAYER-SHELL-CLIENT" :export t)))
     (:file "client")))))

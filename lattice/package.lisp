;;;; lattice/package.lisp --- The lattice extension.
;;;;
;;;; This system depends on LATTICEWM/POLICY and the runtime, and on nothing
;;;; else.  It contains no edit to any file under src/, which is DESIGN D21's
;;;; experiment: if the lattice can be added as an extension — new methods, new
;;;; state on PROPS, a new container kind, no core surgery — then the
;;;; extensibility claim is true and there is proof of it.
;;;;
;;;; The result is written up in FINDINGS.org.

(defpackage #:lattice
  (:use #:cl)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime))
  (:documentation
   "An infinite two-dimensional plane of cells, each holding a split tree.

Each workspace becomes a GRID: cells addressed by integer (X, Y), origin at
(0,0), +X right and +Y up.  The viewport is an N-by-M window over the plane,
and *zoom is the choice of N and M* — 1 cell, 2, 4, 6, 8 — which is the novel
part of the design.  Zoom is normally a mode you enter and leave; here it is a
continuous layout control, one knob replacing both workspace switching and
tiling-layout selection.

    (load-extension \"lattice\")
    (lattice:enable)

Everything the conventional layer does still works inside every cell, and
motion runs straight through the cell boundary as though it were not there.")
  (:export
   ;; coordinates
   #:cell #:cell-x #:cell-y #:cell-equal #:cell-string
   ;; the plane
   #:grid #:make-grid #:grid-cells #:grid-viewport #:grid-names
   #:grid-col-widths #:grid-row-heights #:grid-cell-scales #:grid-bonds
   #:bond-group #:bonded-p #:normalize-bonds #:expand-bonded-movers
   #:col-width #:row-height #:cell-scale #:unset-cell-scale #:uniform-p
   #:plane-state #:apply-plane-state #:collect-planes #:apply-planes
   #:ensure-cell #:occupied-cells #:tidy-grid #:forget-empty-cell #:cell-named-p
   ;; the viewport
   #:viewport #:viewport-origin #:viewport-cols #:viewport-rows
   #:viewport-cells #:viewport-contains-p #:ensure-visible
   #:zoom-index #:set-zoom #:zoom-origin #:cell-rects #:cell-tracks
   ;; the camera's glide: DESIGN's open question, pan animation
   #:*pan-animation* #:*pan-flight* #:*pan-timer-name* #:pan-origin
   #:pan-viewport #:pan-cell-between #:pan-flight-advance #:pan-flight-tick
   #:pan-flight-stop
   ;; the policy
   #:lattice-mixin #:lattice-policy #:lattice-policy-class
   #:*zoom-mode* #:*zoom-ladder* #:*cell-width* #:*cell-height* #:*cell-gap*
   #:*coordinate-overlay* #:*tidy-on-leave*
   #:*coordinate-tint* #:coordinate-hue #:tag-cell
   ;; the Z axis: infinitely many planes, one behind another
   #:*default-viewport* #:*new-workspace-zoom* #:*new-workspace-origin*
   #:*new-workspace-cells* #:*workspace-entry*
   #:cursor-plane #:cursor-grid #:cursor-cell #:cursor-grid-path
   #:workspace-entry-cell #:new-workspace-viewport
   ;; using it
   #:enable #:enable-in #:disable #:enabled-p #:install-lattice-keys
   #:install-lattice-vocabulary
   #:*overlay-scale* #:*overlay-background* #:*overlay-foreground*
   #:*overlay-min-cell* #:cell-label #:draw-coordinate-overlay
   #:*map-threshold* #:*map-background* #:*map-cell-color* #:*map-empty-color*
   #:*map-text-color* #:*map-detail-color* #:*float-box-color* #:map-mode-p #:map-shown-p
   #:draw-map #:draw-map-on
   ;; #38: a glance at the whole plane, drawn over the session so that no
   ;; window is resized for the privilege.
   #:*peek* #:peek-active-p #:peek-begin #:peek-end
   #:peek-viewport #:plane-viewport
   ;; L13/L14: the hold modifier, and what releasing it restores.
   #:*hold-view* #:hold-view-active-p #:hold-overlay-active-p
   #:hold-view-begin #:hold-view-end #:hold-view-dismiss
   ;; L16: DESIGN D1's ephemeral jump labels -- a letter badge per occupied
   ;; cell, and a key grab that expires and always releases.
   #:*jump-label-alphabet* #:*jump-label-timeout* #:*jump-label-background*
   #:*jump-label-foreground* #:*jump-label-scale* #:*jump-label-timer-name*
   #:*jump-label-watch-interval* #:*jump-labels* #:*jump-label-keymaps*
   #:*jump-label-started* #:jump-labels-active-p #:jump-label-cells
   #:jump-label-strings #:jump-label-keymap #:jump-labels-grabbed-p
   #:jump-labels-end #:jump-labels-expire #:jump-labels-begin
   #:jump-label-go #:draw-jump-labels #:draw-jump-labels-on
   ;; #30: the map is a picture with addresses on it, so a click on one is a
   ;; request to go there.
   #:map-cell-at #:map-area #:goto-pointer
   ;; #29: the plane is a thing you can take hold of.
   #:*drag-pan* #:drag-panning-p #:drag-pan-begin #:drag-pan-update
   #:drag-pan-end #:drag-pan-tracking #:drag-pan-released #:cell-pitch
   #:zoom-at-pointer #:*drag-dock* #:cell-holding #:record-drag-dock
   ;; #23: every workspace at once, in miniature.
   #:*preview* #:*preview-background* #:*preview-panel-color*
   #:*preview-here-color*
   #:preview #:preview-off #:preview-active-p #:preview-begin
   #:preview-end #:preview-panels #:preview-panel-at #:preview-columns
   #:preview-claim-press #:draw-preview #:draw-preview-on
   #:draw-coordinate-overlay-on #:copy-viewport
   #:current-grid #:current-cell #:grid-path #:cell-path
   #:goto-cell))

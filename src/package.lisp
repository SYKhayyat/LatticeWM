;;;; package.lisp --- Package structure for LatticeWM.
;;;;
;;;; The package boundaries encode the architecture:
;;;;
;;;;   LATTICEWM/RIVER    generated protocol bindings.  Plumbing.  Policy code
;;;;                      must never call into this package directly — see
;;;;                      LATTICEWM/WIRE for why.
;;;;   LATTICEWM/WAYLAND generated wayland-protocol bindings for the standard
;;;;                      extension protocols (capture, #135).  Plumbing too.
;;;;   LATTICEWM/WIRE     the sequence discipline and one checked wrapper per
;;;;                      generated request.  Still plumbing.
;;;;   LATTICEWM/CORE     the model: nodes, containers, paths, geometry, and
;;;;                      pure tree surgery.  No protocol calls anywhere.
;;;;   LATTICEWM/POLICY   *the extension surface*.  Generic functions and their
;;;;                      docstrings, plus the shipped default methods.  An
;;;;                      extension depends on this package and nothing else.
;;;;   LATTICEWM/RUNTIME  window lifecycle, the placement emitter, keys,
;;;;                      commands, the session.
;;;;   LATTICEWM/USER     the package ~/.config/latticewm/init.lisp is read in.
;;;;                      Everything a user or an extension needs is visible
;;;;                      here without a single prefix.
;;;;
;;;; The dependency arrows run CORE <- POLICY <- RUNTIME, and WIRE <- RUNTIME.
;;;; POLICY never depends on WIRE: a policy decides *where things go*, and the
;;;; runtime decides which protocol sequence that turns into.

(defpackage #:latticewm/river
  (:use #:cl)
  ;; The river protocols refer to core Wayland interfaces without defining
  ;; them: wl_surface for shell surfaces and decorations, wl_output for the
  ;; output a stylus or touchscreen maps to, wl_seat for the seat an input
  ;; device is assigned to.  wayflan already generates the core protocol into
  ;; its own client package, so import the classes rather than generating a
  ;; second, incompatible copy of each here.
  (:import-from #:xyz.shunter.wayflan.client #:wl-surface #:wl-output #:wl-seat)
  (:documentation
   "Generated river protocol bindings, produced by wayflan's scanner from the
vendored XML under src/protocol/.

Do not call anything in here from policy code.  wayflan generates requests as
plain functions rather than generic functions, so the manage/render sequence
discipline cannot be attached to them with DEFMETHOD, and redefining a
generated function in place would be silently reverted by the next scanner
run.  LATTICEWM/WIRE exists to hold that discipline."))

(defpackage #:latticewm/wayland
  (:use #:cl)
  ;; The wayland-protocols this program needed and wayflan does not ship:
  ;; capture sources and copies (#135).  Same reason as LATTICEWM/RIVER for
  ;; importing rather than regenerating: wl_buffer and wl_shm are already
  ;; generated into wayflan's client package, and two incompatible copies of
  ;; one class is a bug waiting to be written.
  (:import-from #:xyz.shunter.wayflan.client
                #:wl-buffer #:wl-callback #:wl-surface #:wl-subsurface
                #:wl-output #:wl-pointer)
  (:documentation
   "Generated wayland-protocol bindings for the extension protocols.

KEPT SEPARATE FROM LATTICEWM/RIVER on purpose: RIVER is one compositor's own
protocol, this is the standard extensions anyone may implement, and the two get
re-vendored on different days (see src/protocol/PINNED).  Nothing here is a
dependency of the model; the runtime binds what the compositor offers and treats
the absence of every global in here as an ordinary state."))

(defpackage #:latticewm/wire
  (:use #:cl)
  (:local-nicknames (#:river #:latticewm/river)
                    (#:wl #:xyz.shunter.wayflan.client)
                    (#:a #:alexandria))
  (:documentation
   "The manage/render sequence discipline, and a checked wrapper for every
generated request.

River splits client-callable state into two disjoint categories.  *Window
management state* — dimensions, fullscreen, keyboard focus, keybindings — may
only be modified during a manage sequence.  *Rendering state* — position,
render order, hide/show, borders, clip boxes — may be modified during either.
Violating this is a hard protocol error that kills the connection.

Rather than encode that per call site, every generated request gets a wrapper
that consults *SEQUENCE* before a single byte reaches the wire, and signals a
continuable SEQUENCE-VIOLATION if the context is wrong.")
  (:export
   ;; the discipline
   #:*sequence*
   #:sequence-violation
   #:sequence-violation-request
   #:sequence-violation-actual
   #:sequence-violation-required
   #:check-sequence
   #:with-manage-sequence
   #:with-render-sequence
   #:*render-legal-in-manage*
   #:request-sequence-class
   #:all-wrapped-requests
   ;; the small vocabulary the runtime uses
   #:wm-manage-finish #:wm-render-finish #:wm-manage-dirty
   #:wm-exit-session #:wm-stop #:wm-get-shell-surface
   #:window-close #:window-propose-dimensions #:window-set-dimension-bounds
   #:window-set-capabilities #:window-set-tiled #:window-use-csd #:window-use-ssd
   #:window-fullscreen #:window-exit-fullscreen
   #:window-inform-maximized #:window-inform-unmaximized
   #:window-inform-fullscreen #:window-inform-not-fullscreen
   #:window-inform-resize-start #:window-inform-resize-end
   #:window-hide #:window-show #:window-set-borders
   #:window-set-clip-box #:window-set-content-clip-box
   #:window-get-node #:window-destroy
   #:node-set-position #:node-place-top #:node-place-bottom
   #:node-place-above #:node-place-below #:node-destroy
   #:seat-focus-window #:seat-clear-focus #:seat-focus-shell-surface
   #:seat-set-xcursor-theme #:seat-pointer-warp
   #:seat-op-start-pointer #:seat-op-end #:seat-get-pointer-binding
   #:output-set-presentation-mode #:output-destroy
   #:layer-shell-get-output #:layer-shell-get-seat
   #:layer-output-set-default #:layer-output-destroy #:layer-seat-destroy
   #:shell-surface-get-node #:shell-surface-destroy
   #:seat-destroy
   #:binding-enable #:binding-disable #:binding-destroy
   #:bindings-seat-destroy #:binding-set-layout-override
   #:pointer-binding-enable #:pointer-binding-disable
   #:bindings-get-seat #:bindings-get-xkb-binding
   #:bindings-seat-ensure-next-key-eaten
   #:bindings-seat-cancel-ensure-next-key-eaten
   #:bindings-seat-modifiers-watch
   ;; touch gestures (#16)
   #:gestures-get-seat #:gestures-seat-destroy #:gestures-seat-get-gesture
   #:gesture-enable #:gesture-disable #:gesture-destroy
   #:gesture-set-direction #:gesture-set-edge #:gesture-set-threshold-motion
   #:gesture-set-threshold-scale
   ;; input configuration: keyboards, mice and touchpads
   #:input-destroy #:input-set-repeat-info #:input-set-scroll-factor
   #:input-map-to-output #:input-assign-to-seat
   #:libinput-destroy #:libinput-set-send-events #:libinput-set-tap
   #:libinput-set-tap-button-map #:libinput-set-drag #:libinput-set-drag-lock
   #:libinput-set-three-finger-drag #:libinput-set-accel-profile
   #:libinput-set-accel-speed #:libinput-set-natural-scroll
   #:libinput-set-left-handed #:libinput-set-click-method
   #:libinput-set-clickfinger-button-map #:libinput-set-middle-emulation
   #:libinput-set-scroll-method #:libinput-set-scroll-button
   #:libinput-set-scroll-button-lock #:libinput-set-dwt #:libinput-set-dwtp
   #:libinput-set-rotation #:libinput-set-calibration-matrix
   #:xkb-create-keymap #:xkb-keymap-destroy #:xkb-keyboard-destroy
   #:xkb-keyboard-set-keymap #:xkb-keyboard-set-layout-by-index
   #:xkb-keyboard-set-layout-by-name
   #:xkb-keyboard-capslock-enable #:xkb-keyboard-capslock-disable
   #:xkb-keyboard-numlock-enable #:xkb-keyboard-numlock-disable
   ;; enums, as plain integers
   #:+mod-none+ #:+mod-shift+ #:+mod-ctrl+ #:+mod-alt+
   #:+mod-mod3+ #:+mod-super+ #:+mod-mod5+
   #:+edges-none+ #:+edge-top+ #:+edge-bottom+ #:+edge-left+ #:+edge-right+
   #:+edges-all+
   #:+cap-window-menu+ #:+cap-maximize+ #:+cap-fullscreen+ #:+cap-minimize+
   #:+caps-all+ #:+protocol-modifier-bits+
   #:color-component #:premultiplied-rgba #:clamp-unit #:clamp-int32))

(defpackage #:latticewm/core
  (:use #:cl)
  (:local-nicknames (#:a #:alexandria))
  (:documentation
   "The model.  Nodes, the container protocol, paths, pure geometry and pure
tree surgery.

Nothing in this package touches the protocol, the compositor, or any global
state.  All of it is unit-testable without a compositor, and all of it is
deliberately decomposed so that policy can redirect it.")
  (:export
   ;; rectangles
   #:rect #:make-rect #:rect-x #:rect-y #:rect-w #:rect-h
   ;; #123: the one spelling of "a float with no better size", used by the
   ;; class's initform and by the no-output fallback alike.
   #:make-default-float-rect #:*default-float-width* #:*default-float-height*
   #:rect-p #:copy-rect #:rect-right #:rect-bottom #:rect-contains-p
   #:rect-intersect #:rect-empty-p #:rect-equal #:rect-inset #:rect-center
   #:rect-union
   #:divide-rect
   ;; directions
   #:+directions+ #:direction-p #:direction-axis #:direction-sign
   #:opposite-direction #:direction-horizontal-p #:direction-vertical-p
   #:direction-for
   ;; nodes
   #:node #:props #:prop #:node-id #:node-label
   #:leaf #:leaf-window #:make-leaf #:leaf-empty-p
   #:container #:children #:weights #:container-p #:sequential-container
   #:split #:split-axis #:make-split
   #:stack #:stack-selected #:make-stack
   ;; the container protocol.  REPLACE-CHILD was here for the life of the
   ;; project and was never defined anywhere — a DEFGENERIC that does not exist,
   ;; on the advertised surface, which nothing could see because the container
   ;; protocol had no generated document and no membership test.  It has both
   ;; now; see model/surface.lisp.  (SETF CHILD-AT) is what it would have been.
   #:container-addresses #:child-at #:remove-child #:insert-child
   #:address-equal #:container-count
   #:map-nodes #:find-node-if #:node-leaves #:node-windows #:node-window-count
   #:leaf-holding #:duplicate-windows
   #:copy-node #:copy-node-slots #:node-signature #:node-empty-p #:simplify-node
   #:default-address #:empty-pane-p
   #:container-alternatives-p #:container-selection #:container-splits-along-p
   #:visible-node
   #:serialize-node #:deserialize-node
   #:node-extra-facts #:restore-node-extra-facts
   #:*insertion-weight-function* #:default-insertion-weight
   #:insertion-weight-for
   ;; the container protocol, describing itself.  The sibling of
   ;; LATTICEWM/POLICY's extension surface, and it exists for the same reason:
   ;; a surface documented by hand rots, and one generated from the image
   ;; cannot.
   #:container-protocol-p #:container-protocol-generics
   #:undocumented-container-generics #:container-surface
   #:print-container-surface #:+container-protocol-extras+
   #:generic-description #:method-description #:specializer-name
   #:print-generic-descriptions #:accessor-generic-p #:node-lineage-p
   ;; paths
   #:resolve-path #:resolve-chain #:path-valid-p #:node-path-to
   #:node-contains-p
   #:parent-path #:path-last #:path-append #:path-equal
   ;; weights.  Read through WEIGHTS, changed through ADJUST-WEIGHT; WEIGHT-AT,
   ;; SET-WEIGHT and NORMALIZED-WEIGHTS were here with no caller, no test and no
   ;; document, and gate 16 is what asks now.
   #:adjust-weight
   ;; surgery: pure functions on a root, returning (values root path)
   #:tree-remove-at #:tree-replace-at
   #:tree-split-at #:tree-swap #:tree-move #:tree-transplant
   #:default-split-join-p
   #:repair-path #:first-leaf-path #:last-leaf-path #:leaf-paths
   #:next-leaf-path #:previous-leaf-path
   ;; windows.  The class is model state; the runtime fills it from protocol
   ;; events and owns the proxy, but policy has to be able to ask a window
   ;; about itself, and policy may not depend on the runtime.
   #:window #:window-proxy #:window-identifier #:window-app-id #:window-title
   #:window-width #:window-height #:window-parent-window #:window-live-p
   #:window-min-width #:window-min-height #:window-max-width #:window-max-height
   #:window-floating-p #:window-minimized-p #:window-fullscreen-p
   #:window-pinned-p
   #:window-decoration-hint #:window-rect #:window-tags #:window-home-path
   #:window-preferred-size
   #:window-capture-sessions #:window-captured-p
   ;; input devices.  Model state for the same reason a window is: policy has
   ;; to be able to ask a device what it is before deciding how to configure
   ;; it, and policy may not depend on the runtime.
   #:input-device #:input-device-proxy #:input-device-libinput
   #:input-device-keyboard #:input-device-name #:input-device-kind
   #:input-device-capabilities #:input-device-capability
   #:input-device-settings #:input-device-setting
   #:input-device-matches-p #:+input-device-types+
   ;; the world
   #:world #:world-root #:world-cursor #:world-cursors #:world-outputs #:world-inputs
   #:world-scratchpad
   ;; A world's props are reached through PROPS, the same accessor a node's are:
   ;; it is one slot on two classes on purpose, so a rule written against a node
   ;; works against the world.  WORLD-PROPS was the accessor's name before that
   ;; and stayed in this list after the rename, exported and denoting nothing --
   ;; REPLACE-CHILD fifty lines above, found the same way and fixed the same way.
   ;; Gate 16 is the thing that will not let it happen a third time.
   #:world-floats #:make-world #:world-focused-float #:world-forget-seat
   #:float-of-window #:float-placed-rect
   #:floating-window #:float-anchor #:float-rect #:float-window #:float-node
   #:output #:output-proxy #:output-rect #:output-name #:output-scale
   #:window-state #:window-state-name
   #:output-share-group #:output-share-rect #:share-follower-p
   #:share-siblings-p #:refresh-share-rects
   #:output-capture-sessions #:output-captured-p #:world-captures
   #:world-node-at #:world-leaf-at #:world-window-at #:world-focus-window
   #:world-window-count #:copy-float-record #:copy-float-records
   #:current-workspace #:workspace-path #:world-workspaces))

(defpackage #:latticewm/policy
  (:use #:cl)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:a #:alexandria))
  ;; INTERNED AND NOT EXPORTED.  policy/keymap.lisp defines it and the lattice
  ;; reads it to bind its own motion keys the same way the shipped keymap does;
  ;; the runtime DEFPACKAGE imports it, and :IMPORT-FROM needs a symbol that
  ;; already exists.  Publishing it would make it a promise, which it is not --
  ;; gate 16 would then require a document to name it.
  (:intern #:+direction-keys+)
  (:documentation
   "THE EXTENSION SURFACE.

Every decision the window manager makes that a user might plausibly want to
change is a generic function declared here, with a docstring stating its
contract.  src/policy/protocol.lisp contains generics and docstrings only —
not one method — so that it can be read in a single sitting and used as the
map of what is changeable.

The shipped behaviour lives in src/policy/conventional.lisp as methods on
CONVENTIONAL-POLICY.  To change any of it, write a DEFMETHOD from outside.
You never edit this package.")
  (:export
   ;; policy objects and tier-0 options
   #:policy #:conventional-policy #:*policy* #:current-policy #:policy-name
   #:define-option #:option #:option-documentation #:all-options
   #:option-default #:option-boundp #:option-readers #:option-reader-name
   #:option-shadows #:option-shadow-name #:options-by-generic #:option-print-name
   ;; the tier-0 values themselves.  Every P1 fork in the design is here.
   #:*gaps* #:*outer-gaps* #:*border-width*
   #:*focused-border-color* #:*unfocused-border-color* #:*empty-pane-color*
   #:*cursor-border-color*
   #:*spawn-mode* #:*split-axis* #:*new-child-side*
   #:*collapse-degenerate-splits* #:*move-into-occupied* #:*focus-after-close*
   #:*float-dialogs* #:*focus-follows-mouse* #:*focus-new-windows*
   #:*float-fixed-size-limit* #:*window-rules* #:+window-rule-keys+
   #:window-matches-rule-p #:check-window-rule #:node-window-prop
   #:*empty-pane-keys* #:*float-fraction* #:*float-minimum-size* #:*smart-gaps*
   ;; --- layout ---------------------------------------------------------
   #:layout-children #:layout-node #:window-dimensions #:gravity
   #:gaps #:border-width #:border-color #:border-state #:border-color-for
   #:visible-p #:render-order
   #:clip-rect #:outer-rect #:reserved-space #:run-reserve-hooks
   #:*solo-windows* #:solo-window #:output-solo-window #:solo-node-p
   #:output-content #:default-workspace-for #:ensure-workspaces-for-outputs
   #:+snap-places+ #:snap-place-p #:snap-rect
   #:echo-content #:cursor-place-name #:window-name #:name-of-window
   #:cell-picture
   ;; --- motion and focus -----------------------------------------------
   #:step-address #:entry-address #:motion-escapes-p
   #:focus-after-remove #:on-focus-change #:focus-target
   #:*focus-history-size* #:focus-history-of #:focus-history-cursor
   #:focus-history-step #:focus-history-entries #:forget-focus-history
   #:find-motion-target #:move-cursor #:jump-cursor #:descend-to-leaf
   #:repair-cursor #:motion-rects #:best-aligned-address
   #:mru-path #:node-rect #:place-node
   ;; --- structure ------------------------------------------------------
   #:spawn-target #:*spawn-target* #:set-spawn-target #:clear-spawn-target
   #:spawn-target-latch #:note-spawn-target-used #:*spawn-target-used-p*
   #:split-axis-for #:new-child-side #:should-collapse-p
   #:move-into-occupied #:insertion-weight
   ;; what a workspace is made of.  The Z axis of "lattices one behind
   ;; another" is this generic and nothing else.
   #:make-workspace #:*new-workspace*
   ;; the split mechanism, as policy rather than as a TYPEP
   #:container-axis #:equalize-container #:tab-siblings #:resize-container
   #:*resize-amount*
   #:join-existing-split-p #:split-join-predicate
   ;; logging, and the boundary every policy method is called behind
   #:logmsg #:note-once #:guarded #:best-effort #:with-abandon
   #:install-debugger-hook #:*debug-on-error*
   #:*log-level* #:*log-stream* #:+log-levels+
   #:*log-file* #:*log-max-bytes* #:*log-keep* #:*log-to-stderr*
   #:default-log-file #:resolved-log-file #:close-log-file #:log-backtrace
   #:log-line #:add-emergency-thunk #:*emergency-thunks*
   #:run-emergency-thunks
   ;; the command registry.  §extensibility-real: "the command registry
   ;; is a user interface rather than an implementation detail".
   #:defcommand #:command #:find-command #:all-commands #:run-command
   #:command-name #:command-symbol #:command-documentation #:command-function
   #:command-lambda-list #:command-interactive #:command-interactive-p
   #:command-no-key
   #:command-arguments #:*commands* #:undocumented-commands
   #:*last-command* #:*not-repeatable*
   #:*command-wrappers* #:add-command-wrapper #:remove-command-wrapper
   #:*command-source* #:*command-cursor-function*
   #:*command-observed-function*
   #:*seat*
   #:define-argument-type #:argument-type #:argument-type-name
   #:argument-type-prompt #:argument-type-candidates
   #:argument-type-parser #:argument-type-documentation #:*argument-types*
   ;; text, as it reads: where a summary ends, where a line breaks,
   ;; what a truncation looks like -- decisions, not drawing
   #:summary-of #:truncate-text #:wrap-text #:split-lines #:split-words #:substitute-arguments
   ;; the five values people change on their first day
   #:*terminal* #:*editor* #:*browser* #:*file-manager* #:*modifier*
   ;; keysyms, key specs and keymaps.  The keymap is the most
   ;; user-edited object in the system; dispatching it is the runtime's.
   #:keysym-named
   #:keysym-name
   #:parse-key
   #:kbd
   #:key-to-string
   #:keymap
   #:make-keymap
   #:keymap-entries
   #:keymap-parent
   #:keymap-name
   #:define-key
   #:lookup-key
   #:keymap-keys
   #:all-bound-keys
   ;; The shipped keymap.  It lived in runtime/config.lisp beside the code
   ;; that finds $XDG_CONFIG_HOME, which is not where a reader looks for
   ;; "how are the keys decided" -- see policy/keymap.lisp.
   #:install-default-keymap
   #:modifier-string
   #:bindable-keys
   #:*shift-map* #:shifted-character #:*warn-on-rebinding*
   #:*keyboard-layout* #:*shift-maps* #:register-shift-map #:find-shift-map
   #:shift-map-names #:current-shift-map #:command-repeatable-p
   ;; input devices: the hardware half of input policy.  River hands the
   ;; window manager the machine's keyboards, mice and touchpads and expects
   ;; it to configure them, because nothing else on the system will.
   #:input-settings #:keyboard-layout-for
   #:option-settings #:apply-input-rules #:*input-rules*
   #:*tap-to-click* #:*tap-and-drag* #:*drag-lock* #:*natural-scroll*
   #:*left-handed* #:*middle-emulation* #:*disable-while-typing*
   #:*click-method* #:*scroll-method* #:*scroll-button*
   #:*accel-profile* #:*accel-speed* #:*scroll-factor*
   #:*repeat-rate* #:*repeat-delay* #:*numlock*
   #:*xkb-layout* #:*xkb-variant* #:*xkb-options* #:*xkb-model* #:*xkb-rules*
   ;; the six protocols POLICY implements
   #:layout-policy #:appearance-policy #:motion-policy
   #:structure-policy #:lifecycle-policy #:input-policy
   #:+policy-protocols+ #:policy-lineage-p
   ;; hooks: noticing that something happened
   #:*hooks*
   #:*hook-documentation*
   #:*hook-arguments*
   #:defhook
   #:add-hook
   #:remove-hook
   #:run-hooks
   #:all-hooks
   #:hook-arguments
   #:lambda-list-arity
   #:accepted-arity
   #:arity-accepts-p
   #:*warn-on-undeclared-hooks*
   #:*keymap*
   #:*pending-keymap*
   #:*help-visible*
   #:modifier-mask
   #:modifier-names
   #:*modifier-aliases*
   #:+modifier-order+
   #:+named-keysyms+
   ;; *ECHO-MESSAGE* is the policy's variable (see src/policy/appearance.lisp),
   ;; exported here rather than from the runtime's list: two export lines for
   ;; one symbol is how it came to be reported as two variables with one name
   ;; (#129).  The exports never disagreed -- R:NOTIFY writes this symbol
   ;; because the runtime package uses this package -- but a list that names the
   ;; same object twice reads as though there were two.
   #:*echo-message* #:current-message
   #:keymap-choices
   #:pending-keymap-segments
   ;; how the system describes itself, as generics rather than defuns
   #:binding-description
   #:help-entries
   #:keys-running
   #:command-help-rows
   #:welcome-rows
   ;; appearance: the widget layer's decisions, moved out of src/runtime/
   #:font #:font-p #:make-font #:font-name #:font-width #:font-height
   #:font-first-code #:font-glyphs #:font-stride
   #:*fonts* #:*default-font* #:register-font #:find-font #:font-names
   #:*keys-hint* #:*keymap-ever-opened* #:keys-hint
   #:*ui-font* #:font-for #:glyph-row #:font-text-width #:font-text-height
   #:*echo-area* #:*echo-height* #:*echo-scale* #:*echo-position*
   #:*echo-background* #:*echo-foreground* #:*echo-accent* #:*echo-divider*
   #:*echo-message-seconds*
   #:*minibuffer-prompt-color* #:*minibuffer-completion-color*
   #:*minibuffer-caret-color* #:*minibuffer-candidates-shown* #:*history-length*
   #:*help-columns* #:*help-background* #:*help-key-color* #:*help-text-color*
   #:*help-scale*
   #:*show-empty-panes* #:*empty-pane-hint* #:*empty-outline-color*
   #:*empty-hint-color* #:*overlay-buffer-idle* #:overlay-buffer-idle-p
   ;; --- window lifecycle -----------------------------------------------
   #:on-window-open #:on-window-close #:should-float-p #:on-minimize
   #:on-restore #:window-capabilities #:decoration-mode
   #:default-float-rect #:window-rule-for
   ;; --- input ----------------------------------------------------------
   #:key-unbound #:on-key #:pointer-focus #:capture-keys #:capture-wanted-p
   #:watched-modifiers #:modifiers-changed
   #:*readline-chords*
   #:pointer-drag-rect #:pointer-resize-edges #:pointer-press
   ;; #19: which new windows may take the cursor, and the evidence for it.
   #:*focus-steal-policy* #:*focus-quiet-seconds* #:may-take-focus-p
   #:same-application-p #:dialog-p #:*last-user-activity*
   #:note-user-activity #:focus-quiet-p
   ;; #16: the gesture table, as a table -- the runtime applies the plans.
   #:*gestures* #:gesture-spec-p #:gesture-trigger #:gesture-plans
   #:gesture-add #:gesture-remove #:gesture-table-names #:gesture-command-of
   #:parse-gesture-spec #:gesture-spec-text #:gesture-scale-for
   ;; #9: easing and the transition table.  The *shape* of an animation is
   ;; policy and a pure function of elapsed time; the clock is the runtime's.
   ;; #11: the keys can be handed back to applications, keeping one way back.
   #:*keys-suspended* #:keys-suspended-p #:give-keys-away #:take-keys-back
   #:way-back-key
   ;; #1: what a relative workspace step does at the far end.
   #:*workspace-nav* #:grow-workspace-nav-p
   ;; #5: what a recorder must not replay -- a look, not a move.
   #:*view-commands* #:view-command-p
   #:ease #:+animation-curves+ #:*animations* #:animation-for
   #:animation-key #:animation-transitions #:animation-forget
   #:animation-progress #:animation-finished-p #:*animation-duration*
   #:*animation-curve*
   #:+gesture-directions+ #:+gesture-edges+ #:+gesture-pinches+
   #:+gesture-swipe-distance+ #:+gesture-pinch-scale+
   #:+pointer-buttons+ #:pointer-button-code #:*pointer-bindings*
   #:*click-to-focus* #:*click-to-raise* #:*float-on-drag*
   #:*honour-client-move-requests* #:*pointer-resize-minimum* #:*pointer-snap*
   ;; --- reading from the user -------------------------------------------
   #:complete-candidates #:argument-type-for #:*argument-naming-convention*
   #:subsequence-match-p #:rank-candidates
   ;; --- stacks / workspaces --------------------------------------------
   #:stack-visible-address #:container-label #:container-role
   #:container-role-name #:world-role-name
   ;; --- introspection --------------------------------------------------
   ;; GENERIC-DESCRIPTION was here and is in LATTICEWM/CORE now, with the two
   ;; helpers it is built from: describing a CLOS generic knows nothing about
   ;; policy, and the container protocol needs the identical description.
   #:policy-generic-p #:policy-generics #:extension-surface
   #:print-extension-surface #:print-hook-surface #:undocumented-generics
   #:*motion-reference-rect*
   ;; --- the screens, and where you last were on each -------------------
   #:output-workspace #:output-showing #:output-in-direction
   #:*motion-crosses-outputs* #:cross-to-output
   #:*remember-place* #:remembered-place))

(defpackage #:latticewm/runtime
  (:use #:cl)
  ;; The two container-protocol generics whose *methods* live here.  They are
  ;; declared in model/node.lisp with the rest of the protocol and imported so
  ;; that `r:serialize-node' keeps resolving -- the lattice specializes both,
  ;; and the whole point of moving the declaration was to change where the
  ;; obligation is documented, not to break the extension that meets it.
  (:import-from #:latticewm/core
   #:serialize-node
   #:deserialize-node)
  ;; Imported rather than prefixed at every call site.  The command registry
  ;; and the logging boundary moved to LATTICEWM/POLICY -- see PLAN §log5 --
  ;; and importing them means the move cost zero edits in the four hundred
  ;; places that use LOGMSG, GUARDED and DEFCOMMAND.  They are re-exported
  ;; below as well, so `r:defcommand' keeps resolving for the lattice.
  (:import-from #:latticewm/policy
   #:defcommand
   #:command
   #:find-command
   #:all-commands
   #:run-command
   #:command-name
   #:command-symbol
   #:command-documentation
   #:command-function
   #:command-lambda-list
   #:command-interactive
   #:command-interactive-p
   #:command-no-key
   #:command-arguments
   #:command-repeatable-p
   #:*command-wrappers*
   #:add-command-wrapper
   #:remove-command-wrapper
   #:*command-source*
   #:*command-cursor-function*
   #:*seat*
   #:*last-command*
   #:*not-repeatable*
   #:*commands*
   #:undocumented-commands
   #:define-argument-type
   #:argument-type
   #:argument-type-name
   #:argument-type-prompt
   #:argument-type-candidates
   #:argument-type-parser
   #:argument-type-documentation
   #:*argument-types*
   #:logmsg
   #:note-once
   #:guarded
   #:best-effort
   #:with-abandon
   #:install-debugger-hook
   #:*log-level*
   #:*log-stream*
   #:+log-levels+
   #:substitute-arguments
   #:*hooks*
   #:*hook-documentation*
   #:*hook-arguments*
   #:defhook
   #:add-hook
   #:remove-hook
   #:run-hooks
   #:all-hooks
   #:hook-arguments
   #:*warn-on-undeclared-hooks*
   #:keysym-named
   #:keysym-name
   #:parse-key
   #:kbd
   #:key-to-string
   #:keymap
   #:make-keymap
   #:keymap-entries
   #:keymap-parent
   #:keymap-name
   #:define-key
   #:lookup-key
   #:keymap-keys
   #:all-bound-keys
   #:install-default-keymap
   #:modifier-string
   ;; Not exported from either package: the lattice reads it as
   ;; r::+direction-keys+ to bind its own motion keys the same way, and
   ;; importing it here is what keeps that spelling working now that the
   ;; keymap lives in policy/.  It is INTERNed by the policy DEFPACKAGE
   ;; rather than exported, because DEFPACKAGE's :IMPORT-FROM needs the
   ;; symbol to exist before policy/keymap.lisp is compiled.
   #:+direction-keys+
   #:*keymap*
   #:*pending-keymap*
   #:*help-visible*
   #:modifier-mask
   #:modifier-names
   #:*modifier-aliases*
   #:+modifier-order+
   #:+named-keysyms+
   ;; no *ECHO-MESSAGE* here: it is the policy's, exported there.  See #129.
   #:keymap-choices
   #:pending-keymap-segments
   #:binding-description
   #:help-entries
   #:keys-running
   #:command-help-rows
   #:welcome-rows
   #:*terminal* #:*editor* #:*browser* #:*file-manager* #:*modifier*
   #:summary-of #:truncate-text #:wrap-text #:split-lines #:split-words)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    ;; W is the wire discipline; WP is the protocol the wire
                    ;; discipline does not cover.  Two prefixes rather than one
                    ;; because the distinction the two packages exist for is
                    ;; exactly "checked sequence" versus "generated request",
                    ;; and a shared prefix would hide which one a call is.
                    (#:w #:latticewm/wire)
                    (#:wp #:latticewm/wayland)
                    (#:river #:latticewm/river)
                    (#:wl #:xyz.shunter.wayflan.client)
                    (#:a #:alexandria))
  (:documentation
   "The parts that talk to river: window lifecycle, the placement emitter,
keybindings, the command registry, and the session loop.")
  (:export
   ;; the live session
   #:*world* #:*server* #:server #:seat #:primary-seat #:default-seat
   #:seat-key #:call-as-seat #:seat-focused #:server-manager
   #:server-display #:server-seats #:server-running #:*session-end* #:seat-proxy
   #:window-of-proxy #:all-windows #:all-outputs #:current-output
   ;; OUTPUT-SHOWING-WORKSPACE was here and is P:OUTPUT-SHOWING now, so that
   ;; motion -- which has to ask the same question and may not call the runtime
   ;; -- asks it of the one function that answers it.
   #:output-at #:output-for-rect #:output-of-window #:pointer-binding-pressed
   #:node-rect-now
   #:overlay-for #:all-overlays #:destroy-overlay #:forget-overlays-for-output
   #:hide-overlays #:overlay-kind #:overlay-output #:overlay-name
   #:overlay-visible-p #:destroy-canvas #:canvas-width #:canvas-height
   ;; the frame clock: when drawing is worth anything.  See DRAW-WHEN-READY.
   #:draw-when-ready #:overlay-frame #:forget-frame
   #:current-node #:current-leaf #:current-window #:current-path
   #:workspace-stack #:grow-workspaces-to #:show-workspace
   ;; #10: an extension that lays out a fresh plane asks the same two questions
   ;; the key does -- grow the list, then show it -- so the command is exported
   ;; rather than reimplemented from three model calls at the call site.
   #:new-workspace
   #:focused-window #:in-wm-thread-p
   #:window-river-node #:guarded #:best-effort #:with-abandon
   ;; the batch selection.  A list of windows marked for one operation, kept
   ;; in the runtime because it is a UI gesture rather than a property of the
   ;; layout, and emptied by the batch verb that consumes it.
   #:*selection* #:selected-windows #:mark-selected #:clear-selected
   #:float-window-now #:unfloat-window #:minimize-window #:restore-window
   #:focus-behaviour #:snap-window
   #:raise-window #:lower-window #:float-window-of
   #:float-away-from-tree #:transition-window #:*window-transitions*
   #:*focus-override* #:with-focus-on #:focused-window
   #:request-fullscreen #:rebind-keys #:request-manage #:after-command
   ;; #16: touch gestures.  EXPORTS FOR THE WIRE HALF so an extension can reach
   ;; the same objects the runtime made, and for the sync a test drives.
   #:server-touch-gestures #:server-gestures-dirty #:sync-gestures
   #:gesture-seat-of #:attach-gesture-seat #:detach-gesture-seat
   #:gesture-moved #:gesture-scaled #:gesture-fingers-changed
   ;; #12: profiles.  The directory and the two verbs are the surface an
   ;; extension or a status line needs; the commands are reachable by name.
   ;; #9: the frame clock.  Overlays are the only thing a window manager can
   ;; fade -- a client cannot animate another client's surface.
   #:+frame-interval+ #:start-animation #:stop-animation #:animation-value
   #:animation-elapsed #:animation-clock-running-p #:stop-all-animations
   #:animate-frame #:overlay-alpha #:faded-color
   ;; #11: the report, exposed because an extension drawing a bar wants the
   ;; same answer the report's page has.
   #:shortcut-rows #:shortcut-summary #:shortcut-first-line
   #:*start-suspended*
   ;; #132: the pin table, exported because an init.lisp writes it directly.
   #:*workspace-pins* #:pinned-output-for #:pinned-output-name
   ;; #134: any container can change kind, keeping its children.
   #:define-container-kind #:remove-container-kind #:container-kind-names
   #:container-kind-registered-p
   #:container-kind-description #:restyle-container #:cursor-container
   #:kind-name #:kind-argument
   ;; Window pixels (#135).
   #:capture-window #:capture-window-async #:capture-available-p #:capture-report
   #:pixels-checksum #:pixels #:pixels-width #:pixels-height
   #:pixels-data #:toplevel #:toplevel-app-id #:toplevel-title #:toplevel-closed
   #:match-toplevel #:server-toplevels
   #:*startup-profile* #:*profiles-directory*
   #:profiles-directory #:profiles-directory-name
   #:profile-names #:profile-path #:profile-name-p #:profile-exists-p
   #:load-profile #:write-profile #:delete-profile #:*current-profile*
   #:option-changes #:profile-forms
   ;; #6: the hidden set.  No new state -- the scratchpad was already the
   ;; answer three files give; these are the report and the picker.
   #:hidden-windows #:hidden-applications #:hidden-return-place
   #:hidden-picker-entries #:show-hidden-window
   ;; #7: a group is a tag.  The noun already existed; these are the verbs that
   ;; make `act on all of them' one command.
   #:group-windows
   #:gesture-finished #:gesture-fired
   #:call-in-wm-thread #:in-wm #:start-swank #:*swank-port*
   ;; things that happen because time passed rather than because a client
   ;; said something.  See ADD-TIMER.
   #:add-timer #:remove-timer #:*poll-interval*
   ;; pointer-driven management
   #:start-pointer-op #:end-pointer-op #:apply-pointer-delta
   #:pointer-op #:pointer-op-kind #:pointer-op-window #:pointer-op-rect
   #:seat-pointer-op #:seat-pointer-window #:seat-pointer-x #:seat-pointer-y
   #:window-under-pointer #:focus-window-from-pointer #:seat-of-proxy
   #:attach-pointer-bindings
   ;; layer shell: panels, bars, wallpapers and lockers
   #:*honour-exclusive-zones* #:layer-shell-holds-keyboard-p
   #:layer-reserved-edges #:set-default-layer-output #:seat-layer-focus
   #:load-config #:config-file #:config-directory #:write-sample-config
   #:sample-config #:data-directories #:data-subdirectory
   #:valid-data-name-p #:data-file #:register-data-registry
   #:extension-loaded-p #:load-extension #:executable-directory
   #:cannot-start #:connect-to-compositor #:emergency-shutdown
   #:install-default-keymap #:install-vocabulary
   #:print-options #:print-commands #:print-keymap
   #:main #:all-hooks #:defhook
   ;; commands
   #:defcommand #:command #:find-command #:all-commands #:run-command
   #:command-name #:command-symbol #:command-documentation #:command-function
   #:command-lambda-list #:command-interactive #:command-no-key
   #:*last-command* #:*not-repeatable*
   ;; interactive arguments
   #:define-argument-type #:argument-type #:argument-type-name
   #:argument-type-prompt #:argument-type-candidates #:argument-type-parser
   #:argument-type-documentation #:command-arguments #:command-interactive-p
   #:call-interactively #:read-arguments #:split-words #:labelled-names
   ;; keys
   #:keymap #:make-keymap #:*keymap* #:keymap-entries #:keymap-parent
   #:keymap-name #:keymap-keys #:all-bound-keys #:keysym-name #:keysym-named
   #:parse-key #:kbd #:define-key #:lookup-key #:key-to-string
   ;; the loop
   #:start #:quit #:relayout #:mark-dirty #:compute-layout #:output-contents
   #:do-windows
   #:spawn #:notify #:*log-level* #:logmsg #:*server* #:*spawn-directory*
   #:overlay #:make-canvas #:canvas-fill #:canvas-rect #:canvas-blit
   #:canvas-text #:picture-fit #:argb
   #:ensure-overlay #:overlay-commit #:overlay-hide #:overlay-rect
   #:overlay-drew #:canvas-drawn #:surface-damage
   ;; Measurement without a screenshot: what the session says it is showing,
   ;; and what its own surfaces have painted (runtime/screen.lisp), and the
   ;; flight recorder of what happened and how long it took (journal.lisp).
   #:screen-state #:screen-text #:screen-probe #:screen-diff
   #:journal #:journal-clear
   #:text-width #:text-height
   #:server-compositor #:server-shm
   #:*help-visible* #:help-entries #:binding-description #:truncate-text
   #:read-string #:reading-p #:end-prompt #:prompt-segments #:echo-segments #:history #:history-push
   #:summary-of #:wrap-text #:show-help-page #:keys-running #:warp-pointer
   ;; fonts from disk
   #:load-psf #:read-file-bytes #:current-font
   ;; welcome
   #:welcome #:welcome-rows #:welcome-marker #:maybe-show-welcome
   ;; The tier-0 options declared in this package.  Every one of these is a
   ;; value the user is *told* to set — the starter init.lisp names
   ;; *TERMINAL* explicitly — and a config file is read in LATTICEWM/USER,
   ;; which inherits this package.  An unexported option is therefore not a
   ;; missing convenience: (setf *terminal* "alacritty") in a config file
   ;; interns a brand new symbol in LATTICEWM/USER and silently changes
   ;; nothing at all, which is the worst of the three possible outcomes.
   #:*cursor-theme* #:*cursor-size* #:*welcome-on-first-run*
   #:*unfloat-returns-home* #:*save-interval-seconds*
   #:*undo-depth* #:*undo-coalesce-seconds* #:*ipc-socket* #:*ipc-timeout-seconds*
   #:*swank-interface* #:*honour-exclusive-zones* #:*announce-capture*
   ;; undo.  NOTE-LAYOUT-SETTLED is the published name now: an extension that
   ;; opens a *fourth* door -- a socket of its own, a timer, a second REPL --
   ;; calls it, and its layout changes become recoverable like everyone
   ;; else's.  WITH-UNDO and RECORD-UNDO are gone; they were the shape that
   ;; put the copy before the test that decided whether to keep it.
   #:undo #:redo #:undo-history #:note-layout-settled #:snapshot-layout
   #:undo-baseline #:reset-undo-baseline #:*undo-label*
   #:layout-snapshot #:undo-ring #:redo-ring #:restore-snapshot
   ;; tags and named scratchpads
   #:tag-window #:untag-window #:jump-to-tag #:gather-tag
   #:scratchpad-put #:scratchpad-show #:scratchpad-toggle
   #:list-scratchpads #:list-tags
   ;; #15: a claim names an application rather than a window, so it survives
   ;; the window it was about.
   #:scratchpad-claim #:scratchpad-unclaim #:list-scratchpad-claims
   #:claim-scratchpad #:unclaim-scratchpad #:claim-window #:claim-for
   #:install-scratchpad-claims #:scratchpad-claim-names
   #:ensure-scratchpad-claims #:*scratchpad-claims*
   #:load-scratchpad-claims #:save-scratchpad-claims
   #:all-tags #:windows-tagged #:window-tagged-p #:normalize-tag
   #:all-scratchpads #:scratchpad-windows #:focus-existing-window
   ;; input devices: keyboards, mice, touchpads.  The commands are exported
   ;; for the same reason the options are -- a configuration file is read in
   ;; LATTICEWM/USER, and (list-inputs) there has to resolve to this one.
   #:input-devices #:list-inputs #:reload-input #:set-input
   #:keyboard-layout #:next-keyboard-layout
   #:apply-input-configuration #:apply-keyboard-layout #:mark-inputs-dirty
   #:wl-output-named #:input-setting-property #:+libinput-settings+
   ;; the control socket
   #:start-ipc-server #:stop-ipc-server #:ipc-socket-path #:ipc-evaluate
   #:call-in-wm-thread-sync #:check-config
   #:*manage-warn-seconds* #:*manage-timeout-seconds*
   ;; hooks, imported from POLICY above and re-exported so that
   ;; `r:add-hook' keeps resolving -- the lattice uses it.
   #:add-hook #:remove-hook #:run-hooks #:*hooks* #:defhook
   #:all-hooks #:hook-arguments #:*hook-documentation* #:*hook-arguments*
   #:*warn-on-undeclared-hooks*
   ;; state
   #:close-window-later #:run-shutdown-once
   #:on-events #:declare-handled-events #:all-handled-events
   #:save-state #:load-state #:save-state-soon #:state-file
   ;; The write that replaces instead of truncating.  #88 built it for the
   ;; core's own state file and left it private; the extensions hold user data
   ;; in files of their own and were still truncating them in place, so the
   ;; pair is published and they are its readers (their saves are the callers).
   #:call-with-replacement-file #:temporary-state-path
   #:read-data-form #:read-data-forms
   #:serialize-node #:deserialize-node #:read-node
   #:serialize-children #:deserialize-children
   #:window-facts #:restore-window-facts))

(defpackage #:latticewm/user
  (:use #:cl #:latticewm/core #:latticewm/policy #:latticewm/runtime)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime)
                    (#:w #:latticewm/wire))
  (:documentation
   "The package a user's init.lisp — and most extensions — are read in.

It inherits LATTICEWM/CORE, LATTICEWM/POLICY and LATTICEWM/RUNTIME wholesale,
so a config file can say

    (defmethod should-float-p ((p policy) (win window))
      (or (call-next-method) (equal (window-app-id win) \"pavucontrol\")))

with no package prefixes anywhere."))

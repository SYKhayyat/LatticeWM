;;;; lattice/commands.lisp --- Zoom, pan, jump, and turning the plane on.

(in-package #:lattice)

(defun current-grid ()
  "The grid the cursor is inside, or NIL.

Searches the cursor's ancestor chain rather than assuming the plane sits at
any particular depth, so a grid nested inside a split inside another grid
works — which is not a feature anybody asked for, but is free, and its being
free is the sign the container abstraction is right.

CURSOR-GRID with the world supplied.  Two names for one walk because the
commands here always mean the live world and the policy methods are handed one,
and a policy method reaching for R:*WORLD* is how a method stops working in a
test."
  (cursor-grid r:*world*))

(defun current-cell ()
  "The address of the cell the cursor is in, or NIL."
  (cursor-cell r:*world*))

(defun grid-path ()
  "The path of the enclosing grid, or NIL.

The grid CURRENT-GRID means, which it did not used to be: this walked forwards
and answered about the outermost plane while CURRENT-GRID walked backwards and
answered about the innermost.  See CURSOR-PLANE."
  (cursor-grid-path r:*world*))

(defun cell-path (address &optional (grid-path (grid-path)))
  "The world path of cell ADDRESS.

Always use this rather than (list address).  A cell address is *relative to its
grid*, and the grid is not the root — it sits inside the workspace stack — so a
bare (list address) resolves against the root and names a workspace index that
does not exist.  That is the single easiest mistake to make when writing a
window rule, and it fails with a confusing message about a stack."
  (append grid-path (list address)))

(defmacro with-grid ((grid) &body body)
  "Run BODY with GRID bound to the enclosing grid, or do nothing.

Answers what BODY answers, so a caller -- a test, a wrapper, M-x recording
what happened -- sees the value the command computed rather than the NIL
MARK-DIRTY happens to return."
  `(let ((,grid (current-grid)))
     (when ,grid
       (multiple-value-prog1 (progn ,@body)
         (r:mark-dirty)))))

;;; ==================================================================
;;; ZOOM
;;; ==================================================================

(r:defcommand zoom-out (&optional (steps 1))
  "Show more of the plane: 1 cell, then 2, then 4, 6, 8, and on.

Pure view control.  Stepping out and back in returns to exactly the previous
state, because zoom changes nothing about the layout — only how much of it you
are looking at.  That is DESIGN D7's central ruling and the reason zoom feels
like a camera rather than a command.

Note what it costs, because it is not free and cannot be made free: there is
no scaling primitive anywhere in the river protocol, so every zoom step gives
every visible window new dimensions.  Terminals rewrap.  Browsers reflow.  This
is why zoom is not animated — it would relayout every window every frame."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((focus (current-cell)))
      (set-zoom grid (+ (zoom-index (grid-viewport grid)) steps) :focus focus))))

(r:defcommand zoom-in (&optional (steps 1))
  "Show less of the plane, down to a single cell filling the screen."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (zoom-out (- steps)))

(r:defcommand zoom-reset ()
  "Back to one cell, filling the screen."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid) (set-zoom grid 0 :focus (current-cell))))

(r:defcommand zoom-to (cols rows)
  "Show exactly COLS by ROWS cells, whether or not that is on the ladder."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((viewport (grid-viewport grid))
          (focus (current-cell)))
      (leave-fullscreen-for-viewport-change)
      (pan-flight-stop)
      (setf (viewport-cols viewport) (max 1 cols)
            (viewport-rows viewport) (max 1 rows))
      (when focus
        (setf (viewport-origin viewport) (zoom-origin focus cols rows))
        (ensure-visible grid focus)))))

(r:defcommand zoom-fit ()
  "Zoom out just far enough to show everything that has a window in it."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((cells (occupied-cells grid)))
      (when cells
        (let ((min-x (reduce #'min cells :key #'cell-x))
              (max-x (reduce #'max cells :key #'cell-x))
              (min-y (reduce #'min cells :key #'cell-y))
              (max-y (reduce #'max cells :key #'cell-y))
              (viewport (grid-viewport grid)))
          (leave-fullscreen-for-viewport-change)
          (pan-flight-stop)
          (setf (viewport-cols viewport) (1+ (- max-x min-x))
                (viewport-rows viewport) (1+ (- max-y min-y))
                (viewport-origin viewport) (cell min-x min-y)))))))

;;; ==================================================================
;;; PAN
;;; ==================================================================

(r:defcommand pan (direction &optional (cells 1))
  "Move the viewport DIRECTION without moving the cursor.

'Where am I standing?', as against zoom's 'how much can I see?'.  The same
amount stays visible; a different part of the plane is under it.

Panning is cheap — it is set_position only, no resize — which is why panning
is the motion this program animates (see *PAN-ANIMATION*) and zooming is not."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let* ((viewport (grid-viewport grid))
           (dx (if (c:direction-horizontal-p direction)
                   (* cells (c:direction-sign direction)) 0))
           (dy (if (c:direction-vertical-p direction)
                   (* cells (- (c:direction-sign direction))) 0)))
      (leave-fullscreen-for-viewport-change)
      (pan-viewport grid
                    (cell (+ (cell-x (viewport-origin viewport)) dx)
                          (+ (cell-y (viewport-origin viewport)) dy))))))

(r:defcommand pan-to-cursor ()
  "Bring the viewport back to wherever the cursor is.

The escape hatch for having panned away and lost yourself, which is the
failure mode a zooming interface has to have an answer for."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((focus (current-cell)))
      (when focus (ensure-visible grid focus)))))

;;; ==================================================================
;;; JUMPING — DESIGN D1's four layers of addressing
;;; ==================================================================

(defun goto-cell (address &key (create t))
  "Put the cursor in the cell at ADDRESS.

ONE CURSOR-PLANE CALL RATHER THAN TWO WALKS, because the grid and the path to
it have to be the *same* grid: this created the cell in one plane and jumped
the cursor into another for as long as anybody nested one plane inside
another."
  (multiple-value-bind (grid ignored base) (cursor-plane r:*world*)
    (declare (ignore ignored))
    (when grid
      (when create (ensure-cell grid address))
      (when (c:child-at grid address)
        (ensure-visible grid address)
        (p:jump-cursor (p:current-policy) r:*world*
                       (append base (list address)))
        (r:mark-dirty)
        address))))

(r:defcommand goto (x y)
  "Jump to the cell at coordinate X, Y.  Negative coordinates are ordinary.

DESIGN D1 layer 4.  Coordinates are displayed everywhere and typeable as a
jump target, but they are the escape hatch rather than the interface —
relative motion is the overwhelming majority of real navigation, and durable
names are the layer humans actually remember."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (goto-cell (cell x y)))

(r:defcommand name-cell (name)
  "Give the current cell a durable name, so it can be jumped to by it.

DESIGN D1 layer 3.  `code', `mail', `scratch'.  Names, not numbers: numbers
are for the machine and for the escape hatch, and a name is what you actually
remember three days later."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((address (current-cell)))
      (when address
        (setf (gethash name (grid-names grid)) address)
        (let ((node (c:child-at grid address)))
          (when node (setf (c:node-label node) name)))
        name))))

(r:defcommand goto-name (name)
  "Jump to the cell named NAME."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (let* ((grid (current-grid))
         (address (and grid (gethash name (grid-names grid)))))
    (when address (goto-cell address))))

(r:defcommand goto-next-occupied (direction)
  "Skip to the next cell in DIRECTION that actually holds something.

The spreadsheet Ctrl+Arrow idiom.  DESIGN D3 makes this the *modified* motion
and plain single-cell motion the default, because zoom-out is the primary
orientation tool and keeping default motion distance-predictable preserves
muscle memory.  This is one modifier away for when you are crossing a gap."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let* ((from (current-cell))
           (dx (if (c:direction-horizontal-p direction)
                   (c:direction-sign direction) 0))
           (dy (if (c:direction-vertical-p direction)
                   (- (c:direction-sign direction)) 0)))
      (when from
        (loop with here = (cell (+ (cell-x from) dx) (+ (cell-y from) dy))
              repeat 1000
              for node = (c:child-at grid here)
              when (and node (not (c:node-empty-p node)))
                do (goto-cell here :create nil)
                   (return here)
              do (setf here (cell (+ (cell-x here) dx) (+ (cell-y here) dy))))))))

;;; ==================================================================
;;; MOVING THINGS BETWEEN CELLS
;;; ==================================================================

(r:defcommand move-to-cell (x y &key (follow t))
  "Move the focused pane to the cell at X, Y.

If that cell is empty the pane becomes its whole contents; if it is occupied
the pane joins as a split, which is the shipped answer to move-onto-occupied
and the only one that never destroys structure."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (move-path-to-cell (c:world-cursor r:*world*) x y :follow follow))

(defun move-path-to-cell (from x y &key follow)
  "Move the pane at path FROM to the cell at X, Y, on the plane FROM is in.

FROM rather than the cursor so that BATCH-MOVE-TO-CELL can move a window that
is not the focused one without walking the cursor across the plane first."
  (multiple-value-bind (grid ignored base) (cursor-plane r:*world*)
    (declare (ignore ignored))
    (let ((target (cell x y)))
      (when (and grid (> (length from) (length base)))
        (ensure-cell grid target)
        (let ((to (append base (list target))))
          (multiple-value-bind (root landed)
              (c:tree-move (c:world-root r:*world*) from to :join :split)
            (setf (c:world-root r:*world*) root)
            (if follow
                (progn (ensure-visible grid target)
                       (p:jump-cursor (p:current-policy) r:*world* landed))
                (p:repair-cursor (p:current-policy) r:*world* from))
            (r:mark-dirty)
            landed))))))

(r:defcommand batch-move-to-cell (x y)
  "Move every selected pane into the cell at X, Y of the plane you are on.

The cell is read in the *current* plane even for windows marked elsewhere: a
batch verb needs one destination, and 'the cell I am looking at' is the only
one the person pressing the key can see.  Panes already in that cell are left
alone rather than reported as failures — a selection is a broad gesture and
half of it being where you are sending it is not an error."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (multiple-value-bind (grid ignored base) (cursor-plane r:*world*)
    (declare (ignore ignored))
    (let ((target (cell x y))
          ;; The window, not the leaf: TREE-MOVE rebuilds the nodes on its way,
          ;; so an old leaf object is no longer in the tree.
          (start (r:current-window))
          (moved 0))
      (when grid
        (ensure-cell grid target)
        (dolist (window (r:selected-windows))
          (let* ((root (c:world-root r:*world*))
                 (leaf (c:leaf-holding root window))
                 (from (and leaf (c:node-path-to root leaf))))
            ;; ALREADY THERE IS NOT A MOVE.  TREE-MOVE onto a node's own address
            ;; is the one thing it must refuse, and skipping it here keeps a
            ;; batch from stopping halfway on something the user cannot see.
            (let ((address (and from (> (length from) (length base))
                                (nth (length base) from))))
              (when (and from
                         (not (equal address target))
                         (r:guarded "batch-move-to-cell"
                           (move-path-to-cell from x y :follow nil)))
                (incf moved))))))
      ;; BACK ON THE LEAF YOU WERE STANDING IN.  MOVE-PATH-TO-CELL repairs the
      ;; cursor from each source path, which is right for one move and a tour
      ;; of every cell for a batch.
      (let* ((root (c:world-root r:*world*))
             (leaf (and start (c:leaf-holding root start))))
        (p:jump-cursor (p:current-policy) r:*world*
                       (or (and leaf (c:node-path-to root leaf))
                           (c:repair-path root (c:world-cursor r:*world*)))))
      (r:clear-selected)
      (r:notify "moved ~d selected window~:p to cell ~d,~d" moved x y)
      moved)))

(r:defcommand move-cell (direction &key (follow t))
  "Move the focused pane one cell DIRECTION."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (let ((from (current-cell)))
    (when from
      (let ((dx (if (c:direction-horizontal-p direction)
                    (c:direction-sign direction) 0))
            (dy (if (c:direction-vertical-p direction)
                    (- (c:direction-sign direction)) 0)))
        (move-to-cell (+ (cell-x from) dx) (+ (cell-y from) dy) :follow follow)))))

(defun combine-side (direction)
  "Which side of the current cell the DIRECTION neighbour joins on when it is
folded into a split: LEFT and UP go before, RIGHT and DOWN after."
  (if (member direction '(:left :up)) :before :after))

(r:defcommand split-cell (axis)
  "Subdivide the current cell into two real cells: an empty one beside it.

The coordinate-space analogue of the pane SPLIT.  A pane split stays inside
one cell; the lattice's answer to 'put a second window next to this one' is a
second cell.  :HORIZONTAL puts the new empty cell to the right, :VERTICAL
above it, and the cursor moves into it so the next window you open lands
there.  An existing *empty* neighbour is treated as the half already made —
the cursor just steps into it — and an occupied one refuses, because there is
nothing to subdivide and somebody is already standing there."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell)))
      (when here
        (let* ((horizontal (eq axis :horizontal))
               (next (if horizontal
                         (cell (1+ (cell-x here)) (cell-y here))
                         (cell (cell-x here) (1+ (cell-y here)))))
               (occupant (c:child-at grid next)))
          (cond
            ((and occupant (not (c:node-empty-p occupant)))
             (r:notify "already a cell ~a" (if horizontal "to the right" "above")))
            (t
             (ensure-cell grid next)
             (p:jump-cursor (p:current-policy) r:*world*
                            (cell-path next))
             next)))))))

(defun split-target (grid here axis)
  "The address the empty half of HERE along AXIS would go to, or NIL.

NIL when that neighbour already holds something: there is nothing to subdivide
and somebody is already standing there.  An existing *empty* neighbour is the
half already made, and its address is the answer."
  (let* ((horizontal (eq axis :horizontal))
         (next (if horizontal
                   (cell (1+ (cell-x here)) (cell-y here))
                   (cell (cell-x here) (1+ (cell-y here)))))
         (occupant (c:child-at grid next)))
    (when (or (null occupant) (c:node-empty-p occupant))
      next)))

(r:defcommand split-cell-at (x y &optional (axis :horizontal))
  "Split the cell at coordinate X, Y into two cells: an empty one beside it.

The coordinate twin of SPLIT-CELL, which splits the cell you are standing in.
Here the cell is named: X, Y is the one split, wherever the cursor happens to
be, and AXIS says which way the new empty half goes — :HORIZONTAL to the right,
:VERTICAL above.  Coordinates that hold no cell yet are made first, because a
cell on a sparse plane is a coordinate somebody stood in rather than something
that had to pre-exist; an existing *occupied* neighbour refuses for the same
reason SPLIT-CELL's does.  The cursor steps into the new half so the next
window you open lands there."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :number :axis)
  (with-grid (grid)
    (let* ((here (cell x y))
           (next (split-target grid here axis)))
      (cond
        ((null next)
         (r:notify "already a cell ~a"
                   (if (eq axis :horizontal) "to the right" "above")))
        (t
         (ensure-cell grid here)
         (ensure-cell grid next)
         (p:jump-cursor (p:current-policy) r:*world* (cell-path next))
         next)))))

(r:defcommand split-cell-into (count &optional (axis :horizontal))
  "Split the current cell into COUNT cells in a line along AXIS.

SPLIT-CELL makes one empty cell beside this one; this makes COUNT-1 of them, so
a single cell becomes COUNT cells side by side (:HORIZONTAL) or stacked
(:VERTICAL).  The cell you are in keeps everything it holds and the new cells
are empty panes; the cursor steps into the last one made, the same place
SPLIT-CELL leaves it.  Refuses whole — creating nothing — when any coordinate
the split would need already holds something, and does nothing at all for a
COUNT below two."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :axis)
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((< count 2) here)
        (t
         (let* ((horizontal (eq axis :horizontal))
                (targets (loop for step from 1 below count
                               collect (if horizontal
                                           (cell (+ (cell-x here) step) (cell-y here))
                                           (cell (cell-x here) (+ (cell-y here) step)))))
                (blocked (find-if (lambda (address)
                                    (let ((occupant (c:child-at grid address)))
                                      (and occupant (not (c:node-empty-p occupant)))))
                                  targets)))
           (cond
             (blocked
              (r:notify "cell ~a is in the way" (cell-string blocked)))
             (t
              (dolist (address targets) (ensure-cell grid address))
              (let ((last (car (last targets))))
                (p:jump-cursor (p:current-policy) r:*world* (cell-path last))
                last)))))))))

(r:defcommand combine-cells (direction)
  "Merge the current cell with its DIRECTION neighbour into one cell.

The inverse of SPLIT-CELL.  The current cell survives and absorbs the
neighbour: an empty neighbour simply goes away, and an occupied one joins as
a split inside the current cell — the same ':join :split' answer MOVE-TO-CELL
ships for moving onto an occupied cell, and the only one that never destroys
structure.  Refuses when there is no neighbour cell at all."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell)))
      (when here
        (let ((other (cell-step here direction))
              (base (grid-path)))
          (if (null (c:child-at grid other))
              (r:notify "no cell to combine with")
              (let ((other-node (c:child-at grid other)))
                (cond
                  ((c:node-empty-p other-node)
                   (c:remove-child grid other))
                  (t
                   (multiple-value-bind (root ignored)
                       (c:tree-move (c:world-root r:*world*)
                                    (append base (list other))
                                    (append base (list here))
                                    :axis (c:direction-axis direction)
                                    :side (combine-side direction)
                                    :join :split)
                     (declare (ignore ignored))
                     (setf (c:world-root r:*world*) root))
                   (c:remove-child grid other)))
                (p:repair-cursor (p:current-policy) r:*world*
                                 (append base (list here)))
                t)))))))

(defun swap-cells-at (grid here other &key (follow t))
  "Exchange GRID's cells at HERE and OTHER, whatever they hold.

FOLLOW is what every swap until now did: the cursor follows the window it was
standing in to OTHER, where the current cell's contents went.  Without it the
cursor is repaired from the *node* it was standing on, so swapping two cells
somewhere else leaves the cursor where it is — and swapping the cell you are
standing in takes you with your own window rather than dropping you somewhere
arbitrary.

Returns T: once both coordinates hold a cell the exchange is always possible,
and which coordinates those are is the caller's question rather than this
function's."
  (declare (ignore grid))
  (let ((base (grid-path)))
    (multiple-value-bind (root focus)
        (if follow
            (c:tree-swap (c:world-root r:*world*)
                         (append base (list here))
                         (append base (list other)))
            (c:tree-swap (c:world-root r:*world*)
                         (append base (list here))
                         (append base (list other))
                         :focus-path (c:world-cursor r:*world*)))
      (setf (c:world-root r:*world*) root)
      (p:repair-cursor (p:current-policy) r:*world* focus)
      t)))

(r:defcommand swap-cell (direction)
  "Exchange the contents of the current cell and its DIRECTION neighbour.

The coordinate-space analogue of the pane SWAP: two subtrees trade places and
nothing else moves.  The cursor follows the window.  Refuses when there is no
neighbour cell to swap with."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell)))
      (when here
        (let ((other (cell-step here direction)))
          (if (null (c:child-at grid other))
              (r:notify "no cell to swap with")
              (swap-cells-at grid here other)))))))

(r:defcommand swap-cells (x y)
  "Exchange the contents of the current cell and the cell at X, Y.

The coordinate version of SWAP-CELL: SWAP-CELL works on the neighbour in a
direction, this on a named coordinate.  Refuses when there is no cell at X, Y."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell))
          (other (cell x y)))
      (when here
        (if (null (c:child-at grid other))
            (r:notify "no cell at ~a to swap with" (cell-string other))
            (swap-cells-at grid here other))))))

(r:defcommand swap-cell-with (name)
  "Exchange the contents of the current cell and the cell named NAME.

The named counterpart of SWAP-CELL: SWAP-CELL trades places with the neighbour
in a direction and SWAP-CELLS with a coordinate, this one with the cell you
gave a durable name — the addressing layer that survives having walked away
and forgotten where.  NAME is a name from this plane's table, set by
NAME-CELL.  The cursor follows the window it was standing in to NAME's
coordinate, exactly as the direction and coordinate forms do.  Refuses when
nothing on this plane answers to NAME, when the name is this cell's own, and
when the coordinate the name points at holds no cell."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell))
          (other (gethash name (grid-names grid))))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((null other) (r:notify "no cell is named ~a" name))
        ((cell-equal here other) (r:notify "~a is the cell you are in" name))
        ((null (c:child-at grid other))
         (r:notify "the name ~a points at no cell" name))
        (t (swap-cells-at grid here other))))))

(r:defcommand swap-cell-pair (x1 y1 x2 y2)
  "Exchange the contents of the two cells at X1, Y1 and X2, Y2.

The two-coordinate form of SWAP-CELLS: neither cell has to be the one the
cursor is in, so two things on the plane can trade places without walking over
to either.  The cursor stays on the pane it was standing on — which moves
with its cell when that was one of the two — rather than being dragged to a
cell it had nothing to do with.  Refuses when either coordinate holds no cell,
and when both name the same one."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :number :number :number)
  (with-grid (grid)
    (let ((a (cell x1 y1))
          (b (cell x2 y2)))
      (cond
        ((cell-equal a b) (r:notify "a cell cannot be swapped with itself"))
        ((null (c:child-at grid a))
         (r:notify "no cell at ~a to swap with" (cell-string a)))
        ((null (c:child-at grid b))
         (r:notify "no cell at ~a to swap with" (cell-string b)))
        (t (swap-cells-at grid a b :follow nil))))))

;;; ==================================================================
;;; TARGETING THE WHOLE CELL FOR THE NEXT SPAWN
;;; ==================================================================

(defun cell-name-at (grid address)
  "The name GRID's table gives ADDRESS, or NIL.

Linear over the names, because a plane has a handful and the alternative is a
second table mapping address to name, which is a second copy that can disagree
after a rename — the same reason the saved state derives names rather than
storing them."
  (loop for name being the hash-keys of (grid-names grid)
          using (hash-value at)
        when (cell-equal at address)
          return name))

(r:defcommand target-here-cell (&optional (count 1))
  "The next COUNT windows open inside the current cell, splits and all.

TARGET-HERE targets the focused *pane*, which is right when you want the next
window beside the one you are reading.  This targets the *cell*: the next
window joins the cell's own split rather than subdividing the pane you are
standing in, and an empty cell simply receives it.  The difference only shows
in a cell that holds more than one pane, which is exactly when it matters."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number)
  (let ((address (current-cell)))
    (cond
      ((null address) (r:notify "the cursor is not in a cell"))
      (t
       (let ((path (cell-path address)))
         (p:set-spawn-target path :count count)
         (r:notify "the next ~d window~:p will open in cell ~a"
                   (max 1 count)
                   (or (cell-name-at (current-grid) address)
                       (cell-string address)))
         path)))))

(defun target-cell-in-direction (kind direction)
  "Point the next window at the cell KIND places in DIRECTION from the cursor.

KIND is :NEXT-TO or :OUTER-EDGE, and the two commands below differ only in
which cell that is.  The cell is created now rather than when the window
arrives: SPAWN-TARGET-LATCH drops a latch naming nothing, and an empty pane
waiting to be filled is exactly what a D13 hole is for."
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        (t
         (let* ((address (ecase kind
                           (:next-to (cell-step here direction))
                           (:outer-edge (outer-edge-cell grid here direction))))
                (path (cell-path address)))
           (ensure-cell grid address)
           (p:set-spawn-target path)
           (r:notify "the next window will open in cell ~a"
                     (or (cell-name-at grid address) (cell-string address)))
           path))))))

(r:defcommand spawn-next-to (direction)
  "The next window opens in the cell adjacent to this one in DIRECTION.

DESIGN D14's *next to* placement, as a command: a one-shot answer for when
the configured default is something else.  The adjacent cell may be empty,
occupied, or not yet exist — the plane is infinite, and the three are the same
arrival.  To make it the default instead, configure *SPAWN-MODE* as
(:NEXT-TO :RIGHT)."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (target-cell-in-direction :next-to direction))

(r:defcommand spawn-outer-edge (direction)
  "The next window opens just outside the occupied region, in DIRECTION.

DESIGN D14's *outer edge* placement, as a command: where NEXT-TO names the
cell next door, this names the cell beyond every occupied one, aligned with
the cursor's row or column.  Two occupied cells side by side put an OUTER
EDGE spawn in the cell after the second, however many windows the first
holds.  To make it the default, configure *SPAWN-MODE* as
(:OUTER-EDGE :DOWN)."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (target-cell-in-direction :outer-edge direction))

;;; ==================================================================
;;; SENDING A PANE TO A NAMED CELL ON ANOTHER WORKSPACE
;;; ==================================================================
;;
;; SEND-TO-WORKSPACE LANDS WHERE THE WORKSPACE'S ENTRY-ADDRESS SAYS, which is
;; the honest answer to 'send this somewhere over there' and the wrong answer to
;; 'send this to mail'.  Names are D1's third addressing layer and they were
;; plane-local: GOTO-NAME reads the current grid's table and nothing else, so a
;; cell you named on workspace 3 could only be reached by travelling to
;; workspace 3 and naming it again.
;;
;; The move itself is the same TREE-MOVE call SEND-TO-WORKSPACE makes; what is
;; new is resolving the destination from the *target* grid's name table instead
;; of from a direction, and that is all it should be.

(defun first-grid (node)
  "The first grid at or under NODE, or NIL.

A workspace made by the lattice is a grid, so this is usually the node itself.
The descent matters for a workspace that holds a plane inside a split, and for
an extension that wraps workspaces in a container of its own: the destination
of a cell-addressed send is 'the plane in this workspace', however deep the
workspace's shape puts it."
  (or (typecase node (grid node))
      (and (typep node 'c:container)
           (loop for address in (c:container-addresses node)
                 for child = (c:child-at node address)
                 for found = (and child (first-grid child))
                 when found return found))))

(defun resolve-cell-designator (grid designator)
  "The address DESIGNATOR names in GRID, or NIL.

A string is looked up in GRID's name table and a CONS of two integers is a
coordinate (which is what CELL returns, so an address works too) -- so the
REPL can say (send-to-cell 3 `mail`), (send-to-cell 3 (cons 2 1)) or
(send-to-cell 3 (cell 2 1)) and all three mean a place.  A string that names nothing on that
plane is a refusal rather than a guess: sending a window to the nearest thing
with a similar name is how somebody's editor ends up on the wrong screen."
  (typecase designator
    (string (gethash designator (grid-names grid)))
    (cons (let ((x (car designator)) (y (cdr designator)))
            (when (and (integerp x) (integerp y))
              (cell x y))))
    (t nil)))

(r:define-argument-type :cell "cell: "
  :documentation "A cell name on this plane, or a coordinate written x,y."
  ;; The names of THIS plane, which is the only table a prompt can honestly
  ;; offer.  SEND-TO-CELL may be sending to another plane's name, so the prompt
  ;; also takes free text; the completion list is a starting point rather than
  ;; a constraint.
  :candidates (let ((grid (current-grid)))
                (when grid
                  (loop for name being the hash-keys of (grid-names grid)
                        collect name)))
  :parse (lambda (text)
           (let ((text (string-trim " " text)))
             (if (position #\, text)
                 (let* ((comma (position #\, text))
                        (x (parse-integer text :end comma))
                        (y (parse-integer text :start (1+ comma))))
                   (cell x y))
                 text))))

(r:defcommand send-to-cell (workspace cell-or-name &key (follow nil))
  "Move the focused pane into the cell named CELL-OR-NAME on WORKSPACE.

WORKSPACE counts from one, like `workspace 3'.  CELL-OR-NAME is a name from
that plane's table or a coordinate written X,Y.  The pane arrives *in* the
cell — replacing its contents when it is empty just as MOVE-TO-CELL and
SEND-TO-WORKSPACE do, joining as a split when it is not — rather than beside
the plane, which is the bug SEND-TO-WORKSPACE's descend-to-leaf path exists to
avoid.

FOLLOW takes you with it, selecting the workspace and landing on the pane,
which is what makes this usable as 'go there and put this in it' from one key.
Without it the cursor is repaired where the pane came from and the echo area
says where the window went — the pair every send verb uses."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :cell)
  (let* ((stack (r:workspace-stack))
         (from (r:current-path))
         (index (max 0 (1- workspace))))
    (cond
      ((or (null stack) (null from) (<= (length from) 1))
       (r:notify "there is nowhere to send this window"))
      (t
       (let* ((workspace-node (r:grow-workspaces-to stack index))
              (grid (first-grid workspace-node)))
         (cond
           ((null grid)
            (r:notify "workspace ~d does not hold a lattice" (1+ index)))
           (t
            (let ((address (resolve-cell-designator grid cell-or-name)))
              (cond
                ((null address)
                 (r:notify "workspace ~d has no cell ~a"
                           (1+ index) cell-or-name))
                (t
                 (ensure-cell grid address)
                 (let* ((base (c:node-path-to (c:world-root r:*world*) grid))
                        (to (append base (list address))))
                   (multiple-value-bind (root landed)
                       (c:tree-move (c:world-root r:*world*) from to
                                    :join (p:move-into-occupied
                                           (p:current-policy) r:*world*
                                           from to))
                     (setf (c:world-root r:*world*) root)
                     (if follow
                         (progn
                           (setf (c:container-selection stack) index)
                           (p:jump-cursor (p:current-policy) r:*world* landed))
                         (progn
                           (p:repair-cursor (p:current-policy) r:*world* from)
                           (r:notify "sent to ~a on workspace ~d"
                                     (if (stringp cell-or-name)
                                         cell-or-name
                                         (cell-string address))
                                     (1+ index))))
                     (r:mark-dirty)
                     landed))))))))))))

;;; ==================================================================
;;; WHOLE CELLS — the subtree, not the pane you happen to be in
;;; ==================================================================
;;
;; EVERY VERB ABOVE ADDRESSES A PANE.  MOVE-TO-CELL and SWAP-CELL are tree
;; operations on the *cursor's leaf*, so walking into a cell that holds a
;; three-way split and moving it takes one of the three windows with you and
;; leaves the other two behind.  That is the right default — motion is
;; pane-sized, because that is the size a keystroke changes — but it is not the
;; whole vocabulary: 'this cell goes there' is an intention the plane has no
;; verb for, and the plane is the unit people point at.
;;
;; The surgery already takes any node by path, so nothing in the model had to
;; change; what was missing was commands that resolve the *cell node* rather
;; than the leaf the cursor is standing in.

(defun cell-subtree (grid address)
  "The node GRID holds at ADDRESS, or NIL.

Named rather than (c:child-at grid address) for the three commands below, which
all mean 'the cell as a unit' and read better saying so."
  (and grid address (c:child-at grid address)))

(defun region-bounds (x0 y0 x1 y1)
  "The rectangle X0, Y0 to X1, Y1 as (MIN-X MIN-Y MAX-X MAX-Y), whichever way round."
  (list (min x0 x1) (min y0 y1) (max x0 x1) (max y0 y1)))

(defun cell-in-bounds-p (address bounds)
  "True when ADDRESS lies inside BOUNDS (MIN-X MIN-Y MAX-X MAX-Y)."
  (destructuring-bind (min-x min-y max-x max-y) bounds
    (and (<= min-x (cell-x address) max-x)
         (<= min-y (cell-y address) max-y))))

(defun combine-direction (from to)
  "Which direction TO lies in from FROM, for COMBINE-SIDE and DIRECTION-AXIS.

A diagonal neighbour has to be joined one way or the other; the horizontal
axis wins, because reading order is left to right before top to bottom and the
split will be read in that order."
  (cond ((> (cell-x to) (cell-x from)) :right)
        ((< (cell-x to) (cell-x from)) :left)
        ((> (cell-y to) (cell-y from)) :up)
        (t :down)))

(r:defcommand combine-all (&optional x0 y0 x1 y1)
  "Merge every cell in the region into the cell the cursor is in.

The plane-wide counterpart of COMBINE-CELLS, which folds one neighbour in.
Each other cell's whole subtree is folded into the current cell as a split on
the side it was standing on, in reading order, and the coordinate it came from
is left a hole — D13's ordinary object, which TIDY sweeps up.  Nothing is
closed and nothing is dropped: every window that was in the region ends up in
the one cell.  With no arguments the region is the whole plane; with X0 Y0 X1
Y1 it is the rectangle those corners name, whichever way round you gave them."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :number :number :number)
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        (t
         (let* ((base (grid-path))
                (bounds (and x0 y0 x1 y1 (region-bounds x0 y0 x1 y1)))
                (others (remove-if (lambda (address)
                                     (or (cell-equal address here)
                                         (and bounds (not (cell-in-bounds-p address bounds)))))
                                   (occupied-cells grid))))
           (cond
             ((null others)
              (r:notify "there is nothing to combine with"))
             (t
              (let ((standing (c:resolve-path (c:world-root r:*world*)
                                              (c:world-cursor r:*world*)))
                    (moved 0))
                (ensure-cell grid here)
                (dolist (other others)
                  (let ((direction (combine-direction here other)))
                    (multiple-value-bind (root ignored)
                        (c:tree-move (c:world-root r:*world*)
                                     (append base (list other))
                                     (append base (list here))
                                     :axis (c:direction-axis direction)
                                     :side (combine-side direction)
                                     :join :split)
                      (declare (ignore ignored))
                      (setf (c:world-root r:*world*) root)
                      (incf moved))))
                (p:jump-cursor (p:current-policy) r:*world*
                               (or (and standing
                                        (c:node-path-to (c:world-root r:*world*)
                                                        standing))
                                   (c:repair-path (c:world-root r:*world*)
                                                  (append base (list here)))))
                (r:notify "combined ~d cell~:p into ~a" moved (cell-string here))
                moved)))))))))

(defun cell-flat-p (node)
  "True when NODE is one pane already, or one tab group of panes.

A tab group holding a split is not flat: the split is still a split, and it is
what FLATTEN-CELL is for."
  (or (typep node 'c:leaf)
      (and (typep node 'c:stack)
           (every (lambda (address)
                    (typep (c:child-at node address) 'c:leaf))
                  (c:container-addresses node)))))

(r:defcommand flatten-cell ()
  "Remove every split inside the current cell, keeping every window.

A cell may hold a tree of splits; flattening turns that tree into one tab
group — one pane on screen, every window still in the cell's own tab list.
Tabs rather than a single pane because a Wayland window has one rectangle: the
windows cannot all be shown at once without splits, so the flat form of a cell
holding more than one of them is the tab group.  Nothing is closed, moved to
another cell or dropped: the set of windows in the cell is the same before and
after, which is what stops 'remove the splits' from being a synonym for 'close
everything'.  A cell that is one pane, or already one flat tab group, is left
alone."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        (t
         (let ((node (cell-subtree grid here)))
           (cond
             ((null node) (r:notify "there is no cell here"))
             ((cell-flat-p node)
              (r:notify "cell ~a has no splits in it" (cell-string here)))
             (t
              (let* ((root (c:world-root r:*world*))
                     (standing (c:resolve-path root (c:world-cursor r:*world*)))
                     (leaves (c:node-leaves node))
                     (selected (or (position standing leaves :test #'eq) 0)))
                ;; The name lives on the cell node's label, and the state file
                ;; re-derives GRID-NAMES from it; a fresh stack with a NIL
                ;; label would lose the name at the next load.
                (let ((stack (c:make-stack leaves selected)))
                  (setf (c:node-label stack) (c:node-label node))
                  (setf (c:child-at grid here) stack))
                (p:jump-cursor (p:current-policy) r:*world*
                               (or (and standing
                                        (c:node-path-to (c:world-root r:*world*)
                                                        standing))
                                   (c:repair-path (c:world-root r:*world*)
                                                  (append (grid-path) (list here)))))
                t)))))))))

(r:defcommand move-cell-contents (x y &key (follow t))
  "Move the whole cell at the cursor to X, Y — every pane in it.

The cell-sized counterpart to MOVE-TO-CELL, which takes only the focused pane.
An empty destination cell becomes the whole subtree; an occupied one receives
it as a split, the same never-destroy-structure answer MOVE-TO-CELL gives.  The
source cell is left behind as a hole (D13) rather than an empty pane: the cell
itself moved.

FOLLOW moves the cursor with the cell, which is the useful default and matches
MOVE-TO-CELL.  The cursor lands on whatever leaf the move left it on, so moving
a cell you are standing in does not move you somewhere else in it."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (multiple-value-bind (grid ignored base) (cursor-plane r:*world*)
    (declare (ignore ignored))
    (let ((here (and grid (current-cell)))
          (target (cell x y)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((cell-equal here target) (r:notify "the cell is already there"))
        ((null (cell-subtree grid here)) (r:notify "there is no cell to move"))
        (t
         (ensure-cell grid target)
         (let* ((from (append base (list here)))
                (to (append base (list target)))
                ;; The leaf the cursor is on, by identity.  After the move
                ;; JUMP-CURSOR would arrive at the subtree's first leaf —
                ;; 'non-directional arrival wants a leaf' — but when the cell
                ;; you are standing in is the one that moved, the pane you were
                ;; looking at is the one to come back to.
                (standing (c:resolve-path (c:world-root r:*world*)
                                          (c:world-cursor r:*world*))))
           (multiple-value-bind (root landed)
               (c:tree-move (c:world-root r:*world*) from to :join :split)
             (setf (c:world-root r:*world*) root)
             (if follow
                 (progn (ensure-visible grid target)
                        (p:jump-cursor (p:current-policy) r:*world*
                                       (or (and standing
                                                (c:node-path-to root standing))
                                           landed)))
                 ;; Not following means the cursor was standing in the cell that
                 ;; went away, so it has to go somewhere real.
                 (p:repair-cursor (p:current-policy) r:*world* from))
             (r:mark-dirty)
             landed)))))))

(defun copy-cell-shape (node)
  "A copy of NODE's arrangement with empty panes where its windows were.

COPY-NODE duplicates a tree *including* its windows, which is correct for a
journal or a saved layout and wrong here: a window can only be in one pane (the
emitter places it once, closing it empties one leaf and leaves the other naming
a dead object), so a 'copy' that duplicated windows would be a promise the rest
of the program cannot keep.  What a cell can honestly give another cell is its
shape — how many panes, which way they are split, what the weights and the
selected tab are — and the new panes are empty, ready for windows."
  (let ((copy (c:copy-node node)))
    (c:map-nodes (lambda (n)
                   (when (typep n 'c:leaf)
                     (setf (c:leaf-window n) nil)))
                 copy)
    copy))

(defun copy-shape-into (grid from to)
  "Give the cell at TO the shape of the cell at FROM.  Answers TO, or NIL.

Both refusal messages live here rather than in the two commands so that
COPY-CELL and CLONE-CELL refuse for the same reasons and in the same words: no
source cell, and a destination that holds windows.  The scale travels too —
the scale is part of the cell (#31), so a copied cell is the same size as the
one it was copied from."
  (let ((source (cell-subtree grid from))
        (occupant (cell-subtree grid to)))
    (cond
      ((null source) (r:notify "there is no cell to copy") nil)
      ((and occupant (not (c:node-empty-p occupant)))
       (r:notify "cell ~a holds windows" (cell-string to)) nil)
      (t
       (setf (c:child-at grid to) (copy-cell-shape source))
       (setf (cell-scale grid to) (cell-scale grid from))
       to))))

(r:defcommand copy-cell (x y)
  "Give the empty cell at X, Y the current cell's arrangement, without windows.

The second way to duplicate a cell, and the honest one: the panes, splits,
weights and tab selection are copied; the windows stay where they are, because
there is only ever one of each.  Use it to lay out a fresh cell like a finished
one — the counterpart of writing a window rule by hand for a shape you already
have on screen.

Refuses when the destination holds anything.  Copying onto a live cell would
either destroy its windows or silently mean 'move', and neither is what the
verb says."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell))
          (target (cell x y)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((cell-equal here target) (r:notify "the cell is already there"))
        (t (copy-shape-into grid here target))))))

(defun free-cell-beside (grid address)
  "The first coordinate to the right of ADDRESS that holds nothing, or NIL.

An empty pane is free as well as an absent coordinate: an empty cell is a
place somebody made for a window rather than something that can be broken."
  (loop for step from 1 to 1000
        for candidate = (cell (+ (cell-x address) step) (cell-y address))
        for occupant = (c:child-at grid candidate)
        when (or (null occupant) (c:node-empty-p occupant))
          return candidate))

(r:defcommand clone-cell (&optional x y)
  "Give a cell the current cell's arrangement, without its windows.

The name `issues/004' asked for, and COPY-CELL with the destination chosen for
you: with no arguments the copy goes into the nearest cell to the right that
holds nothing.  X and Y name the destination instead, which is exactly
COPY-CELL and refuses the same way — onto a cell holding windows.

A clone of the *contents* is not a thing this program can honestly do.  A
Wayland window has one rectangle and one place in the tree, so a second pane
showing the same window would be a promise the emitter cannot keep.  What is
duplicated is therefore the shape: the panes, splits, weights, tab selection
and cell scale, with empty panes where the windows were."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :number)
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((and x y (cell-equal here (cell x y)))
         (r:notify "the cell is already there"))
        (t
         (let ((target (if (and x y) (cell x y) (free-cell-beside grid here))))
           (cond
             ((null target) (r:notify "no free cell beside ~a" (cell-string here)))
             (t (copy-shape-into grid here target)))))))))

(r:defcommand delete-cell ()
  "Close every window in the current cell and take the cell away.

Neither CLOSE (one pane) nor TIDY (empty cells): this is 'this cell is done'.
Each window is closed through the ordinary path, so the applications get to
save and the :WINDOW-CLOSED hook fires for whatever was watching; the cell's
subtree leaves the plane in the same step rather than being emptied window by
window.  The cursor is repaired to a real cell, which is what TIDY does after
the same kind of change."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell)))
      (when here
        (let ((node (cell-subtree grid here)))
          (if (null node)
              (r:notify "there is no cell here")
              (let ((windows (c:node-windows node)))
                (dolist (window windows)
                  (r:close-window-later window))
                (c:remove-child grid here)
                (p:repair-cursor (p:current-policy) r:*world*)
                (r:notify "closed ~d window~:p; the cell is gone"
                          (length windows))
                (length windows))))))))

(r:defcommand clear-cell (&optional (direction :right))
  "Empty the current cell, keeping the cell and every window in it.

DELETE-CELL closes every window the cell holds and takes the cell away;
CLEAR-CELL keeps the cell and closes nothing.  The cell's whole subtree moves
into the neighbour in DIRECTION — the cell to the right by default, made first
if nobody has stood there — and the current cell is left standing as one empty
pane, ready for the next window.  Moving rather than closing is the whole of
the difference: there is no second copy of a window anywhere in this program,
so 'empty this cell' can only mean 'put what is in it somewhere else'.  Joins
an occupied neighbour as a split exactly as MOVE-CELL-CONTENTS and
COMBINE-CELLS do.  Refuses when the cell already holds nothing."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        (t
         (let ((node (cell-subtree grid here)))
           (cond
             ((null node) (r:notify "there is no cell here"))
             ((c:node-empty-p node)
              (r:notify "cell ~a is already empty" (cell-string here)))
             (t
              (let* ((base (grid-path))
                     (target (cell-step here direction))
                     ;; The cell's own identity -- its name, its size and its
                     ;; glue -- belongs to THIS coordinate, not to the windows
                     ;; that are moving out of it.  C:REMOVE-CHILD (inside
                     ;; TREE-MOVE) drops the scale and the bond, and the node
                     ;; carries the label away, so record them first.
                     (label (c:node-label node))
                     (scale (cell-scale grid here))
                     (group (bond-group grid here)))
                (ensure-cell grid target)
                (multiple-value-bind (root ignored)
                    (c:tree-move (c:world-root r:*world*)
                                 (append base (list here))
                                 (append base (list target))
                                 :axis (c:direction-axis direction)
                                 :side (combine-side direction)
                                 :join :split)
                  (declare (ignore ignored))
                  (setf (c:world-root r:*world*) root))
                ;; The moved node must not carry the cell's name next door.
                (setf (c:node-label node) nil)
                ;; The cell stays, as an empty pane.  That is the difference
                ;; from DELETE-CELL, and the reason it is a leaf rather than
                ;; nothing at all.
                (let ((fresh (ensure-cell grid here)))
                  (when label (setf (c:node-label fresh) label))
                  (unless (= scale 1) (setf (cell-scale grid here) scale)))
                (when group (add-bond grid group))
                (p:repair-cursor (p:current-policy) r:*world*
                                 (append base (list here)))
                t)))))))))

;;; ==================================================================
;;; TRANSFORMS — mirroring, rotating and transposing the plane
;;; ==================================================================
;;
;; A transform is a bijection on the bounding box of the plane's cells: every
;; cell slides to a new coordinate and everything attached to a coordinate —
;; the node, its scale, its name, the column width or row height of its track —
;; goes with it.  Nothing is created, closed or dropped, so after any of these
;; the plane holds exactly the windows it held before, at new addresses.
;;
;; The region is the bounding box of the cells on the plane.  There is no
;; region selection yet — issue 004's SELECT-REGION is a command of its own —
;; so 'a region' is the part of the plane with something on it.

(defun plane-bounds (grid)
  "The bounding box of every cell address GRID holds, or NIL on an empty plane."
  (let ((bounds nil))
    (maphash (lambda (address ignored)
               (declare (ignore ignored))
               (setf bounds
                     (if bounds
                         (list (min (first bounds) (cell-x address))
                               (min (second bounds) (cell-y address))
                               (max (third bounds) (cell-x address))
                               (max (fourth bounds) (cell-y address)))
                         (list (cell-x address) (cell-y address)
                               (cell-x address) (cell-y address)))))
             (grid-cells grid))
    bounds))

(defun transform-plane (grid address-fn column-fn row-fn)
  "Move every cell, scale, name and track in GRID through one coordinate map.

ADDRESS-FN maps a cell address to the address it lands at.  COLUMN-FN maps an
old column index to (AXIS . INDEX) naming where that column's width goes, and
ROW-FN does the same for a row's height — a pair rather than one new index,
because a rotation and a transpose turn columns into rows.

The map must be one-to-one over the addresses that exist; every caller below is
a bijection on PLANE-BOUNDS, so there is no collision check and none could
fire.  A check would only hide a transform that was not one."
  (let ((cells '())
        (scales '())
        (columns (make-hash-table))
        (rows (make-hash-table))
        (names (make-hash-table :test #'equal))
        (bonds (mapcar (lambda (group) (mapcar address-fn group))
                       (grid-bonds grid)))
        (old '()))
    (maphash (lambda (address node)
               (push address old)
               (push (cons (funcall address-fn address) node) cells))
             (grid-cells grid))
    (maphash (lambda (address scale)
               (push (cons (funcall address-fn address) scale) scales))
             (grid-cell-scales grid))
    (maphash (lambda (name address)
               (setf (gethash name names) (funcall address-fn address)))
             (grid-names grid))
    (maphash (lambda (x width)
               (destructuring-bind (axis . index) (funcall column-fn x)
                 (ecase axis
                   (:column (setf (gethash index columns) width))
                   (:row (setf (gethash index rows) width)))))
             (grid-col-widths grid))
    (maphash (lambda (y height)
               (destructuring-bind (axis . index) (funcall row-fn y)
                 (ecase axis
                   (:column (setf (gethash index columns) height))
                   (:row (setf (gethash index rows) height)))))
             (grid-row-heights grid))
    (dolist (address old) (forget-grid-cell grid address))
    (dolist (entry cells) (set-grid-cell grid (car entry) (cdr entry)))
    (clrhash (grid-cell-scales grid))
    (dolist (entry scales)
      (setf (gethash (car entry) (grid-cell-scales grid)) (cdr entry)))
    (clrhash (grid-names grid))
    (maphash (lambda (name address)
               (setf (gethash name (grid-names grid)) address))
             names)
    (setf (grid-bonds grid) (normalize-bonds bonds))
    (clrhash (grid-col-widths grid))
    (maphash (lambda (index width)
               (setf (gethash index (grid-col-widths grid)) width))
             columns)
    (clrhash (grid-row-heights grid))
    (maphash (lambda (index height)
               (setf (gethash index (grid-row-heights grid)) height))
             rows)
    grid))

(defun flip-plane (grid axis)
  "Mirror every cell of GRID across AXIS about its bounding box.

:HORIZONTAL swaps left for right; :VERTICAL swaps top for bottom."
  (let ((bounds (plane-bounds grid)))
    (when bounds
      (destructuring-bind (min-x min-y max-x max-y) bounds
        (ecase axis
          (:horizontal
           (transform-plane grid
                            (lambda (address)
                              (cell (+ min-x (- max-x (cell-x address))) (cell-y address)))
                            (lambda (x) (cons :column (+ min-x (- max-x x))))
                            (lambda (y) (cons :row y))))
          (:vertical
           (transform-plane grid
                            (lambda (address)
                              (cell (cell-x address) (+ min-y (- max-y (cell-y address)))))
                            (lambda (x) (cons :column x))
                            (lambda (y) (cons :row (+ min-y (- max-y y)))))))))
    grid))

(defun transpose-plane (grid)
  "Swap GRID's rows and columns about its bounding box: (x, y) becomes (y, x).

Squared about the lower-left of the bound, so the cells stay in the same corner
of the plane rather than jumping across the origin."
  (let ((bounds (plane-bounds grid)))
    (when bounds
      (destructuring-bind (min-x min-y max-x max-y) bounds
        (declare (ignore max-x max-y))
        (transform-plane grid
                         (lambda (address)
                           (cell (+ min-x (- (cell-y address) min-y))
                                 (+ min-y (- (cell-x address) min-x))))
                         (lambda (x) (cons :row (+ min-y (- x min-x))))
                         (lambda (y) (cons :column (+ min-x (- y min-y)))))))
    grid))

(defun rotate-plane-once (grid)
  "Turn GRID's cells a quarter turn clockwise about its bounding box.

In relative terms, (x, y) goes to (y - min-y, max-x - x): the top-left corner
arrives at the top-right, which is what clockwise means with +Y up."
  (let ((bounds (plane-bounds grid)))
    (when bounds
      (destructuring-bind (min-x min-y max-x max-y) bounds
        (declare (ignore max-y))
        (transform-plane grid
                         (lambda (address)
                           (cell (+ min-x (- (cell-y address) min-y))
                                 (+ min-y (- max-x (cell-x address)))))
                         (lambda (x) (cons :row (+ min-y (- max-x x))))
                         (lambda (y) (cons :column (+ min-x (- y min-y)))))))
    grid))

(defun after-transform (standing)
  "Put the cursor back on STANDING after the plane's cells moved under it.

The node travelled inside its subtree, so its path is not what it was and
NODE-PATH-TO can still answer where it is now; when it cannot, the cursor is
repaired from the path it already has."
  (let ((root (c:world-root r:*world*)))
    (p:jump-cursor (p:current-policy) r:*world*
                   (or (and standing (c:node-path-to root standing))
                       (c:repair-path root (c:world-cursor r:*world*))))
    root))

(r:defcommand flip-cells (axis)
  "Mirror the plane's cells along AXIS: :HORIZONTAL swaps left for right.

Every cell's subtree moves to the mirrored coordinate about the bounding box of
the plane, so the cells stay in the same block of coordinates and the camera
has no reason to move.  Column widths, row heights, cell scales and names
mirror with the cells they belong to.  Nothing is closed or dropped: the plane
holds the same windows at new addresses, and the cursor stays on its own pane.
The region is the plane's bounding box; there is no region selection yet."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((standing (c:resolve-path (c:world-root r:*world*)
                                    (c:world-cursor r:*world*))))
      (flip-plane grid axis)
      (after-transform standing)
      t)))

(r:defcommand rotate-cells (&optional (quarter-turns 1))
  "Turn the plane's cells a quarter turn clockwise, QUARTER-TURNS times.

Four quarter turns are the identity; a negative count turns back the other way.
The turn is about the middle of the plane's bounding box, so the cells arrive
in the same block of coordinates.  Nothing is closed: the same windows are in
the same subtrees at new addresses, the tracks turn with them (rows become
columns), and the cell the cursor is standing in is still under the cursor.
The region is the plane's bounding box; there is no region selection yet."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((standing (c:resolve-path (c:world-root r:*world*)
                                    (c:world-cursor r:*world*)))
          (turns (mod quarter-turns 4)))
      (loop repeat turns do (rotate-plane-once grid))
      (after-transform standing)
      turns)))

(r:defcommand transpose-cells ()
  "Swap the plane's rows and columns: cell (x, y) lands at (y, x).

The transpose reflects the plane in the diagonal through the lower-left corner
of its bounding box, so the cells stay round the same corner and no window
moves to another part of the plane.  A transpose is its own inverse.  Nothing
is closed or dropped: the windows move with their subtrees, and the cursor
stays on its own pane.  The region is the plane's bounding box; there is no
region selection yet."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((standing (c:resolve-path (c:world-root r:*world*)
                                    (c:world-cursor r:*world*))))
      (transpose-plane grid)
      (after-transform standing)
      t)))

;;; ==================================================================
;;; COMPACT — DESIGN D13's explicit closing of gaps
;;; ==================================================================
;;
;; D13 says closing a window leaves a hole and nothing shifts on its own; the
;; gaps are closed only when asked.  COMPACT is that ask.  It moves cells (not
;; windows: every subtree travels whole) toward an edge, preserving their order
;; within each row or column, and a movement is an ordinary coordinate change.

(r:define-argument-type :compact-direction "direction: "
  :documentation "left, right, up, down, or a diagonal corner such as up-left."
  :candidates '("left" "right" "up" "down"
                "up-left" "up-right" "down-left" "down-right")
  :parse (lambda (text)
           (let ((keyword (intern (string-upcase (string-trim " " text)) :keyword)))
             (unless (member keyword '(:left :right :up :down
                                       :up-left :up-right :down-left :down-right))
               (error "~a is not a compact direction" text))
             keyword)))

(r:define-argument-type :compact-scope "scope: "
  :documentation "plane, row, column or region."
  :candidates '("plane" "row" "column" "region")
  :parse (lambda (text)
           (let ((keyword (intern (string-upcase (string-trim " " text)) :keyword)))
             (unless (member keyword '(:plane :row :column :region))
               (error "~a is not a compact scope" text))
             keyword)))

(defun compact-addresses (grid scope here bounds)
  "The cells of GRID that SCOPE puts inside this compact."
  (let ((all (loop for address being the hash-keys of (grid-cells grid)
                   collect address)))
    (case scope
      (:plane all)
      (:row (remove-if-not (lambda (address)
                             (= (cell-y address) (cell-y here)))
                           all))
      (:column (remove-if-not (lambda (address)
                                (= (cell-x address) (cell-x here)))
                              all))
      (:region (remove-if-not (lambda (address)
                                (cell-in-bounds-p address bounds))
                              all))
      (t all))))

(defun pack-pairs (entries horizontal direction moves)
  "Add to MOVES the packing of ENTRIES along one line each.

ENTRIES are (CURRENT . ORIGINAL) pairs; a two-pass diagonal compact needs the
original address to update even after the first pass has moved the cell."
  (let ((buckets (make-hash-table)))
    (dolist (entry entries)
      (push entry (gethash (if horizontal
                               (cell-y (car entry))
                               (cell-x (car entry)))
                           buckets)))
    (maphash (lambda (ignored bucket)
               (declare (ignore ignored))
               (let* ((sorted (sort (copy-list bucket) #'<
                                    :key (lambda (entry)
                                           (if horizontal
                                               (cell-x (car entry))
                                               (cell-y (car entry))))))
                      (n (length sorted))
                      (first (car (first sorted)))
                      (last (car (car (last sorted))))
                      (low (if horizontal (cell-x first) (cell-y first)))
                      (high (if horizontal (cell-x last) (cell-y last)))
                      (toward-low (member direction '(:left :down)))
                      (start (if toward-low low (- high (1- n)))))
                 (loop for entry in sorted
                       for i from 0
                       for to = (if horizontal
                                    (cell (+ start i) (cell-y (car entry)))
                                    (cell (cell-x (car entry)) (+ start i)))
                       do (unless (cell-equal to (car entry))
                            (setf (gethash (cdr entry) moves) to)))))
             buckets)
    moves))

(defun compact-moves (grid direction scope here bounds)
  "The moves COMPACT would make, as a GETHASH-able address -> address map."
  (let ((moves (make-hash-table :test #'equal))
        (addresses (compact-addresses grid scope here bounds)))
    (flet ((pack (entries horizontal dir)
             (pack-pairs entries horizontal dir moves)))
      (case direction
        ((:left :right)
         (pack (mapcar (lambda (address) (cons address address)) addresses)
               t direction))
        ((:up :down)
         (pack (mapcar (lambda (address) (cons address address)) addresses)
               nil direction))
        (t
         ;; A diagonal is the horizontal pack then the vertical one, which is
         ;; what closes gaps toward a corner while keeping order in each line.
         (let ((horizontal (if (member direction '(:up-left :down-left))
                               :left :right))
               (vertical (if (member direction '(:up-left :up-right))
                             :up :down)))
           (pack (mapcar (lambda (address) (cons address address)) addresses)
                 t horizontal)
           (pack (mapcar (lambda (address)
                           (cons (gethash address moves address) address))
                         addresses)
                 nil vertical)))))
    moves))

(defun moves-problem (grid moves)
  "An address MOVES would collide at, or NIL when the move is safe."
  (let ((seen (make-hash-table :test #'equal)))
    (maphash (lambda (from to)
               (declare (ignore from))
               (cond
                 ((gethash to seen) (return-from moves-problem to))
                 ((and (gethash to (grid-cells grid))
                       (not (nth-value 1 (gethash to moves))))
                  (return-from moves-problem to))))
             moves)
    nil))

(defun apply-cell-moves (grid moves)
  "Move every cell of GRID whose address is a key in MOVES to its value.

A cell's scale and name travel with it, and the movement is the ordinary
set-grid-cell write, so the epoch and the derived order are invalidated."
  (let ((old-cells '()) (new-cells '())
        (old-scales '()) (new-scales '())
        (names (make-hash-table :test #'equal))
        (destination (lambda (address) (gethash address moves address))))
    (maphash (lambda (address node)
               (push address old-cells)
               (push (cons (funcall destination address) node) new-cells))
             (grid-cells grid))
    (maphash (lambda (address scale)
               (push address old-scales)
               (push (cons (funcall destination address) scale) new-scales))
             (grid-cell-scales grid))
    (maphash (lambda (name address)
               (setf (gethash name names) (funcall destination address)))
             (grid-names grid))
    (setf (grid-bonds grid)
          (normalize-bonds
           (mapcar (lambda (group) (mapcar destination group))
                   (grid-bonds grid))))
    (dolist (address old-cells) (forget-grid-cell grid address))
    (dolist (entry new-cells) (set-grid-cell grid (car entry) (cdr entry)))
    (clrhash (grid-cell-scales grid))
    (dolist (entry new-scales)
      (setf (gethash (car entry) (grid-cell-scales grid)) (cdr entry)))
    (clrhash (grid-names grid))
    (maphash (lambda (name address)
               (setf (gethash name (grid-names grid)) address))
             names)
    grid))

(r:defcommand compact (direction &optional (scope :plane) x0 y0 x1 y1)
  "Close the gaps between cells, toward an edge and within a scope.

DESIGN D13's explicit command: closing a window leaves a hole and nothing
moves on its own, so this is how gaps are deliberately closed up.  DIRECTION
is one of left, right, up, down, or a diagonal corner (up-left, up-right,
down-left, down-right) — a diagonal compacts toward that corner by packing
each row and then each column.  SCOPE is :plane (the default, every cell),
:row (the cursor's row), :column (the cursor's column), or :region (the
rectangle X0 Y0 X1 Y1, or the plane's bounding box when they are omitted).
Within a line the cells keep their relative order — the leftmost stays
leftmost — and only the gaps between them close.  No window is closed or lost:
the whole subtree moves with its cell, and the cursor follows the pane it was
standing on."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :compact-direction :compact-scope :number :number :number :number)
  (with-grid (grid)
    (let* ((here (current-cell))
           (bounds (if (and x0 y0 x1 y1)
                       (region-bounds x0 y0 x1 y1)
                       (plane-bounds grid)))
           (diagonal (member direction '(:up-left :up-right :down-left :down-right))))
      (cond
        ((and (member scope '(:row :column)) (null here))
         (r:notify "the cursor is not in a cell"))
        ((and diagonal (member scope '(:row :column)))
         (r:notify "a diagonal compact needs :plane or :region"))
        ((and (eq scope :row) (member direction '(:up :down)))
         (r:notify "a row compacts left or right"))
        ((and (eq scope :column) (member direction '(:left :right)))
         (r:notify "a column compacts up or down"))
        (t
         (let ((standing (c:resolve-path (c:world-root r:*world*)
                                         (c:world-cursor r:*world*)))
               (moves (compact-moves grid direction scope here bounds)))
           (cond
             ((zerop (hash-table-count moves))
              (r:notify "there is nothing to compact"))
             (t
              (let ((problem (moves-problem grid moves)))
                (cond
                  (problem
                   (r:notify "cannot compact: ~a is in the way"
                             (cell-string problem)))
                  (t
                   (apply-cell-moves grid moves)
                   (after-transform standing)
                   (r:notify "compacted ~d cell~:p ~a"
                             (hash-table-count moves) direction)
                   (hash-table-count moves))))))))))))

;;; ==================================================================
;;; SHIFT — DESIGN D15: insert cells (row-local) and insert a column
;;; ==================================================================
;;
;; D15 has two commands that look similar and are not: "insert cells, shift
;; right" slides content along one row through the fixed columns, while "insert
;; column" moves the whole column, width included.  INSERT-CELLS is the local
;; one (and the default), INSERT-COLUMN and INSERT-ROW are the plane-wide ones.

(defun grid-addresses (grid)
  "Every cell address GRID holds."
  (loop for address being the hash-keys of (grid-cells grid) collect address))

(defun shift-moves (addresses address-fn)
  "The moves for ADDRESSES under ADDRESS-FN, dropping those that stay put."
  (let ((moves (make-hash-table :test #'equal)))
    (dolist (address addresses)
      (let ((to (funcall address-fn address)))
        (unless (cell-equal to address)
          (setf (gethash address moves) to))))
    moves))

(defun try-cell-moves (grid moves)
  "Apply MOVES unless they collide; answers T when they were applied."
  (let ((problem (moves-problem grid moves)))
    (cond
      (problem (r:notify "cannot shift: ~a is in the way" (cell-string problem))
               nil)
      (t (apply-cell-moves grid moves) t))))

(defun shift-track-table (table threshold delta count)
  "Move the keys of TABLE on the moving side of THRESHOLD by COUNT.

D15: in the plane-wide column and row shifts the track travels with the
column or row, so a width moves to the column the content moved to."
  (let ((entries '()))
    (maphash (lambda (index value) (push (cons index value) entries)) table)
    (clrhash table)
    (dolist (entry entries)
      (let ((index (car entry)))
        (setf (gethash (cond ((and (> delta 0) (>= index threshold))
                              (+ index count))
                             ((and (< delta 0) (<= index threshold))
                              (- index count))
                             (t index))
                       table)
              (cdr entry))))))

(r:defcommand insert-cells (direction &optional (count 1))
  "Insert COUNT empty cells at the cursor, shifting cells in DIRECTION.

DESIGN D15's row-local default: insert cells, shift right, which slides the cells
at and beyond the cursor along its row (or column, for :up and :down) by
COUNT, through fixed column widths, so a window that lands in a differently
sized column takes that column's width.  The inserted coordinates become
empty panes.  It is the default because on a uniform lattice it is invisible,
and INSERT-COLUMN / INSERT-ROW are the explicit plane-wide pair."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :direction :number)
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((< count 1) (r:notify "count must be at least one"))
        (t
         (let* ((horizontal (c:direction-horizontal-p direction))
                (delta (* count (if horizontal
                                    (c:direction-sign direction)
                                    (- (c:direction-sign direction)))))
                (sign (if (> delta 0) 1 -1))
                (hx (cell-x here))
                (hy (cell-y here))
                (movers (expand-bonded-movers
                         grid
                         (loop for address in (grid-addresses grid)
                               when (if horizontal
                                        (and (= (cell-y address) hy)
                                             (if (> delta 0)
                                                 (>= (cell-x address) hx)
                                                 (<= (cell-x address) hx)))
                                        (and (= (cell-x address) hx)
                                             (if (> delta 0)
                                                 (>= (cell-y address) hy)
                                                 (<= (cell-y address) hy))))
                                 collect address))))
           (let ((moves (shift-moves
                         movers
                         (lambda (address)
                           (if horizontal
                               (cell (+ (cell-x address) delta) (cell-y address))
                               (cell (cell-x address) (+ (cell-y address) delta)))))))
             (let ((standing (c:resolve-path (c:world-root r:*world*)
                                             (c:world-cursor r:*world*))))
               (when (try-cell-moves grid moves)
                 (loop for i from 0 below count
                       do (ensure-cell
                           grid
                           (if horizontal
                               (cell (+ hx (* i sign)) hy)
                               (cell hx (+ hy (* i sign))))))
                 (after-transform standing)
                 (r:notify "inserted ~d cell~:p ~a" count direction)
                 (hash-table-count moves))))))))))

(r:defcommand insert-column (&optional (count 1) (direction :right))
  "Insert COUNT columns at the cursor's column, moving the plane's columns.

DESIGN D15's plane-wide insert column: every cell in the columns at or to
the DIRECTION side of the cursor moves by COUNT, and the column widths move
with them, so each column keeps its width — the difference from INSERT-CELLS,
which leaves the widths in place and slides content through them.  A column
has no height of its own; row heights are untouched."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :direction)
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((< count 1) (r:notify "count must be at least one"))
        ((not (member direction '(:left :right)))
         (r:notify "insert-column shifts columns left or right"))
        (t
         (let* ((delta (* count (c:direction-sign direction)))
                (hx (cell-x here))
                (movers (expand-bonded-movers
                         grid
                         (loop for address in (grid-addresses grid)
                               when (if (> delta 0)
                                        (>= (cell-x address) hx)
                                        (<= (cell-x address) hx))
                                 collect address)))
                (moves (shift-moves
                        movers
                        (lambda (address)
                          (cell (+ (cell-x address) delta) (cell-y address)))))
                (standing (c:resolve-path (c:world-root r:*world*)
                                          (c:world-cursor r:*world*))))
           (when (try-cell-moves grid moves)
             (shift-track-table (grid-col-widths grid) hx delta count)
             (after-transform standing)
             (r:notify "inserted ~d column~:p ~a" count direction)
             (hash-table-count moves))))))))

(r:defcommand insert-row (&optional (count 1) (direction :up))
  "Insert COUNT rows at the cursor's row, moving the plane's rows and heights.

The vertical twin of INSERT-COLUMN: every cell in the rows on the DIRECTION
side moves by COUNT, and each row's height travels with its row.  Column
widths are untouched."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :direction)
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((< count 1) (r:notify "count must be at least one"))
        ((not (member direction '(:up :down)))
         (r:notify "insert-row shifts rows up or down"))
        (t
         (let* ((delta (* count (- (c:direction-sign direction))))
                (hy (cell-y here))
                (movers (expand-bonded-movers
                         grid
                         (loop for address in (grid-addresses grid)
                               when (if (> delta 0)
                                        (>= (cell-y address) hy)
                                        (<= (cell-y address) hy))
                                 collect address)))
                (moves (shift-moves
                        movers
                        (lambda (address)
                          (cell (cell-x address) (+ (cell-y address) delta)))))
                (standing (c:resolve-path (c:world-root r:*world*)
                                          (c:world-cursor r:*world*))))
           (when (try-cell-moves grid moves)
             (shift-track-table (grid-row-heights grid) hy delta count)
             (after-transform standing)
             (r:notify "inserted ~d row~:p ~a" count direction)
             (hash-table-count moves))))))))

;;; ==================================================================
;;; GLUE — DESIGN D16: glued cells travel together, they do not merge
;;; ==================================================================

(defun glue-pair (grid a b)
  "Glue A and B in GRID when both are cells, answering the new group or NIL."
  (cond
    ((cell-equal a b)
     (r:notify "a cell cannot be glued to itself") nil)
    ((null (cell-subtree grid a))
     (r:notify "there is no cell at ~a" (cell-string a)) nil)
    ((null (cell-subtree grid b))
     (r:notify "there is no cell at ~a" (cell-string b)) nil)
    (t
     (let ((group (add-bond grid (list a b))))
       (when group
         (r:notify "glued ~a, ~a" (cell-string a) (cell-string b)))
       group))))

(r:defcommand glue-cells (x1 y1 x2 y2)
  "Glue the cells at X1, Y1 and X2, Y2 together so they travel as one.

DESIGN D16: glued cells keep their own coordinates, their own split trees and
their own borders — they are not fused into one larger cell.  What glue means
is that a bonded group displaces as a unit under INSERT-CELLS, INSERT-COLUMN
and INSERT-ROW.  Gluing cells that are already glued joins their groups."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :number :number :number :number)
  (with-grid (grid)
    (glue-pair grid (cell x1 y1) (cell x2 y2))))

(r:defcommand glue-cell (direction)
  "Glue the current cell to its neighbour in DIRECTION.

The direction form of GLUE-CELLS, mirroring COMBINE-CELLS's neighbour: the
cells stay where they are and keep their own borders; they simply travel
together under a shift."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :direction)
  (with-grid (grid)
    (let ((here (current-cell)))
      (when here
        (glue-pair grid here (cell-step here direction))))))

(r:defcommand glue-cell-with (name)
  "Glue the current cell to the cell named NAME.

The named form of GLUE-CELL, for a cell you gave a durable name with
NAME-CELL and have since walked away from.  Refuses a name this plane's table
does not know."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :name)
  (with-grid (grid)
    (let ((here (current-cell))
          (other (gethash name (grid-names grid))))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((null other) (r:notify "no cell is named ~a" name))
        (t (glue-pair grid here other))))))

(r:defcommand unglue-cell ()
  "Take the current cell out of its glued group.

The rest of the group stays glued together; a group that falls to one cell
dissolves, because a bond needs at least two ends."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((here (current-cell)))
      (cond
        ((null here) (r:notify "the cursor is not in a cell"))
        ((unbond-address grid here)
         (r:notify "unglued ~a" (cell-string here))
         t)
        (t (r:notify "cell ~a is not glued" (cell-string here)))))))

(r:defcommand unglue-all-cells ()
  "Remove every glue bond on the plane, leaving every cell where it is."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((count (length (grid-bonds grid))))
      (if (zerop count)
          (r:notify "no cells are glued")
          (progn
            (setf (grid-bonds grid) nil)
            (r:notify "unglued ~d group~:p" count)
            count)))))

;;; ==================================================================
;;; SPREADSHEET GEOMETRY — D8 and D12
;;; ==================================================================

(defvar *warned-about-pan-resize* nil)

(r:defcommand resize-column (&optional (amount 1/10))
  "Widen the current column by AMOUNT, across every row.

DESIGN D8: a width belongs to a *column* and spans every row, exactly like a
spreadsheet.  That is what lets cells be non-uniform without the lattice going
ragged — freely-sized independent cells would destroy the alignment that makes
integer coordinates describe anything real."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((address (current-cell)))
      (when address
        (warn-about-pan-resize grid)
        (setf (col-width grid (cell-x address))
              (+ (col-width grid (cell-x address)) amount))))))

(r:defcommand resize-row (&optional (amount 1/10))
  "Make the current row taller by AMOUNT, across every column."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((address (current-cell)))
      (when address
        (warn-about-pan-resize grid)
        (setf (row-height grid (cell-y address))
              (+ (row-height grid (cell-y address)) amount))))))

(r:defcommand resize-cell (&optional (amount 1/10))
  "Make the current cell bigger by AMOUNT on both axes, and nothing else.

D8's escape hatch, as a verb: a column width still spans every row and a row
height every column, but this cell may deviate from its own track box.  The box
scales about its centre, so the cell still names the same place on the plane —
only its size disagrees with the track grid.  That is the one layout the
spreadsheet cannot express, a cell wider than its same-column neighbours."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((address (current-cell)))
      (when address
        (warn-about-pan-resize grid)
        (setf (cell-scale grid address)
              (+ (cell-scale grid address) amount))))))

(r:defcommand reset-cell-size ()
  "Put the current cell back at its track size: scale 1, on both axes.

The inverse of RESIZE-CELL, for undoing one cell without running
EQUALIZE-CELLS and flattening every column and row you had set."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((address (current-cell)))
      (when address
        (unset-cell-scale grid address)))))

(defun track-columns (grid)
  "Every column on GRID: the occupied ones and the ones already resized."
  (sort (remove-duplicates
         (append (loop for x being the hash-keys of (grid-col-widths grid)
                       collect x)
                 (loop for address being the hash-keys of (grid-cells grid)
                       collect (cell-x address))))
        #'<))

(defun track-rows (grid)
  "Every row on GRID: the occupied ones and the ones already resized."
  (sort (remove-duplicates
         (append (loop for y being the hash-keys of (grid-row-heights grid)
                       collect y)
                 (loop for address being the hash-keys of (grid-cells grid)
                       collect (cell-y address))))
        #'<))

(defun resize-column-range (grid from to amount)
  "Adjust columns FROM through TO by AMOUNT each."
  (loop for x from from to to
        do (setf (col-width grid x) (+ (col-width grid x) amount))))

(defun resize-row-range (grid from to amount)
  "Adjust rows FROM through TO by AMOUNT each."
  (loop for y from from to to
        do (setf (row-height grid y) (+ (row-height grid y) amount))))

(r:defcommand resize-columns (&optional (amount 1/10) from to)
  "Widen a range of columns at once by AMOUNT each, across every row.

DESIGN D12: resizing works on more than one thing at a time.  RESIZE-COLUMN
changes the current column's width; this changes every column from FROM to TO,
inclusive, whichever way round the two were given.  With FROM and TO omitted
the range is every column that holds a cell or has already been resized — the
whole plane's columns, which is the 'resize all cells' half of D12."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :fraction :number :number)
  (with-grid (grid)
    (let ((columns (track-columns grid)))
      (when columns
        (warn-about-pan-resize grid)
        (let* ((from (or from (first columns)))
               (to (or to (car (last columns))))
               (low (min from to))
               (high (max from to)))
          (resize-column-range grid low high amount)
          (r:notify "resized columns ~d..~d by ~a" low high amount))))))

(r:defcommand resize-rows (&optional (amount 1/10) from to)
  "Make a range of rows taller at once by AMOUNT each, across every column.

DESIGN D12's other half: the range counterpart of RESIZE-ROW.  With FROM and
TO omitted every row that holds a cell or has already been resized gets the
change."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :fraction :number :number)
  (with-grid (grid)
    (let ((rows (track-rows grid)))
      (when rows
        (warn-about-pan-resize grid)
        (let* ((from (or from (first rows)))
               (to (or to (car (last rows))))
               (low (min from to))
               (high (max from to)))
          (resize-row-range grid low high amount)
          (r:notify "resized rows ~d..~d by ~a" low high amount))))))

(r:defcommand resize-all (&optional (amount 1/10))
  "Make every column and every row bigger by AMOUNT, which resizes all cells.

DESIGN D12's 'resize all cells': a uniform growth of the whole plane's tracks
rather than one boundary.  It composes RESIZE-COLUMNS and RESIZE-ROWS over the
columns and rows that exist; EQUALIZE-CELLS is the way back to the uniform
lattice."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (:interactive :fraction)
  (with-grid (grid)
    (let ((columns (track-columns grid))
          (rows (track-rows grid)))
      (warn-about-pan-resize grid)
      (when columns
        (resize-column-range grid (first columns) (car (last columns)) amount))
      (when rows
        (resize-row-range grid (first rows) (car (last rows)) amount))
      (r:notify "resized all columns and rows by ~a" amount))))

(defun warn-about-pan-resize (grid)
  "Say, once, what the first resize costs under :FIT zoom.

PLAN.org's Delta 3 is right that :FIT makes a column's rendered width depend
on which columns are beside it, so panning across a *non-uniform* lattice
resizes every window on screen.  That cost does not exist until this moment —
it arrives with the first resize — so this is the moment to mention it, rather
than defaulting to :FIXED for everybody to avoid a cost most people never
incur."
  (when (and (eq *zoom-mode* :fit) (uniform-p grid)
             (not *warned-about-pan-resize*))
    (setf *warned-about-pan-resize* t)
    (r:logmsg :info "~
This is the first column, row or cell you have resized.  Under :FIT zoom, a~%~
column's width now depends on which other columns are beside it, so panning~%~
will resize the windows on screen.  If that turns out to be intolerable:~%~
  (setf lattice:*zoom-mode* :fixed)")))

(r:defcommand equalize-cells ()
  "Give every column and row an equal share again, and every cell scale 1."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (clrhash (grid-col-widths grid))
    (clrhash (grid-row-heights grid))
    (clrhash (grid-cell-scales grid))))

;;; ==================================================================
;;; HOUSEKEEPING
;;; ==================================================================

(r:defcommand tidy ()
  "Drop every empty cell except the one you are standing in.

Holes are legitimate and are never removed automatically (D13), but a hole you
made by walking across it is litter rather than intent.  This is the broom."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (with-grid (grid)
    (let ((dropped (tidy-grid grid :keep (list (current-cell)))))
      (r:logmsg :info "dropped ~d empty cell~:p" dropped)
      (p:repair-cursor (p:current-policy) r:*world*))))

(r:defcommand lattice-status ()
  "Print where you are on the plane, and what is on it."
  (:no-key "Reachable by name through M-x; no default keybinding.")
  (let ((grid (current-grid)))
    (if (null grid)
        (format t "~&not inside a lattice~%")
        (let ((viewport (grid-viewport grid)))
          (format t "~&cell ~a   viewport ~dx~d at ~a   ~d cell~:p, ~d occupied~%"
                  (cell-string (or (current-cell) (cell 0 0)))
                  (viewport-cols viewport) (viewport-rows viewport)
                  (cell-string (viewport-origin viewport))
                  (c:container-count grid) (length (occupied-cells grid)))
          (let ((names '()))
            (maphash (lambda (name address) (push (cons name address) names))
                     (grid-names grid))
            (when names
              (format t "names: ~{~a=~a~^  ~}~%"
                      (loop for (name . address) in (sort names #'string< :key #'car)
                            append (list name (cell-string address))))))))))

;;; ==================================================================
;;; TURNING IT ON
;;; ==================================================================

(defvar *lattice-keys-before-enable* nil
  "The bindings INSTALL-LATTICE-KEYS displaced, newest first, each as
(KEYMAP KEY OLD PRESENT TARGET).  DISABLE puts them back so ENABLE/DISABLE is
a reversible change to the keymap as well as to the policy.")

(defvar *lattice-keys-owned-p* nil
  "True while *LATTICE-KEYS-BEFORE-ENABLE* describes the current enable cycle.
A second ENABLE must not snapshot its own bindings as if they were the user's.")

(defun lattice-define-key (keymap spec target)
  "Like R:DEFINE-KEY, remembering the first binding this enable displaced."
  (let ((key (r:kbd spec)))
    (unless (find-if (lambda (entry)
                       (and (eq (first entry) keymap)
                            (equal (second entry) key)))
                     *lattice-keys-before-enable*)
      (multiple-value-bind (old present)
          (gethash key (r:keymap-entries keymap))
        (push (list keymap key old present target)
              *lattice-keys-before-enable*))))
  (r:define-key keymap spec target))

(defun restore-lattice-keys ()
  "Undo INSTALL-LATTICE-KEYS, leaving later user rebinds alone."
  (when *lattice-keys-owned-p*
    (let ((changed nil))
      (dolist (entry *lattice-keys-before-enable*)
        (destructuring-bind (keymap key old present target) entry
          (multiple-value-bind (now nowp)
              (gethash key (r:keymap-entries keymap))
            ;; Only restore a binding that is still the one ENABLE installed;
            ;; a binding the user changed after enabling is theirs, not ours.
            (when (and nowp (equal now target))
              (setf changed t)
              (if present
                  (setf (gethash key (r:keymap-entries keymap)) old)
                  (remhash key (r:keymap-entries keymap)))))))
      (setf *lattice-keys-before-enable* nil
            *lattice-keys-owned-p* nil)
      (when changed (r:rebind-keys)))))

(defvar *policy-before-enable* nil
  "What the policy was before ENABLE composed the lattice over it, as
(CLASS . NAME), or NIL when the lattice is not enabled.

DISABLE puts that back.  It used to construct a fresh CONVENTIONAL-POLICY,
which is only the right answer for a session that never had anything else —
and the sessions that had something else are exactly the ones the extension
story is about.")

(defun lattice-policy-class (base)
  "The class of BASE with LATTICE-MIXIN in front of it.

Three cases, and only the third is interesting.  A policy that is already a
LATTICE-MIXIN is returned unchanged, because composing the mixin over itself is
not a class — the two occurrences of LATTICE-MIXIN in the precedence list
cannot both be more specific than the other, and CLOS says so with an error
that names neither this function nor the second call to ENABLE that caused it.
A plain CONVENTIONAL-POLICY gets LATTICE-POLICY, which is that combination
written down.  Anything else is composed here, and the class is interned under
a derived name so that enabling twice in one session finds the same class
rather than minting a new one and invalidating every generic function's cache.

This is the composable half of the class idiom, which CLOS has always given
away and this extension spent its whole life not taking: the mixin goes in
front, CALL-NEXT-METHOD reaches the policy that was already installed, and
whatever slots it was carrying survive because DISABLE changes the class of the
object rather than replacing it."
  (cond ((subtypep base 'lattice-mixin) base)
        ((eq base (find-class 'p:conventional-policy)) (find-class 'lattice-policy))
        (t (closer-mop:ensure-class
            (intern (format nil "LATTICE-OVER-~a"
                            (or (class-name base) "ANONYMOUS-POLICY"))
                    '#:lattice)
            :direct-superclasses (list (find-class 'lattice-mixin) base)))))

(defun enabled-p ()
  "True while the lattice is composed over the current policy."
  (typep (p:current-policy) 'lattice-mixin))
(defparameter *lattice-hooks*
  '((:draw-overlays draw-coordinate-overlay draw-map draw-preview draw-jump-labels)
    (:pointer-moved drag-pan-tracking)
    (:pointer-released drag-pan-released)
    (:layout-restored rewrap-after-restore))
  "Every hook the lattice owns, and the functions it installs on each.

Symbols rather than function objects, because ADD-HOOK's own docstring says a
symbol follows redefinition and a second attachment replaces rather than
accumulates.  The functions live in files loaded after this one; they are
looked up at ENABLE time, after the whole system is loaded, so no forward
function reference is needed here.")

(defun install-lattice-feature-hooks ()
  "Attach the lattice's drawing, pointer and restore hooks, and its wrapper."
  (dolist (entry *lattice-hooks*)
    (dolist (function (rest entry))
      (r:add-hook (first entry) function)))
  (p:add-command-wrapper 'plane-undo-wrapper)
  nil)

(defun remove-lattice-feature-hooks ()
  "Remove every hook and command wrapper ENABLE installed."
  (dolist (entry *lattice-hooks*)
    (dolist (function (rest entry))
      (r:remove-hook (first entry) function)))
  (p:remove-command-wrapper 'plane-undo-wrapper)
  nil)

(defun enable (&key ((:cols cols) nil cols-p) ((:rows rows) nil rows-p) (keys t))
  "Switch the running window manager over to the lattice.  Live.

    (load-extension \"lattice\")
    (lattice:enable)

Wraps each existing workspace in a grid, installs the lattice policy, binds
the lattice keys, and relays out.  Every window you have open stays open and
stays where it was, because nothing about them changed — a workspace that was
a split tree becomes cell (0,0) of a plane whose other cells are empty.

AND WHATEVER POLICY WAS ALREADY INSTALLED STAYS INSTALLED, underneath.  This
used to be `(setf p:*policy* (make-instance 'lattice-policy))', so loading
examples/03-master-stack.lisp, running (master-stack) and then calling this
discarded the master-stack policy without a word — the second party's first
act, answered with silence and load order.  LATTICE-MIXIN is now composed over
the class of the policy in force and the object is CHANGE-CLASSed rather than
replaced, so any slots that policy was carrying survive and CALL-NEXT-METHOD in
every lattice method reaches its answers.  Calling this twice is a no-op on the
policy rather than an error.

AND EVERY WORKSPACE MADE AFTERWARDS IS A PLANE TOO, which is not the same
statement and used not to be true.  This wraps what exists; P:MAKE-WORKSPACE,
answered by LATTICE-POLICY, is what makes a *new* workspace a plane — so
'infinite workspaces of lattices one behind another' is the permanent shape of
the thing rather than an arrangement that stops at whatever was open when this
was called.  See *NEW-WORKSPACE-ZOOM*, *NEW-WORKSPACE-ORIGIN* and
*WORKSPACE-ENTRY* for what a new plane is born looking at, and where you land
on it.

This is the whole extensibility claim, executed: a new container kind, a new
layout model, a new set of commands, and a live switch, with no edit to
anything under src/ and no restart.

*Safe to call before there is a world*, which is not a hypothetical: it is what
`latticewm --check-config' does, and what a REPL does when somebody evaluates
their configuration file by hand before starting anything.  The policy and the
keys are installed either way; the tree surgery waits for a tree.  Without this
the shipped starter configuration -- which offers exactly these two lines --
reported an error under the very tool written to check configurations."
  (let* ((policy (p:current-policy))
         (base (class-of policy)))
    (if (typep policy 'lattice-mixin)
        (r:logmsg :debug "lattice: already composed over ~a; policy left alone"
                  (p:policy-name policy))
        (let ((was (p:policy-name policy)))
          (setf *policy-before-enable* (cons base was))
          (change-class policy (lattice-policy-class base))
          ;; CHANGE-CLASS keeps the value of every slot both classes have, and
          ;; %NAME is one of them — so the initform on LATTICE-MIXIN never runs
          ;; and the composed policy would have gone on calling itself
          ;; "conventional".  Naming it here also lets it say what it is
          ;; composed over, which is the one thing `latticewm --status' could
          ;; not have told you before.
          (setf (p:policy-name policy)
                (if (eq base (find-class 'p:conventional-policy))
                    "lattice"
                    (format nil "lattice over ~a" was)))
          (r:logmsg :info "lattice: policy is now ~a" (p:policy-name policy))))
    (setf p:*policy* policy))
  ;; Remembered before anything else, so that a workspace created hours later
  ;; is born the same shape as the ones created here.  Without it, ENABLE's
  ;; COLS and ROWS described a moment rather than a session, and workspace 7
  ;; opened at a zoom nobody had asked for.
  ;; #157: COLS and ROWS are optional.  When given they apply to every plane
  ;; in the world, including one that came back from a saved layout with an
  ;; 8x6 viewport; the argument is the instruction the user just typed, and
  ;; silently keeping a saved size over it is the bug the issue names.  When
  ;; omitted they leave a restored plane's own viewport alone (a new plane
  ;; still gets 1x1, or whatever an earlier explicit ENABLE recorded here),
  ;; because REWRAP-AFTER-RESTORE calls ENABLE-IN with no arguments and must
  ;; not flatten every saved viewport to 1x1.
  (when cols-p (setf (car *default-viewport*) (max 1 (or cols 1))))
  (when rows-p (setf (cdr *default-viewport*) (max 1 (or rows 1))))
  (setf cols (and cols-p (max 1 (or cols 1)))
        rows (and rows-p (max 1 (or rows 1))))
  (when keys (install-lattice-keys))
  ;; Attach the drawing/pointer hooks, the restore rewrap, and the plane-undo
  ;; wrapper only now: loading the system must remain invisible until enabled.
  (install-lattice-feature-hooks)
  (let ((world r:*world*))
    (unless world
      (r:logmsg :info "lattice policy installed; no world yet, so nothing to wrap")
      (return-from enable :policy-only))
    (enable-in world :cols cols :rows rows)))

(defun rewrap-after-restore ()
  "Put the planes back after a saved layout replaced the tree.

Idempotent: ENABLE-IN wraps only workspaces that are not already planes, so a
state file written by a version that *does* save the grid — every version since
SERIALIZE-NODE became a protocol — comes back already correct and this does
nothing at all."
  (let ((world r:*world*))
    (when (and world (typep p:*policy* 'lattice-mixin))
      (enable-in world))))

(defun enable-in (world &key cols rows)
  "Wrap every workspace of WORLD in a plane, and relayout.

COLS and ROWS, when non-NIL, are set on every plane already in WORLD as well
as on any plane this call creates; NIL leaves an existing plane's viewport as
it found it.  That is what lets a saved 8x6 plane be restored intact by the
layout-restored hook (called with neither) while `(enable :cols 1 :rows 1)`
still does what it says (#157).  A new plane gets 1x1 when its axis is NIL."
  (let* ((root (c:world-root world))
         (new-cols (or cols 1))
         (new-rows (or rows 1)))
    (flet ((apply-viewport (grid)
             (let ((viewport (grid-viewport grid)))
               (when viewport
                 (when cols (setf (viewport-cols viewport) cols))
                 (when rows (setf (viewport-rows viewport) rows))))))
      ;; Wrap each workspace that is not already a plane, and apply an
      ;; explicit viewport to the ones that already are.
      (if (typep root 'c:stack)
          (loop for index from 0 below (c:container-count root)
                for child = (c:child-at root index)
                do (if (typep child 'grid)
                       (apply-viewport child)
                       (setf (c:child-at root index)
                             (make-grid :cols new-cols :rows new-rows
                                        :cells (list (cons (cell 0 0) child))))))
          (if (typep root 'grid)
              (apply-viewport root)
              (setf (c:world-root world)
                    (make-grid :cols new-cols :rows new-rows
                               :cells (list (cons (cell 0 0) root)))))))
    ;; Every path in the world just grew a cell on the front of it, so the
    ;; cursor moves even though nothing the user can see did.  Through
    ;; REPAIR-CURSOR rather than into the slot: it is REPAIR-PATH plus
    ;; ON-FOCUS-CHANGE plus the :FOCUS-CHANGED hook, and a status bar that
    ;; shows the address needs to hear about this one most of all.
    (p:repair-cursor (p:current-policy) world)
    (r:relayout :force t)
    (r:logmsg :info "lattice enabled: ~dx~d viewport"
              (or cols new-cols) (or rows new-rows))
    t))

(defun install-lattice-keys (&optional (keymap r:*keymap*))
  "Bind the lattice commands.  Generated, like the core keymap.

Everything the conventional layer bound still works: Super+arrows still move
between panes, and now keep going into the cell next door when they run out of
panes, because motion never knew the difference."
  (unless *lattice-keys-owned-p*
    (setf *lattice-keys-owned-p* t
          *lattice-keys-before-enable* nil))
  (flet ((mod+ (&rest extra) (apply #'r::modifier-string extra)))
    (let ((mod (mod+)) (shift (mod+ :shift)) (ctrl (mod+ :ctrl)))
      ;; Zoom.  minus and equal because that is what every other zoom is.
      (lattice-define-key keymap (format nil "~aminus" mod) '("zoom-out"))
      (lattice-define-key keymap (format nil "~aequal" mod) '("zoom-in"))
      (lattice-define-key keymap (format nil "~a0" ctrl) '("zoom-reset"))
      (lattice-define-key keymap (format nil "~aequal" shift) '("zoom-fit"))
      ;; Pan, and the cell-wise motions, on the same direction table the core
      ;; keymap uses — so nothing here has to know which keys mean which way.
      ;; The #154 key layout, in one place:
      ;;
      ;;   Super+HJKL          focus within the cell, stopping at its edge
      ;;                       (the core FOCUS binding stays; the lattice's
      ;;                        STEP-ADDRESS answers NIL at the cell boundary)
      ;;   Alt+Super+HJKL      next occupied cell, skipping empty ones
      ;;   Ctrl+Super+HJKL     resize the pane (core binding restored)
      ;;   Shift+Ctrl+Super+HJKL pan the plane
      ;;   Alt+Shift+Super+HJKL swap panes within the cell (core binding)
      ;;
      ;; The displaced core commands get a key each (#153):
      ;;   Ctrl+Alt+Super+HJKL send-to-output
      ;;   Alt+Super+t         tidy (was Shift+Super+t, which is jump-to-tag)
      ;;   Alt+Super+minus     scratchpad-toggle (Super+minus is zoom-out)
      ;; And the remaining eighth direction combination carries the lattice's
      ;; move-cell, so no lattice command loses its way out either.
      (loop for (direction . keys) in r::+direction-keys+
            do (dolist (key keys)
                 (lattice-define-key keymap (format nil "~a~a" mod key)
                   (list "focus" direction))
                 (lattice-define-key keymap (format nil "~a~a" shift key)
                   (list "move" direction))
                 (lattice-define-key keymap (format nil "~a~a" ctrl key)
                   (list "resize" direction))
                 (lattice-define-key keymap (format nil "~a~a" (mod+ :alt) key)
                   (list "goto-next-occupied" direction))
                 (lattice-define-key keymap (format nil "~a~a" (mod+ :ctrl :shift) key)
                   (list "pan" direction))
                 (lattice-define-key keymap (format nil "~a~a" (mod+ :alt :shift) key)
                   (list "swap" direction))
                 (lattice-define-key keymap (format nil "~a~a" (mod+ :ctrl :alt) key)
                   (list "send-to-output" direction))
                 (lattice-define-key keymap
                   (format nil "~a~a" (mod+ :ctrl :alt :shift) key)
                   (list "move-cell" direction))))
      (lattice-define-key keymap (format nil "~ag" mod) '("pan-to-cursor"))
      (lattice-define-key keymap (format nil "~at" (mod+ :alt)) '("tidy"))
      (lattice-define-key keymap (format nil "~aminus" (mod+ :alt))
        '("scratchpad-toggle"))
      ;; NOT Super+/.  That is HELP -- the one key that finds every other key,
      ;; the key the status-line hint points at, and the key a lost user is
      ;; told to press.  Taking it meant enabling the lattice silently removed
      ;; the way out of not knowing anything, and the hint became a lie.
      ;; lattice-status goes in the question submap beside the other "tell me
      ;; about this" commands, where it belongs.
      (let ((help-map (r:lookup-key keymap (r:kbd (format nil "~aquestion" shift)))))
        (when (typep help-map 'r:keymap)
          (lattice-define-key help-map "l" '("lattice-status"))))
      (r:rebind-keys)
      keymap)))

(defun disable ()
  "Take the lattice back off, restoring whatever it was composed over.

Not `go back to the conventional policy'.  That is what this did — a fresh
CONVENTIONAL-POLICY, so a session that had loaded somebody else's policy first
lost it here as surely as it lost it in ENABLE, and any slots it was carrying
went with it.  The class the policy had is remembered in
*POLICY-BEFORE-ENABLE* and put back, on the same object, so a policy carrying
state comes back carrying it.

The plane stays in the tree; it simply lays out as a single cell again because
the policy underneath has no idea what to do with a grid — which is worth
seeing once, because it is what the container protocol guarantees: an unknown
container is inert, not broken."
  (let ((policy p:*policy*))
    (cond ((not (typep policy 'lattice-mixin))
           (r:logmsg :info "lattice: not enabled, so nothing to take off")
           nil)
          (t (destructuring-bind (class . name)
                 (or *policy-before-enable*
                     (cons (find-class 'p:conventional-policy) "conventional"))
               (change-class policy class)
               (setf (p:policy-name policy) name))
             (setf *policy-before-enable* nil)
             ;; Every hook, the command wrapper and the key bindings go with
             ;; the feature.  Leaving the hooks attached made loading and
             ;; disabling invisible on paper only: the lattice kept drawing
             ;; its overlays, wrapping every command and holding its keys
             ;; after ENABLE was undone.
             (restore-lattice-keys)
             (remove-lattice-feature-hooks)
             (r:relayout :force t)
             t))))

;;; ==================================================================
;;; MAKING THE VOCABULARY REACHABLE
;;; ==================================================================

(defun install-lattice-vocabulary (&optional (package '#:latticewm/user))
  "Make the lattice's names visible in PACKAGE, which defaults to the one
configuration files and the REPL are read in.

Without this, loading the system gives you a working lattice whose commands
you cannot type: DEFCOMMAND interns its symbols in the package the file was
compiled in, which is LATTICE, and LATTICEWM/USER has no reason to know about
a package that did not exist when it was defined.  So (zoom-out) at a REPL is
an undefined function, and the whole extension appears to be broken while
working perfectly.

The mechanics -- USE-PACKAGE at load time, conflicts settled in the user's
favour before they can interrupt it -- live in R:INSTALL-VOCABULARY, which is
this paragraph's argument made executable once instead of three times (#121).
It returns the package it installed into.

THE NAME IS SPELLED OUT, and it was not: this was INSTALL-VOCABULARY, which is
exactly what R:INSTALL-VOCABULARY is called, so the two collided in
LATTICEWM/USER and the runtime's meaning was the one kept -- correctly, by the
rule that the name already there wins.  The result was a documented function
nobody could reach: a configuration file following this docstring and writing
(=install-vocabulary=) with no argument got the runtime function with no
source, which warns and installs nothing.  Two functions with one name and
different arguments is not a conflict to resolve, it is a collision to avoid,
and the fix is the name this file's sibling verb already uses:
=install-lattice-keys=.  #136."
  (r:install-vocabulary '#:lattice :package package :label "lattice"))

(eval-when (:load-toplevel :execute)
  (install-lattice-vocabulary))

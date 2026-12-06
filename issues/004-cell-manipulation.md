---
name: Cell Manipulation Primitives
about: Low-level operations for manipulating cells within the lattice
title: '[Module] Cell Manipulation Primitives'
labels: enhancement, module
---

## Summary

The user wants to "really be able to do anything" with cells — split, combine, swap, and any other operation. The only thing that should be a bug is something that cannot be done.

## Current State

The lattice provides:
- **Navigation**: goto, goto-name, goto-next-occupied, pan, zoom
- **Movement**: move-to-cell, move-cell
- **Sizing**: resize-column, resize-row
- **Naming**: name-cell
- **Viewing**: zoom-in, zoom-out, zoom-fit, zoom-to

## Missing Operations

### 1. Split Operations
- `split-cell` — Split the current cell into two cells along an axis
- `split-cell-at` — Split at a specific coordinate
- `split-cell-into` — Split into N cells

### 2. Combine Operations
- `combine-cells` — Merge adjacent cells
- `combine-all` — Merge all cells in a region
- `flatten-cell` — Remove all splits inside a cell

### 3. Swap Operations
- `swap-cell` — Swap with adjacent cell in a direction
- `swap-cell-with` — Swap with a named cell
- `swap-cell-pair` — Swap two specific cells

### 4. Copy Operations
- `copy-cell` — Copy a cell's contents to another cell
- `clone-cell` — Duplicate a cell

### 5. Delete Operations
- `delete-cell` — Remove a cell and its contents
- `clear-cell` — Empty a cell but keep it
- `tidy-grid` — Remove all empty cells (already exists in lattice/grid.lisp)

### 6. Region Operations
- `select-region` — Select a rectangular region of cells
- `move-region` — Move a region to another location
- `resize-region` — Resize a region of cells

### 7. Transform Operations
- `rotate-cells` — Rotate cells in a region
- `flip-cells` — Flip cells along an axis
- `transpose-cells` — Transpose rows and columns

## Implementation Notes

These operations would be implemented as:
1. Commands in `lattice/commands.lisp`
2. Generic functions in the policy layer for customization
3. Methods that operate on the grid's hash table

The key insight is that cells are just hash table entries at (X, Y) coordinates, so:
- Split = create new entries at adjacent coordinates
- Combine = move entries from one coordinate to another
- Swap = exchange entries at two coordinates

## Integration with Existing Code

The existing `tree-move` function in `model/surgery.lisp` already handles moving nodes between paths. The new operations would use similar machinery but adapted for the grid's coordinate system.

## Questions

- Should these operations work across different planes (Z-axis)?
- How should undo/redo work with cell operations?
- Should there be a selection mechanism for batch operations?

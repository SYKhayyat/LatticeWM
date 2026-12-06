---
name: Cell Operations Module
about: Split, combine, and swap cells within the lattice
title: '[Module] Cell Operations'
labels: enhancement, module
---

## Summary

The user wants full flexibility to manipulate cells within the lattice: split a cell into sub-cells, combine multiple cells into one, and swap cells with each other. All operations should work within each cell.

## Motivation

Currently, the lattice provides:
- Navigation between cells
- Moving windows between cells
- Resizing columns and rows
- Naming cells

But it lacks:
- Splitting a cell into sub-cells (like splitting a pane in the default layout)
- Combining multiple cells into one (merging)
- Swapping two cells (exchanging their contents)

## Proposed Design

### Commands

1. **split-cell** — Split the current cell along an axis, creating two cells
   - Takes a direction (:horizontal or :vertical)
   - The current window stays in one cell, an empty pane goes in the other

2. **combine-cells** — Merge the current cell with an adjacent cell
   - Takes a direction
   - Moves all windows from the target cell into the current cell
   - The target cell becomes empty

3. **swap-cell** — Swap the contents of two cells
   - Takes a direction (swap with the cell in that direction)
   - Exchanges windows between the two cells

4. **swap-cell-with** — Swap the current cell with a named cell
   - Takes a cell name
   - Exchanges windows between the two cells

### Implementation Notes

These operations work on the grid's hash table:
- `split-cell` would create a new cell at an adjacent coordinate
- `combine-cells` would move all children from one cell to another
- `swap-cell` would exchange the nodes at two coordinates

### Integration with Existing Commands

The existing `move-to-cell` and `move-cell` commands move windows between cells. The new commands would:
- `split-cell` creates new cells (like `split-pane` does for splits)
- `combine-cells` removes cells (like `close-window` does for leaves)
- `swap-cell` exchanges cell contents (like `swap` does for windows)

## Questions

- Should `split-cell` create a split inside the cell, or split the cell itself?
- How should combining cells handle conflicts (e.g., both cells have windows)?
- Should these commands work across different planes (Z-axis)?

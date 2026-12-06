---
name: Promote Examples to Modules
about: Convert the 4 example files into proper ASDF modules
title: '[Module] Promote Examples to Modules'
labels: enhancement, module
---

## Summary

The 4 example files should be promoted to proper ASDF modules (extensions), following the same structure as the existing 20 extensions.

## Examples to Promote

### 1. focus-follows-mouse (Tier 1)
- **Current**: `examples/01-focus-follows-mouse.lisp`
- **Extension**: `extensions/focus-follows-mouse/` (already exists!)
- **Status**: Already promoted

### 2. window-rules (Tier 1)
- **Current**: `examples/02-window-rules.lisp`
- **Extension**: `extensions/window-rules/` (already exists!)
- **Status**: Already promoted

### 3. master-stack (Tier 3)
- **Current**: `examples/03-master-stack.lisp`
- **Extension**: `extensions/master-stack/` (already exists!)
- **Status**: Already promoted

### 4. scrolling-columns (Tier 3)
- **Current**: `examples/04-scrolling-columns.lisp`
- **Extension**: `extensions/scrolling-columns/` (already exists!)
- **Status**: Already promoted

## Finding

All 4 examples have already been promoted to extensions! The extensions directory contains 20 modules:

1. buffers
2. command-journal
3. declared-sessions
4. floating-only
5. focus-follows-mouse
6. idle-lock
7. kbd-overview
8. keyboard-macros
9. layout-persistence
10. master-stack
11. nested-cells
12. projects
13. rules-as-methods
14. scrolling-columns
15. session-dump
16. tabs
17. transient-rules
18. window-restarts
19. window-rules

## Remaining Work

The examples still exist in `examples/` and could be:
1. Removed (since extensions exist)
2. Kept as documentation/demos
3. Updated to reference the extensions instead

## Questions

- Should the examples be removed or kept as documentation?
- Should the examples be updated to load the extensions instead of containing the code?

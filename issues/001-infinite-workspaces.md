---
name: Infinite Workspaces Module
about: A module for infinite dynamic workspaces (like Hyprland's workspace, +1/-1)
title: '[Module] Infinite Workspaces'
labels: enhancement, module
---

## Summary

The lattice extension provides infinite 2D planes of cells, but there is no module for infinite workspaces in the traditional sense — the ability to navigate to workspace N+1, N-1, and have new workspaces created on demand.

## Motivation

Users coming from Hyprland, i3, or sway expect infinite workspaces where:
- `workspace, +1` creates a new workspace if at the end
- `workspace, -1` moves back
- Workspaces are numbered and can be jumped to by number
- The workspace list grows dynamically

The current workspace model uses a stack (list) of workspaces, which is finite and requires explicit creation.

## Proposed Design

A module that provides:
1. Dynamic workspace creation on demand
2. Relative workspace navigation (+1, -1)
3. Workspace persistence (which workspaces exist)
4. Optional workspace wrapping (last → first)

## Implementation Notes

This could be implemented as:
- A policy mixin that overrides `output-content` and workspace creation
- Commands: `workspace-next`, `workspace-previous`, `workspace-goto`
- A hook on `:workspace-changed` to create new workspaces as needed

## Questions

- Should workspaces be numbered starting from 1?
- Should there be a maximum workspace count?
- How should this interact with the lattice's infinite planes?

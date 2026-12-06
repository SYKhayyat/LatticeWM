---
name: Searchable Launcher Module
about: Search applications, projects, and actions from the running LatticeWM image
title: '[Module] Searchable Launcher'
labels: enhancement, module
---

## Summary

Add an optional launcher module for LatticeWM. One key opens a searchable list of applications, projects, `$PATH` commands, calculator results, and user-defined Lisp actions. Selecting an item executes it in the running window manager.

The module should use LatticeWM's existing minibuffer, command registry, and live Lisp image. It should not add a second daemon, a second window, or a second configuration language.

## Motivation

LatticeWM already has the difficult parts needed for a launcher:

- a resident Common Lisp process;
- a minibuffer with completion;
- commands and argument types;
- live configuration and reloading;
- a control socket and SWANK;
- project state through the `projects` extension.

What is missing is a single searchable action surface for desktop applications, `$PATH` commands, projects, and arbitrary Lisp actions. A separate launcher would duplicate the process, UI, configuration, and failure handling that LatticeWM already provides.

## Proposed Design

Create a separate ASDF extension, provisionally named `launcher`, with no changes under `src/`.

### Sources

A source returns candidate records. Each record contains a title, optional subtitle, source name, stable identity, and an action.

Initial sources:

- XDG desktop entries;
- executables in `$PATH`;
- registered projects from the `projects` extension;
- arithmetic expressions;
- user-defined Lisp actions.

Desktop-entry parsing should ignore entries that are not valid launchers, and execution should not silently invoke an untrusted shell string.

### Matching and ranking

- Fuzzy subsequence matching with configurable scoring.
- Prefix and substring matches as ranking bonuses.
- Optional frecency from `$XDG_STATE_HOME`.
- Deterministic tie-breaking.
- A bounded result list for the minibuffer.

Matching and ranking should be replaceable through documented generic functions, not hard-coded into the source registry.

### Actions

An action is selected in the minibuffer and executed in the LatticeWM process. The first actions should include:

- launch a desktop application;
- run a `$PATH` executable;
- switch to a project;
- copy a result to the clipboard when a clipboard backend is available;
- evaluate a configured Lisp action.

The launcher should catch action errors, report them through the existing notification path, and keep the session alive.

### Configuration

The module should be configured from `~/.config/latticewm/init.lisp`:

```lisp
(load-extension "launcher")
(launcher:enable)
(launcher:define-action "lattice"
  "Switch to the lattice project"
  (lambda () (projects:switch-to-project "lattice")))
```

The exact package name and project API may change during implementation, but the extension must not require users to edit `src/`.

## Non-goals for the first version

- No second resident daemon.
- No native X11 or Wayland renderer.
- No network search unless explicitly configured.
- No plugin marketplace or out-of-process plugin protocol.
- No replacement for the existing `M-x` command palette.

## Acceptance Criteria

- [ ] Loading the module does not change core LatticeWM behavior when disabled.
- [ ] The core loads and runs without the module.
- [ ] One key opens a searchable list using the existing minibuffer.
- [ ] Desktop applications, `$PATH` executables, projects, calculator input, and Lisp actions can be represented.
- [ ] Matching and ranking are replaceable and covered by unit tests.
- [ ] Selecting an item runs the action without terminating LatticeWM.
- [ ] A failing action is reported and does not crash the window manager.
- [ ] Desktop-entry parsing and action execution are tested without a compositor.
- [ ] The module composes with `projects` rather than owning project state.
- [ ] The extension is documented as an extension, not as a core subsystem.

## Questions

- Should the launcher reuse the existing minibuffer directly, or add a dedicated launcher prompt?
- Should the initial release include frecency persistence?
- Which clipboard mechanism should be supported first?
- Should the extension live in this repository or in the planned `latticewm-contrib` repository?
- Should desktop-entry actions use a direct `posix_spawn` path, or a constrained command representation?

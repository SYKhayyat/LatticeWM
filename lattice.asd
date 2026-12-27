;;;; lattice.asd --- The lattice, as a separate system.
;;;;
;;;; It is a separate system on purpose, and the purpose is falsifiability.
;;;;
;;;; PLAN.org Delta 2: "the lattice lives in a separate ASDF system that
;;;; depends only on the core's exported policy package.  Core loads, starts
;;;; and runs with the lattice absent.  Any core edit the lattice demands shows
;;;; up as a failing gate, on the day it happens, from day one.  This keeps
;;;; D21's falsifiability and removes its scheduling risk.  It costs nothing."
;;;;
;;;; Two rules, and they are the project:
;;;;
;;;;   1. Nothing in lattice/ may edit anything in src/.
;;;;   2. The core must load, start and run with this system absent.
;;;;
;;;; Both are checked by tools/gates.lisp, gates 3 and 4, on every build.

(defsystem "lattice"
  :description "An infinite zoomable plane of cells, as an extension to LatticeWM."
  :long-description
  "Workspaces become an unbounded two-dimensional plane of cells, each holding
an ordinary split tree, with a zoom that goes out to a map of the whole plane.
It is a separate system that depends only on the core's exported policy
package, and it is here to be the proof that the extension surface is one: it
adds a container kind, ten policy methods and a vocabulary of commands, and
edits nothing under src/."
  :author "Shaul Khayyat"
  :mailto "shaul.khayyat@cloudresearch.com"
  :homepage "https://github.com/SYKhayyat/LatticeWM"
  :source-control (:git "https://github.com/SYKhayyat/LatticeWM.git")
  :bug-tracker "https://github.com/SYKhayyat/LatticeWM/issues"
  :license "GPL-3.0-or-later"
  ;; The same VERSION file the core reads, and deliberately not a version of
  ;; its own.  The lattice is a separate *system* so that the core can be built
  ;; without it; it is not a separately *released* thing, and giving it a
  ;; number that can drift from the core's would invent a compatibility
  ;; question nobody has asked.  See latticewm.asd for why the file exists.
  :version (:read-file-line "VERSION")
  :depends-on ("latticewm")
  :serial t
  :components
  ((:module "lattice"
    :serial t
    :components
    ((:file "package")
     (:file "grid")
     (:file "policy")
     (:file "commands")
     (:file "undo")
     (:file "map")
     ;; after map, because the peek is the map drawn over the session rather
     ;; than instead of it: MAP-SHOWN-P is the question PEEK answers yes to.
     (:file "peek")
     ;; after peek: a press claims the map, and the map is what the peek shows.
     (:file "pointer")
     ;; after pointer: a press on empty space is a handle, and the map decides
     ;; what counts as empty.
     (:file "pan")
     ;; after pan: the preview claims a press the same way, through the seam
     ;; pan.lisp declares.
     (:file "preview")
     (:file "overlay")
     ;; after overlay: the ephemeral jump labels are a badge drawn on the same
     ;; cells, from the same CELL-RECTS, and share its overlay machinery.
     (:file "labels")))))

(defsystem "lattice/tests"
  :description "Tests for the lattice, and for its interoperation with splits."
  :depends-on ("lattice" "latticewm/tests" "fiveam")
  :serial t
  :components
  ((:module "tests"
    :serial t
    :components
    ((:file "test-lattice"))))
  :perform (test-op (o c) (symbol-call :lattice/tests :run-all)))

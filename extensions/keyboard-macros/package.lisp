;;;; keyboard-macros/package.lisp

(defpackage #:keyboard-macros
  (:use #:cl)
  (:local-nicknames (#:c #:latticewm/core)
                    (#:p #:latticewm/policy)
                    (#:r #:latticewm/runtime))
  (:documentation
   "Record a sequence of commands; play it back.

    (let ((macro-map (make-keymap :name \"macro\")))
      (define-key macro-map \"(\" '(\"start-macro\"))
      (define-key macro-map \")\" '(\"stop-macro\"))
      (define-key macro-map \"p\" '(\"play-macro\"))
      (define-key *keymap* \"Super+x\" macro-map))

One wrapper on the command path is the whole mechanism.")
  (:export #:*macro*
           #:*macros*
           #:*excluded-commands*
           #:enable #:disable #:enabled-p
           #:recording-p
           #:start-macro #:stop-macro
           #:play-macro
           #:save-macro
           #:all-macro-names
           #:delete-macro))

(require "helix/editor.scm")
(require "helix/misc.scm")

(provide set-labels!
         clear-labels!)

(define (clear-labels!)
    (set-jump-labels (editor-focus) '()))

(define (set-labels! entries)
    (set-jump-labels (editor-focus) entries))

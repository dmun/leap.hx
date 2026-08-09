(require "helix/editor.scm")
(require "helix/misc.scm")

(provide push-labels!
         pop-labels!)

(define (pop-labels!)
    (set-jump-labels (editor-focus) '()))

(define (push-labels! entries)
    (set-jump-labels (editor-focus) entries))

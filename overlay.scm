(require "helix/editor.scm")
(require "helix/misc.scm")

(provide
  set-labels!
  clear-labels!)

(define (clear-labels!)
  (set-jump-labels (editor-focus) '()))

(define (set-labels! labels)
  (set-jump-labels
    (editor-focus)
    (map
      (lambda (label)
        (list (+ 2 (car label)) (string (cadr label))))
      (filter (lambda (l)
               (cadr l))
        labels))))

(require "helix/editor.scm")
(require "helix/misc.scm")

(provide
  set-labels!
  clear-labels!)

(define (clear-labels!)
  (set-jump-labels (editor-focus) '()))

(define (set-labels! view-id labels)
  (set-jump-labels
    view-id
    (map
      (lambda (label)
        (list (+ 2 (car label)) (string (cadr label))))
      (filter (lambda (l)
               (cadr l))
        labels))))

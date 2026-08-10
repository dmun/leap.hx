(require "helix/editor.scm")
(require "helix/misc.scm")

(provide
  set-labels!
  clear-labels!)

(define (clear-labels!)
  (set-jump-labels (editor-focus) '()))

(define (set-labels! view-id targets)
  (set-jump-labels
    view-id
    (map
      (lambda (t)
        (list (+ 2 (car t)) (string (cdr t))))
      (filter (lambda (l)
               (cdr l))
        targets))))

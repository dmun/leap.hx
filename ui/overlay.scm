(require "helix/misc.scm")
(require "../core/target.scm")

(provide set-target-labels!
         clear-labels!)

(define (clear-labels! view-id)
  (set-jump-labels view-id '()))

(define (set-target-labels! view-id targets)
  (set-jump-labels
    view-id
    (map (lambda (value)
           (list (target-start value) (string (target-label value))))
         (filter (lambda (value) (target-label value)) targets))))

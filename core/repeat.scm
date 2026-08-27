(provide repeat-recipe
         repeat-recipe?
         repeat-recipe-direction
         repeat-recipe-query
         record-repeat!
         last-repeat-recipe
         reverse-direction)

(struct repeat-recipe (direction query) #:transparent)

;; Durable command history is the one intentional global.  It never retains
;; an active context, editor range, or target.
(define last-repeat (box #f))

(define (record-repeat! direction query)
  (set-box! last-repeat (repeat-recipe direction query)))

(define (last-repeat-recipe)
  (unbox last-repeat))

(define (reverse-direction direction)
  (cond
    [(equal? direction 'forward) 'backward]
    [(equal? direction 'backward) 'forward]
    [else 'both]))

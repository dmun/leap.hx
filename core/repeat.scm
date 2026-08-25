(require "context.scm")

(provide repeat-recipe
         repeat-recipe?
         repeat-recipe-spec
         repeat-recipe-query
         record-repeat!
         last-repeat-recipe
         reversed-spec)

(struct repeat-recipe (spec query) #:transparent)

;; Durable command history is the one intentional global.  It never retains
;; an active context, editor range, or target.
(define last-repeat (box #f))

(define (record-repeat! invocation-spec query)
  (when (spec-repeatable? invocation-spec)
    (set-box! last-repeat (repeat-recipe invocation-spec query))))

(define (last-repeat-recipe)
  (unbox last-repeat))

(define (reverse-direction direction)
  (cond
    [(equal? direction 'forward) 'backward]
    [(equal? direction 'backward) 'forward]
    [else 'both]))

(define (reversed-spec value)
  (spec (spec-source value)
        (reverse-direction (spec-direction value))
        (spec-min-query-chars value)
        (spec-max-query-chars value)
        (spec-label-mode value)
        (spec-labels value)
        (spec-auto-jump? value)
        (spec-repeatable? value)
        (spec-jump-select? value)))

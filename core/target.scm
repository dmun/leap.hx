(require "helix/static.scm")

(provide target
         target?
         target-view-id
         target-key
         target-range
         target-label
         set-target-label!
         target-start
         target-end)

;; Targets are fresh per context.  Only label is mutated after construction.
(struct target (view-id key range label)
  #:mutable
  #:transparent)

(define (target-start value)
  (range->from (target-range value)))

(define (target-end value)
  (range->to (target-range value)))

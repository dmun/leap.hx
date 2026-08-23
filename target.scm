(require "macros.scm")
(require "helix/static.scm")

(provide label?
         target
         target?
         target-start
         target-end
         target-range
         target-view-id
         target-chars
         target-label
         set-target-label!)

(struct target (view-id chars range label)
  #:mutable
  #:transparent)

(define/contract (target-start target)
  (->/c target? number?)
  (range->from (target-range target)))

(define/contract (target-end target)
  (->/c target? number?)
  (range->to (target-range target)))

(define/contract (label? v)
  (->/c any/c bool?)
  (or
    (equal? v #f)
    (char? v)
    (string? v)))

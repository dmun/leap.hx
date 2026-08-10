(struct target (view-id chars range label)
  #:mutable
  #:transparent)

(define (target-start target)
  (range->from (target-range target)))

(define (target-end target)
  (range->to (target-range target)))

(define (target-label-value? value)
  (or
    (equal? value #f)
    (char? value)
    (string? value)))

(define (target-index? value)
  (and
    (int? value)
    (>= value 0)))

(provide
  (contract/out target
    (->/c any/c any/c any/c target-label-value? target?))
  target?
  (contract/out target-range
    (->/c target? any/c))
  (contract/out target-start
    (->/c target? any/c))
  (contract/out target-end
    (->/c target? any/c))
  (contract/out target-view-id
    (->/c target? any/c))
  (contract/out target-chars
    (->/c target? any/c))
  (contract/out target-label
    (->/c target? target-label-value?))
  (contract/out set-target-range!
    (->/c target? any/c any/c))
  (contract/out set-target-view-id!
    (->/c target? any/c any/c))
  (contract/out set-target-chars!
    (->/c target? any/c))
  (contract/out set-target-label!
    (->/c target? target-label-value? any/c)))

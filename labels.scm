(require "helix/static.scm")
(require "target.scm")

(define LABELS (string->list "sfnutr/SFNLHMGVQYT?"))
(define CONCEALED-LABEL " ")

(provide prepare-targets)

;; sorts and filters targets based on cursor and direction
(define (prepare-targets targets cursor direction)
  (define (distance target)
    (abs (- (target-start target) cursor)))
  (define (wanted? pos)
    (cond
      [(equal? direction 'forward) (> pos cursor)]
      [(equal? direction 'backward) (< pos cursor)]
      [else (not (= pos cursor))]))
  (sort
    (transduce targets
      (filtering (lambda (target) (wanted? (target-start target))))
      (into-list))
    (lambda (a b) (< (distance a) (distance b)))))

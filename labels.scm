(require "helix/static.scm")
(require "target.scm")

(define LABELS (string->list "sfnutr/SFNLHMGVQYT?"))
(define OFFSET #f)
(define CONCEALED-LABEL " ")

(provide
  prepare-targets
  conceal-conflicts
  labelled)

(define (zip-labels positions labels)
  (map (lambda (position label)
        (list position (list->string (list label))))
    positions
    labels))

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

;; sorts and filters pairs based on cursor and direction
(define (prepare-pairs pairs cursor direction)
  (sort (filter (lambda (pair)
                 (let ([pos (car pair)])
                   (cond
                     [(equal? direction 'forward) (> pos cursor)]
                     [(equal? direction 'backward) (< pos cursor)]
                     [else (not (= pos cursor))])))
         pairs)
    (lambda (a b) (< (abs (- (car a) cursor)) (abs (- (car b) cursor))))))

(define (labelled targets)
  (if (null? targets)
    '()
    (zip-labels
      (map (lambda (p)
                   (if OFFSET
                       (+ 2 p)
                       p))
        (cdr targets))
      LABELS)))

(define (conceal-conflicts entries starts)
  (define (claimed-twice? pos)
    (< 1 (length (filter (lambda (e) (= (car e) pos)) entries))))
  (map (lambda (e)
        (if (or (claimed-twice? (car e)) (member (car e) starts))
          (list (car e) CONCEALED-LABEL)
          e))
    entries))

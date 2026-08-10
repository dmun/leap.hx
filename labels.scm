(require "helix/static.scm")
(require "target.scm")

(define LABELS (string->list "sfnutr/SFNLHMGVQYT?"))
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
  (sort (filter (lambda (target)
                 (let ([pos (target-start target)])
                   (log::debug! target)
                   (cond
                     [(equal? direction 'forward) (> pos cursor)]
                     [(equal? direction 'backward) (< pos cursor)]
                     [else (not (= pos cursor))])))
         targets)
    (lambda (a b)
      (let ([p1 (target-start a)]
            [p2 (target-start b)])
        (< (abs (- p1 cursor)) (abs (- p2 cursor)))))))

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
    (zip-labels (map (lambda (p) (+ 2 p)) (cdr targets)) LABELS)))

(define (conceal-conflicts entries starts)
  (define (claimed-twice? pos)
    (< 1 (length (filter (lambda (e) (= (car e) pos)) entries))))
  (map (lambda (e)
        (if (or (claimed-twice? (car e)) (member (car e) starts))
          (list (car e) CONCEALED-LABEL)
          e))
    entries))

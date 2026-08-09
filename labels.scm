(define LABELS (string->list "sfnutr/SFNLHMGVQYT?"))
(define CONCEALED-LABEL " ")

(provide find-targets
         conceal-conflicts
         labelled)

(define (zip-labels positions labels)
  (map (lambda (position label)
         (list position (list->string (list label))))
       positions
       labels))


(define (find-targets positions cursor direction)
  (sort (filter (lambda (p)
                  (cond
                    [(equal? direction 'forward) (> p cursor)]
                    [(equal? direction 'backward) (< p cursor)]
                    [else (not (= p cursor))]))
                positions)
        (lambda (a b) (< (abs (- a cursor)) (abs (- b cursor))))))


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


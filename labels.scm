(define LABELS (string->list "sfnutr/SFNLHMGVQYT?"))
(define CONCEALED-LABEL " ")

(provide candidates-from
         conceal-conflicts
         labelled)

(define (zip-labels positions labels)
  (map (lambda (position label)
         (list position (list->string (list label))))
       positions
       labels))


(define (candidates-from positions origin direction)
  (sort (filter (lambda (p)
                  (cond
                    [(equal? direction 'forward) (> p origin)]
                    [(equal? direction 'backward) (< p origin)]
                    [else (not (= p origin))]))
                positions)
        (lambda (a b) (< (abs (- a origin)) (abs (- b origin))))))


(define (label-pos p)
  (+ 2 p))


(define (labelled candidates)
  (if (null? candidates)
      '()
      (zip-labels (map (lambda (p) (+ 2 p)) (cdr candidates)) LABELS)))


(define (conceal-conflicts entries starts)
  (define (claimed-twice? pos)
    (< 1 (length (filter (lambda (e) (= (car e) pos)) entries))))
  (map (lambda (e)
         (if (or (claimed-twice? (car e)) (member (car e) starts))
             (list (car e) CONCEALED-LABEL)
             e))
       entries))


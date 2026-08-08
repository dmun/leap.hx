(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require-builtin helix/core/text as text.)

(define DEFAULT-HEIGHT 40)

(provide window-pairs
         pair-matches
         pair-groups)
          

(define (upper? c)
  (not (char=? c (char-downcase c))))


(define (char-matcher c1)
  (if (upper? c1) char=? char-ci=?))


(define (fold-case c1 c2)
  (if (upper? c1) c2 (char-downcase c2)))


(define (search-window rope)
  (let* ([area (editor-focused-buffer-area)]
         [height (if area (area-height area) DEFAULT-HEIGHT)]
         [line (get-current-line-number)]
         [lo (max 0 (- line height))]
         [hi (+ line height 1)])
    (list (text.rope-line->char rope lo)
          (if (>= hi (text.rope-len-lines rope))
            (text.rope-len-chars rope)
            (text.rope-line->char rope hi)))))


(define (window-pairs rope c1)
  (let* ([window (search-window rope)]
         [offset (car window)]
         [chars (string->list
                  (text.rope->string (text.rope->slice rope offset (cadr window))))]
         [same? (char-matcher c1)])
    (define (walk rest i acc)
      (if (or (null? rest) (null? (cdr rest)))
        (reverse acc)
        (walk (cdr rest)
              (+ i 1)
              (if (same? (car rest) c1)
                (cons (cons (+ offset i) (cadr rest)) acc) acc))))
    (walk chars 0 '())))


(define (pair-matches pairs c1 c2)
  (let ([same? (char-matcher c1)])
    (map car (filter (lambda (p) (same? (cdr p) c2)) pairs))))


(define (pair-groups pairs c1)
  (define (keys rest acc)
    (cond
      [(null? rest) (reverse acc)]
      [(member (fold-case c1 (cdr (car rest))) acc) (keys (cdr rest) acc)]
      [else (keys (cdr rest) (cons (fold-case c1 (cdr (car rest))) acc))]))
  (map (lambda (key)
         (map car
              (filter (lambda (p) (equal? (fold-case c1 (cdr p)) key)) pairs)))
       (keys pairs '())))


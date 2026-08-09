(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require-builtin helix/core/text as text.)

(define DEFAULT-HEIGHT 40)

(provide find-view-pairs
         find-matching-pair-positions
         pairs->pair-groups)
          

(define (upper? ch)
  (not (char=? ch (char-downcase ch))))


(define (char-matcher ch1)
  (if (upper? ch1) char=? char-ci=?))


(define (fold-case ch1 ch2)
  (if (upper? ch1) ch2 (char-downcase ch2)))


;;@doc
;;
;; Return the character bounds of the current search window.
;;
;; ```scheme
;; (current-search-window rope)
;; ```
;;
;; rope : Rope
;; -> (list start end)
;;
(define (current-search-window rope)
  (let* ([area (editor-focused-buffer-area)]
         [height (if area (area-height area) DEFAULT-HEIGHT)]
         [line (get-current-line-number)]
         [lo (max 0 (- line height))]
         [hi (+ line height 1)])
    (list (text.rope-line->char rope lo)
          (if (>= hi (text.rope-len-lines rope))
            (text.rope-len-chars rope)
            (text.rope-line->char rope hi)))))

;;@doc
;;
;; Find character pairs in the current search window.
;;
;; ```scheme
;; (find-view-pairs rope ch1)
;; ```
;;
;; rope : Rope
;; ch1 : char
;; -> (list (position . char))
;;
(define (find-view-pairs view-id ch1)
  (let* ([rope (editor->text (editor->doc-id view-id))]
         [window (current-search-window rope)]
         [offset (car window)]
         [chars (string->list
                  (text.rope->string (text.rope->slice rope offset (cadr window))))]
         [same? (char-matcher ch1)])
    (define (walk rest i acc)
      (if (or (null? rest) (null? (cdr rest)))
        (reverse acc)
        (walk (cdr rest)
              (+ i 1)
              (if (same? (car rest) ch1)
                (cons (cons (+ offset i) (cadr rest)) acc) acc))))
    (walk chars 0 '())))


;;@doc
;;
;; Find pair positions whose second character matches ch2.
;;
;; ```scheme
;; (find-matching-pair-positions pairs ch1 ch2)
;; ```
;;
;; pairs : (list (position . char))
;; ch1 : char
;; ch2 : char
;; -> (list position)
;;
(define (find-matching-pair-positions pairs ch1 ch2)
  (let ([same? (char-matcher ch1)])
    (map car (filter (lambda (p) (same? (cdr p) ch2)) pairs))))


;;@doc
;;
;; Group pair positions by their second character.
;;
;; ```scheme
;; (pairs->pair-groups pairs ch1)
;; ```
;;
;; pairs : (list (position . char))
;; ch1 : char
;; -> (list (list position))
;;
(define (pairs->pair-groups pairs ch1)
  (define (keys rest acc)
    (cond
      [(null? rest) (reverse acc)]
      [(member (fold-case ch1 (cdr (car rest))) acc) (keys (cdr rest) acc)]
      [else (keys (cdr rest) (cons (fold-case ch1 (cdr (car rest))) acc))]))
  (map (lambda (key)
         (map car
              (filter (lambda (p) (equal? (fold-case ch1 (cdr p)) key)) pairs)))
       (keys pairs '())))

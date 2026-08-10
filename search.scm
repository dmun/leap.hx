(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require-builtin helix/core/text)

(define DEFAULT-HEIGHT 40)

(provide
  find-view-pairs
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
    (list (rope-line->char rope lo)
      (if (>= hi (rope-len-lines rope))
        (rope-len-chars rope)
        (rope-line->char rope hi)))))

(define (positions->pairs positions window-rope window-start)
  (cond
    [(null? positions) '()]
    [else
      (let* ([start (car positions)]
             [end (cadr positions)]
             [position (+ window-start start)]
             [second-char
               (rope-char-ref window-rope (- end 1))])
        (cons
          (list position second-char)
          (positions->pairs
            (cddr positions)
            window-rope
            window-start)))]))

(define (positions->ranges lst)
  (let loop ([xs lst] [acc '()])
    (if (null? xs)
      (reverse acc)
      (loop (cddr xs) (cons (range (car xs) (cadr xs)) acc)))))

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
         [window-start (car window)]
         [window-rope (rope->slice rope window-start (cadr window))]
         [positions (rope-regex-positions (string ch1 #\.) window-rope)]
         [ranges (positions->ranges positions)])
    (map
      (lambda (range)
        (let ([doc-position (+ window-start (range->from range))]
              [char2 (rope-char-ref window-rope (- (range->to range) 1))])
          (cons doc-position char2)))
      ranges)))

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
(define (pairs->pair-groups pairs)
  (define groups (hash))
  (for-each
    (lambda (pair)
      (let* ([key (cdr pair)]
             [existing (if (hash-contains? groups key)
                        (hash-get groups key)
                        '())])
        (set! groups
          (hash-insert groups key
            (cons pair existing)))))
    pairs)
  groups)

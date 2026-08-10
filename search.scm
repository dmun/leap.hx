(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require "helix/configuration.scm")
(require-builtin helix/core/text)

(require "target.scm")

(define DEFAULT-HEIGHT 40)

(provide
  find-view-targets
  pairs->pair-groups)

(define (upper? char)
  (not (char=? char (char-downcase char))))

(define (char-matcher char1)
  (if (upper? char1) char=? char-ci=?))

(define (fold-case char1 char2)
  (if (upper? char1) char2 (char-downcase char2)))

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

(define (ci-search? char1)
  (and
    (get-config-option-value "search.smart-case")
    (not (upper? char1))))

(define (pair-pattern char1)
  (if (ci-search? char1)
    (string-append "(?i)" (string char1 #\.))
    (string-append (string char1 #\.))))

;; -> (list (list target) (hash char2 (list target)))
(define (find-view-targets view-id char1)
  (let* ([rope (editor->text (editor->doc-id view-id))]
         [window (current-search-window rope)]
         [window-rope (rope->slice rope (car window) (cadr window))]
         [positions
           (map (lambda (pos)
                 (+ pos (car window)))
             (rope-regex-positions
               (pair-pattern char1)
               window-rope))]
         [ranges (positions->ranges positions)])
    (let loop ([remaining (reverse ranges)] [targets '()] [sublists (hash)])
      (if (null? remaining)
        (list targets sublists)
        (let* ([range (car remaining)]
               [char2 (rope-char-ref rope (+ (range->from range) 1))]
               [key (fold-case char1 char2)]
               [t (target view-id (cons char1 char2) range #f)]
               [existing (if (hash-contains? sublists key)
                           (hash-get sublists key)
                           '())])
          (loop (cdr remaining)
            (cons t targets)
            (hash-insert sublists key (cons t existing))))))))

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

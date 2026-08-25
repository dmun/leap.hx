(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require "helix/configuration.scm")
(require-builtin helix/core/text)

(require "target.scm")

(provide current-search-window
         discover-targets
         prepare-targets
         narrow-targets
         group-targets-by-next-char
         query-matches-prefix?
         normalized-next-char)

(define default-height 40)

(define (current-search-window rope)
  (let* ([area (editor-focused-buffer-area)]
         [height (if area (area-height area) default-height)]
         [line (get-current-line-number)]
         [low (max 0 (- line height))]
         [high (+ line height 1)])
    (list (rope-line->char rope low)
          (if (>= high (rope-len-lines rope))
              (rope-len-chars rope)
              (rope-line->char rope high)))))

(define (positions->ranges positions offset)
  (let loop ([rest positions] [result '()])
    (if (null? rest)
        (reverse result)
        (loop (cddr rest)
              (cons (range (+ offset (car rest))
                           (+ offset (cadr rest)))
                    result)))))

(define (word-targets view-id rope window-start window-end)
  (let* ([window-rope (rope->slice rope window-start window-end)]
         [ranges (positions->ranges
                   (rope-regex-positions "\\b\\w+" window-rope)
                   window-start)])
    (map (lambda (match-range)
           (target view-id
                   (rope->string
                     (rope->slice rope
                                  (range->from match-range)
                                  (range->to match-range)))
                   match-range
                   #f))
         ranges)))

(define (character-targets view-id rope window-start window-end width)
  (let loop ([position window-start] [result '()])
    (if (> (+ position width) window-end)
        (reverse result)
        (let ([key (rope->string
                     (rope->slice rope position (+ position width)))])
          (loop (+ position 1)
                (if (or (string-contains? key "\n")
                        (string-contains? key "\r"))
                    result
                    (cons (target view-id key
                                  (range position (+ position width)) #f)
                          result)))))))

(define (source-targets source view-id rope window-start window-end)
  (cond
    [(equal? source 'word-start)
     (word-targets view-id rope window-start window-end)]
    [(equal? source 'two-character)
     (character-targets view-id rope window-start window-end 2)]
    [(equal? source 'character)
     (character-targets view-id rope window-start window-end 1)]
    [else (error "boing: unknown target source" source)]))

(define (prepare-targets targets origin direction)
  (define (wanted? value)
    (let ([position (target-start value)])
      (cond
        [(equal? direction 'forward) (> position origin)]
        [(equal? direction 'backward) (< position origin)]
        [else (not (= position origin))])))
 (define (distance value)
     (abs (- (target-start value) origin)))
 (sort (filter wanted? targets)
       (lambda (left right)
         (let ([left-distance (distance left)]
               [right-distance (distance right)])
           (or (< left-distance right-distance)
               (and (= left-distance right-distance)
                    (< (target-start left) (target-start right))))))))

(define (discover-targets source view-id origin direction)
  (let* ([rope (editor->text (editor->doc-id view-id))]
         [window (current-search-window rope)])
    (prepare-targets
      (source-targets source view-id rope (car window) (cadr window))
      origin
      direction)))

(define (uppercase? character)
  (not (char=? character (char-downcase character))))

(define (smart-case?)
  (get-config-option-value "search.smart-case"))

(define (matching-char? query-character target-character)
  (if (and (smart-case?) (not (uppercase? query-character)))
      (char=? (char-downcase query-character)
              (char-downcase target-character))
      (char=? query-character target-character)))

(define (query-matches-prefix? query key)
  (and (<= (string-length query) (string-length key))
       (let loop ([index 0])
         (or (= index (string-length query))
             (and (matching-char? (string-ref query index)
                                  (string-ref key index))
                  (loop (+ index 1)))))))

(define (narrow-targets targets query)
  (filter (lambda (value)
            (query-matches-prefix? query (target-key value)))
          targets))

;; The key used by the grouping cache must follow the same smart-case rule as
;; prefix matching.
(define (normalized-next-char query character)
  (if (smart-case?)
      (char-downcase character)
      character))

(define (hash-push groups key value)
  (hash-insert groups key
    (append (if (hash-contains? groups key) (hash-get groups key) '())
            (list value))))

(define (group-targets-by-next-char targets query)
  (let ([query-length (string-length query)])
    (foldl
      (lambda (value groups)
        (let ([key (target-key value)])
          (if (< query-length (string-length key))
              (hash-push groups
                         (normalized-next-char
                           query (string-ref key query-length))
                         value)
              groups)))
      (hash)
      targets)))

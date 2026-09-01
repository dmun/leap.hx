(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require "helix/configuration.scm")
(require-builtin helix/core/text)

(require "../util.scm")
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

(transduce
  "abcdefghijklmnop"
  (zipping "abcdefhijklmnop")
  (mapping (lambda (x) (string (car x) (cadr x))))
  (into-list))

(define/contract (pair-targets rope window-start window-end ch)
  (->/c Rope? int? int? char? (listof target?))
  (let* ([window-rope (rope->slice rope window-start window-end)]
         [window-text (rope->string window-rope)])
    (transduce window-text
      (zipping (substring window-text 1))
      (mapping (lambda (x) (string (car x) (cadr x))))
      (enumerating)
      (filtering (lambda (x) (matching-char? ch (string-ref (cadr x) 0))))
      (mapping
        (lambda (zipped)
          (let* ([start (+ window-start (car zipped))]
                 [end (+ start 2)])
            (target
                (second zipped)
                (range start end)
                #f))))
      (into-list))))

(define/contract (word-targets rope window-start window-end ch)
  (->/c Rope? int? int? char? (listof target?))
  (let* ([window-rope (rope->slice rope window-start window-end)]
         [ranges (positions->ranges
                   (rope-regex-positions
                     (string-append "\\b(?i:" (string ch) ")\\w+")
                     ; "\\b\\w?"
                     window-rope)
                   ; (rope-regex-positions "[a-zA-Z\\d]{2}" window-rope)
                   window-start)])
    (map (lambda (match-range)
           (target (rope->string
                     (rope->slice rope
                                  (range->from match-range)
                                  (range->to match-range)))
                   match-range
                   #f))
         ranges)))

(define/contract (prepare-targets targets origin direction)
  (->/c (listof target?) int? symbol? (listof target?))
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

(define (discover-targets view-id origin direction ch)
  (let* ([rope (editor->text (editor->doc-id view-id))]
         [window (current-search-window rope)])
    (dbg!
      (prepare-targets
        (word-targets rope (car window) (cadr window) ch)
        origin
        direction))))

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

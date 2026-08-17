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

(define (positions->ranges lst)
  (let loop ([xs lst] [acc '()])
    (if (null? xs)
      (reverse acc)
      (loop (cddr xs) (cons (range (car xs) (cadr xs)) acc)))))

(define (ci-search? char1)
  (and
    (get-config-option-value "search.smart-case")
    (not (upper? char1))))

(define (escape-regex char)
  (let ([chars (string->list "\\.+*?()|[]{}^$#&-~")])
    (if (member char chars)
      (string #\\ char)
      (string char))))

(define (pair-pattern char1)
  (define pattern (if (ci-search? char1)
                   (string-append "(?i)" (escape-regex char1) ".")
                   (string-append (escape-regex char1) ".")))
  (string-append "\\b" pattern "\\w*"))

;; all ranges in window
(define (match-ranges rope char1)
  (let* ([window (current-search-window rope)]
         [window-start (car window)]
         [window-rope (rope->slice rope window-start (cadr window))])
    (positions->ranges
      (map (lambda (pos) (+ pos window-start))
        (rope-regex-positions (pair-pattern char1) window-rope)))))

(define (hash-push groups key value)
  (hash-insert groups key
    (cons value
      (if (hash-contains? groups key) (hash-get groups key) '()))))

(define (group-by-char2 targets char1)
  (foldr
    (lambda (t groups)
      (hash-push groups (fold-case char1 (cdr (target-chars t))) t))
    (hash)
    targets))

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

;; -> (list (list target) (hash char2 (list target)))
(define (find-view-targets view-id char1 cursor direction)
  (define rope (editor->text (editor->doc-id view-id)))
  (define (range->target range)
    (let ([char2 (rope-char-ref rope (+ (range->from range) 1))])
      (target view-id (cons char1 char2) range #f)))
  (define targets (prepare-targets
                   (map range->target (match-ranges rope char1))
                   cursor
                   direction))
  (cons targets (group-by-char2 targets char1)))

(define (pairs->pair-groups pairs)
  (foldl (lambda (pair groups) (hash-push groups (cdr pair) pair))
    (hash)
    pairs))

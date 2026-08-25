(provide spec
         spec?
         spec-source
         spec-direction
         spec-min-query-chars
         spec-max-query-chars
         spec-label-mode
         spec-labels
         spec-auto-jump?
         spec-repeatable?
         spec-jump-select?
         direction?
         label-mode?
         valid-spec?
         default-labels
         leap-spec
         sneak-spec
         clever-f-spec
         flash-spec
         context
         context?
         context-spec
         context-view-id
         context-origin
         context-query
         context-targets
         context-targets-by-next-char
         context-targets-by-label
         context-saved-scrolloff
         context-finished?
         set-context-view-id!
         set-context-origin!
         set-context-query!
         set-context-targets!
         set-context-targets-by-next-char!
         set-context-targets-by-label!
         set-context-saved-scrolloff!
         set-context-finished?!
         make-context)

;; A spec is immutable and can safely be retained as repeat history.
(struct spec
  (source
   direction
   min-query-chars
   max-query-chars
   label-mode
   labels
   auto-jump?
   repeatable?
   jump-select?)
  #:transparent)

(define default-labels (string->list "sfnutr/SFNLHMGVQYT?"))

(define (direction? value)
  (and (memq value '(forward backward both)) #t))

(define (label-mode? value)
  (and (memq value '(none static dynamic)) #t))

(define (valid-query-limits? minimum maximum)
  (and (integer? minimum)
       (> minimum 0)
       (or (not maximum)
           (and (integer? maximum) (>= maximum minimum)))))

(define (character-list? values)
  (or (null? values)
      (and (char? (car values)) (character-list? (cdr values)))))

(define (valid-spec? value)
  (and (spec? value)
       (memq (spec-source value) '(word-start two-character character))
       (direction? (spec-direction value))
       (valid-query-limits? (spec-min-query-chars value)
                            (spec-max-query-chars value))
       (label-mode? (spec-label-mode value))
       (list? (spec-labels value))
       (character-list? (spec-labels value))
       (if (equal? (spec-label-mode value) 'none)
           (null? (spec-labels value))
           (not (null? (spec-labels value))))
       (boolean? (spec-auto-jump? value))
       (boolean? (spec-repeatable? value))
       (boolean? (spec-jump-select? value))))

(define (leap-spec direction)
  (spec 'word-start direction 2 2 'static default-labels #t #t #t))

(define (sneak-spec direction)
  (spec 'two-character direction 2 2 'none '() #t #t #f))

(define (clever-f-spec direction)
  (spec 'character direction 1 1 'none '() #t #t #f))

(define (flash-spec direction)
  (spec 'word-start direction 1 #f 'dynamic default-labels #t #f #t))

;; All state which belongs to an active invocation lives here.  In particular,
;; there is deliberately no global "current context".
(struct context
  (spec
   view-id
   origin
   query
   targets
   targets-by-next-char
   targets-by-label
   saved-scrolloff
   finished?)
  #:mutable
  #:transparent)

(define (make-context invocation-spec)
  (unless (valid-spec? invocation-spec)
    (error "boing: invalid specification" invocation-spec))
  (context invocation-spec #f #f "" '() (hash) (hash) #f #f))

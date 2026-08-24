(provide boing-spec)
(struct boing-spec
  (repeatable
   labelled
   pattern
   max-char
   scope)
  #:transparent)

(provide context)
(struct context
  (boing-spec
   query
   targets
   targets-by-next-char
   targets-by-label)
  #:mutable
  #:transparent)

; (define-syntax with-context
;         (syntax-rules ()))
                      

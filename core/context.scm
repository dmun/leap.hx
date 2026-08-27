(provide direction?
         context
         context?
         context-direction
         context-view-id
         context-query
         context-targets
         context-targets-by-next-char
         context-targets-by-label
         context-saved-scrolloff
         context-finished?
         set-context-view-id!
         set-context-query!
         set-context-targets!
         set-context-targets-by-next-char!
         set-context-targets-by-label!
         set-context-saved-scrolloff!
         set-context-finished?!)
         ; make-context)

(define (direction? value)
  (and (memq value '(forward backward both)) #t))

(struct context
  (direction
   view-id
   query
   targets
   targets-by-next-char
   targets-by-label
   saved-scrolloff
   finished?)
  #:mutable
  #:transparent)

; (define (make-context direction)
;   (unless (direction? direction)
;     (error "leap: invalid direction" direction))
;   (context direction #f "" '() (hash) (hash) #f #f))

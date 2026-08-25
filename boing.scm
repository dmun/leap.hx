(require "core/context.scm")
(require "core/component.scm")
(require "core/repeat.scm")

(require "helix/misc.scm")

(provide boing
         leap
         leap-forward
         leap-backward
         leap-bidirectional
         sneak-forward
         sneak-backward
         sneak-bidirectional
         clever-f-forward
         clever-f-backward
         clever-f-bidirectional
         flash
         boing-repeat
         boing-repeat-reverse)

(define (boing invocation-spec)
  (let ([cx (make-context invocation-spec)])
    (prepare-context! cx)
    (push-component! (boing-component cx))))

(define (leap direction)
  (boing (leap-spec direction)))

(define (leap-forward) (leap 'forward))
(define (leap-backward) (leap 'backward))
(define (leap-bidirectional) (leap 'both))

(define (sneak-forward) (boing (sneak-spec 'forward)))
(define (sneak-backward) (boing (sneak-spec 'backward)))
(define (sneak-bidirectional) (boing (sneak-spec 'both)))

(define (clever-f-forward) (boing (clever-f-spec 'forward)))
(define (clever-f-backward) (boing (clever-f-spec 'backward)))
(define (clever-f-bidirectional) (boing (clever-f-spec 'both)))

(define (flash) (boing (flash-spec 'both)))

(define (run-repeat recipe reverse?)
  (if (not recipe)
      (set-status! "boing: nothing to repeat")
      (let* ([saved-spec (repeat-recipe-spec recipe)]
             [invocation-spec (if reverse?
                                  (reversed-spec saved-spec)
                                  saved-spec)]
             [cx (make-context invocation-spec)])
        (prepare-context! cx)
        (resolve-repeat! cx (repeat-recipe-query recipe)))))

(define (boing-repeat)
  (run-repeat (last-repeat-recipe) #f))

(define (boing-repeat-reverse)
  (run-repeat (last-repeat-recipe) #t))

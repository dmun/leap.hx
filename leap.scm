(require "core/context.scm")
(require "core/component.scm")
(require "core/repeat.scm")

(require "helix/misc.scm")

(provide leap
         leap-forward
         leap-backward
         leap-bidirectional
         leap-repeat
         leap-repeat-reverse)

(define (leap direction)
  (start-leap! (make-context direction)))

(define (leap-forward) (leap 'forward))
(define (leap-backward) (leap 'backward))
(define (leap-bidirectional) (leap 'both))

(define (run-repeat recipe reverse?)
  (if (not recipe)
      (set-status! "leap: nothing to repeat")
      (let* ([saved-direction (repeat-recipe-direction recipe)]
             [direction (if reverse?
                            (reverse-direction saved-direction)
                            saved-direction)]
             [cx (make-context direction)])
        (resolve-repeat! cx (repeat-recipe-query recipe)))))

(define (leap-repeat)
  (run-repeat (last-repeat-recipe) #f))

(define (leap-repeat-reverse)
  (run-repeat (last-repeat-recipe) #t))

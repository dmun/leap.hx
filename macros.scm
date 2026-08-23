(provide dbg!)
(define-syntax dbg!
  (syntax-rules ()
    [(_ expr)
     (let ([v expr])
       (log::debug! (list 'expr '=> v))
       v)]))

; (define-syntax (struct/provide stx)
;   (syntax-case stx ()
;     [(_ name (field ...) options ...)
;      #'(begin
;          (struct name (field ...) options ...)
;          (provide name predicate accessor ...))]))
; (provide struct/provide)

(define-syntax defun
  (lambda (stx)
    (syntax-case stx ()
      [(_ name (args ...) body ...)
       #'(define (name args ...)
           body ...)])))

(defun foo (bruh)
  "fjieoawpjfieaf"
  (string-append "AIJOIAJIFO" bruh))

(foo "bruh")


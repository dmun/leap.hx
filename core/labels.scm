(require "context.scm")
(require "target.scm")
(require "search.scm")

(provide clear-target-labels!
         assign-static-branch-labels!
         assign-dynamic-labels!
         rebuild-label-cache!
         label-target)

(define (clear-target-labels! targets)
  (for-each (lambda (value) (set-target-label! value #f)) targets))

(define (zip-labels! targets labels)
  (unless (or (null? targets) (null? labels))
    (set-target-label! (car targets) (car labels))
    (zip-labels! (cdr targets) (cdr labels))))

;; The #f entry leaves the closest member of every second-character branch
;; unlabelled.  Label characters may intentionally repeat across branches.
(define (assign-static-branch-labels! cx)
  (for-each
    (lambda (branch)
      (zip-labels! branch (cons #f (spec-labels (context-spec cx)))))
    (hash-values->list (context-targets-by-next-char cx)))
  (set-context-targets-by-label! cx (hash)))

(define (available-dynamic-labels cx)
  (let ([safe (filter (lambda (label)
                        (null?
                          (narrow-targets
                            (context-targets cx)
                            (string-append (context-query cx)
                                           (string label)))))
                      (spec-labels (context-spec cx)))])
    (if (null? safe) (spec-labels (context-spec cx)) safe)))

(define (assign-dynamic-labels! cx)
  (clear-target-labels! (context-targets cx))
  (zip-labels! (context-targets cx) (available-dynamic-labels cx))
  (rebuild-label-cache! cx))

(define (rebuild-label-cache! cx)
  (set-context-targets-by-label!
    cx
    (foldl (lambda (value labels)
             (if (target-label value)
                 (hash-insert labels (target-label value) value)
                 labels))
           (hash)
           (context-targets cx))))

(define (label-target cx character)
  (hash-try-get (context-targets-by-label cx) character))

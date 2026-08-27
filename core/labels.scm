(require "context.scm")
(require "target.scm")

(provide assign-static-branch-labels!
         rebuild-label-cache!
         label-target)

(define default-labels (string->list "sfnutr/SFNLHMGVQYT?"))

(define (zip-labels! targets labels)
  (unless (or (null? targets) (null? labels))
    (set-target-label! (car targets) (car labels))
    (zip-labels! (cdr targets) (cdr labels))))

;; The #f entry leaves the closest member of every second-character branch
;; unlabelled.  Label characters may intentionally repeat across branches.
(define (assign-static-branch-labels! cx)
  (for-each
    (lambda (branch)
      (zip-labels! branch (cons #f default-labels)))
    (hash-values->list (context-targets-by-next-char cx)))
  (set-context-targets-by-label! cx (hash)))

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

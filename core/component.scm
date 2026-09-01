(require "helix/editor.scm")
(require "helix/misc.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require "helix/configuration.scm")
(require "helix/commands.scm")

(require "context.scm")
(require "target.scm")
(require "search.scm")
(require "labels.scm")
(require "repeat.scm")
(require "../ui/overlay.scm")

(provide start-leap!
         finish-leap!
         make-context
         resolve-repeat!)

(define (make-context direction)
  (let* ([view-id (editor-focus)]
         [origin (cursor-position)]
         [saved-scrolloff (get-config-option-value "scrolloff")])
         ; [targets (discover-targets view-id origin direction)])
    (context direction view-id "" #f (hash) (hash) saved-scrolloff #f)))

(define (start-leap! cx)
  (set-option! 'scrolloff 0)
  (push-component! (leap-component cx)))

(define (finish-leap! cx status)
  (unless (context-finished? cx)
    (set-context-finished?! cx #t)
    (clear-labels! (context-view-id cx))
    (when (context-saved-scrolloff cx)
      (set-option! 'scrolloff
                   (inexact->exact (context-saved-scrolloff cx))))
    (set-context-saved-scrolloff! cx #f)
    (when status (set-status! status))))

(define (place-target! value save?)
  (when save? (save_selection))
  (set-current-selection-object!
    (range->selection (target-range value)))
  (flip_selections))

(define (complete-jump! cx value save?)
  (place-target! value save?)
  (record-repeat! (context-direction cx) (context-query cx))
  (finish-leap! cx ""))

(define (refresh-indexes! cx)
  (set-context-targets-by-next-char!
    cx
    (group-targets-by-next-char (context-targets cx)
                                (context-query cx))))

(define (query-complete? cx)
  (>= (string-length (context-query cx)) 2))

(define (update-labels! cx)
  (if (query-complete? cx)
      (rebuild-label-cache! cx)
      (begin
        (refresh-indexes! cx)
        (assign-static-branch-labels! cx))))

(define (finish-no-match! cx)
  (finish-leap! cx "leap: no match")
  event-result/close)

(define (resolve-after-query! cx)
  (let ([targets (context-targets cx)])
    (cond
      [(null? targets) (finish-no-match! cx)]
      [(not (query-complete? cx))
       (set-target-labels! (context-view-id cx) targets)
       event-result/consume]
      [(null? (cdr targets))
       (complete-jump! cx (car targets) #t)
       event-result/close]
      [else
       (place-target! (car targets) #t)
       (record-repeat! (context-direction cx) (context-query cx))
       (set-target-labels! (context-view-id cx) targets)
       event-result/consume])))

(define (append-query! cx character)
  (let ([query (string-append (context-query cx) (string character))])
    (set-context-query! cx query)
    (set-context-targets!
      cx (narrow-targets (context-targets cx) query))
    (update-labels! cx)
    (resolve-after-query! cx)))

(define (handle-character! cx character)
  (unless (context-targets cx)
    (set-context-targets!
      cx (discover-targets
           (context-view-id cx)
           (cursor-position)
           (context-direction cx)
           character)))
  (if (not (query-complete? cx))
      (append-query! cx character)
      (let ([target (label-target cx character)])
        (if target
            (begin
              (complete-jump! cx target #f)
              event-result/close)
            (begin
              (finish-leap! cx #f)
              event-result/ignore-and-close)))))

(define (handle-event cx event)
  (cond
    [(not (key-event? event)) event-result/ignore]
    [(key-event-char event)
     (handle-character! cx (key-event-char event))]
    [else
     (finish-leap! cx #f)
     event-result/close]))

(define (leap-component cx)
  (new-component!
    "leap"
    cx
    (lambda _ void)
    (hash 'handle_event handle-event)))

(define (resolve-repeat! cx query)
  (set-context-query! cx query)
  (set-context-targets!
    cx (narrow-targets (context-targets cx) query))
  (if (null? (context-targets cx))
      (finish-leap! cx "leap: no match")
      (begin
        (place-target! (car (context-targets cx)) #t)
        ; (record-repeat! (context-direction cx) query)
        (finish-leap! cx ""))))

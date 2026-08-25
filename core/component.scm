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

(provide prepare-context!
         finish-boing!
         boing-component
         resolve-repeat!)

(define (prepare-context! cx)
  (let* ([invocation-spec (context-spec cx)]
         [view-id (editor-focus)]
         [origin (cursor-position)]
         [saved-scrolloff (get-config-option-value "scrolloff")])
    (set-context-view-id! cx view-id)
    (set-context-origin! cx origin)
    (set-context-query! cx "")
    (set-context-targets-by-next-char! cx (hash))
    (set-context-targets-by-label! cx (hash))
    (set-context-saved-scrolloff! cx saved-scrolloff)
    (set-context-finished?! cx #f)
    (set-context-targets!
      cx
      (discover-targets (spec-source invocation-spec)
                        view-id
                        origin
                        (spec-direction invocation-spec)))
    (set-option! 'scrolloff 0)))

(define (finish-boing! cx status)
  (unless (context-finished? cx)
    ;; Mark first so cleanup remains idempotent even if an editor effect below
    ;; results in another close path.
    (set-context-finished?! cx #t)
    (clear-labels! (context-view-id cx))
    (when (context-saved-scrolloff cx)
      (set-option! 'scrolloff
                   (inexact->exact (context-saved-scrolloff cx))))
    (set-context-saved-scrolloff! cx #f)
    (when status (set-status! status))))

(define (selection-for-target invocation-spec value)
  (let ([target-range-value (target-range value)])
    (range->selection
      (if (spec-jump-select? invocation-spec)
          target-range-value
          (range (target-start value) (+ (target-start value) 1))))))

(define (place-target! cx value save?)
  (when save? (save_selection))
  (set-current-selection-object!
    (selection-for-target (context-spec cx) value))
  (flip_selections))

(define (complete-jump! cx value save?)
  (place-target! cx value save?)
  (record-repeat! (context-spec cx) (context-query cx))
  (finish-boing! cx ""))

(define (refresh-indexes! cx)
  (set-context-targets-by-next-char!
    cx
    (group-targets-by-next-char (context-targets cx)
                                (context-query cx))))

(define (query-at-least-minimum? cx)
  (>= (string-length (context-query cx))
      (spec-min-query-chars (context-spec cx))))

(define (query-at-maximum? cx)
  (let ([maximum (spec-max-query-chars (context-spec cx))])
    (and maximum (>= (string-length (context-query cx)) maximum))))

(define (update-labels! cx)
  (let ([mode (spec-label-mode (context-spec cx))])
    (cond
      [(equal? mode 'static)
       (if (query-at-maximum? cx)
           (rebuild-label-cache! cx)
           (assign-static-branch-labels! cx))]
      [(equal? mode 'dynamic)
       (assign-dynamic-labels! cx)]
      [else
       (set-context-targets-by-label! cx (hash))])))

(define (finish-no-match! cx)
  (finish-boing! cx "boing: no match")
  event-result/close)

(define (resolve-after-query! cx)
  (let ([targets (context-targets cx)]
        [invocation-spec (context-spec cx)])
    (cond
      [(null? targets) (finish-no-match! cx)]
      ;; Before the minimum, even a unique Leap prefix still requires the next
      ;; query character.
      [(not (query-at-least-minimum? cx))
       (set-target-labels! (context-view-id cx) targets)
       event-result/consume]
      [(and (null? (cdr targets))
            (spec-auto-jump? invocation-spec))
       (complete-jump! cx (car targets) #t)
       event-result/close]
      [(equal? (spec-label-mode invocation-spec) 'static)
       ;; Leap selects the nearest target immediately, then keeps this same
       ;; component alive so a displayed label can choose a farther target.
       (place-target! cx (car targets) #t)
       (record-repeat! invocation-spec (context-query cx))
       (set-target-labels! (context-view-id cx) targets)
       event-result/consume]
      [(equal? (spec-label-mode invocation-spec) 'none)
       (complete-jump! cx (car targets) #t)
       event-result/close]
      [else
       (set-target-labels! (context-view-id cx) targets)
       event-result/consume])))

(define (append-query! cx character)
  (let ([query (string-append (context-query cx) (string character))])
    (set-context-query! cx query)
    ;; Narrowing the already viable list preserves its distance order and is
    ;; sufficient because queries only grow during an invocation.
    (set-context-targets!
      cx (narrow-targets (context-targets cx) query))
    (refresh-indexes! cx)
    (update-labels! cx)
    (resolve-after-query! cx)))

(define (valid-next-query-character? cx character)
  (not (null?
         (narrow-targets
           (context-targets cx)
           (string-append (context-query cx) (string character))))))

(define (handle-character! cx character)
  (let* ([below-minimum (not (query-at-least-minimum? cx))]
         [label (and (not below-minimum) (label-target cx character))]
         [can-grow (not (query-at-maximum? cx))])
    (cond
      [below-minimum (append-query! cx character)]
      ;; Dynamic labels avoid valid continuation characters.  Checking query
      ;; continuation first also makes the fallback unambiguous if exhausted.
      [(and can-grow (valid-next-query-character? cx character))
       (append-query! cx character)]
      [label
       (complete-jump! cx label #f)
       event-result/close]
      [can-grow (append-query! cx character)]
      [else
       (finish-boing! cx #f)
       event-result/ignore-and-close])))

(define (handle-event cx event)
  (cond
    [(not (key-event? event)) event-result/ignore]
    [(key-event-char event)
     (handle-character! cx (key-event-char event))]
    [else
     ;; Escape and other non-character keys explicitly cancel.  Helix's Steel
     ;; event API does not currently expose a distinct Escape predicate.
     (finish-boing! cx #f)
     event-result/close]))

(define (boing-component cx)
  (new-component!
    "boing"
    cx
    (lambda _ void)
    (hash "handle_event" handle-event)))

(define (resolve-repeat! cx query)
  (set-context-query! cx query)
  (set-context-targets!
    cx (narrow-targets (context-targets cx) query))
  (if (null? (context-targets cx))
      (finish-boing! cx "boing: no match")
      (begin
        (place-target! cx (car (context-targets cx)) #t)
        (record-repeat! (context-spec cx) query)
        (finish-boing! cx ""))))

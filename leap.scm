(require "helix/editor.scm")
(require "helix/misc.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require "helix/configuration.scm")
(require-builtin helix/core/text as text.)

(require "search.scm")
(require "labels.scm")
(require "overlay.scm")
(require "debug.scm")

(require "target.scm")

(provide
  leap
  leap-forward
  leap-backward
  leap-bidirectional
  smart-leap-forward
  smart-leap-backward
  smart-leap-bidirectional)

;;; Options

(define JUMP-SELECT #t)
(define LABELS (string->list "sfnutr/SFNLHMGVQYT?"))

;;; Helpers

(define (flatten lists)
  (apply append lists))

(define (index-of lst value)
  (define (walk rest i)
    (cond
      [(null? rest) #f]
      [(equal? (car rest) value) i]
      [else (walk (cdr rest) (+ i 1))]))
  (walk lst 0))

(define (primary-range)
  (selection->primary-range (current-selection-object)))

;;; Scrolloff

(define SAVED-SCROLLOFF (box #f))

(define (scrolloff-off!)
  (set-box! SAVED-SCROLLOFF (get-config-option-value "scrolloff"))
  (set-option! 'scrolloff 0))

(define (scrolloff-restore!)
  (let ([saved (unbox SAVED-SCROLLOFF)])
    (when saved
      (set-option! 'scrolloff (inexact->exact saved))
      (set-box! SAVED-SCROLLOFF #f))))

;;; Jump

(define (jump-to! target)
  (set-current-selection-object!
    (range->selection (range target (+ target 1))))
  (when JUMP-SELECT
    (move_next_word_end)
    (flip_selections)))

;;; Flow

(define (make-label-handler targets)
  (lambda (event)
    (clear-labels!)
    (let* ([char (on-key-event-char event)]
           [index (and char (index-of LABELS char))]
           [valid? (and index (< index (length targets)))])
      (when valid?
        (jump-to! (list-ref targets index)))
      (scrolloff-restore!)
      (if valid?
        event-result/close
        event-result/ignore-and-close))))

(define (find-target targets label)
  (findf (lambda (t) (eqv? (target-label t) label)) targets))

(define (leap-component targets)
  (new-component! "leap"
    targets
    (lambda _ void)
    (hash "handle_event"
      (lambda (state event)
        (if (key-event? event)
          (let* ([label (key-event-char event)]
                 [target (and label (find-target state label))])
            (clear-labels!)
            (when target (jump-to! (target-start target)))
            (scrolloff-restore!)
            (if target event-result/close event-result/ignore-and-close))
          event-result/ignore)))))

(define (resolve-targets! targets)
  (let ([positions (map target-start targets)]
        [labels (map target-label targets)])
    ;; 0 targets > do nothing
    ;; 1 target  > jump
    ;; * targets > jump and label
    (log::debug! "resolving")
    (cond
      [(null? positions)
        (scrolloff-restore!)
        (set-status! "leap: no match")]
      [(null? (cdr positions))
        (save_selection)
        (jump-to! (car positions))
        (scrolloff-restore!)]
      [else
        (save_selection)
        (jump-to! (car positions))
        (set-labels! (editor-focus)
          (map cons positions labels))
        (push-component! (leap-component targets))])))

(define (pairs->targets pairs cursor direction)
  (let ([pair-groups (pairs->pair-groups pairs)])
    (flatten
      (map (lambda (char)
            (map (lambda (pair label)
                  (target))
              (prepare-targets (hash-get pair-groups char) cursor direction)
              (cons #f LABELS)))
        (hash-keys->list pair-groups)))))

(define (prepare-target-groups target-groups cursor direction)
  (fold
    (lambda (char2 result)
      (hash-insert
        result
        (car char2)
        (prepare-targets (cdr char2) cursor direction)))
    (hash)
    (hash->list target-groups)))

(define (assign-target-labels! sublists)
  (for-each
    (lambda (targets)
      (for-each (lambda (x)
                 ; (log::debug! x)
                 (set-target-label! (car x) (cdr x)))
        (map cons targets (cons #f LABELS))))
    (hash-values->list sublists)))

;;@doc
;;
;; Leap in a direction.
;;
;; ```scheme
;; (leap direction)
;; ```
;;
;; direction : 'forward | 'backward | 'both
;;
(define (leap direction)
  ; disable scrolloff to avoid jumping screen
  (scrolloff-off!)
  (on-key-callback
    (lambda (event1)
      (let ([char1 (on-key-event-char event1)])
        (if (not char1)
          (scrolloff-restore!)
          (let* ([target-collection (find-view-targets (editor-focus) char1 (cursor-position) direction)]
                 [targets (car target-collection)]
                 [sublists (cdr target-collection)])
            (assign-target-labels! sublists)
            (set-labels!
              (editor-focus)
              (map (lambda (target)
                    (cons
                      (target-start target)
                      (target-label target)))
                targets))
            (on-key-callback
              (lambda (event2)
                (clear-labels!)
                (let* ([char2 (on-key-event-char event2)]
                       [targets (hash-try-get sublists char2)])
                  (if targets
                    (resolve-targets! targets)
                    (scrolloff-restore!)))))))))))

(define (bare-cursor?)
  (> 3 (string-length (current-highlighted-text!))))

(define (smart-leap direction)
  (if (bare-cursor?)
    (leap direction)
    (select_regex)))

(define (smart-leap-forward)
  (smart-leap 'forward))

(define (smart-leap-backward)
  (smart-leap 'backward))

(define (smart-leap-bidirectional)
  (leap 'both))

(define (leap-forward)
  (leap 'forward))

(define (leap-backward)
  (leap 'backward))

(define (leap-bidirectional)
  (leap 'both))

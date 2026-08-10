(require "helix/editor.scm")
(require "helix/misc.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require "helix/configuration.scm")
(require-builtin helix/core/text as text.)

(require "search.scm")
(require "labels.scm")
(require "overlay.scm")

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
  (save_selection)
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

(define (resolve-targets! targets)
  (log::debug! targets)
  (let ([positions (map cadr targets)])
    ;; 0 targets > do nothing
    ;; 1 target  > jump
    ;; * targets > jump and label
    (log::debug! "resolving")
    (cond
      [(null? targets)
        (scrolloff-restore!)
        (set-status! "leap: no match")]
      [(null? (cdr positions))
        (jump-to! (car positions))
        (scrolloff-restore!)]
      [else
        (jump-to! (car positions))
        (set-labels! (map cdr targets))
        (on-key-callback (make-label-handler (cdr positions)))])))

(define (pairs->targets pairs cursor direction)
  (let ([pair-groups (pairs->pair-groups pairs)])
    (flatten
      (map (lambda (char)
            (map (lambda (pair label)
                  (list char (car pair) label))
              (prepare-pairs (hash-get pair-groups char) cursor direction)
              (cons #f LABELS)))
        (hash-keys->list pair-groups)))))

(define (dbg tag x)
  (log::info! (to-string "[leap]" tag x))
  x)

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
          (let* ([pairs (find-view-pairs (editor-focus) char1)]
                 [targets (pairs->targets pairs (cursor-position) direction)])
            (dbg "targets:" targets)
            (dbg "labels:" (map cdr targets))
            (set-labels! (map cdr targets))
            (on-key-callback
              (lambda (event2)
                (clear-labels!)
                (let* ([char2 (on-key-event-char event2)])
                  (if char2
                    (resolve-targets!
                      (filter
                        (lambda (target)
                          (char=? char2 (car target)))
                        targets))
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

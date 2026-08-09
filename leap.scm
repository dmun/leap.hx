(require "helix/editor.scm")
(require "helix/misc.scm")
(require "helix/static.scm")
(require "helix/components.scm")
(require "helix/configuration.scm")
(require-builtin helix/core/text as text.)

(require "search.scm")
(require "labels.scm")
(require "overlay.scm")

(provide leap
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
  ;; 0 targets > do nothing
  ;; 1 target  > jump
  ;; * targets > jump and label
  (cond
    [(null? targets)
     (scrolloff-restore!)
     (set-status! "leap: no match")]
    [(null? (cdr targets))
     (jump-to! (car targets)) 
     (scrolloff-restore!)]
    [else
     (jump-to! (car targets)) 
     (set-labels! (labelled targets))
     (on-key-callback (make-label-handler (cdr targets)))]))


(define (make-match-handler pairs c1 origin direction) 
  (lambda (event2)
    (clear-labels!)
    (let ([c2 (on-key-event-char event2)])
      (if c2
          (resolve-targets!
           (find-targets (find-matching-pair-positions pairs c1 c2)
                            origin
                            direction))
          (scrolloff-restore!)))))


(define (preview! groups origin direction)
  (let ([targets (apply append
                        (map (lambda (g)
                               (labelled (find-targets g origin direction)))
                             groups))]
        [starts (apply append groups)])
    (unless (null? targets)
      (set-labels! (conceal-conflicts targets starts)))))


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
      (let ([c1 (on-key-event-char event1)])
        (if (not c1)
          (scrolloff-restore!)
          (let* ([rope (editor->text (editor->doc-id (editor-focus)))]
                 [pairs (find-window-pairs rope c1)]
                 [origin (range->from (primary-range))])
            (preview! (group-pair-positions pairs c1) origin direction)
            (on-key-callback
              (make-match-handler pairs c1 origin direction))))))))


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


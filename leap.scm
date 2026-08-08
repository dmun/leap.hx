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
         leap-extend-forward
         leap-extend-backward
         leap-extend-bidirectional)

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

(define (jump-to! target extend?)
  (save_selection)
  (set-current-selection-object!
   (range->selection (if extend?
                         (range (range-anchor (primary-range)) target)
                         (range target (+ target 1)))))
  (when (and JUMP-SELECT (not extend?))
    (move_next_word_end)
    (flip_selections)))


;;; Flow

(define (make-label-handler targets extend?)
  (lambda (_ event)
    (if (not (key-event? event))
        event-result/ignore
        (let* ([char (key-event-char event)]
               [index (and char (index-of LABELS char))]
               [valid? (and index (< index (length targets)))])
          (when valid?
            (jump-to! (list-ref targets index) extend?))
          (scrolloff-restore!)
          (if valid?
              event-result/close
              event-result/ignore-and-close)))))


(define (resolve-candidates! candidates rope extend?)
  ;; 0 condidates > do nothing
  ;; 1 candidate  > jump
  ;; * candidates > jump and label
  (cond
    [(null? candidates)
     (scrolloff-restore!)
     (set-status! "leap: no match")]
    [(null? (cdr candidates))
     (jump-to! (car candidates) extend?)
     (scrolloff-restore!)]
    [else
     (jump-to! (car candidates) extend?)
     (push-labels! (labelled candidates)
                   rope
                   (make-label-handler (cdr candidates) extend?))]))


(define (make-match-handler pairs c1 origin direction rope extend?)
  (lambda (event2)
    (pop-labels!)
    (let ([c2 (on-key-event-char event2)])
      (if c2
          (resolve-candidates!
           (find-candidates (find-matching-pair-positions pairs c1 c2)
                            origin
                            direction)
           rope
           extend?)
          (scrolloff-restore!)))))


(define (preview! groups origin direction rope)
  (let ([entries (apply append
                        (map (lambda (g)
                               (labelled (find-candidates g origin direction)))
                             groups))]
        [starts (apply append groups)])
    (unless (null? entries)
      (push-labels! (conceal-conflicts entries starts)
                    rope
                    (lambda _ event-result/ignore)))))


;;@doc
;;
;; Leap in a direction.
;;
;; ```scheme
;; (leap direction extend?)
;; ```
;;
;; direction : 'forward|'backward|'both
;; extend? : boolean?
;;
;; # Examples
;;
;; ```scheme
;; (leap 'forward #f)
;; ```
;;
(define (leap direction extend?)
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
            (preview! (group-pair-positions pairs c1) origin direction rope)
            (on-key-callback
              (make-match-handler pairs c1 origin direction rope extend?))))))))


(define (leap-forward)
  (leap 'forward #f))

(define (leap-backward)
  (leap 'backward #f))

(define (leap-bidirectional)
  (leap 'both #f))

(define (leap-extend-forward)
  (leap 'forward #t))

(define (leap-extend-backward)
  (leap 'backward #t))

(define (leap-extend-bidirectional)
  (leap 'both #t))


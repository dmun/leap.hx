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


;;; Small helpers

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
  (save_selection) ;; so C-o can return
  (set-current-selection-object!
   (range->selection (if extend?
                         (range (range-anchor (primary-range)) target)
                         (range target (+ target 1)))))
  (when (and JUMP-SELECT (not extend?))
    (move_next_word_end)
    (flip_selections)))


;;; Flow

(define (label-handler targets extend?)
  (lambda (_state event)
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


(define (handle-candidates candidates rope extend?)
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
                   (label-handler (cdr candidates) extend?))]))


(define (second-key-handler pairs c1 origin direction rope extend?)
  (lambda (event2)
    (pop-labels!)
    (let ([c2 (on-key-event-char event2)])
      (if c2
          (handle-candidates
           (candidates-from (pair-matches pairs c1 c2)
                            origin
                            direction)
           rope
           extend?)
          (scrolloff-restore!)))))


(define (preview! groups origin direction rope)
  (let ([entries (apply append
                        (map (lambda (g)
                               (labelled (candidates-from g origin direction)))
                             groups))]
        [starts (apply append groups)])
    (unless (null? entries)
      (push-labels! (conceal-conflicts entries starts)
                    rope
                    (lambda (_state _event) event-result/ignore)))))


(define (leap direction extend?)
  (scrolloff-off!)
  (on-key-callback
   (lambda (event1)
     (let ([c1 (on-key-event-char event1)])
       (if (not c1)
           (scrolloff-restore!)
           (let* ([rope (editor->text (editor->doc-id (editor-focus)))]
                  [pairs (window-pairs rope c1)]
                  [origin (range->from (primary-range))])
             (preview! (pair-groups pairs c1) origin direction rope)
             (on-key-callback
              (second-key-handler pairs c1 origin direction rope extend?))))))))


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


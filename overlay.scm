(require "helix/editor.scm")
(require "helix/static.scm")
(require "helix/misc.scm")
(require "helix/components.scm")
(require-builtin helix/core/text as text.)

(provide push-labels!
         pop-labels!)

(define (pop-labels!)
  (with-handler (lambda (_) #f) (pop-last-component-by-name! "jump-labels")))

(define (screen-runs entries rope)
  (let ([cursor (car (current-cursor))]
        [slice (text.rope->slice rope 0 (text.rope-len-chars rope))]
        [sty (style-fg (style) Color/Cyan)])
    (if cursor
        (let* ([doc-pos (cursor-position)]
               [doc-line (text.rope-char->line slice doc-pos)]
               [doc-col (- doc-pos (text.rope-line->char slice doc-line))])
          (map (lambda (e)
                 (let* ([pos (car e)]
                        [line (text.rope-char->line slice pos)]
                        [col (- pos (text.rope-line->char slice line))])
                   (list (+ (position-col cursor) (- col doc-col))
                         (+ (position-row cursor) (- line doc-line))
                         (cadr e)
                         sty)))
               entries))
        '())))

(define (push-labels! entries rope handle-event)
  (push-component!
   (new-component!
    "jump-labels"
    (list (screen-runs entries rope))
    (lambda (state rect frame)
      (for-each (lambda (r)
                  (let ([x (car r)] [y (cadr r)])
                    (when (and (>= x 0)
                               (>= y 0)
                               (< x (area-width rect))
                               (< y (area-height rect)))
                      (frame-set-string! frame x y (caddr r) (cadddr r)))))
                (car state)))
    (hash "handle_event" handle-event "cursor" (lambda (_state _rect) #f)))))


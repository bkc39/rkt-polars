#lang racket/base

;; A `name-map` procedure never runs inside Polars, where an escape or a
;; blocked thread would abort the process.  The query fails on a name it has
;; no answer for; `call/foreign-error` asks the procedure here, as ordinary
;; Racket code, gives Polars the answers and runs the query again.

(require (only-in ffi/unsafe -> _fun _uint64 _uint8)
         (only-in racket/match match)
         (only-in polars/private/compat-ffi _rsstr-list define-compat)
         (only-in polars/private/resource _str))

(provide answer-names! remember-name-map! take-wanted-names unanswered-map)

(define-compat name-map-next-id (_fun -> _uint64))
(define-compat name-map-take-dropped (_fun -> _uint64))
(define-compat name-map-take-wanted (_fun _uint64 -> _rsstr-list))
(define-compat name-map-answer (_fun _uint64 _str _str -> _uint8))

(define procedures (make-hasheqv))

(define (forget-dropped-maps!)
  (define id (name-map-take-dropped))
  (unless (zero? id)
    (hash-remove! procedures id)
    (forget-dropped-maps!)))

(define (remember-name-map! rename)
  (forget-dropped-maps!)
  (define id (name-map-next-id))
  (hash-set! procedures id rename)
  id)

(define (unanswered-map reason)
  (match reason
    [(regexp #rx"name map #([0-9]+) has no answer for " (list _ id)) (string->number id)]
    [_ #f]))

(define (take-wanted-names id)
  (or (name-map-take-wanted id) '()))

(define (answer-names! id names)
  (define rename (hash-ref procedures id))
  (for ([name (in-list names)])
    (name-map-answer id name (rename name))))

(module+ internal
  (provide procedures))

#lang racket/base

;; A `name-map` procedure never runs inside Polars, where an escape or a
;; blocked thread would abort the process.  The query fails on a name it has
;; no answer for; `call/foreign-error` asks the procedure here, as ordinary
;; Racket code, gives Polars the answers and runs the query again.

(require (only-in ffi/unsafe -> _fun _uint64 _uint8)
         (only-in racket/match match)
         (only-in polars/private/compat-ffi _rsstr-list define-compat)
         (only-in polars/private/resource _str))

(provide answer-names! call-with-name-map take-wanted-names unanswered-map)

(define-compat name-map-next-owner (_fun -> _uint64))
(define-compat name-map-take-dropped (_fun _uint64 -> _uint64))
(define-compat name-map-take-wanted (_fun _uint64 -> _rsstr-list))
(define-compat name-map-answer (_fun _uint64 _str _str -> _uint8))

(define procedures (make-hasheqv))

;; Each place owns its maps: Polars reports a dropped one to its owner only.
(define owner (name-map-next-owner))
(define ids (box 0))

(define (next-id)
  (define n (unbox ids))
  (if (box-cas! ids n (add1 n))
      (bitwise-ior (arithmetic-shift owner 32) (add1 n))
      (next-id)))

(define (forget-dropped-maps!)
  (define id (name-map-take-dropped owner))
  (unless (zero? id)
    (hash-remove! procedures id)
    (forget-dropped-maps!)))

;; Kept only once `build` has made an expression with the id.
(define (call-with-name-map rename build)
  (forget-dropped-maps!)
  (define id (next-id))
  (define e (build id))
  (hash-set! procedures id rename)
  e)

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

#lang racket/base

(module+ test
  (require rackunit
           (only-in polars
                    / bottom-k col collect dataframe dataframe->rows lazy lazyframe? len polars-null
                    ref select series series->list top-k))

  (define frame
    (dataframe [g '("x" "x" "y" "y" "y")]
               [a (list 3 1 polars-null 3 2)]
               [b '(1 2 3 4 5)]))
  (define ranked (ref frame "a"))

  (test-case "top-k and bottom-k of a column and a series"
    (check-equal? (series->list (top-k ranked 2)) '(3 3))
    (check-equal? (series->list (top-k ranked 0)) '())
    (check-exn #rx"^top-k: .*nope" (lambda () (top-k ranked (col "nope"))))
    (check-exn #rx"^bottom-k: .*nope" (lambda () (bottom-k ranked (col "nope"))))
    (check-equal? (len (top-k (series '(1 2 3 4 5 6 7)))) 5)
    (check-equal? (len (bottom-k (series '(1 2 3 4 5 6 7)))) 5)
    (check-equal? (series->list (bottom-k (series '("b" "a" "c")) 1)) '("a"))
    (check-equal? (series->list (ref (select frame (top-k "a" (/ (len) 2))) "a")) '(3 3)))

  (test-case "top-k and bottom-k of a frame's rows, nulls last"
    (define (rows d) (map vector->list (dataframe->rows d)))
    (check-equal? (rows (top-k frame 3 #:by "a")) '(("x" 3 1) ("y" 3 4) ("y" 2 5)))
    (check-equal? (rows (bottom-k frame #:by "a"))
                  `(("x" 1 2) ("y" 2 5) ("x" 3 1) ("y" 3 4) ("y" ,polars-null 3)))
    (check-equal? (rows (top-k frame 3 #:by '("a" "b") #:reverse '(#f #t)))
                  '(("x" 3 1) ("y" 3 4) ("y" 2 5)))
    (check-equal? (rows (bottom-k frame 2 #:by '("g" "b") #:reverse '(#t #f)))
                  `(("y" ,polars-null 3) ("y" 3 4)))
    (define plan (top-k (lazy frame) 1 #:by '("a" "b")))
    (check-pred lazyframe? plan)
    (check-equal? (rows (collect plan)) '(("y" 3 4)))
    (check-exn #rx"^top-k: .*nope" (lambda () (top-k frame 1 #:by "nope"))))

  (test-case "top-k names what a frame or a column does not take"
    (define (refused pattern thunk)
      (check-exn (regexp (string-append "^(top|bottom)-k: contract violation.*" pattern)) thunk))
    (refused "need sort keys, #:by" (lambda () (top-k frame 2)))
    (refused "need sort keys, #:by" (lambda () (bottom-k (lazy frame) 2)))
    (refused "length of #:reverse \\(1\\)"
             (lambda () (top-k frame 2 #:by '("a" "b") #:reverse '(#f))))
    (refused "frame-only/c" (lambda () (top-k "a" 2 #:by "b")))
    (refused "frame-only/c" (lambda () (bottom-k ranked 2 #:reverse #t)))
    (refused "k" (lambda () (top-k ranked -1))))

  (test-case "the reference's top-k and bottom-k examples"
    (define scores
      (dataframe [name '("ann" "bob" "cy" "dee")] [score (list 3 polars-null 1 3)]))
    (define (rows d) (map vector->list (dataframe->rows d)))
    (check-equal? (rows (top-k scores 2 #:by "score")) '(("ann" 3) ("dee" 3)))
    (check-equal? (rows (bottom-k scores 2 #:by '("score" "name") #:reverse '(#t #f)))
                  '(("ann" 3) ("dee" 3)))
    (check-equal? (series->list (ref (select scores (top-k "score" 2)) "score")) '(3 3))
    (check-equal? (series->list (bottom-k (series '(4 1 3 2)) 1)) '(1))
    (check-exn #rx"^top-k: contract violation.*need sort keys, #:by" (lambda () (top-k scores 2)))))

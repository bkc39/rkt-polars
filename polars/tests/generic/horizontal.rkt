#lang racket/base

(module+ test
  (require rackunit
           (only-in polars
                    > * alias all all-horizontal any-horizontal col concat-str dataframe
                    dataframe->hash filter lit max-horizontal mean-horizontal
                    min-horizontal polars-null ref select sum-horizontal
                    with-columns)
           (only-in racket/match match-define)
           (only-in polars/tests/generic/test-fixtures check-column))

  (define none polars-null)

  (define sales (dataframe [q1 (list 1 2 none)] [q2 (list 10 none none)]))
  (define (row-wise frame e) (ref (select frame (alias e "out")) "out"))

  (test-case "the row-wise numbers skip nulls"
    (for ([row (in-list
                (list (list sum-horizontal 'int64 '(11 2 0))
                      (list mean-horizontal 'float64 (list 5.5 2.0 none))
                      (list min-horizontal 'int64 (list 1 2 none))
                      (list max-horizontal 'int64 (list 10 2 none))))])
      (match-define (list reduce kind values) row)
      (for ([e (in-list (list (reduce "q1" "q2") (reduce '("q1" "q2"))
                              (reduce (col "q1") '() (col "q2")) (reduce (all))))])
        (check-column (row-wise sales e) kind values)))
    (check-column (row-wise sales (sum-horizontal "q1" "q2" #:ignore-nulls #f)) 'int64
                  (list 11 none none))
    (check-column (row-wise sales (mean-horizontal "q1" "q2" #:ignore-nulls #f)) 'float64
                  (list 5.5 none none))
    (check-equal? (hash-keys (dataframe->hash (select sales (sum-horizontal "q2" "q1"))))
                  '("q2")))

  (test-case "a string is a column and any other value a constant"
    (check-column (row-wise sales (max-horizontal "q1" 5)) 'int64 '(5 5 5))
    (check-column (row-wise sales (sum-horizontal "q1" 0.5)) 'float64 '(1.5 2.5 0.5))
    (define named (dataframe [s (list "a" none)] [n '(1 2)]))
    (check-column (row-wise named (concat-str "s" (lit "s") "n" #t)) 'string
                  (list "as1true" none))
    (check-exn #rx"^select: .*nope" (lambda () (select sales (sum-horizontal "nope")))))

  (test-case "any and all leave an undecided null"
    (define checks (dataframe [a (list #t #f none)] [b (list none #t #f)]))
    (check-column (row-wise checks (any-horizontal "a" "b")) 'boolean (list #t #t none))
    (check-column (row-wise checks (all-horizontal "a" "b")) 'boolean (list none #f #f))
    (check-column (row-wise checks (any-horizontal "a" #f)) 'boolean (list #t #f none)))

  (test-case "concat-str joins by a separator, and skips nulls only when told to"
    (define mixed (dataframe [s (list "a" none "c")] [n (list 1 2 none)]))
    (check-column (row-wise mixed (concat-str "s" "n" #:separator "-")) 'string
                  (list "a-1" none none))
    (check-column (row-wise mixed (concat-str '("s" "n") #:separator "\0é" #:ignore-nulls #t))
                  'string '("a\0é1" "2" "c")))

  (test-case "no input, a symbol and a bad keyword are the caller's violation"
    (for ([f (in-list (list sum-horizontal mean-horizontal min-horizontal max-horizontal
                            any-horizontal all-horizontal concat-str))])
      (define expected (regexp (format "^~a: contract violation" (object-name f))))
      (for ([bad (in-list '(() (()) (a) ("q1" b)))])
        (check-exn expected (lambda () (apply f bad)))))
    (check-exn #rx"^sum-horizontal: contract violation" (lambda () (sum-horizontal)))
    (check-exn #rx"^mean-horizontal: contract violation" (lambda () (mean-horizontal)))
    (check-exn #rx"^min-horizontal: contract violation" (lambda () (min-horizontal)))
    (check-exn #rx"^concat-str: contract violation" (lambda () (concat-str #:separator "-")))
    (check-exn #rx"^sum-horizontal: contract violation"
               (lambda () (sum-horizontal "q1" #:ignore-nulls 1))))

  (test-case "the reference's row-wise examples"
    (define reduced
      (with-columns sales
        (alias (sum-horizontal "q1" "q2") "total")
        (alias (mean-horizontal "q1" "q2") "mean")
        (alias (max-horizontal "q1" "q2" 5) "at-least-5")))
    (check-column (ref reduced "total") 'int64 '(11 2 0))
    (check-column (ref reduced "mean") 'float64 (list 5.5 2.0 none))
    (check-column (ref reduced "at-least-5") 'int64 '(10 5 5))
    (define strict
      (select sales
              (sum-horizontal (all) #:ignore-nulls #f)
              (alias (min-horizontal '("q1" "q2")) "least")))
    (check-column (ref strict "q1") 'int64 (list 11 none none))
    (check-column (ref strict "least") 'int64 (list 1 2 none))
    (check-exn #rx"^select: .*horizontal_mean"
               (lambda () (select sales (mean-horizontal "q1" (lit "x")))))
    (define scores (dataframe [x '(1 2 3)] [y '(0 5 6)]))
    (check-equal? (dataframe->hash (filter scores (all-horizontal (> (all) 1))))
                  (hash "x" #(2 3) "y" #(5 6)))
    (define people
      (dataframe [given '("Ada" "Alan" "Grace")]
                 [family (list "Lovelace" none "Hopper")]
                 [born '(1815 1912 1906)]))
    (check-column (row-wise people (concat-str "given" "family" #:separator " ")) 'string
                  (list "Ada Lovelace" none "Grace Hopper"))
    (check-column
     (row-wise people (concat-str "given" "family" "born" #:separator " " #:ignore-nulls #t))
     'string '("Ada Lovelace 1815" "Alan 1912" "Grace Hopper 1906"))
    (check-column (ref (select people (concat-str "given" (lit " (") "born" (lit ")"))) "given")
                  'string '("Ada (1815)" "Alan (1912)" "Grace (1906)"))
    (check-exn #rx"^concat-str: contract violation"
               (lambda () (concat-str "given" #:separator 'dash))))

  (test-case "the guide's folds"
    (define labelled (dataframe [label '("foo" "bar" "spam")] [a '(1 2 3)] [b '(10 20 30)]))
    (check-column (row-wise labelled (sum-horizontal "a" "b")) 'int64 '(11 22 33))
    (check-column (row-wise labelled (max-horizontal "a" "b" 15)) 'int64 '(15 20 30))
    (define product
      (for/fold ([product (lit 1)]) ([name (in-list '("a" "b"))])
        (* product (col name))))
    (check-column (row-wise labelled product) 'int64 '(10 40 90))
    (define pairs (dataframe [a '(1 2 3)] [b '(0 1 2)]))
    (check-equal? (dataframe->hash (filter pairs (all-horizontal (> (all) 1))))
                  (hash "a" #(3) "b" #(2)))
    (define mixed (dataframe [a '("a" "b" "c")] [b '(1 2 3)]))
    (check-column (row-wise mixed (concat-str "a" "b")) 'string '("a1" "b2" "c3"))
    (check-column (row-wise mixed (concat-str "a" "b" #:separator "-")) 'string
                  '("a-1" "b-2" "c-3"))))

#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date)
           (only-in polars
                    * alias col dataframe define-enum lit max over polars-null ref replace
                    replace-strict select series series-name sum with-columns)
           (only-in polars/tests/generic/test-fixtures check-column))

  (define none polars-null)

  (define shirts (dataframe [size (list "S" "M" "L" none)] [sold '(4 7 2 1)]))
  (define (only frame e) (ref (select frame (alias e "out")) "out"))
  (define spelled (list "small" "M" "large" none))

  (test-case "replace takes a hash, two lists or two values"
    (for ([e (in-list (list (replace "size" (hash "S" "small" "L" "large"))
                            (replace "size" (make-hash '(("S" . "small") ("L" . "large"))))
                            (replace (col "size") '("S" "L") '("small" "large"))
                            (replace "size" (series '("S" "L")) (series '("small" "large")))))])
      (check-column (only shirts e) 'string spelled))
    (check-column (only shirts (replace "size" '("S" "M") "small")) 'string
                  (list "small" "small" "L" none))
    (check-column (only shirts (replace "size" none "?")) 'string '("S" "M" "L" "?"))
    (check-column (only shirts (replace "sold" 7 0)) 'int64 '(4 0 2 1))
    (check-column (only shirts (replace "sold" (max "sold") (sum "sold"))) 'int64 '(4 14 2 1))
    (check-column (only shirts (replace "size" (hash))) 'string (list "S" "M" "L" none)))

  (test-case "replace keeps the column's dtype"
    (check-column (only shirts (replace "size" (hash "S" 1))) 'string (list "1" "M" "L" none))
    (check-column (replace (series '(1 2) #:dtype 'uint8) 1 9) 'uint8 '(9 2))
    (check-column (replace (series (list (date 2024 1 1) none)) none (date 2024 1 2)) 'date
                  (list (date 2024 1 1) (date 2024 1 2)))
    (check-exn #rx"^select: .*conversion from `str` to `i64` failed"
               (lambda () (select shirts (replace "sold" 7 "many")))))

  (test-case "replace-strict takes the new values' dtype, a default or its own"
    (define price (hash "S" 1 "M" 2 "L" 3))
    (check-column (only shirts (replace-strict "size" price)) 'int64 (list 1 2 3 none))
    (check-column (only shirts (replace-strict "size" (hash "S" 1 "L" 3) #:default 0)) 'int64
                  '(1 0 3 0))
    (check-column (only shirts (replace-strict "size" (hash "S" 1) #:default none)) 'int64
                  (list 1 none none none))
    (check-column (only shirts (replace-strict "size" (hash "S" "sold") #:default "sold"))
                  'string '("sold" "sold" "sold" "sold"))
    (check-column (only shirts (replace-strict "size" "S" 100 #:default (col "sold"))) 'int64
                  '(100 7 2 1))
    (check-column (only shirts (replace-strict "size" "S" "x" #:default (series '("p" "q" "r" "s"))))
                  'string '("x" "q" "r" "s"))
    (check-column (only shirts (replace-strict "size" "S" #t #:default #f)) 'boolean
                  '(#t #f #f #f))
    (check-column (only shirts (replace-strict "size" price #:return-dtype 'u8)) 'uint8
                  (list 1 2 3 none))
    (define-enum levels low high)
    (check-column (only shirts (replace-strict "sold" '(1 2) "low" #:default "high"
                                               #:return-dtype levels))
                  levels '("high" "high" "low" "low")))

  (test-case "replace-strict refuses a value it does not name"
    (define (raised thunk) (with-handlers ([exn:fail? exn-message]) (thunk) "nothing raised"))
    (define message (raised (lambda () (select shirts (replace-strict "size" (hash "S" 1))))))
    (check-regexp-match #rx"^select: .*incomplete mapping specified for `replace_strict`" message)
    (check-regexp-match #rx"Pass #:default to set unmapped values" message)
    (check-exn #rx"must specify which values to replace"
               (lambda () (select shirts (replace-strict "size" (hash)))))
    (check-exn #rx"must not contain duplicates"
               (lambda () (select shirts (replace "size" '("S" "S") '("a" "b"))))))

  (test-case "both work on a series and keep its name"
    (define s (series (list 1 2 none) #:name "s"))
    (define out (replace s (hash 1 5)))
    (check-column out 'int64 (list 5 2 none))
    (check-equal? (series-name out) "s")
    (check-column (replace-strict s '(1 2) '("one" "two")) 'string (list "one" "two" none))
    (check-exn #rx"^replace-strict: .*incomplete mapping"
               (lambda () (replace-strict s (hash 1 5)))))

  (test-case "a misused argument is the caller's violation"
    (for ([bad (in-list (list (lambda () (replace "size" "S"))
                              (lambda () (replace "size" (hash "S" "s") "x"))
                              (lambda () (replace 5 1 2))
                              (lambda () (replace "size" "S" void))))])
      (check-exn #rx"^replace: contract violation" bad))
    (for ([bad (in-list (list (lambda () (replace-strict "size" '("S")))
                              (lambda () (replace-strict "size" (hash) "x"))
                              (lambda () (replace-strict "size" (hash) #:default void))
                              (lambda () (replace-strict "size" (hash) #:return-dtype 'nope))))])
      (check-exn #rx"^replace-strict: contract violation" bad))
    (check-exn #rx"new is required unless old is a hash" (lambda () (replace "size" "S")))
    (check-exn #rx"there is no new argument" (lambda () (replace "size" (hash) "x"))))

  (test-case "the reference's replace examples"
    (check-column (ref (with-columns shirts
                         (alias (replace "size" (hash "S" "small" "L" "large")) "spelled"))
                       "spelled")
                  'string spelled)
    (check-column (replace (series '(1 2 99 98)) '(98 99) polars-null) 'int64
                  (list 1 2 none none))
    (check-column (ref (select shirts (replace "size" '("S" "M") "small")) "size") 'string
                  (list "small" "small" "L" none))
    (check-exn #rx"^select: .*conversion from `str` to `i64` failed"
               (lambda () (select shirts (replace "sold" 7 "many"))))
    (define priced
      (with-columns shirts
        (alias (replace-strict "size" '("S" "M" "L") '(10 12 15)) "price")
        (alias (replace-strict "size" (hash "S" 10) #:default 12 #:return-dtype 'f32) "about")))
    (check-column (ref priced "price") 'int64 (list 10 12 15 none))
    (check-column (ref priced "about") 'float32 '(10.0 12.0 12.0 12.0))
    (check-exn #rx"^select: .*incomplete mapping"
               (lambda () (select shirts (replace-strict "size" (hash "S" 10)))))))

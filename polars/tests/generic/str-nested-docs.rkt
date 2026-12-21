#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table columns-of manual-runner refusal-checker)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of))

  (define N polars-null)

  (define run (manual-runner 'lines 's '(lines pairs payloads)))

  (define check-refused (refusal-checker run))

  (define (structs-of names rows)
    (for/list ([row (in-list rows)])
      (for/hash ([name (in-list names)] [v (in-list row)]) (values name v))))

  (define two-fields '(struct ("field_0" string) ("field_1" string)))

  (test-case "the reference gives what it shows"
    (for ([row (in-list
                `([(select lines (str-split "s" " ") (alias (str-split "s" " " #:inclusive #t)
                                                            "inclusive"))
                   (("s" (list string) (("a" "b" "c") ("") ,N ("" "a" "")))
                    ("inclusive" (list string) (("a " "b " "c") () ,N (" " "a "))))]
                  [(select lines (alias (str-split "s" "") "chars")
                           (alias (str-split "s" (col "by")) "by-column"))
                   (("chars" (list string) (("a" " " "b" " " "c") () ,N (" " "a" " ")))
                    ("by-column" (list string) (("a" "b" "c") ("") ,N (" " " "))))]
                  [(select lines (str-split "s" "\\s+" #:literal #f))
                   (("s" (list string) (("a" "b" "c") ("") ,N ("" "a" ""))))]
                  [(select pairs (str-split-exact "s" "_" 1))
                   (("s" ,two-fields ,(structs-of '("field_0" "field_1")
                                                  `(("a" "1") ("b" ,N) (,N ,N) ("c" "2")))))]
                  [(~> pairs (select (str-split-exact "s" "_" 1)) (unnest "s"))
                   (("field_0" string ("a" "b" ,N "c")) ("field_1" string ("1" ,N ,N "2")))]
                  [(~> pairs (select (str-splitn "s" "_" 2)) (unnest "s"))
                   (("field_0" string ("a" "b" ,N "c")) ("field_1" string ("1" ,N ,N "2_x")))]
                  [(select payloads (str-json-decode "j" '(struct [a i64] [b bool])))
                   (("j" (struct ("a" int64) ("b" boolean))
                         (,(hash "a" 1 "b" #t) ,N ,(hash "a" 2 "b" #f))))]
                  [(select (dataframe [j '("[1,2]" "[]" "null")]) (str-json-decode "j" '(list i64)))
                   (("j" (list int64) ((1 2) () ,N)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected))))

  (test-case "the reference's errors name the caller, or the verb that ran the plan"
    (for ([row (in-list '([(str-split "s" 1) str-split "(or/c string? Expr-ptr?)"]
                          [(str-split-exact "s" "_" -1) str-split-exact "split-count/c"]
                          [(str-json-decode "j" '(array i64 2)) str-json-decode
                           "json-decode-dtype/c"]))])
      (match-define (list form who text) row)
      (check-exn (lambda (e)
                   (and ((contract-violation-of who) e) (contains-all? (exn-message e) (list text))))
                 (lambda () (run form))
                 (format "~s" form)))
    (check-refused '(select (dataframe [j '("{\"a\":")]) (str-json-decode "j" '(struct [a i64])))
                   'select "error deserializing JSON")))

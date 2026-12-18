#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table columns-of manual-runner)
           (only-in polars/tests/test-helpers contract-violation-of who-prefix))

  (define N polars-null)

  (define run (manual-runner 'people 'person '(people)))

  (define person-columns
    `(("age" int64 (31 ,N ,N)) ("name" string ("Ann" "Bob" ,N))))

  (test-case "the reference and example 79 give what they show for structs"
    (for ([row (in-list
                `([(select people (struct-field "person" "name"))
                   (("name" string ("Ann" "Bob" ,N)))]
                  [(select people (struct-unnest "person")) ,person-columns]
                  [(select people (struct-field "person" #rx"^n"))
                   (("name" string ("Ann" "Bob" ,N)))]
                  [(struct-unnest (ref people "person")) ,person-columns]
                  [(select people (struct-rename-fields "person" '("years" "who")))
                   (("person" (struct ("years" int64) ("who" string))
                              (,(hash "years" 31 "who" "Ann") ,(hash "years" N "who" "Bob") ,N)))]
                  [(select people (struct-json-encode "person"))
                   (("person" string ("{\"age\":31,\"name\":\"Ann\"}"
                                      "{\"age\":null,\"name\":\"Bob\"}"
                                      "null")))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected)))
    (check-equal? (run '(struct-fields (ref people "person"))) '("age" "name")))

  (test-case "the reference's struct errors name the verb that ran the plan, or the caller"
    (check-exn (regexp (who-prefix 'select))
               (lambda () (run '(select people (struct-field "person" "height")))))
    (for ([row (in-list '([struct-fields (struct-fields (series '(1)))]
                          [struct-rename-fields (struct-rename-fields "person" '("x" "x"))]
                          [struct-json-encode (struct-json-encode 'person)]))])
      (match-define (list who form) row)
      (check-exn (contract-violation-of who) (lambda () (run form)) (format "~s" form)))))

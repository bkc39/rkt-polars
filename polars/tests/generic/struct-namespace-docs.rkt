#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in polars polars-null)
           (only-in polars/tests/generic/frame-table columns-of manual-runner refusal-checker)
           (only-in polars/tests/test-helpers contract-violation-of))

  (define N polars-null)

  (define run (manual-runner 'people 'person '(people)))

  (define check-refused (refusal-checker run))

  (define person-columns
    `(("age" int64 (31 ,N ,N)) ("name" string ("Ann" "Bob" ,N))))

  (test-case "the reference and examples 79 and 80 give what they show for structs"
    (for ([row (in-list
                `([(select people (struct-field "person" "name"))
                   (("name" string ("Ann" "Bob" ,N)))]
                  [(select people (struct-unnest "person")) ,person-columns]
                  [(select people (struct-field "person" #rx"^n"))
                   (("name" string ("Ann" "Bob" ,N)))]
                  [(struct-unnest (ref people "person")) ,person-columns]
                  [(struct-field (ref people "person") "name")
                   (("name" string ("Ann" "Bob" ,N)))]
                  [(struct-field (ref people "person") -1) (("name" string ("Ann" "Bob" ,N)))]
                  [(select people (struct-rename-fields "person" '("years" "who")))
                   (("person" (struct ("years" int64) ("who" string))
                              (,(hash "years" 31 "who" "Ann") ,(hash "years" N "who" "Bob") ,N)))]
                  [(select people (struct-json-encode "person"))
                   (("person" string ("{\"age\":31,\"name\":\"Ann\"}"
                                      "{\"age\":null,\"name\":\"Bob\"}"
                                      "null")))]
                  [(select people (struct-with-fields "person"
                                                      (alias (+ (field "age") 1) "next")
                                                      (alias (field "name") "label")))
                   (("person" (struct ("age" int64) ("name" string) ("next" int64) ("label" string))
                              (,(hash "age" 31 "name" "Ann" "next" 32 "label" "Ann")
                               ,(hash "age" N "name" "Bob" "next" N "label" "Bob")
                               ,N)))]
                  [(select people (struct-with-fields "person" (alias (field "age") "was")
                                                      (* (field "age") 2)))
                   (("person" (struct ("age" int64) ("name" string) ("was" int64))
                              (,(hash "age" 62 "name" "Ann" "was" 31)
                               ,(hash "age" N "name" "Bob" "was" N)
                               ,N)))]
                  [(select people (struct-with-fields "person" (cast (field "age" "name") 'str)))
                   (("person" (struct ("age" string) ("name" string))
                              (,(hash "age" "31" "name" "Ann") ,(hash "age" N "name" "Bob") ,N)))]
                  [(select (with-columns people (alias (lit 1) "id"))
                           (struct-with-fields "person" "id"))
                   (("person" (struct ("age" int64) ("name" string) ("id" int32))
                              (,(hash "age" 31 "name" "Ann" "id" 1)
                               ,(hash "age" N "name" "Bob" "id" 1)
                               ,N)))]
                  [(select people (name-prefix-fields "person" "p_"))
                   (("person" (struct ("p_age" int64) ("p_name" string))
                              (,(hash "p_age" 31 "p_name" "Ann") ,(hash "p_age" N "p_name" "Bob")
                               ,N)))]
                  [(select people (struct-unnest (name-suffix-fields "person" "_1")))
                   (("age_1" int64 (31 ,N ,N)) ("name_1" string ("Ann" "Bob" ,N)))]))])
      (match-define (list form expected) row)
      (test-case (format "~s" form)
        (check-equal? (columns-of (run form)) expected)))
    (check-equal? (run '(struct-fields (ref people "person"))) '("age" "name")))

  (test-case "the reference's struct errors name the verb that ran the plan, or the caller"
    (for ([row (in-list
                '([(select people (struct-field "person" "height")) "height"]
                  [(select people (struct-with-fields "person" (field "height")))
                   "field `height` does not exist on struct with fields [\"age\", \"name\"]"]
                  [(select people (field "age")) "`field` called outside of struct-with-fields"]))])
      (match-define (list form text) row)
      (check-refused form 'select text))
    (for ([row (in-list '([struct-fields (struct-fields (series '(1)))]
                          [struct-rename-fields (struct-rename-fields "person" '("x" "x"))]
                          [struct-json-encode (struct-json-encode 'person)]
                          [name-prefix-fields (name-prefix-fields "person" 'p_)]))])
      (match-define (list who form) row)
      (check-exn (contract-violation-of who) (lambda () (run form)) (format "~s" form)))))

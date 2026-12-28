#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor datetime)
           (only-in threading ~>)
           (prefix-in contracted: polars/private/generic/selectors)
           (only-in (submod polars/private/generic/selectors internal) all exclude)
           (only-in polars/private/generic/clauses dataframe)
           (only-in polars/private/generic/core
                    column-names dtype lazyframe? ref series shape)
           (only-in polars/private/generic/operators p*)
           (only-in polars/private/generic/reductions alias sum)
           (only-in polars/private/generic/reshape
                    agg cast collect drop filter group-by lazy select with-columns)
           (only-in polars/tests/generic/test-fixtures
                    col datetime named-frame nul-names ops-df polars-null))

  (define people
    (dataframe
     [name '("Alice Archer" "Ben Brown" "Chloe Cooper" "Daniel Donovan")]
     [birthdate
      (list (datetime 1997 1 10) (datetime 1985 2 15) (datetime 1983 3 22) (datetime 1981 4 30))]
     [weight '(57.9 72.5 53.6 83.1)]
     [height '(1.56 1.77 1.65 1.75)]))
  (define people/date (with-columns people (cast "birthdate" 'date)))
  (define iris
    (dataframe [sepal_length '(5.1 4.9)]
               [sepal_width '(3.5 3.0)]
               [petal_length '(1.4 1.3)]
               [petal_width '(0.2 0.2)]
               [species '("setosa" "setosa")]))
  (define ints-only (dataframe [a '(1 2) #:dtype 'i32]))

  (check-equal? (column-names (select people (all))) (column-names people))
  (check-equal? (format "~a" (select people (all))) (format "~a" people))
  (check-pred lazyframe? (select (lazy people) (all)))
  (check-equal? (format "~a" (~> people lazy (select (all)) collect))
                (format "~a" people))

  (check-equal? (column-names (select ops-df (exclude (all) "group")))
                '("value" "cost"))
  (check-equal? (format "~a" (select ops-df (exclude (all) "group")))
                (format "~a" (drop ops-df "group")))
  (check-equal? (column-names (select ops-df (exclude (all) "group" "cost")))
                '("value"))
  (check-equal? (column-names (select ops-df (~> (all) (exclude "group") (exclude "cost"))))
                '("value"))
  (check-equal? (column-names (select ops-df (exclude (all) "nope")))
                '("group" "value" "cost"))
  (check-equal? (column-names (select iris (exclude (all) #rx"^sepal_")))
                '("petal_length" "petal_width" "species"))
  (check-equal? (column-names (select people (exclude (col 'float64) "height")))
                '("weight"))
  (check-equal? (column-names (~> ops-df (group-by "group") (agg (sum (exclude (all) "cost")))))
                '("group" "value"))

  (check-equal? (column-names (select people (col 'float64))) '("weight" "height"))
  (check-equal? (column-names (select people (col 'f64))) '("weight" "height"))
  (check-equal? (column-names (select people (col 'string))) '("name"))
  (check-equal? (column-names (select people (col 'str))) '("name"))
  (check-equal? (column-names (select people/date (col 'date))) '("birthdate"))
  (check-equal? (column-names (select people (col '(datetime microseconds)))) '("birthdate"))
  (check-equal? (column-names (select people (col (~> people (ref "birthdate") dtype))))
                '("birthdate"))
  (check-equal? (column-names (select people (col 'datetime))) '("birthdate"))
  (check-equal? (column-names (select people (col '(datetime milliseconds)))) '())
  (check-equal? (shape (select ints-only (col 'float64))) '(0 0))
  (check-equal? (~> (dataframe [a '(1)] [n (list polars-null) #:dtype 'null])
                    (select (col 'null))
                    column-names)
                '("n"))

  (check-equal? (column-names (select iris (col #rx"^sepal_")))
                '("sepal_length" "sepal_width"))
  (check-equal? (column-names (select iris (col #rx"_width$")))
                '("sepal_width" "petal_width"))
  (check-equal? (column-names (select iris (col #rx"tal")))
                '("petal_length" "petal_width"))
  (check-equal? (column-names (select iris (col #rx"^species$"))) '("species"))
  (check-equal? (column-names (select iris (col #rx"length|species")))
                '("sepal_length" "petal_length" "species"))
  (check-equal? (column-names (select iris (col #px"^[sp]e.*_length$")))
                '("sepal_length" "petal_length"))
  (check-equal? (column-names (select iris (col #rx"zzz"))) '())
  (check-equal? (column-names (select iris (col "^sepal_.*$")))
                '("sepal_length" "sepal_width"))

  (check-equal? (column-names (select people (col "weight" "name"))) '("weight" "name"))
  (check-equal? (column-names (select iris (col "species" #rx"^sepal_")))
                '("sepal_length" "sepal_width" "species"))
  (check-equal? (column-names (select iris (col "^petal_.*$" "species")))
                '("petal_length" "petal_width" "species"))
  (check-equal? (column-names (select people (col 'float64 'string))) '("name" "weight" "height"))
  (check-equal? (column-names (select ints-only (col 'float64 'string))) '())
  (check-exn #rx"^select: .*\"nope\" not found"
             (lambda () (select people (col "weight" "nope"))))
  (check-exn #rx"^col: contract violation;\n names and dtypes cannot be mixed"
             (lambda () (col "weight" 'string)))
  (check-exn #rx"^exclude: contract violation;\n names and dtypes cannot be mixed"
             (lambda () (contracted:exclude (all) 'string "weight")))
  (check-exn #rx"^col: contract violation" (lambda () (col "weight" 5)))
  (check-equal? (column-names (select people (exclude (all) 'float64))) '("name" "birthdate"))
  (check-equal? (column-names (select people (exclude (all) 'f64 '(datetime microseconds))))
                '("name"))
  (check-equal? (column-names (select people (exclude (col 'float64 'string) 'string)))
                '("weight" "height"))
  (check-equal? (column-names (select people (exclude (all) 'i64)))
                '("name" "birthdate" "weight" "height"))

  (let ([out (select iris (p* (col #rx"^sepal_") 2))])
    (check-equal? (column-names out) '("sepal_length" "sepal_width"))
    (check-equal? (ref (ref out "sepal_length") 0) 10.2))
  (let ([out (select people (p* (col 'float64) 1.1))])
    (check-equal? (column-names out) '("weight" "height"))
    (check-= (ref (ref out "weight") 0) (* 57.9 1.1) 1e-9))
  (check-exn #rx"^select: .*duplicate.*'x'"
             (lambda () (select people (~> (col 'float64) (p* 2) (alias "x")))))
  (check-exn #rx"^col: contract violation;\n Polars' regex engine has no lookahead; .*column-names.*\n  given: #px\"\\^\\(\\?!id\\)\""
             (lambda () (col #px"^(?!id)")))
  (check-equal? (column-names (select people (filter (lambda (name) (regexp-match? #px"^(?!b)" name))
                                                     (column-names people))))
                '("name" "weight" "height"))
  (for ([rx (list #px"(?=a)" #rx"(?!a)" #px"(?<=a)b" #rx"(?<!a)b" #px"(?>a)" #rx"(a)?(?(1)b|c)"
                  #px"(a)\\1")]
        [construct '("lookahead" "lookahead" "lookbehind" "lookbehind" "atomic groups"
                     "conditionals" "backreferences")])
    (check-exn (regexp (string-append "^col: contract violation;\n Polars' regex engine has no "
                                      construct ";"))
               (lambda () (col rx)))
    (check-exn (regexp (string-append "^exclude: contract violation;\n Polars' regex engine has no "
                                      construct ";"))
               (lambda () (contracted:exclude (all) "id" rx))))
  (check-exn #rx"^col: contract violation\n  expected: \\(or/c string\\? regexp\\? dtype-spec\\?\\)\n  given: 5"
             (lambda () (col 5)))
  (check-equal? (column-names (select people (col #px"(?:ei)"))) '("weight" "height"))
  (check-equal? (column-names (select people (col #rx"(?i:NAME)"))) '("name"))

  (define odd-names
    '("d" "q1" "aa" "a" "a{2}" "w_x" "back\\slash" "br[ack]et" "amp&and" "tilde~x"
      "Sepal" "\u0663" "\u00e9t\u00e9" "two words" "nb\u00A0sp" "line\nbreak" "+-" "p]q"
      ",./" "x-y" "b\\.c" "e\\]f"
      "T_\u212A" "\u017F" "\u03C2" "\u03C3" "\u03A3" "\u00DF" "\u1E9E" "\u0130" "\u0131"
      "i" "I" "ABC" "\u02B0" "tab\there" "v\vt" "del\177" "bell\a"
      "pa" "!" ":" "k" "K" "\u00C9" "AB" "temp_\u00B0C" "\u00A9 owner"
      "pua_\uE000"))
  (define odd (dataframe (for/list ([name (in-list odd-names)]) (series '(0) #:name name))))
  (define (racket-matches rx)
    (for/list ([name (in-list odd-names)] #:when (regexp-match? rx name)) name))
  (define odd-patterns
    (list #rx"\\d" #rx"\\w" #rx"a{2}" #rx"(a)\\1" #rx"\\." #rx"p]"
          #rx"[\\d]" #rx"[]a]" #rx"[&~]" #rx"[[:alpha:]]" #rx"[+-/]"
          #rx"." #rx"^line.break$" #rx"(?i:sepal)" #rx"^q[0-9]$"
          #rx"(?m:^break)" #rx"(?m:line.break)" #rx"(?s:line.break)"
          #rx"(?-s:line.break)" #rx"(?i-m:SEPAL)" #rx"[\\]]"
          #px"\\d" #px"\\D" #px"\\w" #px"\\s" #px"\\S" #px"a{2}" #px"^a{,1}$"
          #px"[[:digit:]]" #px"[\\d&]" #px"[^\\w]" #px"\\p{Ll}" #px"\\p{^Ll}"
          #px"\\bw" #px"e\\B" #px"^.*$" #px"[+-/]" #px"\\P{^Lu}"
          #px"\\p{L&}" #px"c{1,}?" #px"[\\S]" #px"\\\\\\." #px"[\\]]"
          #px"[\\.-z]"
          #rx"(?i:k)" #rx"(?i:s)" #rx"(?i:\u03C3)" #rx"(?i:\u00DF)"
          #rx"(?i:\u0130)" #rx"(?i:\u0131)" #rx"(?i:i)" #rx"(?i:[^k])"
          #rx"(?i:[a-z])" #rx"(?i:a(?-i:B))" #rx"(?i:ab)c" #px"(?i:\\w)"
          #px"(?i:\\W)" #px"(?i:[[:upper:]])" #px"(?i:\\p{Lu})"
          #px"(?i:[[:lower:]])" #px"[[:space:]]" #px"[[:print:]]"
          #px"[^[:print:]]" #px"[[:cntrl:]]" #px"[[:graph:]]" #px"[[:blank:]]"
          #px"[[:punct:][a]" #px"\\p{Cs}" #px"\\P{Cs}" #px"\\p{.}"
          #px"^a{}$" (regexp "x|\0?") (regexp "a\\")
          #rx"(?i:\\k)" #px"(?i:\\\u00E9)" #rx"(?i:\\a\\b)"
          #px"\\p{C}" #px"\\P{C}" #px"\\p{^C}"))
  (for ([rx (in-list odd-patterns)])
    (define matched (racket-matches rx))
    (check-equal? (column-names (select odd (col rx))) matched (format "col ~s" rx))
    (check-equal? (column-names (select odd (exclude (all) rx)))
                  (for/list ([name (in-list odd-names)] #:unless (member name matched)) name)
                  (format "exclude ~s" rx)))

  (check-exn #rx"^exclude: contract violation\n  expected: multi-column-expr\\?\n  given: 5"
             (lambda () (contracted:exclude 5 "a")))
  (check-exn #rx"^exclude: contract violation\n  expected: multi-column-expr\\?"
             (lambda () (contracted:exclude (col "value") "cost")))
  (check-exn #rx"^exclude: contract violation\n  expected: multi-column-expr\\?"
             (lambda () (contracted:exclude (sum "value") "cost")))
  (check-exn #rx"^exclude: contract violation\n  expected: \\(or/c string\\? regexp\\? dtype-spec\\?\\)\n  given: 'a"
             (lambda () (contracted:exclude (all) 'a)))
  (check-exn exn:fail:contract:arity? (lambda () (contracted:exclude (all))))
  (check-exn exn:fail:contract:arity? (lambda () (contracted:all 1)))
  (check-exn #rx"^col: contract violation" (lambda () (col 'nope)))
  (for ([n (in-list nul-names)])
    (define named (named-frame n))
    (check-equal? (column-names (select named (exclude (all) n))) '("a"))
    (check-equal? (column-names (select named (exclude (all) "a"))) (list n))))

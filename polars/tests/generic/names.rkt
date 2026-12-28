#lang racket/base

(module+ test
  (require rackunit
           (prefix-in cs: polars/selectors)
           (only-in polars
                    * + / alias agg all cast col collect column-names dataframe dtype explain
                    expr->string expr-drop filter group-by lazy lit mean meta-output-name
                    name-keep name-map name-map-fields name-prefix name-prefix-fields name-replace
                    name-suffix name-to-lowercase name-to-uppercase over ref select series
                    series->list
                    struct-fields sum with-columns ~>)
           (only-in (rename-in polars [not pl:not]) pl:not)
           (only-in (submod polars/private/name-maps internal) procedures)
           (only-in polars/tests/test-helpers message-of))

  (define frame
    (dataframe ["Name" '("Ada" "Bo")] ["Width" '(1.5 2.5)] ["high" '(4.0 5.0)] ["n" '(1 2)]))
  (define points (dataframe ["p" (list (hash 'x 1 'Y 2))] ["q" (list (hash 'x 3))]))

  (define (names-of e [df frame])
    (column-names (select df e)))

  (define (reversed name)
    (list->string (reverse (string->list name))))

  (define-check (check-names e expected)
    (define found (names-of e))
    (unless (equal? found expected)
      (fail-check (format "~s" found))))

  (test-case "each verb renames every column, computing nothing"
    (check-names (name-prefix (cs:float) "in_") '("in_Width" "in_high"))
    (check-names (~> (col "Width" "high") (* 1.1) (name-suffix "*1.1")) '("Width*1.1" "high*1.1"))
    (check-names (name-prefix (cs:float) "") '("Width" "high"))
    (check-names (name-to-lowercase (all)) '("name" "width" "high" "n"))
    (check-names (name-to-uppercase (all)) '("NAME" "WIDTH" "HIGH" "N"))
    (check-names (name-prefix "n" "é") '("én"))
    (check-equal? (series->list (ref (select frame (name-suffix "Width" "_cm")) "Width_cm"))
                  '(1.5 2.5)))

  (test-case "name-keep undoes a renaming, taking the name of the first column read"
    (check-names (name-keep (alias (col "Width") "z")) '("Width"))
    (check-names (name-keep (alias (* (col "Width") (col "high")) "z")) '("Width"))
    (check-names (name-keep (name-prefix "Width" "a")) '("Width"))
    (check-exn #rx"^select: .*expected at least one column name"
               (lambda () (names-of (name-keep (lit 1))))))

  (test-case "name-replace reads a pattern, a regexp in Racket's syntax or literal text"
    (check-names (name-replace (cs:float) "[Wh]i" "_") '("_dth" "_gh"))
    (check-names (name-replace (cs:float) "^(.)i" "${1}o") '("Wodth" "hogh"))
    (check-names (name-replace (cs:float) #px"^(\\w)i" "${1}o") '("Wodth" "hogh"))
    (check-names (name-replace (cs:float) "i" "I" #:literal #t) '("WIdth" "hIgh"))
    (check-names (name-replace (cs:float) "^(.)i" "x" #:literal #t) '("Width" "high"))
    (check-names (name-replace (cs:float) #rx"i" "I" #:literal #f) '("WIdth" "hIgh"))
    (check-names (name-replace (alias (col "Width") "banana") "a" "o") '("bonono"))
    (check-exn #rx"^select: .*unclosed group" (lambda () (names-of (name-replace "n" "(" "x"))))
    (check-exn #rx"^name-replace: contract violation;?\n a regexp cannot be read literally"
               (lambda () (name-replace "n" #rx"n" "x" #:literal #t)))
    (check-exn #rx"^name-replace: contract violation;?\n.*no lookahead"
               (lambda () (name-replace "n" #px"n(?=x)" "x"))))

  (test-case "a verb takes no series, number or missing argument"
    (check-exn #rx"^name-prefix: contract violation.*expected: string[?].*given: 'in_"
               (lambda () (name-prefix (cs:float) 'in_)))
    (check-exn #rx"^name-suffix: contract violation.*expected: col-expr/c"
               (lambda () (name-suffix (ref frame "n") "x")))
    (check-exn #rx"^name-map: contract violation.*given: \"up\"" (lambda () (name-map "n" "up")))
    (check-exn #rx"^name-map-fields: contract violation" (lambda () (name-map-fields "n" 5)))
    (check-exn #rx"^name-keep: contract violation" (lambda () (name-keep 5))))

  (test-case "a renaming passes through the operations around it"
    (check-names (+ (name-prefix (cs:float) "a_") 1) '("a_Width" "a_high"))
    (check-names (cast (name-suffix (cs:float) "_i") 'i64) '("Width_i" "high_i"))
    (check-names (name-suffix (over (sum (cs:float)) "Name") "_s") '("Width_s" "high_s"))
    (check-names (~> (cs:float) (name-prefix "a_") (name-suffix "_b")) '("a_Width_b" "a_high_b"))
    (check-equal? (column-names (agg (group-by frame "n") (name-prefix (sum (cs:float)) "sum_")))
                  '("n" "sum_Width" "sum_high"))
    (check-equal? (column-names (with-columns frame (name-suffix (cs:float) "2")))
                  '("Name" "Width" "high" "n" "Width2" "high2"))
    (check-exn #rx"^select: .*duplicate output name 'same'"
               (lambda () (names-of (name-map (cs:float) (lambda (_) "same"))))))

  (test-case "a reciprocal keeps its operand's renaming"
    (check-names (/ (name-prefix (cs:float) "per_")) '("per_Width" "per_high"))
    (check-names (/ (* 2 (name-prefix "n" "x"))) '("literal"))
    (check-names (/ (* (name-map (cs:float) reversed) 2)) '("htdiW" "hgih"))
    (check-names (/ (alias (col "Width") "z")) '("z"))
    (check-equal? (series->list (ref (select frame (/ (name-prefix "high" "per_"))) "per_high"))
                  '(0.25 0.2)))

  (test-case "name-map calls the procedure on each name, in any kind of query"
    (check-names (name-map (all) string-upcase) '("NAME" "WIDTH" "HIGH" "N"))
    (check-names (name-map (alias (col "Width") "z") (lambda (name) (string-append name name)))
                 '("zz"))
    (check-names (~> (cs:float) (name-map string-upcase) (name-map reversed)) '("HTDIW" "HGIH"))
    (check-equal? (column-names (agg (group-by frame "n") (name-map (sum (cs:float)) reversed)))
                  '("n" "htdiW" "hgih"))
    (check-equal? (column-names (~> (lazy frame)
                                    (select (name-map (all) string-upcase))
                                    (filter (~> (col "N") (+ 0) (* 1) (cast 'boolean)))
                                    collect))
                  '("NAME" "WIDTH" "HIGH" "N"))
    (check-equal? (meta-output-name (name-map "Width" string-upcase)) "WIDTH")
    (check-regexp-match #rx"WIDTH" (explain (select (lazy frame) (name-map (all) string-upcase))))
    (check-equal? (expr->string (name-map "n" string-upcase)) "col(\"n\").name.map()"))

  (test-case "name-map-fields calls it on each field of a struct"
    (check-equal? (dtype (ref (select points (name-map-fields "p" string-upcase)) "p"))
                  '(struct ("Y" int64) ("X" int64)))
    (define twice (~> "p" (name-prefix-fields "a") (name-map-fields reversed)))
    (check-equal? (dtype (ref (select points twice) "p"))
                  '(struct ("Ya" int64) ("xa" int64)))
    (check-exn #rx"^select: .*not supported for dtype `i64`"
               (lambda () (names-of (name-map-fields "n" string-upcase)))))

  (test-case "the reference's and the guide's examples"
    (define sizes
      (dataframe [name '("Ada" "Bo")] ["width" '(1.5 2.5)] ["height" '(4.0 5.0)]))
    (for ([(e expected)
           (in-parallel
            (list (name-prefix (cs:float) "in_")
                  (~> (col "width" "height") (* 2) (name-suffix "*2"))
                  (name-to-uppercase (all))
                  (name-replace (cs:float) #rx"(.)i" "${1}y")
                  (name-replace (cs:float) "t" "T" #:literal #t)
                  (name-map (all) (lambda (name) (substring name 0 1)))
                  (name-keep (alias (+ (col "width") (col "height")) "sum")))
            '(("in_width" "in_height") ("width*2" "height*2") ("NAME" "WIDTH" "HEIGHT")
              ("wydth" "heyght") ("widTh" "heighT") ("n" "w" "h") ("width")))])
      (check-equal? (names-of e sizes) expected))
    (check-exn #rx"^name-prefix: contract violation.*expected: string[?]"
               (lambda () (name-prefix (cs:float) 'in_)))
    (check-exn #rx"^name-map: contract violation.*expected: string[?].*given: 5"
               (lambda () (select sizes (name-map "width" string-length))))
    (define people (dataframe [person (list (hash "name" "Ann" "age" 31))]))
    (check-equal? (struct-fields (ref (select people (name-map-fields "person" string-upcase))
                                      "person"))
                  '("AGE" "NAME"))
    (define df (dataframe [ticker '("A")] [day_high '(131.0)] [day_low '(1.31)] [year_high '(2.18)]))
    (check-equal? (column-names (select df
                                        (~> (col #rx"^year_") (/ 1.09) (name-prefix "in_eur_"))
                                        (~> (col "day_high" "day_low")
                                            (/ 1.31)
                                            (name-suffix "_gbp"))))
                  '("in_eur_year_high" "day_high_gbp" "day_low_gbp"))
    (define flags (dataframe [name '("Anna")] [has_kids '(#f)] [has_partner '(#t)]))
    (define negated (select flags (name-prefix (pl:not (col #rx"^has_")) "not_")))
    (check-equal? (column-names negated) '("not_has_kids" "not_has_partner"))
    (check-equal? (series->list (ref negated "not_has_kids")) '(#t))
    (check-equal? (column-names (~> sizes
                                    (group-by "name")
                                    (agg (~> (col "width" "height") mean (name-prefix "avg_")))))
                  '("name" "avg_width" "avg_height")))

  (test-case "a name is asked for once, however wide the frame"
    (define wide (apply dataframe (for/list ([i 40]) (series '(1) #:name (format "c~a" i)))))
    (define asked '())
    (define e (name-map (name-map (all) (lambda (name) (set! asked (cons name asked)) name))
                        string-upcase))
    (check-equal? (names-of e wide) (for/list ([i 40]) (format "C~a" i)))
    (check-equal? (names-of e wide) (for/list ([i 40]) (format "C~a" i)))
    (check-equal? (reverse asked) (for/list ([i 40]) (format "c~a" i))))

  (test-case "what the procedure raises is the query's error, and the query may be run again"
    (define broken? #t)
    (define plan
      (select (lazy frame)
              (name-map (cs:float)
                        (lambda (name)
                          (when broken? (raise-arguments-error 'rename "not yet" "name" name))
                          (string-upcase name)))))
    (check-exn #rx"^rename: not yet\n  name: \"Width\"$" (lambda () (collect plan)))
    (set! broken? #f)
    (check-equal? (column-names (collect plan)) '("WIDTH" "HIGH")))

  (test-case "an answer that is no string is a contract violation of name-map's client"
    (define message
      (message-of (lambda () (names-of (name-map "n" (lambda (_) 1))))))
    (check-regexp-match #rx"^name-map: contract violation.*expected: string[?].*given: 1" message)
    (check-regexp-match #rx"range of" message))

  (test-case "the procedure may escape, block, print and run queries of its own"
    (check-equal? (let/ec return (names-of (name-map "n" (lambda (name) (return (list name))))))
                  '("n"))
    (check-names (name-map "n" (lambda (name)
                                 (define done (make-semaphore))
                                 (thread (lambda () (sleep 0.01) (semaphore-post done)))
                                 (semaphore-wait done)
                                 (collect-garbage)
                                 (string-upcase name)))
                 '("N"))
    (define-values (in out) (make-pipe 16))
    (define reader (thread (lambda () (for ([_ (in-port read-char in)]) (void)))))
    (check-names (name-map "n" (lambda (name)
                                 (write-string (make-string 4096 #\x) out)
                                 (string-append name name)))
                 '("nn"))
    (close-output-port out)
    (thread-wait reader)
    (check-names (name-map "n" (lambda (name) (car (names-of (name-map name string-upcase)))))
                 '("N")))

  (test-case "one map serves many threads at once"
    (define e (name-map (all) (lambda (name) (sleep 0) (string-upcase name))))
    (define results (make-vector 8 #f))
    (for-each thread-wait
              (for/list ([i 8]) (thread (lambda () (vector-set! results i (names-of e))))))
    (check-equal? (vector->list results) (for/list ([_ 8]) '("NAME" "WIDTH" "HIGH" "N"))))

  (test-case "queries that run at once agree on a name"
    (define calls 0)
    (define e (name-map "n" (lambda (_)
                              (set! calls (add1 calls))
                              (define answer (format "v~a" calls))
                              (sleep 0.01)
                              answer)))
    (define results (make-vector 4 #f))
    (for-each thread-wait
              (for/list ([i 4]) (thread (lambda () (vector-set! results i (names-of e))))))
    (check-equal? (vector->list results) (for/list ([_ 4]) (names-of e))))

  (test-case "a procedure is asked for the names a frame has, and no others"
    (define odd (dataframe ["a\0b" '(1)] [c '(2)]))
    (check-equal? (names-of (name-map (all) string-upcase) odd) '("A\0B" "C"))
    (check-equal? (names-of (name-map (name-map "c" (lambda (_) "x\0y")) string-upcase) odd)
                  '("X\0Y"))
    (define asked '())
    (define e
      (~> (cs:float)
          (name-map (lambda (name) (string-append "L-" name)))
          (name-replace "[^a-zA-Z]" "")
          (name-map (lambda (name) (set! asked (cons name asked)) name))))
    (check-names e '("LWidth" "Lhigh"))
    (check-equal? asked '("Lhigh" "LWidth"))
    (define marked (name-map (cs:float) (lambda (name) (string-append "L-" name))))
    (check-equal? (names-of marked (dataframe ["Width" '(1.5)])) '("L-Width"))
    (set! asked '())
    (check-names (~> marked
                     (name-replace "[^a-zA-Z]" "")
                     (name-map (lambda (name) (set! asked (cons name asked)) name)))
                 '("LWidth" "Lhigh"))
    (check-equal? asked '("Lhigh" "LWidth"))
    (define renames (hash "a" "b" "x" "y"))
    (define again (name-map (all) (lambda (name) (hash-ref renames name))))
    (define plan
      (~> (lazy (dataframe [a '(1)]))
          (select again)
          (select (name-replace (all) "^." "x"))
          (select again)))
    (check-equal? (column-names (collect plan)) '("y")))

  (test-case "a message that reads like a missing answer is only a message"
    (check-exn #rx"^select: .*name map #1 has no answer for "
               (lambda () (names-of (col "name map #1 has no answer for \"n\"")))))

  (test-case "a procedure is held as long as an expression or a plan may ask it"
    (define (held) (hash-count procedures))
    (define (forget!) (expr-drop (name-map "n" values)))
    (forget!)
    (define e (name-map "n" string-upcase))
    (define before (held))
    (define plan (select (lazy frame) e))
    (expr-drop e)
    (for ([_ 3]) (collect-garbage))
    (forget!)
    (check-equal? (column-names (collect plan)) '("N"))
    (for ([_ 20]) (forget!))
    (check-true (<= (held) (add1 before))))

  (test-case "a procedure is not held for a map that was never made"
    (define dropped (col "n"))
    (expr-drop dropped)
    (define before (hash-count procedures))
    (for ([_ 20])
      (check-exn exn:fail? (lambda () (name-map dropped values))))
    (check-true (<= (hash-count procedures) before)))

  (test-case "another instance of the library leaves this one's maps to it"
    (expr-drop (name-map "n" values))
    (define before (hash-count procedures))
    (for ([e (for/list ([_ 20]) (name-map "n" values))]) (expr-drop e))
    (parameterize ([current-namespace (make-base-empty-namespace)])
      (define their-map (dynamic-require 'polars 'name-map))
      (define their-drop (dynamic-require 'polars 'expr-drop))
      (their-drop (their-map "n" values)))
    (expr-drop (name-map "n" values))
    (check-true (<= (hash-count procedures) (add1 before)))))

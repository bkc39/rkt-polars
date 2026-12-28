#lang racket/base

(module+ test
  (require rackunit (only-in threading ~>)
           racket/match
           (prefix-in base: (only-in racket/base sort))
           (for-syntax (only-in syntax/parse expr))
           (only-in gregor datetime datetime<?)
           (only-in racket/contract exn:fail:contract:blame?)
           (only-in racket/contract/base contract-name or/c)
           (only-in racket/dict in-dict)
           (only-in racket/list cartesian-product make-list range remove-duplicates take)
           (only-in racket/math nan?)
           (only-in syntax/parse/define define-syntax-parse-rule)
           (only-in polars/private/bulk series->list)
           (only-in polars/private/c-integer uint64/c)
           (only-in polars/private/expr-core expr->string lit)
           (only-in polars/private/generic/clauses dataframe)
           (only-in polars/private/generic/core
                    column-names dtype height lazyframe? ref series)
           (only-in polars/private/generic/cumulative diff shift)
           (prefix-in cs: polars/selectors)
           (only-in polars/private/generic/math p-abs [round p-round])
           (only-in polars/private/generic/operators p* p+)
           (only-in polars/private/generic/reductions alias first last max mean sum)
           (only-in polars/private/generic/reshape
                    agg cast collect filter group-by head lazy select with-columns)
           (only-in polars/private/generic/strings str-to-uppercase)
           (only-in polars/private/generic/window over)
           (prefix-in contracted: polars/private/generic/ordering)
           (only-in polars/private/generic/ordering arg-sort gather)
           (only-in (submod polars/private/generic/ordering internal) rank sort sort-by)
           (only-in polars/tests/generic/test-fixtures
                    Expr-ptr? col column datetime nul-names ops-df polars-null polars-null?
                    series-cells series-shape v64))
  (define df (dataframe [x '(30 10 50 20 40) #:dtype 'i64] [g '("b" "a" "b" "a" "b")]))
  ;; rank is length-preserving -> with-columns
  (define ranked (~> df (with-columns (alias (rank "x" #:method 'dense) "r"))))
  ;; x = (30 10 50 20 40) -> dense ranks (3 1 5 2 4)
  (check-equal? (for/list ([i (in-range 5)]) (ref (ref ranked #:columns "r") i))
                '(3 1 5 2 4))
  ;; sort-by / gather collapse or reorder -> select (all columns share a length)
  (define sorted (select df (alias (sort-by "x" #:by "x") "xs")))
  (check-equal? (for/list ([i (in-range 5)]) (ref (ref sorted #:columns "xs") i))
                '(10 20 30 40 50))
  (define gathered (select df (alias (contracted:gather "x" '(0 2 4)) "xg")))
  (check-equal? (for/list ([i (in-range 3)]) (ref (ref gathered #:columns "xg") i))
                '(30 50 40))
  (for ([indices (list (list 1 2.5) (list (expt 2 70)) (list -1 (expt 2 63)) (list (expt 2 63)))])
    (check-exn (regexp (string-append
                        "^gather: contract violation\n"
                        "  expected: [(]or/c Expr-ptr[?] series[?]"
                        " [(]listof [(]or/c [(]integer-in -9223372036854775808 9223372036854775807[)]"
                        " polars-null[?][)][)][)]\n"))
               (lambda () (contracted:gather "x" indices))
               (format "~a" indices)))
  (let ()
    (define (gathered indices)
      (~> df (select (contracted:gather "x" indices)) (ref #:columns "x") series-shape))
    (check-equal? (gathered (list 0 polars-null)) (list 'int64 (list 30 polars-null)))
    (check-equal? (gathered (list polars-null)) (list 'int64 (list polars-null)))
    (check-equal? (gathered '()) '(int64 ())))
  (let ([scores (dataframe [name '("a" "b" "c" "d")] [score '(30 10 30 20)])])
    (check-equal? (~> scores (select (contracted:gather "name" '(3 0))) (column "name"))
                  '("d" "a"))
    (check-equal? (~> scores (select (contracted:gather "score" (list 0 polars-null)))
                      (column "score"))
                  (list 30 polars-null)))

  (check-equal? (contracted:sort '(3 1 2) <) '(1 2 3))
  (check-equal? (contracted:sort '(3 1 2) < #:descending #t) '(3 2 1))
  (check-equal? (contracted:sort '((a . 1) (b . 2) (c . 1)) < #:key cdr #:descending #t)
                '((b . 2) (a . 1) (c . 1)))
  (check-equal? (contracted:sort '((a . 1) (b . 2) (c . 1) (d . 2)) < #:key cdr #:descending #t)
                '((b . 2) (d . 2) (a . 1) (c . 1)))
  (check-equal? (contracted:sort '("b" "c" "a") string<? #:descending #f) '("a" "b" "c"))
  (check-exn #rx"^sort: contract violation\n  expected: boolean\\?\n  given: '\\(#t\\)"
             (lambda () (contracted:sort '(3 1 2) < #:descending '(#t))))
  (check-exn #rx"^rank: contract violation\n  expected: \\(or/c .*ordinal\\)+\n  given: 'first"
             (lambda () (contracted:rank "x" #:method 'first)))
  (check-pred Expr-ptr? (contracted:rank "x" #:method 'ordinal #:descending #t #:seed 7))
  (check-pred Expr-ptr? (contracted:rank "x" #:seed (sub1 (expt 2 64))))
  (check-exn
   (regexp (format "^rank: contract violation\n  expected: ~a\n  given: 18446744073709551616"
                   (regexp-quote (format "~s" (contract-name (or/c #f uint64/c))))))
   (lambda () (contracted:rank "x" #:seed (expt 2 64))))


  (define (frame-rows d)
    (define cols (for/list ([name (in-list (column-names d))])
                   (~> d (ref #:columns name) series-cells list->vector)))
    (for/vector ([i (in-range (height d))])
      (for/vector ([c (in-list cols)]) (vector-ref c i))))

  (define (flag-lists k) (apply cartesian-product (make-list k '(#f #t))))

  (define sort-pools
    (hash 'int64 '(-2 -1 0 1 2)
          'int32 '(-2 -1 0 1 2)
          'float64 (list -1.5 0.0 2.25 +inf.0 -inf.0 +nan.0)
          'string '("" "a" "b" "B" "é")
          'boolean '(#t #f)
          'datetime (list (datetime 1999 12 31) (datetime 2020 1 1) (datetime 2020 1 1 12))))

  (define (random-sort-frame rng dtypes n density #:payload? [payload? #t])
    (define (cell dtype)
      (define pool (hash-ref sort-pools dtype))
      (if (< (random rng) density) polars-null (list-ref pool (random (length pool) rng))))
    (define keys
      (for/list ([dtype (in-list dtypes)] [j (in-naturals)])
        (series (for/list ([_ (in-range n)]) (cell dtype)) #:name (format "k~a" j) #:dtype dtype)))
    (define rows (series (range n) #:name "row" #:dtype 'int64))
    (dataframe (if payload? (append keys (list rows)) keys)))

  (define (sort-value-compare a b)
    (cond
      [(and (flonum? a) (nan? a)) (if (and (flonum? b) (nan? b)) 0 1)]
      [(and (flonum? b) (nan? b)) -1]
      [(real? a) (cond [(< a b) -1] [(< b a) 1] [else 0])]
      [(string? a) (cond [(string<? a b) -1] [(string<? b a) 1] [else 0])]
      [(boolean? a) (cond [(eq? a b) 0] [a 1] [else -1])]
      [(datetime<? a b) -1]
      [(datetime<? b a) 1]
      [else 0]))

  (define (sort-key-compare a b descending? nulls-last?)
    (cond
      [(and (polars-null? a) (polars-null? b)) 0]
      [(polars-null? a) (if nulls-last? 1 -1)]
      [(polars-null? b) (if nulls-last? -1 1)]
      [descending? (sort-value-compare b a)]
      [else (sort-value-compare a b)]))

  (define (reference-sort-order rows key-idxs descending nulls-last)
    (define (row<? i j)
      (define first-difference
        (for*/first ([(k d l) (in-parallel key-idxs descending nulls-last)]
                     [c (in-value (sort-key-compare (vector-ref (vector-ref rows i) k)
                                                    (vector-ref (vector-ref rows j) k)
                                                    d l))]
                     #:unless (zero? c))
          c))
      (and first-difference (negative? first-difference)))
    (base:sort (range (vector-length rows)) row<?))

  (define (sort-result-ok? out expected rows key-idxs #:exact? exact? #:payload? payload?)
    (define got (frame-rows out))
    (define (payload-of row) (vector-ref row (sub1 (vector-length row))))
    (cond
      [exact? (equal? got (list->vector expected))]
      [else
       (and (= (vector-length got) (length expected))
            (for*/and ([(g e) (in-parallel got expected)] [k (in-list key-idxs)])
              (equal? (vector-ref g k) (vector-ref e k)))
            (or (not payload?)
                (let ([ids (for/list ([g (in-vector got)]) (payload-of g))])
                  (and (equal? ids (remove-duplicates ids))
                       (for/and ([g (in-vector got)] [id (in-list ids)])
                         (equal? g (vector-ref rows id)))))))]))

  (define (sort-law-case d dtypes payload?)
    (define k (length dtypes))
    (define keys (for/list ([j (in-range k)]) (format "k~a" j)))
    (define key-idxs (range k))
    (define rows (frame-rows d))
    (define n (vector-length rows))
    (for* ([ds (in-list (flag-lists k))] [ls (in-list (flag-lists k))] [exact? '(#t #f)])
      (define expected
        (for/list ([i (in-list (reference-sort-order rows key-idxs ds ls))]) (vector-ref rows i)))
      (define why (format "~s" (list dtypes n ds ls exact?)))
      (define (ok? out [m n])
        (sort-result-ok? out (take expected m) rows key-idxs #:exact? exact? #:payload? payload?))
      (define (sorted x) (sort x keys #:descending ds #:nulls-last ls #:maintain-order exact?))
      (check-true (ok? (sorted d)) why)
      (check-true (ok? (~> d lazy sorted collect)) why)
      (define m (quotient (add1 n) 2))
      (check-true (ok? (~> d lazy sorted (head m) collect) m) why))
    (for* ([d1 '(#f #t)] [l1 '(#f #t)])
      (check-equal? (~> d (sort keys #:descending d1 #:nulls-last l1 #:maintain-order #t) frame-rows)
                    (~> d
                        (sort keys #:descending (make-list k d1) #:nulls-last (make-list k l1)
                              #:maintain-order #t)
                        frame-rows)))
    (define (schema x) (for/list ([name (in-list (column-names x))])
                         (list name (dtype (ref x #:columns name)))))
    (check-equal? (~> d (sort keys #:descending #t #:nulls-last #t) schema) (schema d))
    (check-equal? (~> d lazy (sort keys #:descending #t #:nulls-last #t) collect schema) (schema d))
    (check-equal? (frame-rows d) rows))

  (define (sort-column-laws d dtypes)
    (define rows (frame-rows d))
    (for* ([j (in-range (length dtypes))] [ds '(#f #t)] [ls '(#f #t)])
      (define name (format "k~a" j))
      (define expected (for/list ([i (in-list (reference-sort-order rows (list j) (list ds) (list ls)))])
                         (vector-ref (vector-ref rows i) j)))
      (define why (format "~s" (list (list-ref dtypes j) (vector-length rows) ds ls)))
      (define (resorted x) (sort x #:descending ds #:nulls-last ls))
      (define (resorted-by x) (sort x name #:descending ds #:nulls-last ls))
      (define (presorted-by x) (sort x name #:descending ds))
      (define (col-of out) (column out name))
      (define s (ref d #:columns name))
      (define one (select d name))
      (check-equal? (~> s resorted series-cells) expected why)
      (check-equal? (~> s (sort #:descending ds) resorted series-cells) expected why)
      (check-equal? (~> d (select (resorted name)) col-of) expected why)
      (check-equal? (~> d lazy (select (resorted (col name))) collect col-of) expected why)
      (check-equal? (~> d presorted-by (select (resorted name)) col-of) expected why)
      (check-equal? (~> one resorted-by col-of) expected why)
      (check-equal? (~> one presorted-by resorted-by col-of) expected why)
      (check-equal? (~> d lazy resorted-by (select name) collect col-of) expected why)
      (check-equal? (~> d presorted-by lazy resorted-by (select name) collect col-of) expected why)))

  (define (sort-by-laws d k)
    (define keys (for/list ([j (in-range k)]) (format "k~a" j)))
    (define rows (frame-rows d))
    (for* ([ds (in-list (flag-lists k))] [ls (in-list (flag-lists k))])
      (define order (reference-sort-order rows (range k) ds ls))
      (define why (format "~s" (list k (vector-length rows) ds ls)))
      (define (reordered x by #:maintain-order [maintain-order #f])
        (sort-by x #:by by #:descending ds #:nulls-last ls #:maintain-order maintain-order))
      (check-equal? (~> d (select (reordered "row" keys #:maintain-order #t)) (column "row"))
                    order why)
      (check-equal? (~> d (select (reordered (col "row") (map col keys) #:maintain-order #t))
                        (column "row"))
                    order why)
      (for ([j (in-range k)] [key (in-list keys)])
        (check-equal? (~> d (select (reordered key keys)) (column key))
                      (for/list ([i (in-list order)]) (vector-ref (vector-ref rows i) j))
                      why))))

  (define nl-df (dataframe [a (list 3 polars-null 1 polars-null 2)]
                           [b (list "x" "y" polars-null "x" "y")]))
  (check-equal? (~> nl-df (sort "a") (column "a")) (list polars-null polars-null 1 2 3))
  (check-equal? (~> nl-df (sort "a" #:descending #t) (column "a"))
                (list polars-null polars-null 3 2 1))
  (check-equal? (~> nl-df (sort "a" #:nulls-last #t) (column "a"))
                (list 1 2 3 polars-null polars-null))
  (check-equal? (~> nl-df (sort "a" #:descending #t #:nulls-last #t) (column "a"))
                (list 3 2 1 polars-null polars-null))
  (let ([d (sort nl-df '("b" "a") #:descending '(#f #t) #:nulls-last '(#t #f))])
    (check-equal? (column d "a") (list polars-null 3 polars-null 2 1))
    (check-equal? (column d "b") (list "x" "x" "y" "y" polars-null)))
  (check-equal? (~> nl-df (sort "a" #:nulls-last '(#t)) (column "a"))
                (~> nl-df (sort '("a") #:nulls-last #t) (column "a")))
  (check-equal? (~> nl-df (ref #:columns "a") (sort #:descending #t #:nulls-last #t) series-cells)
                (list 3 2 1 polars-null polars-null))
  (check-equal? (~> nl-df (select (sort "a" #:descending #t #:nulls-last #t)) (column "a"))
                (list 3 2 1 polars-null polars-null))
  (check-equal? (~> nl-df (select (sort (col "a") #:descending #t)) (column "a"))
                (list polars-null polars-null 3 2 1))
  (let ([d (with-columns nl-df (alias (sort "a") "s"))])
    (check-equal? (column-names d) '("a" "b" "s"))
    (check-equal? (column d "a") (column nl-df "a"))
    (check-equal? (column d "s") (list polars-null polars-null 1 2 3)))
  (let* ([g (dataframe [g '("a" "a" "b" "b" "c")] [v (list 1 polars-null 3 4 polars-null)])]
         [out (~> g (group-by "g")
                  (agg (alias (first (sort "v" #:descending #t #:nulls-last #t)) "top_nl")
                       (alias (first (sort "v" #:descending #t)) "top_nf")
                       (alias (max "v") "max")))])
    (check-equal? (for/hash ([k (in-list (column out "g"))] [nl (in-list (column out "top_nl"))]
                             [nf (in-list (column out "top_nf"))] [m (in-list (column out "max"))])
                    (values k (list nl nf m)))
                  (hash "a" (list 1 polars-null 1)
                        "b" (list 4 4 4)
                        "c" (list polars-null polars-null polars-null))))
  (let* ([g (dataframe [g '("a" "a" "a" "b" "b" "b")]
                       [v (list 3 1 2 5 polars-null 4)]
                       [b (list #t polars-null #f polars-null #t #f)])]
         [out (~> g (group-by "g")
                  (agg (alias (~> "v" shift (sort #:nulls-last #t) first) "f")
                       (alias (~> "v" shift (sort #:nulls-last #t) last) "l")
                       (alias (~> "v" shift (sort #:descending #t) first) "fd")
                       (alias (~> "b" shift (sort #:descending #t #:nulls-last #t) first) "bf"))
                  (sort "g"))]
         [over-g (lambda (e) (~> g (select (alias (over e "g") "s")) (column "s")))])
    (check-equal? (column out "f") '(1 5))
    (check-equal? (column out "l") (list polars-null polars-null))
    (check-equal? (column out "fd") (list polars-null polars-null))
    (check-equal? (column out "bf") '(#t #t))
    (check-equal? (over-g (~> "v" diff (sort #:nulls-last #t)))
                  (list -2 1 polars-null polars-null polars-null polars-null))
    (check-equal? (over-g (~> "v" diff (sort #:descending #t)))
                  (list polars-null 1 -2 polars-null polars-null polars-null))
    (check-equal? (over-g (sort "b" #:descending #t #:nulls-last #t))
                  (list #t #f polars-null #t #f polars-null))
    (define shifted-by-itself (sort-by (shift "v") #:by (shift "v") #:nulls-last #t))
    (check-equal? (~> g (group-by "g") (agg (alias (first shifted-by-itself) "f")
                                            (alias (last shifted-by-itself) "l"))
                      (sort "g") (select "f" "l") frame-rows)
                  (vector (vector 1 polars-null) (vector 5 polars-null)))
    (check-equal? (over-g shifted-by-itself)
                  (list 1 3 polars-null 5 polars-null polars-null)))
  (let ([nulls (~> (dataframe [n (list polars-null polars-null polars-null) #:dtype 'int64]
                              [v '(3 1 2)])
                   (with-columns (cast "n" 'null)))])
    (for* ([d '(#f #t)] [l '(#f #t)])
      (define (sorted x) (sort x "n" #:descending d #:nulls-last l #:maintain-order #t))
      (define why (format "~s" (list d l)))
      (check-equal? (~> nulls (select (sort "n" #:descending d #:nulls-last l)) (column "n"))
                    (list polars-null polars-null polars-null)
                    why)
      (check-equal? (~> nulls sorted (column "v")) '(3 1 2) why)
      (check-equal? (~> nulls lazy sorted collect (column "v")) '(3 1 2) why)))

  (for* ([d '(#f #t)]
         [l '(#f #t)]
         [(e printed) (in-dict (list (cons "v" "col(\"v\")")
                                     (cons (sum "v") "col(\"v\").sum()")
                                     (cons (lit "x") "\"x\"")
                                     (cons (p+ (col "v") (sum "v"))
                                           "[(col(\"v\")) + (col(\"v\").sum())]")
                                     (cons (p-abs (sum "v")) "col(\"v\").sum().abs()")
                                     (cons (p-round (mean "v")) "col(\"v\").mean().round()")))])
    (check-equal? (expr->string (sort e #:descending d #:nulls-last l))
                  (string-append printed (if d ".sort(desc)" ".sort(asc)"))))
  (let ([flights (dataframe [carrier '("UA" "AA" "UA" "AA" "B6")]
                            (delay
                              (list 12 polars-null 340 -3 polars-null)))])
    (check-equal? (~> flights
                      (group-by "carrier")
                      (agg (sort (p-round (mean "delay")) #:descending #t))
                      (sort "carrier")
                      frame-rows)
                  (vector (vector "AA" -3.0) (vector "B6" polars-null) (vector "UA" 176.0))))
  (let ([g (dataframe [g '("a" "a" "b" "b" "c")] [v (list 1 polars-null 3 4 polars-null)])])
    (for* ([d '(#f #t)] [l '(#f #t)])
      (define total (sort (sum "v") #:descending d #:nulls-last l))
      (define why (format "~s" (list d l)))
      (define out (~> g (group-by "g") (agg (alias total "s")) (sort "g")))
      (check-equal? (dtype (ref out #:columns "s")) 'int64 why)
      (check-equal? (column out "s") '(1 7 0) why)
      (check-equal? (~> g (select (alias (over total "g") "s")) (column "s")) '(1 1 7 7 0) why)))
  (let ([words (dataframe [g
                           (for/list ([i (in-range 1000)])
                             (if (< i 2) "a" "b"))]
                          [s
                           (for/list ([i (in-range 1000)])
                             (format "w~a" i))]
                          [v
                           (for/list ([i (in-range 1000)])
                             (- i))])])
    (for* ([d '(#f #t)] [l '(#f #t)])
      (define (sorted e) (sort e #:descending d #:nulls-last l))
      (define why (format "~s" (list d l)))
      (define (check-one-per-group e want)
        (check-equal? (~> words (group-by "g") (agg (alias (sorted e) "x")) (sort "g") (column "x"))
                      want
                      why)
        (check-equal? (~> words (select (alias (over (sorted e) "g") "x")) (head 3) (column "x"))
                      (list (car want) (car want) (cadr want))
                      why))
      (check-one-per-group (first "s") '("w0" "w2"))
      (check-one-per-group (lit "x") '("x" "x"))
      (check-one-per-group (str-to-uppercase (first "s")) '("W0" "W2"))
      (check-one-per-group (p-abs (sum "v")) '(1 499499))
      (define per-row (sorted (p+ (col "v") (sum "v"))))
      (check-equal? (~> words (group-by "g") (agg (alias (first per-row) "x")) (sort "g") (column "x"))
                    (if d '(-1 -499501) '(-2 -500498))
                    why)
      (check-equal? (~> words (select (alias (over per-row "g") "w")) (head 2) (column "w"))
                    (if d '(-1 -2) '(-2 -1))
                    why)))
  (let* ([delays (for/list ([i (in-range 300)])
                   (if (zero? (modulo i 7)) polars-null (- (modulo (* i 37) 211) 100)))]
         [d (dataframe (delay
                         delays)
                       [id (range 300)])]
         [want (lambda (k) (~> (filter number? delays) (base:sort >) (take k)))])
    (for ([k '(1 5 60)])
      (check-equal? (~> d (sort "delay" #:descending #t #:nulls-last #t) (head k) (column "delay"))
                    (want k))
      (check-equal? (~> d (select "delay") (sort "delay" #:descending #t #:nulls-last #t)
                        (head k) (column "delay"))
                    (want k))))

  (check-equal? (~> ops-df lazy
                    (group-by "group")
                    (agg (alias (sum (col "value")) "sum_value"))
                    (sort "sum_value" #:descending #t)
                    collect
                    (column "group"))
                '("b" "a" "c"))
  (check-equal? (~> ops-df (sort '("group" "value") #:descending '(#f #t)) (column "value"))
                '(25 10 30 7 18))
  (check-equal? (~> v64 sort series-cells) '(7 10 18 25 30))
  (check-equal? (~> v64 (sort #:descending #t) series-cells) '(30 25 18 10 7))

  (define-syntax-parse-rule (check-blame rx:expr call:expr)
    (check-exn (lambda (e) (and (exn:fail:contract:blame? e) (regexp-match? rx (exn-message e))))
               (lambda () call)))
  (define lengths-rx "the length of #:nulls-last \\(1\\) does not match the number of sort keys \\(2\\)")
  (check-blame #rx"^sort: contract violation.*expected: sortable/c" (contracted:sort 42))
  (check-blame #rx"^sort: contract violation.*racket/base sort needs a less-than\\? procedure"
               (contracted:sort '(3 1 2)))
  (check-blame #rx"^sort: contract violation.*expected: boolean\\?"
               (contracted:sort '(3 1 2) < #:descending 1))
  (check-blame #rx"^sort: contract violation.*expected: polars-only/c"
               (contracted:sort '(3 1 2) < #:nulls-last #t))
  (check-blame #rx"^sort: contract violation.*expected: frame-only/c"
               (contracted:sort '(3 1 2) < #:maintain-order #t))
  (check-blame #rx"^sort: contract violation.*procedure-arity-includes/c 2"
               (contracted:sort '(3 1 2) "x"))
  (for ([frame (list ops-df (lazy ops-df))])
    (check-blame #rx"^sort: contract violation.*sorting a dataframe or lazyframe needs sort keys"
                 (contracted:sort frame)))
  (for ([by (list '() 'group '("group" 1))])
    (check-blame #rx"^sort: contract violation.*expected: sort-keys/c" (contracted:sort ops-df by)))
  (check-blame (pregexp (string-append "^sort: contract violation.*" lengths-rx))
               (contracted:sort ops-df '("group" "value") #:nulls-last '(#t)))
  (check-blame #rx"^sort: contract violation.*#:descending \\(2\\) does not match the number of sort keys \\(1\\)"
               (contracted:sort ops-df "value" #:descending '(#t #f)))
  (check-blame #rx"^sort: contract violation.*\\(1\\) does not match the number of sort keys \\(2\\)"
               (contracted:sort (lazy ops-df) '("group" "value") #:descending '(#t)))
  (check-blame #rx"^sort: contract violation.*expected: sort-flags/c"
               (contracted:sort ops-df "value" #:nulls-last 1))
  (check-blame #rx"^sort: contract violation.*expected: boolean\\?"
               (contracted:sort ops-df "value" #:maintain-order 'yes))
  (check-blame #rx"^sort: contract violation.*expected: list-only/c"
               (contracted:sort ops-df "value" #:key car))
  (check-blame #rx"^sort: contract violation.*expected: list-only/c" (contracted:sort v64 #:key car))
  (check-blame #rx"^sort: contract violation.*expected: frame-or-list-only/c"
               (contracted:sort v64 "value"))
  (check-blame #rx"^sort: contract violation.*expected: frame-or-list-only/c"
               (contracted:sort (col "value") "x"))
  (check-blame #rx"^sort: contract violation.*expected: frame-only/c"
               (contracted:sort v64 #:maintain-order #t))
  (check-blame #rx"^sort: contract violation.*expected: frame-only/c"
               (contracted:sort "value" #:maintain-order #t))
  (check-blame #rx"^sort: contract violation.*expected: boolean\\?"
               (contracted:sort v64 #:nulls-last '(#t)))
  (check-blame #rx"^sort: contract violation.*expected: boolean\\?"
               (contracted:sort (col "value") #:descending '(#t)))
  (check-blame #rx"^sort-by: contract violation.*col-expr/c" (contracted:sort-by 5 #:by "x"))
  (check-blame #rx"^sort-by: contract violation.*sort-by-keys/c" (contracted:sort-by "x" #:by '()))
  (check-blame (pregexp (string-append "^sort-by: contract violation.*" lengths-rx))
               (contracted:sort-by "x" #:by '("a" "b") #:nulls-last '(#t)))
  (check-blame #rx"^sort-by: contract violation.*sort-flags/c"
               (contracted:sort-by "x" #:by "a" #:descending 'yes))
  (check-blame #rx"^sort-by: contract violation.*boolean\\?"
               (contracted:sort-by "x" #:by "a" #:maintain-order 1))

  (let-values ([(required accepted) (procedure-keywords contracted:sort)])
    (check-equal? required '())
    (check-equal? accepted '(#:cache-keys? #:descending #:key #:maintain-order #:nulls-last)))
  (let-values ([(required accepted) (procedure-keywords contracted:sort-by)])
    (check-equal? required '(#:by))
    (check-equal? accepted '(#:by #:descending #:maintain-order #:nulls-last)))
  (check-equal? (contracted:sort '((3 . a) (1 . b) (3 . c)) < #:key car) '((1 . b) (3 . a) (3 . c)))
  (check-equal? (contracted:sort '((3 . a) (1 . b) (3 . c)) < #:key car #:cache-keys? #t)
                '((1 . b) (3 . a) (3 . c)))
  (check-equal? (contracted:sort '() <) '())
  (check-equal? (contracted:sort '(3 1 2) <) '(1 2 3))

  (check-exn (lambda (e) (and (not (exn:fail:contract:blame? e))
                              (regexp-match? #rx"^sort: not found: [^\n]*\"nope\"[^\n]*$"
                                             (exn-message e))))
             (lambda () (contracted:sort ops-df "nope")))
  (define lazy-missing (contracted:sort (lazy ops-df) "nope"))
  (check-pred lazyframe? lazy-missing)
  (check-exn #rx"^collect: not found: unable to find column \"nope\"[^\n]*$"
             (lambda () (collect lazy-missing)))
  (check-exn #rx"^select: not found: unable to find column \"nope\"[^\n]*$"
             (lambda () (select ops-df (sort (col "nope")))))

  (define dtypes '(int64 int32 float64 string boolean datetime))
  (for* ([dtype (in-list dtypes)] [shape (in-list '((0 7) (1/4 1) (3/4 23) (1 5)))])
    (match-define (list density n) shape)
    (define d (random-sort-frame (vector->pseudo-random-generator (vector 82 95 88 1 2 3))
                                 (list dtype) n density))
    (sort-law-case d (list dtype) #t)
    (sort-law-case (select d "k0") (list dtype) #f)
    (sort-column-laws d (list dtype))
    (sort-by-laws d 1))
  (define rng (vector->pseudo-random-generator (vector 4 8 15 16 23 42)))
  (for* ([k '(2 3)] [i (in-range 10)])
    (define ks (for/list ([_ (in-range k)]) (list-ref dtypes (random (length dtypes) rng))))
    (define n (if (zero? i) 0 (list-ref '(0 1 2 5 17 40) (random 6 rng))))
    (define d (random-sort-frame rng ks n (list-ref '(0 1/4 3/4 1) (random 4 rng))))
    (sort-law-case d ks #t)
    (sort-column-laws d ks)
    (sort-by-laws d k))
  (for ([n (in-list nul-names)])
    (define keyed (dataframe [a '(3 4)] ['(2 1) #:name n]))
    (check-equal? (~> keyed (sort n) (ref "a") series->list) '(4 3))
    (check-equal? (~> keyed lazy (sort n) collect (ref "a") series->list) '(4 3)))

  (let ()
    (define frame
      (dataframe [g '("x" "x" "y" "y" "y")]
                 [a (list 3 1 polars-null 3 2)]
                 [b '(1 2 3 4 5)]))
    (define ranked (ref frame "a"))

    (test-case "arg-sort gives row numbers"
      (check-equal? (series->list (arg-sort ranked)) '(2 1 4 0 3))
      (check-equal? (series->list (arg-sort ranked #:descending #t #:nulls-last #t)) '(0 3 4 1 2))
      (check-equal? (dtype (arg-sort ranked)) 'uint32)
      (check-equal? (series->list (ref (select frame (gather "b" (arg-sort "a"))) "b")) '(3 2 5 1 4))))

  (test-case "the reference's arg-sort examples"
    (define scores
      (dataframe [name '("ann" "bob" "cy" "dee")] [score (list 3 polars-null 1 3)]))
    (check-equal? (column (select scores (arg-sort "score" #:nulls-last #t)) "score") '(2 0 3 1))
    (check-equal? (column (select scores
                                  (gather "name" (arg-sort "score" #:descending #t #:nulls-last #t)))
                          "name")
                  '("ann" "dee" "cy" "bob"))
    (check-equal? (series->list (arg-sort (series '("b" "a" "c")))) '(1 0 2))
    (check-exn #rx"^arg-sort: contract violation" (lambda () (arg-sort scores))))

  (test-case "a frame sorts by expressions, names and selectors, eagerly and lazily"
    (define frame
      (dataframe [s '("b" "a" "b")] [x '(1 -3 2)] [y (list 2.0 1.0 polars-null)]))
    (define-syntax-parse-rule (check-order expected:expr by:expr option ...)
      (let ([keys by])
        (check-equal? (~> frame (sort keys option ...) (column "x")) expected)
        (check-equal? (~> frame lazy (sort keys option ...) collect (column "x")) expected)))
    (check-order '(2 1 -3) (p* (col "x") -1))
    (check-order '(-3 2 1) (p-abs (col "x")) #:descending #t)
    (check-order '(-3 2 1) (list "s" (p* (col "x") -1)))
    (check-order '(-3 2 1) (list "s" (col "x")) #:descending '(#f #t))
    (check-order '(-3 1 2) (cs:numeric))
    (check-order '(2 1 -3) (cs:numeric) #:descending '(#t))
    (check-order '(1 -3 2) (col "y") #:descending #t #:nulls-last #t)
    (check-order '(-3 2 1) (list (p* (col "x") 0) "s" (p* (col "x") -1)) #:maintain-order #t)
    (check-order '(1 -3 2) (p* (col "x") 0) #:maintain-order #t)
    (check-order '(-3 1 2) "^[xy]$")
    (check-equal? (column-names (sort frame (p* (col "x") -1))) '("s" "x" "y"))
    (define-syntax-parse-rule (check-refused rx:expr by:expr)
      (let ([keys by])
        (check-exn rx (lambda () (sort frame keys)))
        (check-exn rx (lambda () (collect (sort (lazy frame) keys))))))
    (check-refused #rx"^(sort|collect): .*unable to find column \"zz\"" (col "zz"))
    (check-refused #rx"^(sort|collect): .*must have same length as DataFrame" (sum "x"))
    (check-exn #rx"^sort: contract violation.*#:descending \\(2\\).*number of sort keys \\(1\\)"
               (lambda () (contracted:sort frame (cs:numeric) #:descending '(#t #f)))))

  (test-case "the reference's sorts by an expression"
    (define flights
      (dataframe [carrier '("UA" "AA" "UA" "AA" "B6")]
                 ["delay" (list 12 polars-null 340 -3 polars-null)]))
    (define (rows d) (vector->list (frame-rows d)))
    (check-equal? (rows (sort flights (p* (col "delay") -1) #:nulls-last #t #:maintain-order #t))
                  (list (vector "UA" 340) (vector "UA" 12) (vector "AA" -3)
                        (vector "AA" polars-null) (vector "B6" polars-null)))
    (check-equal? (rows (sort flights (list "carrier" (p-abs (col "delay")))
                              #:descending '(#f #t) #:nulls-last #t))
                  (list (vector "AA" -3) (vector "AA" polars-null) (vector "B6" polars-null)
                        (vector "UA" 340) (vector "UA" 12)))
    (check-exn #rx"^sort: .*must have same length as DataFrame"
               (lambda () (sort flights (sum "delay"))))))

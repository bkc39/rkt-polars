#lang racket/base

(module+ test
  (require (only-in gregor date<?)
           rackunit
           racket/match
           (only-in racket/list
                    append-map check-duplicates drop filter-map filter-not range remove-duplicates
                    take)
           (only-in racket/set list->seteq)
           (only-in racket/string string-join)
           (only-in racket/vector vector-sort)
           (only-in polars
                    = alias arr->list col dataframe dataframe? expr->string filter height join
                    list->array mod otherwise
                    polars-null? ref
                    select series->list slice then vstack with-columns [when p-when])
           (only-in polars/tests/generic/frame-table columns-of recorded-columns refusal-checker)
           (only-in polars/tests/generic/arr-namespace-table
                    arr-functions cases fixtures recorded run wrong-dtype-text)
           (only-in polars/tests/generic/nested-gen generated-cases leaf-pool)
           (only-in (submod polars/tests/generic/test-fixtures test) call-each-in-child)
           (only-in polars/tests/test-helpers contains-all? contract-violation-of message-of))

  (define N (run 'N))

  (define flags '(#t #f))

  (define frame-names
    (filter-map (match-lambda [(cons name _) (and (dataframe? (run name)) name)]) fixtures))

  (define check-refused (refusal-checker run))

  (define (lazily form)
    (define (lazy-frames form)
      (match form
        [(? symbol? name) #:when (memq name frame-names) `(lazy ,name)]
        [(list parts ...) (map lazy-frames parts)]
        [_ form]))
    `(collect ,(lazy-frames form)))

  (test-case "the table and Python's record name the same cases, once each"
    (check-false (check-duplicates (map car cases)))
    (check-equal? (list->seteq (map car cases)) (list->seteq (hash-keys recorded))))

  (for ([row (in-list cases)])
    (match-define (list name (and form (list verb _ ...)) carried ...) row)
    (define python (recorded-columns recorded name))
    (test-case (format "~a gives Python's columns, or raises as it does, lazily too" name)
      (match carried
        ['()
         (check-equal? (columns-of (run form)) python)
         (check-equal? (columns-of (run (lazily form))) python)]
        [(list text)
         (check-false python)
         (check-refused form verb text)
         (check-refused (lazily form) 'collect text)])))

  (define fixed-cases
    `([(select dates (arr-eval "v" (element))) ,(columns-of (run 'dates))]
      [(select full (arr-eval "v" (cast (element) 'date)))
       ,(columns-of (run '(select full (cast "v" '(array date 3)))))]
      [(select masked (arr-max "v")) (("v" int64 (2 ,N)))]
      [(select masked (arr-min "v")) (("v" int64 (1 ,N)))]
      [(select masked (arr-get "v" 1)) (("v" int64 (2 ,N)))]
      [(select masked (arr-first "v")) (("v" int64 (1 ,N)))]
      [(select masked (arr-last "v")) (("v" int64 (2 ,N)))]
      [(select dated (arr-head "v" 1 #:as-array #t))
       (("v" (array date 1) (,(vector (run '(date 2024 1 2))))))]
      [(select enumed (arr-head "v" 1 #:as-array #t)) (("v" (array (enum c a b) 1) (#(a))))]
      [(select nulls (arr-contains "v" polars-null)) (("v" boolean (#t ,N)))]
      [(select nulls (arr-contains "v" polars-null #:nulls-equal #f)) (("v" boolean (,N ,N)))]
      [(select null-lists (list-contains "v" polars-null)) (("v" boolean (#t ,N)))]
      [(select null-lists (list-contains "v" polars-null #:nulls-equal #f))
       (("v" boolean (,N ,N)))]
      [(select stacked (arr-head "v" "n")) (("v" (list int64) ((1) (4 5) ,N)))]
      [(select stacked (arr-tail "v" "n")) (("v" (list int64) ((3) (5 6) ,N)))]
      [(select stacked (arr-slice "v" "n" 1)) (("v" (list int64) ((2) (6) ,N)))]
      [(select tags (arr-min "t")) (("t" string ("a" "c" ,N ,N)))]
      [(select tags (arr-max "t")) (("t" string ("b" "c" ,N ,N)))]
      [(select dates (arr-min "v"))
       (("v" date (,(run '(date 2023 1 2)) ,(run '(date 2020 1 1)) ,N)))]
      [(select dates (arr-max "v"))
       (("v" date (,(run '(date 2024 3 1)) ,(run '(date 2020 1 1)) ,N)))]
      [(select bools (arr-min "b")) (("b" boolean (#f #f ,N #t ,N)))]
      [(select bools (arr-max "b")) (("b" boolean (#t #f ,N #t ,N)))]
      [(select cats (arr-min "v")) (("v" categorical (heron auk)))]
      [(select cats (arr-max "v")) (("v" categorical (tern tern)))]
      [(select enums (arr-min "v")) (("v" (enum c a b) (c b ,N)))]
      [(select enums (arr-max "v")) (("v" (enum c a b) (a b ,N)))]
      [(select width0 (arr-sum "v")) (("v" int64 (0 0)))]
      [(select width0 (arr-min "v")) (("v" int64 (,N ,N)))]
      [(select width0 (arr-max "v")) (("v" int64 (,N ,N)))]
      [(select width0-null (arr-sum "v")) (("v" int64 (0 ,N)))]
      [(select width0-null (arr-max "v")) (("v" int64 (,N ,N)))]
      [(select main (arr-head "v" 1 #:as-array #t))
       (("v" (array int64 1) (#(3) #(2) ,N #(,N))))]
      [(select main (arr-tail "v" 1 #:as-array #t))
       (("v" (array int64 1) (#(,N) #(5) ,N #(,N))))]
      [(select main (arr-slice "v" 1 2 #:as-array #t))
       (("v" (array int64 2) (#(1 ,N) #(2 5) ,N #(,N ,N))))]
      [(select all-null (arr-head "v" 1 #:as-array #t)) (("v" (array int64 1) (,N ,N)))]
      [(select deep (arr-contains "l" (cast (concat-list 1) '(list i64))))
       (("l" boolean (#t #f ,N)))]
      [(select deep (arr-contains "s" (cast (as-struct (alias (lit 1) "a")) '(struct [a i64]))))
       (("s" boolean (#t #f ,N)))]
      [(select main (arr-get "v" (- (expt 2 63)) #:null-on-oob #t)) (("v" int64 (,N ,N ,N ,N)))]
      [(select main (arr-get "v" "n")) (("v" int64 (,N 2 ,N ,N)))]
      [(select null-index (arr-get "v" "i")) (("v" int64 (,N 10)))]
      [(select past-i64 (arr-get "v" "i" #:null-on-oob #t)) (("v" int64 (,N)))]
      [(select deep (arr-contains "l" (cast (lit polars-null) '(list i64)) #:nulls-equal #f))
       (("l" boolean (,N ,N ,N)))]
      [(select width0-nested (arr-reverse "v")) (("v" (array (array int64 2) 0) (#() #())))]
      [(select width0-nested (arr-unique "v")) (("v" (list (array int64 2)) (() ())))]
      [(select stacked (gather "v" '())) (("v" (array int64 3) ()))]
      [(select tags (reverse (col "t")))
       (("t" (array string 2) (#(,N ,N) ,N #("c" ,N) #("b" "a"))))]
      [(select bools (reverse (col "b")))
       (("b" (array boolean 2) (#(,N ,N) #(,N #t) ,N #(#f #f) #(#t #f))))]
      [(select deep (reverse (col "l")))
       (("l" (array (list int64) 2) (,N #(() ,N) #((1) (2 3)))))]
      [(select width0 (reverse (col "v"))) (("v" (array int64 0) (#() #())))]))

  (for ([row (in-list fixed-cases)])
    (match-define (list form expected) row)
    (test-case (format "~s gives the right rows, lazily too" form)
      (check-equal? (columns-of (run form)) expected)
      (check-equal? (columns-of (run (lazily form))) expected)))

  (test-case "arr-get of an index past 2^63-1 is out of bounds, lazily too"
    (define form '(select past-i64 (arr-get "v" "i")))
    (check-exn #rx"out of bounds" (lambda () (run form)))
    (check-exn #rx"out of bounds" (lambda () (run (lazily form)))))

  (define (width0 leaf)
    `(dataframe [v (list (vector) (vector)) #:dtype '(array ,leaf 0)]))

  (for ([row (in-list `([date (element) date]
                        [categorical (element) categorical]
                        [i32 (cast (element) 'date) date]))])
    (match-define (list leaf evaluation result) row)
    (test-case (format "an elementwise arr-eval of a width-0 ~a array gives a width-0 ~a one"
                       leaf result)
      (define df (width0 leaf))
      (for ([form (in-list `((select ,df (arr-eval "v" ,evaluation))
                             (collect (select (lazy ,df) (arr-eval "v" ,evaluation)))))])
        (check-equal? (columns-of (run form)) (columns-of (run (width0 result)))
                      (format "~s" form)))))

  (define integers '(int8 int32 int64))
  (define leaves (append integers '(boolean string date)))

  (define array-columns
    (for/list ([generated (in-list (generated-cases 150 #:seed 413 #:leaves leaves
                                                    #:kinds '(array)))]
               #:when (match generated [(list _ (list 'array (? symbol?) _) _) #t] [_ #f]))
      (match-define (list _ (list 'array leaf width) cells) generated)
      (list leaf width cells)))

  (test-case "the generated columns cover every leaf, and widths 0 to 3"
    (check-equal? (list->seteq (map car array-columns)) (list->seteq leaves))
    (check-equal? (list->seteq (map cadr array-columns)) (list->seteq '(0 1 2 3))))

  (define (array-frame leaf width cells)
    (dataframe ["v" cells #:dtype (list 'array leaf width)]
               ["i" (range (length cells)) #:dtype 'i64]))

  (define (copies-of leaf width cells)
    (define df (array-frame leaf width cells))
    (define height (length cells))
    (define twice (append cells cells))
    (define odd-cells (for/list ([cell (in-list cells)] [i (in-naturals)] #:when (odd? i)) cell))
    (define odd-rows (= (mod (col "i") 2) 1))
    (define even-rows (= (mod (col "i") 2) 0))
    (list (list df cells)
          (list (vstack df df) twice)
          (list (slice (vstack df df) 1 height) (take (drop twice (min 1 height)) height))
          (list (filter df odd-rows) odd-cells)
          (list (join (dataframe ["i" (range (+ height 2)) #:dtype 'i64]) df
                      #:on '("i") #:how 'left)
                (append cells (list N N)))
          (list (with-columns df (alias (otherwise (then (p-when even-rows) (col "v")) N) "v"))
                (for/list ([cell (in-list cells)] [i (in-naturals)]) (if (even? i) cell N)))))

  (define copies
    (append-map (match-lambda
                  [(list leaf width cells)
                   (for/list ([copy (in-list (copies-of leaf width cells))])
                     (list* leaf width copy))])
                array-columns))

  (define (values-of df e)
    (series->list (ref (select df e) "v")))

  (define (present cell)
    (filter-not polars-null? cell))

  (define ((of-present f) cell)
    (match (present cell)
      ['() N]
      [xs (f xs)]))

  (define (before? a b)
    (match a
      [(? number?) (< a b)]
      [(? string?) (string<? a b)]
      [(? boolean?) (and (not a) b)]
      [_ (date<? a b)]))

  (define ((sorted descending nulls-last) cell)
    (define ascending (sort (present cell) before?))
    (define values (if descending (reverse ascending) ascending))
    (define nulls (filter polars-null? cell))
    (if nulls-last (append values nulls) (append nulls values)))

  (define ((wrapped-sum bits) cell)
    (define total (modulo (apply + (present cell)) (expt 2 bits)))
    (if (< total (expt 2 (sub1 bits))) total (- total (expt 2 bits))))

  (define (rounded-mean xs)
    (exact->inexact (/ (apply + xs) (length xs))))

  (define ((at index) cell)
    (define i (if (negative? index) (+ (length cell) index) index))
    (match (and (< -1 i (length cell)) (drop cell i))
      [(cons x _) x]
      [#f N]))

  (define ((window offset count) cell)
    (define height (length cell))
    (define (clamp i) (max 0 (min i height)))
    (define start (if (negative? offset) (+ height offset) offset))
    (define from (clamp start))
    (define to (if count (clamp (+ start count)) height))
    (take (drop cell from) (max 0 (- to from))))

  (define ((some ignore-nulls) cell)
    (cond
      [(member #t cell) #t]
      [(and (not ignore-nulls) (member N cell)) N]
      [else #f]))

  (define ((every ignore-nulls) cell)
    (cond
      [(member #f cell) #f]
      [(and (not ignore-nulls) (member N cell)) N]
      [else #t]))

  (define ((joined ignore-nulls) cell)
    (if (and (not ignore-nulls) (member N cell)) N (string-join (present cell) "-")))

  (define ((as-vector f) cell)
    (list->vector (f cell)))

  (define (nonempty width)
    (positive? width))
  (define (any-width width)
    #t)

  (define counterparts
    (append
     (list (list '(arr-len "v") length leaves any-width)
           (list '(arr-n-unique "v") (compose1 length remove-duplicates) leaves any-width)
           (list '(arr-sum "v") (wrapped-sum 64) '(int8 int64) nonempty)
           (list '(arr-sum "v") (wrapped-sum 32) '(int32) nonempty)
           (list '(arr-mean "v") (of-present rounded-mean) '(int8 int32) any-width)
           (list '(arr-min "v") (of-present (lambda (xs) (apply min xs))) integers nonempty)
           (list '(arr-max "v") (of-present (lambda (xs) (apply max xs))) integers nonempty)
           (list '(arr-first "v") (at 0) leaves any-width)
           (list '(arr-last "v") (at -1) leaves any-width)
           (list '(arr-head "v") (window 0 5) leaves any-width)
           (list '(arr-tail "v") (window -5 5) leaves any-width)
           (list '(arr-reverse "v") (as-vector reverse) leaves any-width)
           (list '(arr-unique "v" #:maintain-order #t) remove-duplicates leaves any-width)
           (list '(arr->list "v") values leaves any-width))
     (for*/list ([descending (in-list flags)] [nulls-last (in-list flags)])
       (list `(arr-sort "v" #:descending ,descending #:nulls-last ,nulls-last)
             (as-vector (sorted descending nulls-last))
             leaves
             any-width))
     (append-map
      (lambda (ignore-nulls)
        (list (list `(arr-any "v" #:ignore-nulls ,ignore-nulls) (some ignore-nulls) '(boolean)
                    any-width)
              (list `(arr-all "v" #:ignore-nulls ,ignore-nulls) (every ignore-nulls) '(boolean)
                    any-width)
              (list `(arr-join "v" "-" #:ignore-nulls ,ignore-nulls) (joined ignore-nulls)
                    '(string) any-width)))
      flags)
     (for/list ([i (in-range -4 4)])
       (list `(arr-get "v" ,i #:null-on-oob #t) (at i) leaves any-width))
     (for*/list ([offset (in-range -4 5)] [count (in-list '(#f 0 1 2))])
       (list `(arr-slice "v" ,offset ,count) (window offset count) leaves any-width))
     (for*/list ([leaf (in-list leaves)]
                 [item (in-list (cons N (vector->list (leaf-pool leaf))))])
       (list `(arr-contains "v" ',item) (lambda (cell) (and (member item cell) #t))
             (list leaf) any-width))))

  (for ([row (in-list counterparts)])
    (match-define (list form counterpart defined width-ok?) row)
    (test-case (format "~s is its Racket counterpart on each array and each copy" form)
      (define e (run form))
      (for ([copy (in-list copies)])
        (match-define (list leaf width df cells) copy)
        (when (and (memq leaf defined) (width-ok? width))
          (check-equal? (values-of df e)
                        (for/list ([cell (in-list cells)])
                          (if (polars-null? cell) N (counterpart (vector->list cell))))
                        (format "~s ~s" leaf cells))))))

  (define (rows-alone df e)
    (for*/list ([i (in-range (height df))]
                [v (in-list (values-of (slice df i 1) e))])
      v))

  (test-case "a column argument gives each row what it gives the row alone"
    (define df
      (run '(dataframe [v (list (vector 3 1 N) (vector 2 2 5) N (vector 4 N 6) (vector 7 8 9))
                          #:dtype '(array i64 3)]
                       [t (list (vector "a" "b") (vector "c" N) N (vector "d" "e") (vector "f" "g"))
                          #:dtype '(array str 2)]
                       [i (list 0 N -1 4 1)]
                       [n (list N 2 1 0 3)]
                       [k (list 3 N 1 4 8)]
                       [sep (list "-" "+" N N "/")])))
    (for ([form (in-list '((arr-get "v" "i" #:null-on-oob #t) (arr-head "v" "n")
                           (arr-tail "v" "n") (arr-slice "v" "i" "n") (arr-slice "v" 1 "n")
                           (arr-slice "v" "i") (arr-contains "v" (col "k"))
                           (alias (arr-join "t" (col "sep")) "v")))])
      (define e (run form))
      (check-equal? (values-of df e) (rows-alone df e) (format "~s" form))))

  (define (columns-under df form)
    (with-handlers ([exn:fail? exn-message]) (columns-of (select df (run form)))))

  (define (twin f)
    (list (list (string->symbol (format "arr-~a" f)) "v")
          `(,(string->symbol (format "list-~a" f)) (arr->list "v"))))

  (define twins
    (append
     (for/list ([f (in-list '(len n-unique first last head tail))])
       (list (twin f) leaves any-width))
     (list (list (twin 'mean) (remq 'date leaves) any-width))
     (for/list ([f (in-list '(any all))])
       (list (twin f) '(boolean) any-width))
     (for/list ([f (in-list '(sum min max))])
       (list (twin f) integers nonempty))
     (list (list '[(arr-unique "v" #:maintain-order #t)
                   (list-unique (arr->list "v") #:maintain-order #t)]
                 leaves any-width)
           (list '[(arr-get "v" 1 #:null-on-oob #t) (list-get (arr->list "v") 1 #:null-on-oob #t)]
                 leaves any-width)
           (list '[(arr-slice "v" -2 1) (list-slice (arr->list "v") -2 1)] leaves any-width)
           (list '[(arr-contains "v" polars-null) (list-contains (arr->list "v") polars-null)]
                 leaves any-width)
           (list '[(arr-join "v" "-") (list-join (arr->list "v") "-")] '(string) any-width))
     (for/list ([f (in-list '(sort reverse))])
       (list `[(,(string->symbol (format "arr-~a" f)) "v")
               (list->array (,(string->symbol (format "list-~a" f)) (arr->list "v")) w)]
             leaves any-width))
     (list (list '[(arr-eval "v" (* (element) 2))
                   (list->array (list-eval (arr->list "v") (* (element) 2)) w)]
                 integers any-width))))

  (test-case "each arr- function is its list- twin over arr->list, and width-keeping ones come back"
    (for* ([copy (in-list copies)] [row (in-list twins)])
      (match-define (list leaf width df _) copy)
      (match-define (list (list form other) defined width-ok?) row)
      (when (and (memq leaf defined) (width-ok? width))
        (define (with-width f) `(let ([w ,width]) ,f))
        (check-equal? (columns-under df (with-width form)) (columns-under df (with-width other))
                      (format "~s ~a ~a" form leaf width)))))

  (test-case "head and tail are slices, and #:as-array gives the known width"
    (for ([copy (in-list copies)])
      (match-define (list leaf width df cells) copy)
      (for ([n (in-range 5)])
        (check-equal? (columns-under df `(arr-head "v" ,n))
                      (columns-under df `(arr-slice "v" 0 ,n)))
        (when (positive? n)
          (check-equal? (columns-under df `(arr-tail "v" ,n))
                        (columns-under df `(arr-slice "v" (- ,n) ,n))))
        (unless (memq N cells)
          (for ([row (in-list `([(arr-head "v" ,n) 0] [(arr-tail "v" ,n) 0]
                                [(arr-slice "v" 1 ,n) 1]))])
            (match-define (list form skipped) row)
            (define as-array (append form '(#:as-array #t)))
            (match (columns-under df as-array)
              [(list (list _ dtype _))
               (check-equal? dtype (list 'array leaf (min n (max 0 (- width skipped))))
                             (format "~s ~a ~a" form leaf width))]
              [other (fail (format "~s ~a: ~s" form leaf other))])
            (check-equal? (columns-under df `(arr->list ,as-array)) (columns-under df form)))))))

  (define same-everywhere
    `([(arr-first (arr-reverse "v")) (arr-last "v") ,leaves]
      [(arr-reverse (arr-reverse "v")) "v" ,leaves]
      [(arr-eval "v" (element)) "v" ,leaves]
      [(arr-n-unique "v") (list-len (arr-unique "v")) ,leaves]
      [(arr-contains "v" polars-null)
       (> (arr-len "v") (list-len (list-drop-nulls (arr->list "v"))))
       ,leaves]
      [(list->array (arr->list "v") w) "v" ,leaves]))

  (for ([row (in-list same-everywhere)])
    (match-define (list form other defined) row)
    (test-case (format "~s equals ~s on every copy" form other)
      (for ([copy (in-list copies)])
        (match-define (list leaf width df _) copy)
        (when (memq leaf defined)
          (define (with-width f) (run `(let ([w ,width]) ,f)))
          (check-equal? (columns-of (select df (with-width form)))
                        (columns-of (select df (with-width other)))
                        (format "~a ~a" leaf width))))))

  (test-case "arr-any is the negation of arr-all on the negated elements"
    (for* ([ignore-nulls (in-list flags)]
           [copy (in-list copies)])
      (match-define (list leaf _ df _) copy)
      (when (eq? leaf 'boolean)
        (check-equal?
         (columns-of (select df (run `(arr-any "v" #:ignore-nulls ,ignore-nulls))))
         (columns-of (select df (run `(not (arr-all (arr-eval "v" (not (element)))
                                                    #:ignore-nulls ,ignore-nulls)))))))))

  (test-case "list->array round-trips and checks every row's width"
    (define listed (run '(dataframe [l (list '(1 2) N '(3 4))])))
    (define stacked (vstack listed listed))
    (for ([df (in-list (list listed stacked (slice stacked 1 4)))])
      (check-equal? (columns-of (select df (arr->list (list->array "l" 2))))
                    (columns-of (select df "l"))))
    (check-refused '(select short (list->array "l" 3)) 'select
                   "not all elements have the specified width 3"))

  (test-case "a cast from a masked Array of List to a List of List keeps its rows"
    (define masked-lists
      '(select (dataframe [v (list (vector '(1) '(2)) (vector '(3) '(4)) (vector '(5) polars-null))
                             #:dtype '(array (list i64) 2)]
                          [m '(#t #f #t)])
               (alias (otherwise (then (when (col "m")) (col "v")) polars-null) "v")))
    (define expected `(("v" (list (list int64)) (((1) (2)) ,N ((5) ,N)))))
    (check-equal? (columns-of (run `(select ,masked-lists (cast "v" '(list (list i64))))))
                  expected)
    (check-equal? (columns-of (run `(select ,masked-lists (arr->list "v")))) expected))

  (define (check-contract-refusal form expected)
    (match-define (list verb _ ...) form)
    (check-exn (lambda (e)
                 (and ((contract-violation-of verb) e)
                      (contains-all? (exn-message e) (list expected "blaming: top-level"))))
               (lambda () (run form))
               (format "~s" form)))

  (for ([row (in-list arr-functions)])
    (match-define (list _ (list verb _ arguments ...)) row)
    (test-case (format "~a refuses a receiver that is not a column" verb)
      (for ([receiver (in-list '(5 'v main '(1 2)))])
        (check-contract-refusal `(,verb ,receiver ,@arguments) "col-expr/c"))))

  (test-case "a misused argument is the caller's contract violation"
    (for ([row (in-list
                '([(arr-get "v" 1.5) "expected: arr-index/c"]
                  [(arr-get "v" (expt 2 63)) "expected: arr-index/c"]
                  [(arr-get "v" polars-null) "expected: arr-index/c"]
                  [(arr-get "v" 0 #:null-on-oob 1) "expected: boolean?"]
                  [(arr-head "v" -1) "expected: arr-length/c"]
                  [(arr-head "v" polars-null) "expected: arr-length/c"]
                  [(arr-tail "v" 1.0) "expected: arr-length/c"]
                  [(arr-slice "v" 0 -1) "arr-length/c"]
                  [(arr-slice "v" 1.5) "expected: arr-index/c"]
                  [(arr-head "v" 2 #:as-array 1) "expected: boolean?"]
                  [(arr-head "v" "n" #:as-array #t)
                   "#:as-array needs a literal offset and length"]
                  [(arr-tail "v" (col "n") #:as-array #t)
                   "#:as-array needs a literal offset and length"]
                  [(arr-slice "v" (col "i") #:as-array #t)
                   "#:as-array needs a literal offset and length"]
                  [(arr-slice "v" 0 "n" #:as-array #t)
                   "#:as-array needs a literal offset and length"]
                  [(arr-contains "v" '(1)) "expected: arr-item/c"]
                  [(arr-contains "v" 3 #:nulls-equal 1) "expected: boolean?"]
                  [(arr-any "v" #:ignore-nulls 1) "expected: boolean?"]
                  [(arr-sort "v" #:descending 1) "expected: boolean?"]
                  [(arr-unique "v" #:maintain-order 1) "expected: boolean?"]
                  [(arr-join "v" 1) "expected: separator/c"]
                  [(arr-join "v" polars-null) "expected: separator/c"]
                  [(arr-eval "v" "x") "expected: Expr-ptr?"]
                  [(arr-eval "v" (element) #:as-list 1) "expected: boolean?"]
                  [(list->array "l" -1) "expected: size/c"]
                  [(list->array "l" 2.0) "expected: size/c"]
                  [(list->array 5 2) "expected: (or/c series? col-expr/c)"]))])
      (apply check-contract-refusal row)))

  (test-case "a flat column, a List column or a missing one raises under the verb that ran the plan"
    (for* ([row (in-list arr-functions)]
           [frame (in-list '(flat lists))])
      (match-define (list _ form) row)
      (define text (wrong-dtype-text frame))
      (check-refused `(with-columns ,frame ,form) 'with-columns text)
      (check-refused `(filter ,frame (is-null ,form)) 'filter text))
    (for ([row (in-list arr-functions)])
      (match-define (list _ (list verb _ arguments ...)) row)
      (check-refused `(select main (,verb "zz" ,@arguments)) 'select
                     "unable to find column \"zz\""))
    (check-refused '(select main (arr-eval "v" (+ (element) (sum "k")))) 'select
                   "named columns are not allowed in `eval` functions"))

  (test-case "no function changes its frame or its arguments"
    (define (snapshot)
      (for/list ([name (in-list frame-names)]) (columns-of (run name))))
    (define before (snapshot))
    (for ([row (in-list cases)])
      (match-define (list _ form _ ...) row)
      (message-of (lambda () (run form))))
    (check-equal? (snapshot) before)
    (define arguments (run '(list (col "v") (col "i") (col "n") (lit "-") (* (element) 2))))
    (define printed (map expr->string arguments))
    (define build
      (run '(lambda (v i n separator evaluation)
              (list (arr-len v) (arr-get v i) (arr-first v) (arr-head v n) (arr-tail v n)
                    (arr-slice v i n) (arr-contains v i) (arr-any v) (arr-sort v)
                    (arr-unique v) (arr-join v separator) (arr-eval v evaluation) (arr->list v)
                    (list->array v 2)))))
    (check-equal? (length (apply build arguments)) 14)
    (check-equal? (map expr->string arguments) printed))

  (test-case "list->array clashes with math/array's, which except-in resolves"
    (define namespace (make-base-namespace))
    (define (declared-value required)
      (define name (gensym 'client))
      (parameterize ([current-namespace namespace])
        (eval `(module ,name racket/base
                 (require ,@required)
                 (provide value)
                 (define value (procedure? list->array))))
        (dynamic-require `',name 'value)))
    (check-true (declared-value '((except-in math/array list->array) polars)))
    (check-exn #rx"identifier already required.*list->array"
               (lambda () (declared-value '(math/array polars)))))

  (test-case "the functions print nothing on native stderr, a Polars panic included"
    (define-values (status runs _completed _errors)
      (call-each-in-child
       '()
       '((series->list (ref (select (dataframe [v (list (vector 2 1)) #:dtype '(array i64 2)])
                                    (arr-sort "v"))
                            "v"))
         (with-handlers ([exn:fail? (lambda (e) 'raised)])
           (select (dataframe [v (list (vector 2000000000)) #:dtype '(array i32 1)])
                   (arr-eval (cast "v" '(array date 1)) (dt-strftime (element) "%Y")))))))
    (check-equal? (list status runs) '(0 (((#(1 2)) "") (raised ""))))))

#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in racket/list check-duplicates make-list)
           (only-in racket/set list->seteq)
           (prefix-in p: (only-in polars + - * / = != mod))
           (only-in polars
                    cast col dataframe dataframe? dtype len lit polars-null ref select series
                    series->list series-name struct-field)
           (only-in polars/tests/generic/frame-table columns-of recorded-columns refusal-checker)
           (only-in polars/tests/generic/nested-operators-table
                    cases deviations fixtures recorded run)
           (only-in polars/tests/test-helpers contract-violation-of raised-by refused))

  (define N polars-null)

  (define check-refused (refusal-checker run))

  (define frame-names
    (for/list ([fixture (in-list fixtures)] #:when (dataframe? (run (car fixture))))
      (car fixture)))

  (define (lazily form)
    (match form
      [(? symbol? name) #:when (memq name frame-names) `(lazy ,name)]
      [(list parts ...) (map lazily parts)]
      [_ form]))

  (test-case "the table and Python's record name the same cases, once each"
    (check-false (check-duplicates (map car cases)))
    (check-equal? (list->seteq (map car cases)) (list->seteq (hash-keys recorded))))

  (test-case "each deviation names a case of the table"
    (check-false (check-duplicates (map car deviations)))
    (check-not-false (andmap (lambda (d) (assq (car d) cases)) deviations)))

  (for ([row (in-list cases)])
    (match-define (list name (and form (list verb _ ...)) carried ...) row)
    (define python (recorded-columns recorded name))
    (define frame-verb? (eq? verb 'select))
    (define (check-columns expected)
      (check-equal? (columns-of (run form)) expected)
      (when frame-verb?
        (check-equal? (columns-of (run `(collect ,(lazily form)))) expected)))
    (define deviation (assq name deviations))
    (test-case (format (if deviation
                           "~a keeps a recorded deviation from Python's columns"
                           "~a gives Python's columns, or raises as it does")
                       name)
      (match* (carried deviation)
        [('() (list _ reason ours))
         (with-check-info (['deviation reason])
           (check-not-equal? python ours)
           (check-columns ours))]
        [('() #f) (check-columns python)]
        [((list text) #f)
         (check-false python)
         (check-refused form verb text)
         (when frame-verb?
           (check-refused `(collect ,(lazily form)) 'collect text))])))

  (define lists (run 'lists))
  (define arrays (run 'arrays))
  (define operators (list p:+ p:- p:* p:/ p:mod))

  (define (cells s) (list (dtype s) (series->list s)))

  (define (outcome thunk)
    (with-handlers ([exn:fail? (lambda (e) `(raises ,(regexp-replace #rx"^[^:]*: " (exn-message e) "")))])
      (cells (thunk))))

  (test-case "a number broadcasts as a series of that number would"
    (for* ([s (in-list (list (ref lists "l1") (ref arrays "a1")))]
           [op (in-list operators)]
           [k (in-list '(2 -3 7))])
      (define repeated (series (make-list (len s) k)))
      (check-equal? (cells (op s k)) (cells (op s repeated))
                    (format "~a ~a ~a" (series-name s) op k))))

  (test-case "an eager operator gives the column its expression gives"
    (for* ([(frame a b) (in-parallel (list lists lists lists arrays)
                                     '("l1" "l1" "i" "a1")
                                     '("l2" "i" "l1" "a2"))]
           [op (in-list (append operators (list p:= p:!=)))])
      (check-equal? (outcome (lambda () (op (ref frame a) (ref frame b))))
                    (outcome (lambda () (ref (select frame (op (col a) (col b))) a)))
                    (format "~a ~a ~a" a op b))))

  (test-case "+ and * commute on integer leaves, and - undoes +"
    (match-define (list l1 l2 a1 a2)
      (list (ref lists "l1") (ref lists "l2") (ref arrays "a1") (ref arrays "a2")))
    (for ([op (list p:+ p:*)])
      (check-equal? (cells (op l1 l2)) (cells (op l2 l1)))
      (check-equal? (cells (op a1 a2)) (cells (op a2 a1))))
    (check-equal? (cells (p:- (p:+ l1 l2) l2)) (cells l1))
    (check-equal? (cells (p:- (p:+ a1 a2) a2)) (cells a1)))

  (test-case "/ gives float leaves for integer, boolean and null leaves"
    (for ([s (in-list (list (series (list '(1 2) N) #:dtype '(list i64))
                            (series '((1 2)) #:dtype '(list u8))
                            (series '((#t #f)))
                            (series (list (list N)) #:dtype '(list null))
                            (series (list (vector 1 2)) #:dtype '(array i32 2))
                            (series '(((1) (2))))))])
      (define float-leaves
        (let leaves ([d (dtype s)])
          (match d
            [`(list ,inner) `(list ,(leaves inner))]
            [`(array ,inner ,w) `(array ,(leaves inner) ,w)]
            [_ 'float64])))
      (check-equal? (dtype (p:/ s 2)) float-leaves (format "~a" (dtype s)))))

  (test-case "unary / is (/ 1 s) on nested numeric, boolean and null leaves"
    (for ([s (in-list (list (series (list '(1 2) N) #:dtype '(list i64))
                            (series '((#t #f)))
                            (series (list (list N) (list N N)) #:dtype '(list null))
                            (series (list (vector 2 4)) #:dtype '(array i32 2))))])
      (check-equal? (cells (p:/ s)) (cells (p:/ 1 s)) (format "~a" (dtype s)))))

  (test-case "a plain integer beside a List or Array series is checked as beside its leaves"
    (define (leaves s)
      (let flat ([vs (series->list s)])
        (match vs
          [(? list?) (apply append (map flat vs))]
          [(? vector?) (flat (vector->list vs))]
          [v (list v)])))
    (define (leaf-dtype d)
      (match d
        [(or `(list ,inner) `(array ,inner ,_)) (leaf-dtype inner)]
        [_ d]))
    (define (outcome-of thunk)
      (with-handlers ([exn:fail? (lambda (e) (car (regexp-split #rx"\n" (exn-message e))))])
        (define s (thunk))
        (list (leaf-dtype (dtype s)) (leaves s))))
    (for* ([s (in-list (list (series '((100 -1)) #:dtype '(list i8))
                             (series '((1 -1)) #:dtype '(list i8))
                             (series '((250 1)) #:dtype '(list u8))
                             (series '((5)) #:dtype '(list u32))
                             (series '(((100) (-1 2))) #:dtype '(list (list i8)))
                             (series (list (vector 100 -1)) #:dtype '(array i8 2))))]
           [op (in-list (list p:+ p:- p:*))]
           [k (in-list (list 1000 300 (expt 2 33)))])
      (define flat (series (leaves s) #:dtype (leaf-dtype (dtype s))))
      (check-equal? (outcome-of (lambda () (op s k))) (outcome-of (lambda () (op flat k)))
                    (format "~a ~a ~a" (dtype s) op k))))

  (test-case "a field of a struct quotient is the float quotient of the fields"
    (define frame (run 'int-parts))
    (for ([name (in-list '("x" "y"))])
      (check-equal?
       (columns-of (select frame (struct-field (p:/ (col "i") (col "j")) name)))
       (columns-of (select frame (p:/ (cast (struct-field "i" name) 'f64)
                                      (struct-field "j" name))))
       name)))

  (test-case "/ of two struct series gives the column its expression gives"
    (for* ([frame (in-list (list (run 'int-parts) (run 'no-parts)))]
           [(a b) (in-parallel '("i" "j" "i" "i" "none" "none")
                               '("j" "i" "one" "none" "j" "none"))])
      (check-equal? (cells (p:/ (ref frame a) (ref frame b)))
                    (cells (ref (select frame (p:/ (col a) (col b))) a))
                    (format "~a / ~a" a b))))

  (test-case "/ of a struct series with a list field raises under /"
    (define mixed (run 'mixed-frame))
    (check-exn (raised-by '/ "cannot cast List type")
               (lambda () (p:/ (ref mixed "l") (ref mixed "k")))))

  (test-case "a nested literal is the one-row series of its value, broadcast to the frame"
    (define one-row (dataframe [x '(0)]))
    (for ([v (in-list (list '(1 2) (vector 1 2) '((1) (2 3)) '() (list N)
                            (hash "a" 1 "b" "x") (hash "b" '(1) "a" 2.5)))])
      (check-equal? (columns-of (select one-row (lit v)))
                    (columns-of (series (list v) #:name "literal"))
                    (format "~s" v))
      (define three (select (dataframe [x '(1 2 3)]) (col "x") (lit v)))
      (check-equal? (series->list (ref three "literal"))
                    (make-list 3 (car (series->list (series (list v)))))
                    (format "~s" v))))

  (test-case "lit refuses what no series cell can hold, naming lit"
    (check-exn (contract-violation-of 'lit) (lambda () (lit #\a)))
    (check-exn (refused 'lit #\a #:expected (regexp-quote "literal-value/c")) (lambda () (lit #\a)))
    (check-exn (contract-violation-of 'lit) (lambda () (lit (make-hash))))
    (check-exn (raised-by 'lit)
               (lambda () (lit (list 1 #\a)))))

  (test-case "a Racket list beside a series stays refused, as in Python"
    (check-exn (raised-by '+)
               (lambda () (p:+ (ref (run 'pair-frame) "l") '(10 20))))))

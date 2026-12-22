#lang racket/base

(module+ test
  (require rackunit
           racket/match
           (only-in gregor date)
           (only-in racket/format ~r)
           (only-in racket/math sgn)
           (only-in racket/random random-ref)
           (only-in polars
                    cast collect dataframe dtype lazy polars-null polars-null? ref select series
                    series->list str-json-decode)
           (only-in polars/tests/generic/frame-table contract-refusal-checker make-runner)
           (only-in polars/tests/test-helpers raised-by))

  (define N polars-null)

  (define (random-digits count)
    (for/fold ([n 0]) ([_ (in-range count)]) (+ (* 10 n) (random 10))))

  (define (random-unscaled precision)
    (* (random-ref '(-1 1)) (random-digits (random (add1 precision)))))

  (define-values (decimal-dtypes unscaled-rows)
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed 446)
      (for/lists (dtypes rows) ([_ (in-range 200)])
        (define precision (add1 (random 38)))
        (define bound (sub1 (expt 10 precision)))
        (define ns
          (for/list ([_ (in-range (random 8))])
            (if (zero? (random 5)) N (random-unscaled precision))))
        (values (list 'decimal precision (random (add1 precision)))
                (list* bound (- bound) 0 ns)))))

  (define samples (in-parallel decimal-dtypes unscaled-rows))

  (define (per-row f vals)
    (for/list ([v (in-list vals)]) (if (polars-null? v) N (f v))))

  (define (unscaled->text n scale)
    (define-values (whole fraction) (quotient/remainder (abs n) (expt 10 scale)))
    (define sign (if (negative? n) "-" ""))
    (if (zero? scale)
        (format "~a~a" sign whole)
        (format "~a~a.~a" sign whole (~r fraction #:min-width scale #:pad-string "0"))))

  (define (texts-of ns scale)
    (per-row (lambda (n) (unscaled->text n scale)) ns))

  (define (values-of ns scale)
    (per-row (lambda (n) (/ n (expt 10 scale))) ns))

  (define (decimals dtype ns)
    (match-define (list _ _ scale) dtype)
    (cast (series (texts-of ns scale) #:dtype 'str) dtype))

  (define (decoded texts dtype)
    (ref (select (dataframe [j texts #:dtype 'str]) (str-json-decode "j" dtype)) "j"))

  (define (check-column s dt vals [message (format "~s" vals)])
    (check-equal? (dtype s) dt message)
    (check-equal? (series->list s) vals message))

  (test-case "D1: a JSON string, or an integer at scale 0, decodes to exactly its value"
    (for ([(dt ns) samples])
      (match-define (list _ _ scale) dt)
      (define quoted (per-row (lambda (text) (format "~s" text)) (texts-of ns scale)))
      (check-column (decoded quoted dt) dt (values-of ns scale) (format "~s ~s" dt quoted))
      (when (zero? scale)
        (check-column (decoded (texts-of ns 0) dt) dt ns (format "~s ~s" dt ns)))))

  (define overflows
    (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)])
      (random-seed 447)
      (for/list ([_ (in-range 200)])
        (define scale (random 19))
        (define whole (random 18))
        (define dt (list 'decimal (max 1 (+ whole scale)) scale))
        (define smallest (expt 10 (- (cadr dt) scale)))
        (list dt (* (random-ref '(-1 1)) (+ smallest (random-ref (list 0 1 (* 7 smallest)))))))))

  (test-case "D2: a value past the precision raises in a decode and is null in a cast"
    (for ([overflow (in-list overflows)])
      (match-define (list dt v) overflow)
      (match-define (list _ precision scale) dt)
      (define text (number->string v))
      (define past (+ v (* (sgn v) 1/2)))
      (for ([json (in-list (list text
                                 (string-append text ".0")
                                 (number->string (exact->inexact past))
                                 (format "~s" text)))])
        (check-exn (raised-by 'select "error deserializing value")
                   (lambda () (decoded (list "0" json) dt))
                   (format "~s ~a" dt json)))
      (for ([column (in-list (list (series (list 0 v N) #:dtype 'i64)
                                   (series (list 0 v N) #:dtype 'f64)
                                   (series (list 0 past N) #:dtype 'f64)
                                   (series (list "0" text N))))])
        (check-column (cast column dt) dt (list 0 N N)
                      (format "~s ~s" dt (series->list column))))))

  (test-case "D3: the dtype a decimal column reports is a cast target, and the identity on it"
    (for ([(dt ns) samples])
      (match-define (list _ _ scale) dt)
      (define d (decimals dt ns))
      (define message (format "~s ~s" dt ns))
      (check-column d dt (values-of ns scale) message)
      (check-column (cast d (dtype d)) dt (series->list d) message)
      (check-column (cast (series (texts-of ns scale) #:dtype 'str) (dtype d))
                    dt (series->list d) message)))

  (test-case "D4: widening to 38 digits and narrowing back is the identity"
    (for ([(dt ns) samples])
      (match-define (list _ _ scale) dt)
      (define d (decimals dt ns))
      (define wide (list 'decimal 38 scale))
      (define widened (cast d wide))
      (check-column widened wide (series->list d))
      (check-column (cast widened dt) dt (series->list d))))

  (test-case "D5: a precision or scale out of range is the caller's contract violation"
    (define check-contract-refused
      (contract-refusal-checker
       (make-runner '([s (series '(1))]) #:require '((only polars/ffi series-cast)))))
    (for* ([dt (in-list '((decimal 39 0) (decimal 5 6) (decimal 0 0) (decimal 5 -1)
                          (decimal 5.0 2) (decimal 5) decimal))]
           [form (in-list `((cast (col "x") ',dt) (cast s ',dt) (series-cast s ',dt)))])
      (check-contract-refused form "decimal-spec/c")))

  (define conversions
    (list
     (list (list "1.25" "x" "1.255" "123456789.12" N "1e2" " 1" "1.2.3") '(decimal 10 2)
           (list 5/4 N 63/50 N N 100 N N))
     (list '("1.225" "1.235" "1.245" "-1.245" "-1.255") '(decimal 10 2)
           '(61/50 31/25 31/25 -31/25 -63/50))
     (list (list 1 (expt 10 8) -99999999) '(decimal 10 2) (list 1 N -99999999))
     (list '(1.25 1.005 -1.005 +nan.0 +inf.0 1e30) '(decimal 10 2) (list 5/4 1 -1 N N N))
     (list '(1.0 1e9 99999999.995) '(decimal 10 2) (list 1 N N))
     (list '(1.255 1.245) '(decimal 10 2) (list 5/4 5/4))
     (list '(10.0) '(decimal 25 24) (list 9999999999999998758486016/1000000000000000000000000))
     (list '(("1.25" "x")) '(list (decimal 10 2)) (list (list 5/4 N)))
     (list '((1 2) (3)) '(list (decimal 6 1)) '((1 2) (3)))
     (list (list (hash "a" "0.5")) '(struct [a (decimal 4 2)]) (list (hash "a" 1/2)))
     (list '((1 2)) '(array (decimal 5 1) 2) '(#(1 2)))
     (list '((1000000 2)) '(array (decimal 5 1) 2) (list (vector N 2)))
     (list (list '("1.5" "x") N) '(array (decimal 5 1) 2) (list (vector 3/2 N) N))
     (list '(((1 2) (3 4))) '(list (array (decimal 5 1) 2)) '((#(1 2) #(3 4))))
     (list (list (hash "a" '(1 2))) '(struct [a (array (decimal 5 1) 2)])
           (list (hash "a" #(1 2))))))

  (define rewrapped
    (list
     (list '(#(1 2)) '(array i64 2) '(list (decimal 5 1)) '((1 2)))
     (list '((1.5 2)) '(list (decimal 5 1)) '(array (decimal 7 3) 2) '(#(3/2 2)))
     (list '((19.99 5.0)) '(array (decimal 10 2) 2) '(list f64) '((19.99 5.0)))))

  (define (cast-lazily s dt)
    (ref (collect (select (lazy (dataframe [x s])) (cast "x" dt))) "x"))

  (test-case "a cast gives Python's values at strict=False, on a series and in a plan"
    (for ([row (in-list conversions)])
      (match-define (list vals dt expected) row)
      (define s (series vals))
      (for ([s* (in-list (list (cast s dt) (cast-lazily s dt)))])
        (check-equal? (series->list s*) expected (format "~s ~s" vals dt)))))

  (test-case "a decimal keeps its value from a list to an array and back"
    (for ([row (in-list rewrapped)])
      (match-define (list vals from to expected) row)
      (define s (cast (series vals) from))
      (for ([s* (in-list (list (cast s to) (cast-lazily s to)))])
        (check-equal? (series->list s*) expected (format "~s ~s ~s" vals from to)))))

  (test-case "a narrower scale rounds half to even"
    (check-column (cast (cast (series '("1.25" "1.35" "-1.25" "-1.35")) '(decimal 10 2))
                        '(decimal 4 1))
                  '(decimal 4 1)
                  '(6/5 7/5 -6/5 -7/5)))

  (test-case "a boolean and a date do not cast to a decimal"
    (for ([row (in-list (list (list '(#t) "Boolean") (list (list (date 2024 1 1)) "Date")))])
      (match-define (list vals from) row)
      (define text (format "casting from ~a to Decimal(10, 2) not supported" from))
      (define s (series vals))
      (check-exn (raised-by 'cast text) (lambda () (cast s '(decimal 10 2))))
      (check-exn (raised-by 'collect text) (lambda () (cast-lazily s '(decimal 10 2))))))

  (test-case "the manual's decimal examples"
    (define prices (series '("1.25" "1.255" "soon" "123456789.12")))
    (check-column (cast prices '(decimal 10 2)) '(decimal 10 2) (list 5/4 63/50 N N))
    (check-equal? (series->list (cast (series '("19.99" "0.01")) '(decimal 10 2)))
                  '(1999/100 1/100))
    (check-equal? (for/sum ([price (cast (series '("0.10" "0.20")) '(decimal 4 2))]) price) 3/10)))

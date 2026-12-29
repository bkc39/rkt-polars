#lang racket/base

(module+ test
  (require rackunit
           (only-in gregor date datetime moment)
           (only-in polars
                    + alias all cast collect dataframe date-range datetime-range dtype int-range lazy
                    len lit max min over polars-null ref select series series-name
                    with-columns)
           (only-in racket/match match-define)
           (only-in polars/tests/generic/test-fixtures check-column))

  (define queue (dataframe [desk '("a" "b" "a")] [who '("Ada" "Bo" "Cy")]))
  (define (only frame e) (ref (select frame (alias e "out")) "out"))

  (test-case "an eager int-range counts by its step in its dtype"
    (check-column (int-range 3 #:eager #t) 'int64 '(0 1 2))
    (check-column (int-range 1 10 3 #:eager #t) 'int64 '(1 4 7))
    (check-column (int-range 5 0 -2 #:eager #t) 'int64 '(5 3 1))
    (check-column (int-range 5 0 #:eager #t) 'int64 '())
    (check-column (int-range 2 #:dtype 'u8 #:eager #t) 'uint8 '(0 1))
    (check-column (int-range 2 #:dtype 'int16 #:eager #t) 'int16 '(0 1))
    (check-column (int-range (sub1 (expt 2 64)) (sub1 (expt 2 64)) #:dtype 'u64 #:eager #t)
                  'uint64 '())
    (check-column (int-range (lit 1) (+ (lit 1) 2) #:eager #t) 'int64 '(1 2))
    (check-equal? (series-name (int-range 3 #:eager #t)) "literal"))

  (test-case "an int-range expression takes its bounds from the frame"
    (check-column (only queue (int-range (len))) 'int64 '(0 1 2))
    (check-column (only queue (over (int-range 1 (+ (len) 1)) "desk")) 'int64 '(1 1 2))
    (define frame (dataframe [n '(2 5)]))
    (check-column (only frame (int-range (min "n") (max "n"))) 'int64 '(2 3 4))
    (check-column (ref (collect (select (lazy frame) (int-range 2))) "literal") 'int64 '(0 1))
    (check-exn #rx"^select: .*non-scalar start" (lambda () (select frame (int-range "n" "n")))))

  (test-case "an eager range reports Polars' refusal under its own name"
    (check-exn #rx"^int-range: .*300" (lambda () (int-range 0 300 #:dtype 'u8 #:eager #t)))
    (check-exn #rx"^int-range: .*null" (lambda () (int-range (lit polars-null) 3 #:eager #t)))
    (check-exn #rx"^int-range: an eager range is one column"
               (lambda () (int-range (all) 3 #:eager #t)))
    (check-exn #rx"^date-range: .*must be positive"
               (lambda () (date-range (date 2024 1 1) (date 2024 1 2) "-1d" #:eager #t))))

  (test-case "date-range steps by calendar months and keeps the ends it is told to"
    (define (ends closed)
      (date-range (date 2024 1 31) (date 2024 4 30) "1mo" #:closed closed #:eager #t))
    (define jan (date 2024 1 31))
    (define feb (date 2024 2 29))
    (define mar (date 2024 3 31))
    (define apr (date 2024 4 30))
    (check-column (ends 'both) 'date (list jan feb mar apr))
    (check-column (ends 'left) 'date (list jan feb mar))
    (check-column (ends 'right) 'date (list feb mar apr))
    (check-column (ends 'none) 'date (list feb mar))
    (check-column (date-range apr jan #:eager #t) 'date '())
    (check-column (date-range (datetime 2024 1 31 5) (date 2024 2 1) #:eager #t) 'date
                  (list jan (date 2024 2 1))))

  (test-case "a step past the last date ends a range"
    (define start (date 2024 1 1))
    (define (range every) (date-range start (date 2024 3 1) every #:eager #t))
    (check-column (range "260000y") 'date (list start))
    (for ([every (in-list '("4294967296y" "51539607552mo" "51539607553mo" "270000y"))])
      (check-exn #rx"^date-range: .*is too large" (lambda () (range every))))
    (define nanos '(datetime nanoseconds #f))
    (for ([every (in-list '("300y" "110000d" "2562047h"))])
      (check-column (datetime-range (datetime 2020 1 1) (datetime 2024 1 1) every
                                    #:time-unit 'nanoseconds #:eager #t)
                    nanos (list (datetime 2020 1 1)))))

  (test-case "datetime-range takes its unit from the interval or the caller"
    (define hours (list (datetime 2024 1 1) (datetime 2024 1 1 1) (datetime 2024 1 1 2)))
    (check-column (datetime-range (datetime 2024 1 1) (datetime 2024 1 1 2) "1h" #:eager #t)
                  '(datetime microseconds #f) hours)
    (for ([unit (in-list '(milliseconds microseconds nanoseconds))])
      (check-column (datetime-range (datetime 2024 1 1) (datetime 2024 1 1 2) "1h"
                                    #:time-unit unit #:eager #t)
                    (list 'datetime unit #f) hours))
    (check-column (datetime-range (datetime 2024 1 1) (datetime 2024 1 1 0 0 0 1000) "500ns"
                                  #:eager #t)
                  '(datetime nanoseconds #f)
                  (list (datetime 2024 1 1) (datetime 2024 1 1 0 0 0 500)
                        (datetime 2024 1 1 0 0 0 1000)))
    (check-column (datetime-range (date 2024 1 1) (date 2024 1 2) "12h" #:eager #t)
                  '(datetime microseconds #f)
                  (list (datetime 2024 1 1) (datetime 2024 1 1 12) (datetime 2024 1 2)))
    (define coarse
      (dataframe [t (cast (series (list (datetime 2024 1 1) (datetime 2024 1 1 2)))
                          '(datetime milliseconds))]))
    (for ([asked (in-list '(#f microseconds))] [unit (in-list '(milliseconds microseconds))])
      (check-column (only coarse (datetime-range (min "t") (max "t") "1h" #:time-unit asked))
                    (list 'datetime unit #f) hours))
    (define instant (datetime 2024 1 1 0 0 0 1))
    (check-column (datetime-range instant instant #:eager #t) '(datetime nanoseconds #f)
                  (list instant)))

  (test-case "an interval may have spaces and capitals"
    (check-column (datetime-range (date 2024 1 1) (date 2024 1 4) "1D 12h" #:eager #t)
                  '(datetime microseconds #f)
                  (list (datetime 2024 1 1) (datetime 2024 1 2 12) (datetime 2024 1 4)))
    (check-equal? (dtype (datetime-range (date 2024 1 1) (date 2024 1 1) "1 NS" #:eager #t))
                  '(datetime nanoseconds #f))
    (check-column (date-range (date 2024 1 31) (date 2024 3 31) "1 MO" #:eager #t) 'date
                  (list (date 2024 1 31) (date 2024 2 29) (date 2024 3 31))))

  (test-case "datetime-range reads naive bounds in the zone it is given"
    (define paris "Europe/Paris")
    (define days (list (moment 2024 3 30 #:tz paris) (moment 2024 3 31 #:tz paris)
                       (moment 2024 4 1 #:tz paris)))
    (check-column (datetime-range (datetime 2024 3 30) (datetime 2024 4 1) #:time-zone paris
                                  #:eager #t)
                  (list 'datetime 'microseconds paris) days)
    (match-define (list first-day _ last-day) days)
    (check-column (datetime-range first-day last-day #:eager #t)
                  (list 'datetime 'microseconds paris) days)
    (check-exn #rx"^datetime-range: .*Nope/X"
               (lambda () (datetime-range (datetime 2024 3 30) (datetime 2024 4 1)
                                          #:time-zone "Nope/X"))))

  (test-case "a misused argument is the caller's violation"
    (define day (date 2024 1 1))
    (for ([bad (in-list (list (lambda () (int-range 0 5 0))
                              (lambda () (int-range 1.5))
                              (lambda () (int-range 0 5 #:dtype 'f64))
                              (lambda () (int-range 0 5 #:dtype '(list i64)))))])
      (check-exn #rx"^int-range: contract violation" bad))
    (for ([bad (in-list (list (lambda () (date-range 1 day))
                              (lambda () (date-range day day 1))
                              (lambda () (date-range day day #:closed 'neither))))])
      (check-exn #rx"^date-range: contract violation" bad))
    (for ([bad (in-list (list (lambda () (datetime-range day day #:time-unit 'seconds))
                              (lambda () (datetime-range day day #:time-zone 'UTC))))])
      (check-exn #rx"^datetime-range: contract violation" bad)))

  (test-case "the reference's range examples"
    (define numbered
      (with-columns queue
        (alias (int-range (len)) "row")
        (alias (over (int-range 1 (+ (len) 1)) "desk") "place")))
    (check-column (ref numbered "row") 'int64 '(0 1 2))
    (check-column (ref numbered "place") 'int64 '(1 1 2))
    (check-column (int-range 3 0 -1 #:dtype 'u8 #:eager #t) 'uint8 '(3 2 1))
    (check-column (date-range (date 2024 1 1) (date 2024 1 4) #:closed 'left #:eager #t) 'date
                  (list (date 2024 1 1) (date 2024 1 2) (date 2024 1 3)))
    (define logged (dataframe [day (list (date 2024 1 3) (date 2024 1 1))]))
    (check-column (ref (select logged (date-range (min "day") (max "day"))) "day") 'date
                  (list (date 2024 1 1) (date 2024 1 2) (date 2024 1 3)))
    (define paris "Europe/Paris")
    (check-column (datetime-range (datetime 2024 3 30 12) (datetime 2024 4 1) "12h"
                                  #:time-zone paris #:eager #t)
                  (list 'datetime 'microseconds paris)
                  (list (moment 2024 3 30 12 #:tz paris) (moment 2024 3 31 #:tz paris)
                        (moment 2024 3 31 13 #:tz paris)))
    (check-exn #rx"^date-range: .*must consist of full days"
               (lambda () (date-range (date 2024 1 1) (date 2024 1 2) "6h")))
    (check-exn #rx"^datetime-range: .*expected leading integer"
               (lambda () (datetime-range (date 2024 1 1) (date 2024 1 2) "often"))))

  (test-case "the guide's ranges"
    (check-column (date-range (date 2021 1 31) (date 2021 4 30) "1mo" #:eager #t) 'date
                  (list (date 2021 1 31) (date 2021 2 28) (date 2021 3 31) (date 2021 4 30)))
    (define halves
      (datetime-range (datetime 2021 12 16) (datetime 2021 12 16 3) "30m" #:eager #t))
    (check-column halves '(datetime microseconds #f)
                  (for*/list ([hour (in-range 4)] [minute (in-list '(0 30))]
                              #:unless (and (= hour 3) (= minute 30)))
                    (datetime 2021 12 16 hour minute)))))

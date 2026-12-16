#lang racket/base

(require racket/match
         (only-in racket/function negate)
         (only-in racket/list append* append-map shuffle take)
         (only-in racket/promise delay force)
         (only-in gregor date datetime moment)
         (only-in gregor/period microseconds milliseconds nanoseconds period seconds)
         (only-in gregor/time time)
         (only-in polars polars-null polars-null? series series->list))

(provide build-leaves complete-keys generated-cases inferable-leaves json-leaves leaf-pool
         spell-dtype unbuildable-leaf? witness-dtype)

(define N polars-null)

(define build-leaves
  '(int8 int16 int32 int64 uint8 uint16 uint32 uint64 float32 float64 boolean string date time
    (datetime milliseconds #f) (datetime microseconds #f) (datetime nanoseconds #f)
    (datetime microseconds "Europe/London") (duration microseconds) (duration nanoseconds)
    categorical (enum a b c) null))

(define inferable-leaves
  '(int64 float64 boolean string categorical date time (datetime microseconds #f)
    (duration microseconds) null))

(define json-leaves '(int64 float64 boolean string null))

(define field-names '("a" "b" "first name" "λ" "" "a\u0000b"))

(define quarters (for/list ([k (in-range -6 7)]) (/ k 4)))

(define pool-sources
  `((int8 . (-128 127 0 -1))
    (int16 . (-32768 32767 0))
    (int32 . (-2147483648 2147483647 0 7))
    (int64 . (-9223372036854775808 9223372036854775807 0 1))
    (uint8 . (0 255 9))
    (uint16 . (0 65535))
    (uint32 . (0 4294967295))
    (uint64 . (0 9223372036854775808 18446744073709551615))
    (float32 . (,@quarters -0.0 +inf.0 +nan.0))
    (float64 . (,@quarters -0.0 +inf.0 -inf.0 +nan.0 2.0))
    (boolean . (#t #f))
    (string . ("" "λ" "q\"uote" "a\nb" "a\u0000b" "x"))
    (date . (,(date 1970 1 1) ,(date 2024 2 29) ,(date 1500 5 23)))
    (time . (,(time 0 0) ,(time 23 59 59 999999000) ,(time 12 30 1 5000)))
    ((datetime milliseconds #f) . (,(datetime 2001 2 3 4 5 6 7000000) ,(datetime 1969 12 31)))
    ((datetime microseconds #f) . (,(datetime 2001 2 3 4 5 6 7000) ,(datetime 2030 1 1)))
    ((datetime nanoseconds #f) . (,(datetime 2001 2 3 4 5 6 7) ,(datetime 1990 6 1 12)))
    ((datetime microseconds "Europe/London")
     . (,(moment 2000 1 1 #:tz "Europe/London") ,(moment 2015 7 1 12 #:tz "Europe/London")
        ,(moment 2030 3 30 1 30 #:tz "Europe/London")))
    ((duration microseconds) . (,(seconds 5) ,(microseconds -7) ,(period [seconds 90] [milliseconds 1])))
    ((duration nanoseconds) . (,(nanoseconds 3) ,(seconds -2)))
    (categorical . ("a" "b" "c"))
    ((enum a b c) . ("a" "c"))
    (null . ())))

(define pools
  (delay (for/hash ([source (in-list pool-sources)])
           (match-define (cons leaf raw) source)
           (values leaf (list->vector (series->list (series raw #:dtype leaf)))))))

(define (leaf-pool leaf)
  (hash-ref (force pools) leaf))

(define (pick xs)
  (list-ref xs (random (length xs))))

(define (random-node depth leaves kinds min-fields sorted?)
  (if (or (zero? depth) (zero? (random 3)))
      (pick leaves)
      (random-nested depth leaves kinds min-fields sorted?)))

(define (random-nested depth leaves kinds min-fields sorted?)
  (define (element) (random-node (sub1 depth) leaves kinds min-fields sorted?))
  (match (pick kinds)
    ['list (list 'list (element))]
    ['array (list 'array (element) (random 4))]
    ['struct
     (define names (take (shuffle field-names) (+ min-fields (random (- 4 min-fields)))))
     (cons 'struct (for/list ([name (in-list (if sorted? (sort names string<?) names))])
                     (list name (element))))]))

(define finite-only? (make-parameter #f))

(define (random-leaf leaf)
  (define pool
    (for/vector ([x (in-vector (leaf-pool leaf))]
                 #:unless (and (finite-only?) (flonum? x) (not (rational? x))))
      x))
  (if (zero? (vector-length pool)) N (vector-ref pool (random (vector-length pool)))))

(define (random-value dtype drop-keys?)
  (if (< (random) 0.2) N (present-value dtype drop-keys?)))

(define (present-value dtype drop-keys?)
  (match dtype
    [`(list ,element)
     (for/list ([_ (in-range (random 5))]) (random-value element drop-keys?))]
    [`(array ,element ,width)
     (for/vector #:length width ([_ (in-range width)]) (random-value element drop-keys?))]
    [`(struct (,names ,elements) ...)
     (for*/hash ([(name element) (in-parallel names elements)]
                 [dropped? (in-value (and drop-keys? (< (random) 0.2)))]
                 #:unless dropped?)
       (values name (if drop-keys? (present-value element #t) (random-value element #f))))]
    [_ (random-leaf dtype)]))

(define (spell-dtype dtype)
  (match dtype
    [`(list ,element) (list 'list (spell-dtype element))]
    [`(array ,element ,width) (list 'array (spell-dtype element) width)]
    [`(struct (,names ,elements) ...)
     (cons 'struct
           (for/list ([name (in-list names)] [element (in-list elements)])
             (list (if (zero? (random 3)) (string->symbol name) name) (spell-dtype element))))]
    [_ dtype]))

(define (generated-cases count
                         #:seed [seed 410]
                         #:leaves [leaves build-leaves]
                         #:kinds [kinds '(list array struct)]
                         #:min-fields [min-fields 0]
                         #:rows [rows #f]
                         #:drop-keys? [drop-keys? #f]
                         #:sorted? [sorted? drop-keys?]
                         #:finite? [finite? #f])
  (parameterize ([current-pseudo-random-generator (make-pseudo-random-generator)]
                 [finite-only? finite?])
    (force pools)
    (random-seed seed)
    (for/list ([_ (in-range count)])
      (define dtype (random-nested (add1 (random 3)) leaves kinds min-fields sorted?))
      (define height (or rows (random 7)))
      (list (spell-dtype dtype) dtype
            (for/list ([_ (in-range height)]) (random-value dtype drop-keys?))))))

(define (witness-dtype dtype vals)
  (define present (filter (negate polars-null?) vals))
  (match dtype
    [_ #:when (null? present) 'null]
    [`(list ,element) (list 'list (witness-dtype element (append* present)))]
    [`(array ,element ,width)
     (list 'array (witness-dtype element (append-map vector->list present)) width)]
    [`(struct (,names ,elements) ...)
     (cons 'struct
           (for/list ([name (in-list names)]
                      [element (in-list elements)]
                      #:when (for/or ([h (in-list present)]) (hash-has-key? h name)))
             (list name (witness-dtype element (for/list ([h (in-list present)])
                                                  (hash-ref h name N))))))]
    [_ dtype]))

(define (complete-keys dtype v)
  (match* (dtype v)
    [(_ (? polars-null?)) v]
    [(`(list ,element) _) (for/list ([x (in-list v)]) (complete-keys element x))]
    [(`(array ,element ,_) _) (for/vector ([x (in-vector v)]) (complete-keys element x))]
    [(`(struct (,names ,elements) ...) _)
     (for/hash ([name (in-list names)] [element (in-list elements)])
       (values name (complete-keys element (hash-ref v name N))))]
    [(_ _) v]))

(define (unbuildable-leaf? dtype)
  (match dtype
    [(or 'binary `(decimal . ,_)) #t]
    [`(list ,element) (unbuildable-leaf? element)]
    [`(array ,element ,_) (unbuildable-leaf? element)]
    [`(struct (,_ ,elements) ...) (ormap unbuildable-leaf? elements)]
    [_ #f]))

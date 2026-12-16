#lang racket/base

(require (only-in racket/function negate)
         (only-in racket/list append* check-duplicates make-list remove-duplicates)
         racket/match
         (only-in polars/private/bulk series->list)
         polars/private/foreign
         (only-in (submod polars/private/foreign internal)
                  named series-new-array series-new-list series-new-struct)
         (only-in polars/private/resource with-release with-releases)
         (only-in threading ~>)
         (only-in polars/private/generic/dtype
                  coerce-elements common-kind dtype->constructor infer-dtype leaf-check
                  raise-construction show-value))

(provide build-nested-series infer-values-dtype)

(define (render-position steps)
  (for/fold ([skeleton '_]) ([step (in-list steps)])
    (match step
      ['list `(list ,skeleton)]
      [`(array ,width) `(array ,skeleton ,width)]
      [`(field ,name) `(struct (,name ,skeleton))])))

(define (at steps)
  (and (pair? steps) (render-position steps)))

(define (unbuildable-leaf? dtype)
  (match dtype
    [(or 'binary `(decimal . ,_)) #t]
    [`(list ,element) (unbuildable-leaf? element)]
    [`(array ,element ,_) (unbuildable-leaf? element)]
    [`(struct (,_ ,elements) ...) (ormap unbuildable-leaf? elements)]
    [_ #f]))

(define (refuse-unbuildable who dtype steps)
  (when (unbuildable-leaf? dtype)
    (raise-construction who (at steps) "unsupported dtype ~e" dtype)))

(define (series-values who s steps)
  (refuse-unbuildable who (series-dtype s) steps)
  (series->list s))

(define (key-name who key steps)
  (match key
    [(? string?) key]
    [(? symbol?) (symbol->string key)]
    [_ (raise-construction who (at steps) "expected a string or symbol as a hash key, given ~e"
                           key)]))

(define (hash-fields who h steps)
  (define fields
    (for/list ([(key value) (in-hash h)])
      (cons (key-name who key steps) value)))
  (match (check-duplicates (map car fields))
    [#f fields]
    [name (raise-construction who (at steps) "a hash names field ~s twice" name)]))

(define (cell-values who v steps)
  (match v
    [(? list?) v]
    [(? vector?) (vector->list v)]
    [(? Series-ptr?) (series-values who v steps)]))

(define (infer who vals steps)
  (define present (filter (negate polars-null?) vals))
  (match (and (pair? present) (common-kind who present (at steps)))
    [#f 'null]
    ['list-like (infer-lists who present steps)]
    ['hash (infer-struct who present steps)]
    [_ (infer-dtype who present #:at (at steps))]))

(define (infer-lists who cells steps)
  (define typed
    (for/list ([s (in-list cells)]
               #:when (Series-ptr? s)
               #:unless (eq? (series-dtype s) 'null))
      (refuse-unbuildable who (series-dtype s) steps)
      s))
  (match typed
    ['()
     (list 'list (infer who
                        (append* (for/list ([cell (in-list cells)]) (cell-values who cell steps)))
                        (cons 'list steps)))]
    [(cons first more)
     (define element (series-dtype first))
     (match (findf (lambda (s) (not (equal? (series-dtype s) element))) more)
       [#f (list 'list element)]
       [other (raise-construction who (at steps) "cannot infer a dtype from ~a beside ~a"
                                  (show-value first) (show-value other))])]))

(define (infer-struct who hashes steps)
  (define rows (for/list ([h (in-list hashes)]) (hash-fields who h steps)))
  (define names (~> (map (lambda (row) (map car row)) rows) append* remove-duplicates (sort string<?)))
  (cons 'struct
        (for/list ([name (in-list names)])
          (list name
                (infer who
                       (for/list ([row (in-list rows)])
                         (match (assoc name row)
                           [(cons _ value) value]
                           [#f polars-null]))
                       (cons (list 'field name) steps))))))

(define (infer-values-dtype who rows)
  (infer who rows '()))

(define (list-cell who dtype v steps)
  (if (or (list? v) (vector? v) (Series-ptr? v))
      (cell-values who v steps)
      (raise-construction who (at steps) "expected a list, vector or series for ~e, given ~a"
                          dtype (show-value v))))

(define (check who dtype v steps)
  (match* (dtype v)
    [(_ (? polars-null?)) v]
    [(`(list ,element) _)
     (for/list ([x (in-list (list-cell who dtype v steps))])
       (check who element x (cons 'list steps)))]
    [(`(array ,element ,width) _)
     (define xs (list-cell who dtype v steps))
     (unless (= (length xs) width)
       (raise-construction who (at steps) "expected ~a elements for ~e, given ~a"
                           width dtype (show-value v)))
     (for/list ([x (in-list xs)])
       (check who element x (cons (list 'array width) steps)))]
    [(`(struct . ,fields) (? hash?))
     (for/hash ([field (in-list (hash-fields who v steps))])
       (match-define (cons name x) field)
       (match (assoc name fields)
         [(list _ element) (values name (check who element x (cons (list 'field name) steps)))]
         [#f (raise-construction who (at steps) "no field ~s in ~e" name dtype)]))]
    [(`(struct . ,_) _)
     (raise-construction who (at steps) "expected a hash for ~e, given ~a" dtype (show-value v))]
    [(_ _) (leaf-check who dtype v (at steps))]))

(define (validity rows)
  (and (ormap polars-null? rows)
       (apply bytes (for/list ([row (in-list rows)]) (if (polars-null? row) 0 1)))))

(define (offsets rows)
  (for/fold ([acc '(0)] #:result (reverse acc)) ([row (in-list rows)])
    (cons (+ (car acc) (if (polars-null? row) 0 (length row))) acc)))

(define (field-column name rows)
  (for/list ([row (in-list rows)])
    (if (polars-null? row) row (hash-ref row name polars-null))))

(define (build who dtype rows)
  (match dtype
    [`(list ,element)
     (with-release ([inner (build who element (append* (filter list? rows))) series-drop])
       (series-new-list who dtype inner (offsets rows) (length rows) (validity rows)))]
    [`(array ,element ,width)
     (define cells (for/list ([row (in-list rows)])
                     (if (polars-null? row) (make-list width polars-null) row)))
     (with-release ([inner (build who element (append* cells)) series-drop])
       (series-new-array who dtype inner width (length rows) (validity rows)))]
    [`(struct (,names ,elements) ...)
     (with-releases ([fields ([name (in-list names)] [element (in-list elements)])
                             ((named who name) (build who element (field-column name rows)))
                             series-drop])
       (series-new-struct who dtype fields (length rows) (validity rows)))]
    [_ ((dtype->constructor who dtype #f) "" (coerce-elements dtype rows))]))

(define (build-nested-series who dtype rows)
  (refuse-unbuildable who dtype '())
  (build who dtype (for/list ([row (in-list rows)]) (check who dtype row '()))))

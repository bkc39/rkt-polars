#lang racket/base

(require (prefix-in base: racket/base)
         (only-in racket/match match match*)
         polars/private/foreign
         (only-in (submod polars/private/foreign internal) series-cast-to series-rename/who)
         polars/private/expr
         (only-in polars/private/expr-core drop-owned selector?)
         (only-in (submod polars/private/expr internal) selector-difference/who)
         polars/private/generic/core
         polars/private/generic/dtype
         (only-in polars/private/generic/expr-util define-named)
         (only-in polars/private/generic/literals literal->expr/who)
         polars/private/generic/logical
         polars/private/generic/operands
         (only-in polars/private/resource with-release)
         syntax/parse/define
         (for-syntax racket/base syntax/parse))

(provide (all-defined-out)
         (all-from-out polars/private/generic/logical))

(define-syntax-parse-rule (define-cmp name:id expr-op:expr series-op:expr
                                      series-op-reflected:expr base-op:expr)
  (define (name . args)
    (match args
      [_ #:when (andmap base:number? args) (apply base-op args)]
      [(list a b)
       (cond
         [(or (Expr-ptr? a) (Expr-ptr? b)) (call-with-exprs 'name a b expr-op)]
         [(expression-form-op 'name expr-op a b) => values]
         [(series? a) (compare-series 'name series-op a b 'right)]
         [(series? b) (compare-series 'name series-op-reflected b a 'left)]
         [else (base-op a b)])]
      [_ (apply base-op args)])))

(define (compare-series who series-op s other side)
  (call-with-operand-series who s other side
                            (lambda (self operand)
                              (named-after who s other (series-op who self operand)))))

(define (named-after who s other result)
  (cond
    [(series? other) (wrap-series result)]
    [else (series-rename/who who result (series-name s))
          (wrap-series result)]))

(define (base:!= . args) (base:not (apply base:= args)))

(define-cmp >  expr-gt series-gt/who series-lt/who base:>)
(define-cmp <  expr-lt series-lt/who series-gt/who base:<)
(define-cmp >= expr-ge series-ge/who series-le/who base:>=)
(define-cmp <= expr-le series-le/who series-ge/who base:<=)
(define-cmp =  expr-eq series-eq/who series-eq/who base:=)
(define-cmp != expr-ne series-ne/who series-ne/who base:!=)

(define (call-with-exprs who a b proc)
  (with-release ([ea (literal->expr/who who a) (if (eq? ea a) void expr-drop)]
                 [eb (literal->expr/who who b) (if (eq? eb b) void expr-drop)])
    (proc ea eb)))

(define (binary-arith who expr-op series-op base-op a b)
  (cond [(or (Expr-ptr? a) (Expr-ptr? b)) (call-with-exprs who a b expr-op)]
        [(expression-form-op who expr-op a b) => values]
        [(series? a) (arith-series who series-op a b 'right)]
        [(series? b) (arith-series who series-op b a 'left)]
        [else (base-op a b)]))

(define (arith-series who series-op s other side)
  (call-with-operand-series who s other side
                            (lambda (self operand)
                              (wrap-series (match side
                                             ['right (series-op who self operand side)]
                                             ['left (series-op who operand self side)])))))

(define ((sideless series-op) who a b _side)
  (series-op who a b))

(define (integer-like? dt)
  (and (memq dt '(int8 int16 int32 int64 uint8 uint16 uint32 uint64 boolean null)) #t))

(define (float-leaves dt)
  (match dt
    [(list 'struct (list names dtypes) ...)
     (cons 'struct (map (lambda (name d) (list name (float-leaves d))) names dtypes))]
    [_ 'float64]))

(define (series-true-div who a b side)
  (define (cast-to-float s)
    (series-cast-to who s (float-leaves (series-dtype s))))
  (define a-integer? (integer-like? (series-dtype a)))
  (define b-dtype (series-dtype b))
  (define floor? (and a-integer? (integer-like? b-dtype)
                      (not (and (eq? (series-dtype a) 'null) (eq? b-dtype 'null)))))
  (define structs?
    (match* ((series-dtype a) b-dtype)
      [((cons 'struct _) (cons 'struct _)) #t]
      [(_ _) #f]))
  (define cast-a? (or structs? (and a-integer? (not floor?))))
  (define cast-b? (or structs?
                      (and (eq? side 'left) (not floor?)
                           (match b-dtype
                             [(or 'float32 (list 'decimal _ _)) #t]
                             [_ (integer-like? b-dtype)]))))
  (with-release ([a* (if cast-a? (cast-to-float a) a) (if cast-a? series-drop void)]
                 [b* (if cast-b? (cast-to-float b) b) (if cast-b? series-drop void)])
    (define q (series-div/who who a* b*))
    (cond
      [(and floor? (eq? (series-dtype q) 'float64))
       (with-release ([unfloored q series-drop])
         (series-through-expr/raw who unfloored expr-floor))]
      [else q])))

(define (series-negate s)
  (match (series-dtype s)
    ['null s]
    [(or 'int8 'int16 'int32 'int64 'float32 'float64 (list 'duration _) (list 'decimal _ _))
     (series-through-expr '- s expr-neg)]
    [dt (raise-arguments-error '- "cannot negate a series of this dtype" "dtype" dt)]))

(define (expr-reciprocal e)
  (with-release ([divided (p/ 1 e) expr-drop])
    (match (expr-meta-output-name/raw e)
      [#f (expr-name-keep divided)]
      [name (expr-alias divided name)])))

(define (numeric-cells? dt)
  (match dt
    [(or (list 'list inner) (list 'array inner _))
     (or (numeric-dtype? inner) (memq inner '(boolean null)) (numeric-cells? inner))]
    [_ #f]))

(define (series-reciprocal s)
  (match (series-dtype s)
    ['null s]
    [(or (? numeric-dtype?) 'boolean (list 'decimal _ _) (? numeric-cells?))
     (series-through-expr '/ s expr-reciprocal)]
    [dt (raise-arguments-error '/ "cannot take the reciprocal of a series of this dtype"
                               "dtype" dt)]))

(begin-for-syntax
  (define-splicing-syntax-class (one-argument who base-op)
    #:description "a one-argument case (#:unary expr-op series-op, or #:binary-only)"
    #:attributes ([clause 1])
    (pattern (~seq #:unary expr-op:expr series-op:expr)
             #:with (clause ...) #`([(list (? Expr-ptr? a)) (expr-op a)]
                                    [(list (? series? a)) (series-op a)]
                                    [(list a) (#,base-op a)]))
    (pattern (~seq #:binary-only)
             #:with (clause ...) #`([(list) (raise-arity-error '#,who (arity-at-least 2))]
                                    [(list a) (raise-arity-error '#,who (arity-at-least 2) a)]))
    (pattern (~seq)
             #:with (clause ...) #`([(list (and a (or (? Expr-ptr?) (? series?)))) a]
                                    [(list a) (#,base-op a)]))))

(define-syntax-parse-rule (define-arith name:id who:id expr-op:expr series-op:expr base-op:expr
                           (~var one (one-argument #'who #'base-op)))
  (define-named (name who . args)
    (match args
      one.clause ...
      [_ #:when (andmap base:number? args) (apply base-op args)]
      [(cons a more)
       (for/fold ([acc a]) ([b (in-list more)])
         (with-release ([consumed acc (if (eq? consumed a) void drop-owned)])
           (binary-arith 'who expr-op series-op base-op consumed b)))])))

(define-arith p+ + expr-add (sideless series-add/who) base:+)
(define (expr-difference a b)
  (if (and (selector? a) (selector? b))
      (selector-difference/who '- a b)
      (expr-sub a b)))

(define-arith p- - expr-difference (sideless series-sub/who) base:- #:unary expr-neg series-negate)
(define-arith p* * expr-mul (sideless series-mul/who) base:*)
(define-arith p/ / expr-div series-true-div base:/ #:unary expr-reciprocal series-reciprocal)

(define (base:mod a b . more)
  (foldl (lambda (m acc) (base:modulo acc m)) (base:modulo a b) more))

(define-arith mod mod expr-mod (sideless series-mod/who) base:mod #:binary-only)

(struct when-pending (clauses cond))
(struct when-acc (clauses))

(define (then wp value)
  (unless (when-pending? wp)
    (error 'then "`then` must follow `when` / `else-when`, got ~v" wp))
  (when-acc (append (when-pending-clauses wp)
                    (list (list (when-pending-cond wp) (->expr/who 'then value))))))

(define (else-when wa cond)
  (unless (when-acc? wa)
    (error 'else-when "`else-when` must follow `then`, got ~v" wa))
  (when-pending (when-acc-clauses wa) (->expr/who 'else-when cond)))

(define (otherwise wa default)
  (unless (when-acc? wa)
    (error 'otherwise "`otherwise` must follow `then`, got ~v" wa))
  (expr-when (when-acc-clauses wa) #:otherwise (->expr/who 'otherwise default)))

(define-syntax-parser p-when
  [(_ c:expr) #'(when-pending '() (->expr/who 'when c))]
  [(_ test:expr body:expr ...) #'(base:when test body ...)])

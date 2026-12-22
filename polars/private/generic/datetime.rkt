#lang racket/base

(require racket/contract/base
         polars/private/foreign
         polars/private/expr
         (only-in polars/private/expr-core time-unit/c)
         (only-in polars/private/expr-dt expr-dt-convert-time-zone expr-dt-replace-time-zone)
         (only-in (submod polars/private/expr-dt internal) expr-dt-strftime/who)
         (only-in polars/private/generic/core series? wrap-series)
         (only-in polars/private/resource utf-8-name/c)
         polars/private/generic/expr-util)

(define field/c (-> column/c column-result/c))

(provide (contract-out
          [dt-year field/c]
          [dt-month field/c]
          [dt-day field/c]
          [dt-hour field/c]
          [dt-minute field/c]
          [dt-second field/c]
          [dt-iso-year field/c]
          [dt-quarter field/c]
          [dt-week field/c]
          [dt-weekday field/c]
          [dt-ordinal-day field/c]
          [dt-is-leap-year field/c]
          [dt-date field/c]
          [dt-time field/c]
          [dt-millisecond field/c]
          [dt-microsecond field/c]
          [dt-nanosecond field/c]
          [dt-truncate (-> column/c any/c column-result/c)]
          [dt-timestamp (->* (column/c) (#:unit time-unit/c) column-result/c)]
          [dt-strftime (-> column/c utf-8-name/c column-result/c)]
          [dt-convert-time-zone (-> column/c time-zone-name/c column-result/c)]
          [dt-replace-time-zone (->* (column/c (or/c #f time-zone-name/c))
                                     (#:ambiguous (or/c 'raise 'earliest 'latest 'null)
                                      #:non-existent (or/c 'raise 'null))
                                     column-result/c)]))

(define-column-unops
  [dt-year expr-dt-year]
  [dt-month expr-dt-month]
  [dt-day expr-dt-day]
  [dt-hour expr-dt-hour]
  [dt-minute expr-dt-minute]
  [dt-second expr-dt-second]
  [dt-iso-year expr-dt-iso-year]
  [dt-quarter expr-dt-quarter]
  [dt-week expr-dt-week]
  [dt-weekday expr-dt-weekday]
  [dt-ordinal-day expr-dt-ordinal-day]
  [dt-is-leap-year expr-dt-is-leap-year]
  [dt-date expr-dt-date]
  [dt-time expr-dt-time]
  [dt-millisecond expr-dt-millisecond]
  [dt-microsecond expr-dt-microsecond]
  [dt-nanosecond expr-dt-nanosecond])

(define-column-op (dt-timestamp e #:unit [unit 'microseconds]) (expr-dt-timestamp e #:unit unit))
(define-column-op (dt-strftime e fmt) (expr-dt-strftime/who who e fmt))
(define-column-op (dt-truncate e every) (expr-dt-truncate e (->expr/who who every)))

(define (dt-convert-time-zone x zone)
  (define who 'dt-convert-time-zone)
  (if (series? x)
      (wrap-series (series-dt-convert-time-zone who x zone))
      (expr-dt-convert-time-zone (->col-expr who x) zone #:who who)))

(define (dt-replace-time-zone x zone
                              #:ambiguous [ambiguous 'raise]
                              #:non-existent [non-existent 'raise])
  (define who 'dt-replace-time-zone)
  (if (series? x)
      (wrap-series (series-dt-replace-time-zone who x zone ambiguous non-existent))
      (expr-dt-replace-time-zone (->col-expr who x) zone
                                 #:ambiguous ambiguous #:non-existent non-existent #:who who)))

(module+ internal
  (provide dt-convert-time-zone dt-replace-time-zone))

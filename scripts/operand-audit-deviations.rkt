#lang racket/base

(require racket/cmdline
         racket/match
         (only-in racket/list count)
         (only-in polars/tests/generic/operand-audit-classes flat-audit)
         (only-in polars/tests/generic/operand-audit-nested-classes nested-audit)
         (only-in polars/tests/generic/operand-audit-record
                  audit-deviations audit-deviations-path audit-row-key audit-rows class-reasons
                  deviating-rows python-row-outcome recorder-verdict unaccepted-report
                  write-deviations))

(define accept? (box #f))
(command-line
 #:once-each
 [("--accept") "Record new deviations and changed outcomes or classes" (set-box! accept? #t)])

(define (report-unclassified rows)
  (for ([r (in-list rows)])
    (match-define (list key _ got) r)
    (eprintf "unclassified: ~s\n  ours: ~s\n" key got)))

(define (python-by-key audit)
  (for/hash ([row (in-list (audit-rows audit))])
    (values (audit-row-key row) (python-row-outcome row))))

(define (record! audit rows)
  (define classes (class-reasons audit))
  (write-deviations (audit-deviations-path audit) classes
                    (for/list ([r (in-list rows)])
                      (match-define (list key class got) r)
                      (append key (list class got))))
  (for ([c (in-list classes)])
    (match-define (list class _) c)
    (printf "~a ~a\n" class (count (match-lambda [(list _ found _) (eq? found class)]) rows))))

(define (recorded? audit)
  (match (recorder-verdict (deviating-rows audit) (audit-deviations audit) (unbox accept?))
    [(list 'unclassified rows)
     (report-unclassified rows)
     #f]
    [(list 'unaccepted rows)
     (write-string (unaccepted-report rows (python-by-key audit)) (current-error-port))
     #f]
    [(list 'record rows)
     (record! audit rows)
     #t]))

(unless (andmap values (map recorded? (list flat-audit nested-audit)))
  (exit 1))

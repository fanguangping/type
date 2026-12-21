#lang racket

(provide (all-defined-out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 调试打印函数,可接受任意数量参数,并将它们以 pretty 形式打印
; Input:
;   args -> 任意数量的参数(任意类型)
; Output: 无返回值(打印到标准输出)
; Example:
;   (log-print "value:" 42) => 打印 value: 42
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (log-print . args)
  (define debug #f)
  (when debug
    (for-each pretty-display args)
    (newline)))

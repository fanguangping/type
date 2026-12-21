#lang racket

(provide (all-defined-out))

;; ============================================================================
;; 阶段状态通道 (stage state)
;; ============================================================================
;; translate 可通过 #:state 传入跨阶段编译状态；遍历期间该状态被放进一个
;; 局部状态盒，规则函数通过 stage-state / stage-state-set! 读写它。
;; 状态不进入 AST，也不需要序列化/反序列化。
(define current-stage-state (make-parameter #f))

(define (stage-state)
  (define box (current-stage-state))
  (if box (unbox box) '()))

(define (stage-state-set! value)
  (define box (current-stage-state))
  (when box (set-box! box value))
  value)

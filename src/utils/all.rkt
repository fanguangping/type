#lang racket

;; 寄存器分配器(issue #7):重新导出到规则求值命名空间,
;; 使规则文件中的 function 可以直接调用 allocate-registers 等纯辅助函数。

(provide (all-defined-out)
         (all-from-out "register-allocator.rkt")
         (all-from-out "state.rkt")
         (all-from-out "log.rkt")
         (all-from-out "base.rkt")
         (all-from-out "machine.rkt")
         (all-from-out "location.rkt")
         (all-from-out "signature.rkt")
         (all-from-out "relocate.rkt")
         (all-from-out "shuttle.rkt"))

(require "register-allocator.rkt"
         "state.rkt"
         "log.rkt"
         "base.rkt"
         "machine.rkt"
         "location.rkt"
         "signature.rkt"
         "relocate.rkt"
         "shuttle.rkt")

; --- 为 eval 创建预制命名空间 ---

; 1. 创建一个命名空间锚点。当库被加载时,它会捕获当前的命名空间。
;    这个当前命名空间包含了 racket/base 以及本库自身(正在被加载)。
(define-namespace-anchor my-anchor)

; 2. 定义一个函数来创建并返回一个预制的命名空间。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 创建一个预制的命名空间,包含了 racket 和当前库的所有绑定
;   可用于 eval 的安全执行环境
; Input: 无
; Output: 命名空间对象
; Example:
;   (define ns (utils-namespace))
;   (eval '(cons 1 2) ns) => '(1 . 2)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (utils-namespace)
  ; 从锚点获取一个干净的空命名空间,但包含了所有已加载模块的声明。
  ; 注意:此时命名空间的标识符映射是空的。
  (define ns (namespace-anchor->empty-namespace my-anchor))

  ;; 获取当前模块的路径(即 my-lib.rkt 的模块路径)
  (define my-path
    (variable-reference->resolved-module-path (#%variable-reference)))

  (namespace-require 'racket ns)
  ;; 将本库加载到新命名空间中
  (namespace-require my-path ns)

  ; 返回这个已经配置好的命名空间
  ns)

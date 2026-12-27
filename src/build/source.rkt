#lang racket

;; ============================================================================
;; 源码工具 (source tools)
;; ============================================================================
;; 多文件构建时,每个 TYPE 源文件都是一个 (:program ...)。本模块把它们合并
;; 为单个 (:program ...):代码按文件顺序拼接,数据声明按文件顺序拼接。
;;
;; 注释约定与规则文件一致:文件读取已由 rule-loader 负责剥离注释。

(require "loader.rkt")

(provide program-section
         merge-programs
         read-source-programs)

;; 取程序中的命名段。段形式为 (:code ...) / (:data ...) / (:bss ...)。
(define (program-section program tag)
  (if (and (list? program) (pair? program) (eq? (car program) ':program))
      (let ([section (findf (lambda (x)
                              (and (list? x) (pair? x) (eq? (car x) tag)))
                            (cdr program))])
        (if section (cdr section) '()))
      '()))

;; 校验一个源码形式是否是 (:program ...)。
(define (check-program program who)
  (unless (and (list? program) (pair? program) (eq? (car program) ':program))
    (error who "expected (:program ...), got: ~s" program))
  program)

;; 取一个源文件的代码形式列表。每个 (:code ...) 的 cdr 可能包含一层
;; 「文件内代码块」,合并时把它展开为指令/形式序列,使最终只有一个
;; 顶层代码块;链接工序的 (:code ...) 规则因此能一次性看到全部标签。
(define (code-forms program)
  (apply append (program-section program ':code)))

;; 合并多个 (:program ...) 为单个程序。
(define (merge-programs programs [who 'merge-programs])
  (when (null? programs)
    (error who "no source programs to merge"))
  (for-each (lambda (p) (check-program p who)) programs)
  (list ':program
        (cons ':code
              (list (apply append (map code-forms programs))))
        (cons ':data
              (apply append (map (lambda (p) (program-section p ':data)) programs)))
        (cons ':bss
              (apply append (map (lambda (p) (program-section p ':bss)) programs)))))

;; 从一组路径读取源码并合并。路径应已由调用方解析为绝对路径。
(define (read-source-programs paths [who 'read-source-programs]
                               #:root-policy [root-policy #f])
  (merge-programs
   (map (lambda (p) (read-source p #f #:root-policy root-policy)) paths)
   who))

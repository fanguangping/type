#lang racket
(require racket/list)

(provide shuttle)

;; ============================================================================
;; shuttle：列表分层展开与主变量替换
;; ============================================================================
;; 对输入表达式按深度优先、从左到右后序处理：
;; - 长度至少为 2 的列表节点产生一条输出；
;; - 子列表若递归求得主变量，则在父节点输出中被替换为该主变量；
;; - 长度不足 2 的列表没有主变量、不产生输出，在父节点中保留原样；
;; - 非列表节点作为叶子，主变量为自身，不产生输出。
(define (shuttle expr)
  ;; process 返回 (cons main outputs)
  ;;   main    : 该节点的主变量（第 2 个子元素的主变量，递归求得），不存在时为 #f
  ;;   outputs : 该节点及所有后代产生的输出列表（深度优先、从左到右的后序）
  (define (process node)
    (cond
      ;; 叶子：主变量是自身，无输出
      [(not (list? node)) (cons node '())]
      ;; 长度不足 2：无主变量，无输出
      [(< (length node) 2) (cons #f '())]
      ;; 正常列表
      [else
       (let* ([sub-results (map (lambda (e)
                                  (if (list? e)
                                      (process e)
                                      (cons e '())))
                                node)]
              [mains      (map car sub-results)]        ; 每个子元素的主变量
              [all-outs   (append* (map cdr sub-results))] ; 所有后代的输出
              [current-main (cadr mains)]               ; 本节点主变量 = 第 2 个子元素的主变量
              [new-elements
               (for/list ([e (in-list node)] [m (in-list mains)])
                 (if (list? e) (or m e) e))])           ; 子列表替换为主变量
         (cons current-main
               (append all-outs (list new-elements))))]))
  (cdr (process expr)))

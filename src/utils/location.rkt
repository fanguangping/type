#lang racket

(provide (all-defined-out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; 扫描器
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 扫描 S-表达式,收集所有满足谓词 pred? 的符号的路径
; Input:
;   sexp -> S-表达式
;   pred? -> 谓词函数,接受符号并返回布尔值
; Output: 哈希表,键为符号,值为该符号出现位置的所有物理路径列表
; Example:
;   (scanner '(a (b c) a) (lambda (x) (eq? x 'a))) 
;   => 返回哈希表,其中 'a 对应 '((0) (2))(假设索引从0开始)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (scanner sexp pred?)
  (define result (make-hash))   ; 用于收集结果的哈希表
  (let loop ([sexp sexp] [path '()])
    (cond
      [(and (symbol? sexp) (pred? sexp))
       ;; 找到一个目标符号,将当前路径添加到哈希表中
       (hash-update! result sexp
                     (lambda (prev) (cons (reverse path) prev))
                     '())]
      [(pair? sexp)
       ;; 递归遍历列表的每个元素,索引从 0 开始
       (for ([i (in-naturals)] [elem sexp])
         (loop elem (cons i path)))]
      [else (void)]))  ; 忽略其他类型(数字、字符串等)
  result)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; 定位器
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; 主函数:计算从源物理路径到目标物理路径的相对路径
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 计算从源物理路径到目标物理路径的相对导航路径,考虑占位符
;   placeholder? 用于判断节点是否为占位符(不计入逻辑索引)
; Input:
;   expr -> 根 S-表达式
;   src-phys -> 源物理路径(索引列表)
;   dst-phys -> 目标物理路径
;   placeholder? -> 占位符判断函数
; Output: 相对路径列表,元素为 'up 或逻辑索引
; Example:
;   假设 expr = '(a (b c) d),占位符? 恒为 #f
;   (location expr '(0) '(2)) => '(1 up?) 实际上需要根据具体实现
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (location expr src-phys dst-phys placeholder?)

  ;; 辅助函数:获取节点在给定父节点下的逻辑索引(忽略占位符)
  ;; 如果物理索引对应占位符,则返回 #f;否则返回逻辑索引
  (define (phys->logical parent phys-idx)
    (define children (if (pair? parent) parent '()))
    (let loop ([i 0] [logical 0])
      (cond
        [(= i phys-idx)
         (if (and (< i (length children)) (placeholder? (list-ref children i)))
             #f
             logical)]
        [(< i (length children))
         (loop (+ i 1)
               (if (placeholder? (list-ref children i))
                   logical
                   (+ logical 1)))]
        [else (error "物理索引超出范围")])))

  ;; 将物理路径转换为逻辑路径,允许最后一步为占位符
  ;; 返回两个值:逻辑路径列表和最终节点
  (define (physical->logical-path expr phys-path)
    (let loop ([node expr] [phys phys-path] [log-path '()])
      (if (null? phys)
          (values log-path node)
          (let* ([idx (car phys)]
                 [children (if (pair? node) node '())]
                 [next-node (list-ref children idx)])
            (if (null? (cdr phys))  ; 最后一步
                (let ([log-idx (phys->logical node idx)])
                  (if log-idx
                      (values (append log-path (list log-idx)) next-node)
                      (values (append log-path (list `(phys ,idx))) next-node)))
                (let ([log-idx (phys->logical node idx)])
                  (if (not log-idx)
                      (error "路径中间包含占位符,无效")
                      (loop next-node (cdr phys) (append log-path (list log-idx))))))))))

  ;; 计算两个逻辑路径的最长公共前缀
  (define (common-prefix a b)
    (cond
      [(or (null? a) (null? b)) '()]
      [(equal? (car a) (car b)) (cons (car a) (common-prefix (cdr a) (cdr b)))]
      [else '()]))
  
  (define-values (src-log src-node) (physical->logical-path expr src-phys))
  (define-values (dst-log dst-node) (physical->logical-path expr dst-phys))
  (define prefix (common-prefix src-log dst-log))
  (define len (length prefix))
  (define src-rest (list-tail src-log len))
  (define dst-rest (list-tail dst-log len))
  ;; 相对路径 = 向上步数 + 向下步数
  (append (make-list (length src-rest) 'up) dst-rest))

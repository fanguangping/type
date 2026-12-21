#lang racket

(provide (all-defined-out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; relocate-program: 重定位程序
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (relocate-program program label-definition? [skip-tags '()])
  ;; skip-tags 中的形式(如 :la-hi/:la-lo)整体跳过;链接工序已把代码标签的
  ;; 绝对地址写入 global,因此这些包装形式中的符号会在编码前直接求值。
  ;;
  ;; 步骤1: 遍历程序,收集标签定义位置和有效指令信息
  (define def-map (make-hash))          ; 标签名 -> 原始索引
  (define effective-indices '())         ; 有效指令的原始索引列表
  (define original->effective (make-hash)) ; 原始索引 -> 有效索引

  (let loop ((i 0) (eff 0))
    (when (< i (length program))
      (let ((item (list-ref program i)))
        (cond
          [(label-definition? item)
           ;; 标签定义,格式应为 (label name)
           (match item
             [(list 'label name)
              (hash-set! def-map name i)]
             [_ (error "无效的标签定义格式" item)])
           (loop (+ i 1) eff)]          ; 不增加有效索引
          [else
           ;; 有效指令
           (set! effective-indices (append effective-indices (list i)))
           (hash-set! original->effective i eff)
           (loop (+ i 1) (+ eff 1))]))))

  ;; 检查是否有标签定义但没有有效指令
  (when (and (not (hash-empty? def-map)) (null? effective-indices))
    (error "程序中没有有效指令,无法重定位标签"))

  ;; 步骤2: 为每个标签定义分配目标有效索引
  ;; 注意:多个标签可以紧邻并指向同一条后续指令(别名),不能让它们
  ;; 因为"该指令已被前一个标签使用"而顺延到下一条指令,否则引用偏移会错一条。
  (define def->target (make-hash))

  ;; 按原始索引排序标签定义
  (define sorted-defs
    (sort (hash->list def-map)
          (lambda (a b) (< (cdr a) (cdr b)))))

  (for-each (lambda (p)
              (define name (car p))
              (define raw-idx (cdr p))
              ;; 从定义之后查找第一条有效指令;所有紧邻标签共享该目标。
              (let loop ((j (+ raw-idx 1)))
                (cond
                  [(>= j (length program))
                   ;; 无有效指令,目标为有效指令总数(末尾)
                   (hash-set! def->target name (length effective-indices))]
                  [else
                   (let ((item (list-ref program j)))
                     (if (label-definition? item)
                         (loop (+ j 1))   ; 跳过其他标签定义
                         (hash-set! def->target name
                                    (hash-ref original->effective j))))])))
            sorted-defs)

  ;; 步骤3: 遍历程序,替换引用,生成新程序及映射
  (define replacement-map (make-hash))
  (define (process-item item raw-idx)
    (cond
      [(label-definition? item)
       ;; 标签定义本身保持不变
       item]
      [(and (pair? item) (symbol? (car item)) (memq (car item) skip-tags))
       ;; 取地址包装形式整体保留,目标符号交给 global 解析为绝对地址
       item]
      [(pair? item)
       ;; 指令:递归处理其每个子元素
       (for/list ([sub (in-list item)] [pos (in-naturals)])
         (process-sub sub (list raw-idx pos)))]
      [else
       ;; 原子(如数字、符号)按原样返回
       item]))

  (define (process-sub sub path)
    (cond
      [(and (pair? sub) (symbol? (car sub)) (memq (car sub) skip-tags))
       ;; 取地址包装形式内部的符号保持原样
       sub]
      [(pair? sub)
       ;; 子列表继续递归
       (for/list ([s (in-list sub)] [pos (in-naturals)])
         (process-sub s (append path (list pos))))]
      [(symbol? sub)
       ;; 符号:检查是否是标签引用
       (if (hash-has-key? def-map sub)
           (let* ((src-raw-idx (car path))   ; 当前指令的原始索引
                  (src-eff (hash-ref original->effective src-raw-idx))
                  (dst-eff (hash-ref def->target sub))
                  (offset (- dst-eff src-eff))
                  (marker (string->symbol (format "~a:~a" sub offset))))
             (hash-set! replacement-map marker offset)
             marker)
           sub)]
      [else sub]))

  (define new-program
    (for/list ([i (in-naturals)] [item program])
      (process-item item i)))

  new-program)

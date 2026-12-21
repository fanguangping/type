#lang racket

(provide (all-defined-out))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 判断对象是否为原子(非 pair 且非 null)
; Input:
;   x -> 任意对象
; Output: 如果 x 是原子则返回 #t,否则 #f
; Example:
;   (atom? 'a) => #t
;   (atom? '(a b)) => #f
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (atom? x)
  (not (or (pair? x) (null? x))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 安全地应用函数 f 到参数 t,如果 t 是空列表则直接返回空列表
; Input:
;   f -> 一个单参数函数
;   t -> 列表
; Output: 如果 t 为空则返回空列表,否则返回 (f t)
; Example:
;   (safe car '(a b c)) => 'a
;   (safe car '()) => '()
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (safe f t)
  (if (null? t) t
      (f t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 检查 sexp 的第一个元素是否为指定的符号 sym
; Input:
;   sexp -> 一个列表(S-表达式)
;   sym -> 符号
; Output: 如果 sexp 非空且其 car 等于 sym 则返回 #t,否则 #f
; Example:
;   (tag? '(in x) 'in) => #t
;   (tag? '(out y) 'in) => #f
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (tag? sexp sym)
  (equal? (safe car sexp) sym))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 根据变量名和个数生成一系列符号,格式为 var0, var1, ...
; Input:
;   var -> 基础符号
;   size -> 生成的个数
; Output: 符号列表
; Example:
;   (sym-seqs 'x 3) => '(x0 x1 x2)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (sym-seqs var size)
  (map (lambda (i)
         (string->symbol (string-append (symbol->string var) (~a i))))
       (range size)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 对列表的每个元素应用 f,然后将结果列表连接起来(flatten 一层)
; Input:
;   f -> 函数,接受一个元素并返回列表
;   lst -> 列表
; Output: 扁平化后的列表
; Example:
;   (flatmap (lambda (x) (list x x)) '(1 2)) => '(1 1 2 2)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (flatmap f lst)
  (apply append (map f lst)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 双列表版本的 flatmap,对 lst1 和 lst2 的对应元素应用 f
; Input:
;   f -> 函数,接受两个参数并返回列表
;   lst1 -> 列表
;   lst2 -> 列表
; Output: 扁平化后的列表
; Example:
;   (flatmap2 list '(a b) '(1 2)) => '((a 1) (b 2))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (flatmap2 f lst1 lst2)
  (apply append (map f lst1 lst2)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 收集所有以指定 tag 为第一个元素的子列表
; Input:
;   tag -> 符号标记
;   lst -> S-表达式
; Output: 所有匹配的子列表组成的列表
; Example:
;   (collect-tagged-code 'in '((in x) (out y) (in z))) => '((in x) (in z))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (collect-tagged-code tag lst)
  (define (walk node)
    (cond
      [(null? node) '()]
      [(pair? node)
       (let ([first (car node)]
             [rest (cdr node)])
         (append
          (if (and (pair? first) (eq? (car first) tag))
              (list first)
              '())
          (walk first)
          (walk rest)))]
      [else '()]))
  (walk lst))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 通用的树遍历函数,根据停止条件、叶子处理、分支处理进行递归
; Input:
;   sexp -> S-表达式
;   stop-p -> 停止条件谓词
;   leaf-p -> 叶子处理函数
;   branch-p -> 分支处理函数(将节点拆分为子节点列表)
;   ctl-num -> 递归深度控制(防止无限递归)
; Output: 遍历结果
; Example:
;   (walk '(a (b c)) atom? identity identity 10) => 保持不变
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (walk sexp stop-p leaf-p branch-p ctl-num)
  (if (= ctl-num 0)
      (error "failed")
      (if (stop-p sexp)
          (leaf-p sexp)
          (map (lambda (s) (walk s stop-p leaf-p branch-p (- ctl-num 1)))
               (branch-p sexp)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 在 S-表达式 sexp 中根据绑定列表进行符号替换
; Input:
;   sexp -> S-表达式
;   bindings -> 绑定列表,每个元素为 (原符号 新符号)
; Output: 替换后的新 S-表达式
; Example:
;   (walk-replace '(f x y) '((x a) (y b))) => '(f a b)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (walk-replace sexp bindings)
  (define (replace-with sexp binding)
    (walk sexp
          atom?
          (lambda (s)
            (if (equal? s (first binding))
                (second binding)
                s))
          identity
          1000))
  (foldr
   (lambda (bd s)
     (replace-with s bd))
   sexp bindings))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将符号 sym 中的子字符串 s 替换为 r 的字符串表示,并转回符号
; Input:
;   sym -> 原始符号
;   s -> 要替换的子串
;   r -> 替换的目标符号(其字符串形式)
; Output: 替换后的新符号
; Example:
;   (symbol-replace 'foo-bar "bar" 'baz) => 'foo-baz
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (symbol-replace sym s r)
  (string->symbol
   (string-replace
    (symbol->string sym) s (symbol->string r))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 从嵌套列表 nlist 中按照路径 path 获取所有值
;   nlist 是一个形如 ((key value) ...) 的嵌套结构,每个 value 可以是子列表
;   path 是一个符号列表,表示键的层次
; Input:
;   nlist -> 嵌套关联列表
;   path -> 路径列表
; Output: 匹配路径的所有叶子值组成的列表
; Example:
;   (define data '((a (b (1 2) (c 3))) (d 4)))
;   (get-values data '(a b)) => '(1 2)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (get-values nlist path)
  (cond
    ((null? nlist) '())
    ((null? path) '())
    (#t
     (let ((e (filter (lambda (t) (equal? (safe car t) (car path))) nlist)))
       (if e
           (if (= (length path) 1)
               (flatmap cdr e)
               (get-values (flatmap cdr e) (cdr path)))
           '())))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 在嵌套列表 nlist 中设置指定路径的值
; Input:
;   nlist -> 嵌套关联列表
;   path -> 路径列表
;   value -> 新值
; Output: 修改后的新嵌套列表
; Example:
;   (set-value '((a (b 1))) '(a b) 2) => '((a (b 2)))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (set-value nlist path value)
  (define (match-path-node? lst path-node)
    (and (list? lst)
         (tag? lst path-node)))
  (define (update lst pth new-value)
    (cons (if (match-path-node? lst (car pth))
              (list (car lst) new-value)
              lst)
          (cdr pth)))
  (cond
    ((null? nlist) nlist)
    ((null? path) nlist)
    (#t
     (map (lambda (node)
            (let* ((matched (match-path-node? node (car path)))
                   (cs (update node path value))
                   (upd (car cs))
                   (nextp (cdr cs))
                   (ended (null? nextp)))
              (if matched
                  (if ended
                      upd
                      (set-value node nextp value))
                  node)))
          nlist))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 向指定路径追加值,将原值和新值组合成列表
; Input:
;   nlist -> 嵌套关联列表
;   path -> 路径列表
;   value -> 要追加的值
; Output: 修改后的新嵌套列表
; Example:
;   (append-value '((a (b 1))) '(a b) 2) => '((a (b (1 2))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (append-value nlist path value)
  (let ((old (get-values nlist path)))
    ;; 新值始终作为单个元素追加;列表值不会展开。
    (set-value nlist path
               (append old (list value)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 根据重命名方案重命名嵌套列表中的符号
;   rename-schema 是一个列表,每个元素为 (path 新基础符号)
;   从 nlist 中取出路径对应的值,生成新符号列表,然后执行替换
; Input:
;   nlist -> 嵌套关联列表
;   rename-schema -> 重命名方案
; Output: 返回两个值的列表:新列表 和 替换绑定列表
; Example:
;   (rename '((a x y)) '(((a) z))) => (list '((a z0 z1)) '((x z0) (y z1)))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (rename nlist rename-schema)
  (if (null? nlist)
      (list '() '())
      (let ((bindings
             (flatmap (lambda (cfg)
                        (let* ((src (get-values nlist (car cfg)))
                               (dst (sym-seqs (cadr cfg) (length src))))
                          (map (lambda (s t) (list s t))
                               src
                               dst)))
                      rename-schema)))
        (list (walk-replace nlist bindings)
              bindings))))

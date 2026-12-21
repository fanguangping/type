#lang racket

(provide (all-defined-out))

;; 主函数:根据函数签名解析调用并绑定参数
;; 调用格式:
;;   (call name)                     - 无 in/out 子句的函数
;;   (call name (arg ...))           - 只有 in 或只有 out 的函数
;;   (call name (arg ...) (var ...)) - 既有 in 又有 out 的函数
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 根据函数定义解析调用表达式,返回参数绑定列表
;   func-def 格式: (function name [in (param ...)] [out (param ...)] body)
;   call-expr 格式: (call name [args] [vars]),具体见上
; Input:
;   func-def -> 函数定义列表
;   call-expr -> 调用表达式
; Output: 绑定列表,每个元素为 (形参 . 实参) 或 (形参 . 变量)
; Example:
;   (bind-call '(function foo (in (x y)) body) '(call foo (1 2))) 
;   => '((x . 1) (y . 2))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (bind-call func-def call-expr)
  ;; 解析函数定义,返回 (name in-params out-params body has-in? has-out?)
  (define (parse-func-def expr)
    (match expr
      [(list 'function name rest ...)
       (define (parse rest in out has-in? has-out?)
         (match rest
           ['() (error "函数定义缺少 body")]
           [(cons (cons 'in params) rest1)
            (if (not has-in?)
                (let ((real-params (if (and (pair? params) (list? (car params)))
                                       (car params)   ; 处理 (in (x y)) 形式
                                       params)))      ; 处理 (in x y) 形式
                  (parse rest1 real-params out #t has-out?))
                (error "重复的 in 子句"))]
           [(cons (cons 'out params) rest1)
            (if (not has-out?)
                (let ((real-params (if (and (pair? params) (list? (car params)))
                                       (car params)
                                       params)))
                  (parse rest1 in real-params has-in? #t))
                (error "重复的 out 子句"))]
           [else (values name in out (car rest) has-in? has-out?)]))
       (parse rest '() '() #f #f)]
      [_ (error "无效的函数定义")]))
  
  (define-values (fname in-params out-params body has-in? has-out?) (parse-func-def func-def))

  (define (match-call)
    (match call-expr
      [(list 'call cname)
       (unless (eq? fname cname) (error "函数名不匹配"))
       (cond
         [(and (not has-in?) (not has-out?)) '()]
         [else (error "调用格式不匹配:函数需要参数列表")])]
      [(list 'call cname args)
       (unless (eq? fname cname) (error "函数名不匹配"))
       (unless (list? args) (error "参数应为列表"))
       (cond
         [(and has-in? (not has-out?))
          (unless (= (length args) (length in-params))
            (error "输入参数个数不匹配"))
          (for/list ([param in-params] [arg args])
            (cons param arg))]
         [(and has-out? (not has-in?))
          (unless (= (length args) (length out-params))
            (error "输出参数个数不匹配"))
          (for/list ([param out-params] [var args])
            (cons param var))]
         [else (error "调用格式不匹配:函数需要两个列表或无需列表")])]
      [(list 'call cname in-args out-vars)
       (unless (eq? fname cname) (error "函数名不匹配"))
       (unless (and (list? in-args) (list? out-vars))
         (error "调用参数应为列表"))
       (cond
         [(and has-in? has-out?)
          (unless (= (length in-args) (length in-params))
            (error "输入参数个数不匹配"))
          (unless (= (length out-vars) (length out-params))
            (error "输出参数个数不匹配"))
          (append
           (for/list ([param in-params] [arg in-args])
             (cons param arg))
           (for/list ([param out-params] [var out-vars])
             (cons param var)))]
         [else (error "调用格式不匹配:函数不应提供两个列表")])]
      [_ (error "无效的调用表达式")]))
  (match-call))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 根据函数签名匹配函数实例,生成变量绑定列表。签名可包含任意数量的关键字参数,
;              每个关键字对应实例中的一个同名子列表。剩余的实例元素作为 body。
;   签名格式: (name [#:keyword1 var1] [#:keyword2 var2] ... body-var)
;           其中每个 #:keyword 后必须跟一个符号变量,最后必须有一个 body 变量。
;   实例格式: (name [keyword1 (expr...)] [keyword2 (expr...)] ... body-exprs...)
;           其中 keyword 子列表以符号开头,body-exprs 为剩余所有元素。
; Input:
;   signature -> 签名列表
;   instance  -> 实例列表
; Output: 绑定列表,每个元素为 (变量 表达式)
; Example:
;   (match-signature '(foo #:in x #:out y body)
;                    '(foo (in (a b)) (out (c)) (add a b)))
;   => '((x (in (a b))) (y (out (c))) (body ((add a b))))
;
;   (match-signature '(bar #:arg a #:opt b body)
;                    '(bar (arg (1 2)) (opt (3)) (display a) (display b)))
;   => '((a (arg (1 2))) (b (opt (3))) (body ((display a) (display b))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (match-signature signature instance)
  ;; 解析签名,返回 (函数名 关键字-变量映射列表 body-变量)
  (define (parse-signature sig)
    (match sig
      [(list name args ...)
       (let loop ([args args] [kw-vars '()] [body-var #f])
         (cond
           [(null? args)
            (if body-var
                (values name (reverse kw-vars) body-var)
                (error "签名中缺少 body 变量"))]
           [(keyword? (car args))  ; 如 #:in
            (if (and (pair? (cdr args)) (symbol? (cadr args)))
                (let* ((kw-str (keyword->string (car args)))
                       (kw (string->symbol kw-str))  ; 转为符号 'in
                       (var (cadr args)))
                  (loop (cddr args) (cons (cons kw var) kw-vars) body-var))
                (error (format "签名中 ~a 后应跟一个符号变量" (car args))))]
           [else
            ;; 剩余部分作为 body 变量,只允许一个符号
            (if body-var
                (error "签名中 body 部分只能有一个变量")
                (loop (cdr args) kw-vars (car args)))]))]
      [_ (error "无效的签名格式")]))

  ;; 解析实例,返回 (函数名 剩余部分列表)
  (define (parse-instance inst)
    (match inst
      [(list name rest ...) (values name rest)]
      [_ (error "无效的实例格式")]))

  (define-values (sig-name sig-kw-vars sig-body-var) (parse-signature signature))
  (define-values (inst-name inst-rest) (parse-instance instance))

  (unless (eq? sig-name inst-name)
    (error (format "函数名不匹配: 签名是 ~a, 实例是 ~a" sig-name inst-name)))

  ;; 从 inst-rest 中提取关键字子列表,剩余部分作为 body
  (define kw-expr-map (make-hasheq))
  (define body-parts '())
  (let loop ((rest inst-rest))
    (cond
      [(null? rest)
       (set! body-parts (reverse body-parts))]
      [(and (pair? (car rest)) (symbol? (caar rest)))
       (let* ((item (car rest))
              (kw (caar rest)))
         (if (assoc kw sig-kw-vars)  ; 如果该关键字在签名中
             (begin
               (hash-set! kw-expr-map kw item)
               (loop (cdr rest)))
             (begin
               (set! body-parts (cons item body-parts))
               (loop (cdr rest)))))]
      [else
       (set! body-parts (cons (car rest) body-parts))
       (loop (cdr rest))]))

  ;; 检查签名中要求的关键字在实例中是否存在
  (for ([kw-var (in-list sig-kw-vars)])
    (define kw (car kw-var))
    (unless (hash-has-key? kw-expr-map kw)
      (error (format "实例中缺少 ~a 子列表" kw))))

  ;; 构建绑定列表,按签名顺序添加关键字绑定,最后添加 body 绑定
  (define bindings
    (append
     (for/list ([kw-var (in-list sig-kw-vars)])
       (define kw (car kw-var))
       (define var (cdr kw-var))
       (list var (hash-ref kw-expr-map kw)))
     (list (list sig-body-var body-parts))))
  bindings)

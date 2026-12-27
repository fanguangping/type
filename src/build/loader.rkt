#lang racket

;; ============================================================================
;; 规则与源码加载器 (rule loader)
;; ============================================================================
;; 统一处理示例构建器中重复出现的注释剥离与 S 表达式读取逻辑。
;; 注释约定:首元素与末元素均为以 * 开头/结尾的符号,例如 (*** 说明 ***)。
;; 只使用基础 Scheme/Racket 过程,兼容 Racket 7.5。

(require "env.rkt")

(provide remove-comments
         file->sexps
         file->sexp
         read-source
         read-rules
         relative->path-string
         path-string->path
         (struct-out root-policy)
         read-root-config
         apply-source-policy)

;; 规则根策略数据结构：
;; forbid-prefixes/forbid-symbols/allow-symbols 为字符串列表；
;; escapes 为 (源前缀 . 解码前缀) 的列表，按配置顺序匹配。
(struct root-policy (forbid-prefixes forbid-symbols allow-symbols escapes)
  #:transparent)

;; 安全取第一个/最后一个元素。
(define (safe-first t) (if (null? t) #f (car t)))
(define (safe-last t) (if (null? t) #f (car (reverse t))))

(define (symbol-prefix? sym prefix)
  (and (symbol? sym)
       (string-prefix? (symbol->string sym) prefix)))

(define (symbol-suffix? sym suffix)
  (and (symbol? sym)
       (string-suffix? (symbol->string sym) suffix)))

;; 判断一个 S 表达式是否为注释。
(define (comment? sexp)
  (and (list? sexp)
       (symbol-prefix? (safe-first sexp) "*")
       (symbol-suffix? (safe-last sexp) "*")))

;; 递归遍历 S 表达式并剥除注释节点。ctl-num 为递归深度上限。
(define (remove-comments sexp [ctl-num 5000])
  (define (walk node depth)
    (if (<= depth 0)
        (error 'remove-comments "recursion limit exceeded")
        (if (not (list? node))
            node
            (map (lambda (child) (walk child (- depth 1)))
                 (filter (lambda (child) (not (comment? child))) node)))))
  (walk sexp ctl-num))

;; 读取文件中所有顶层 S 表达式,并剥除注释。
(define (file->sexps path)
  (remove-comments
   (call-with-input-file path
     (lambda (in) (port->list read in)))))

;; 读取文件中的第一个顶层 S 表达式,并剥除注释。
(define (file->sexp path)
  (let ([forms (file->sexps path)])
    (if (null? forms)
        (error 'file->sexp "no S-expression in ~a" path)
        (car forms))))

;; ---------------------------------------------------------------------------
;; Source-level include resolution.
;; ---------------------------------------------------------------------------

(define (include-leaf-forms x)
  (cond
    [(and (pair? x) (symbol? (car x))
          (memq (car x) '(:program :code :data :bss :readonly)))
     (append* (map include-leaf-forms (cdr x)))]
    [(and (pair? x) (pair? (car x)))
     (append* (map include-leaf-forms x))]
    [else (list x)]))

;; ---------------------------------------------------------------------------
;; 规则根与源码符号策略
;; ---------------------------------------------------------------------------

(define (root-config-fail path fmt . args)
  (error 'root-config "~a: ~a" path (apply format fmt args)))

(define (string-list-root-field path key values)
  (for ([value (in-list values)])
    (unless (string? value)
      (root-config-fail path "~a expects string values, got ~s" key value))
    (when (string=? value "")
      (root-config-fail path "~a must not be empty" key)))
  values)

(define (parse-source-symbols path form)
  (define prefixes '())
  (define symbols '())
  (define allows '())
  (define escapes '())
  (for ([entry (in-list (cdr form))])
    (unless (and (list? entry) (pair? entry))
      (root-config-fail path "bad source-symbols option: ~s" entry))
    (define key (car entry))
    (define args (cdr entry))
    (case key
      [(forbid-prefix)
       (when (null? args)
         (root-config-fail path "forbid-prefix expects at least one string"))
       (set! prefixes
             (append prefixes
                     (string-list-root-field path 'forbid-prefix args)))]
      [(forbid-symbol)
       (when (null? args)
         (root-config-fail path "forbid-symbol expects at least one string"))
       (set! symbols
             (append symbols
                     (string-list-root-field path 'forbid-symbol args)))]
      [(allow-symbol)
       (when (null? args)
         (root-config-fail path "allow-symbol expects at least one string"))
       (set! allows
             (append allows
                     (string-list-root-field path 'allow-symbol args)))]
      [(escape)
       (unless (and (= (length args) 2)
                    (string? (car args))
                    (string? (cadr args))
                    (not (string=? (car args) ""))
                    (not (string=? (cadr args) "")))
         (root-config-fail path
                           "escape expects (escape 源码前缀 解码前缀) with non-empty strings, got ~s"
                           entry))
       (set! escapes (append escapes (list (cons (car args) (cadr args)))))]
      [else
       (root-config-fail path "unknown source-symbols option: ~s" key)]))
  (root-policy prefixes symbols allows escapes))

;; 读取规则根文件 ruleset/root.scm。
(define (read-root-config path)
  (define path-str (if (path? path) (path->string path) path))
  (define form (file->sexp path-str))
  (unless (and (list? form) (pair? form) (eq? (car form) 'root))
    (root-config-fail path-str "expected (root ...), got ~s" form))
  (define version-seen? #f)
  (define version #f)
  (define source-form #f)
  (define source-seen? #f)
  (for ([entry (in-list (cdr form))])
    (unless (and (list? entry) (pair? entry))
      (root-config-fail path-str "bad root option: ~s" entry))
    (case (car entry)
      [(version)
       (when version-seen?
         (root-config-fail path-str "duplicate version option"))
       (unless (and (= (length entry) 2) (integer? (cadr entry)))
         (root-config-fail path-str "version expects one integer, got ~s" entry))
       (set! version-seen? #t)
       (set! version (cadr entry))]
      [(source-symbols)
       (when source-seen?
         (root-config-fail path-str "duplicate source-symbols option"))
       (set! source-seen? #t)
       (set! source-form entry)]
      [else
       (root-config-fail path-str "unknown root option: ~s" (car entry))]))
  (unless version-seen?
    (root-config-fail path-str "missing version option"))
  (unless (= version 1)
    (root-config-fail path-str "unsupported root version ~s" version))
  (unless source-seen?
    (root-config-fail path-str "missing source-symbols option"))
  (parse-source-symbols path-str source-form))

;; 对源码 S-表达式应用规则根：先解码转义符号，再检查禁用符号。
;; 未传规则根时原样返回，保持旧调用兼容。
(define (apply-source-policy form policy [source-path #f])
  (if (not policy)
      form
      (let ([path (cond
                    [(not source-path) "<source>"]
                    [(path? source-path) (path->string source-path)]
                    [else source-path])]
            [prefixes (root-policy-forbid-prefixes policy)]
            [symbols (root-policy-forbid-symbols policy)]
            [allows (root-policy-allow-symbols policy)]
            [escapes (root-policy-escapes policy)])
        (define (rewrite-symbol sym)
          (define text (symbol->string sym))
          (define escape
            (findf (lambda (entry)
                     (string-prefix? text (car entry)))
                   escapes))
          (if escape
              (string->symbol
               (string-append (cdr escape)
                              (substring text (string-length (car escape)))))
              (cond
                [(member text allows) sym]
                [(member text symbols)
                 (error 'root-source
                        "~a: forbidden source symbol ~s (forbid-symbol)"
                        path text)]
                [else
                 (define bad-prefix
                   (findf (lambda (prefix) (string-prefix? text prefix))
                          prefixes))
                 (if bad-prefix
                     (error 'root-source
                            "~a: forbidden source symbol ~s (forbid-prefix ~s)"
                            path text bad-prefix)
                     sym)])))
        (define (walk node)
          (cond
            [(symbol? node) (rewrite-symbol node)]
            [(pair? node) (cons (walk (car node)) (walk (cdr node)))]
            [(vector? node) (list->vector (map walk (vector->list node)))]
            [else node]))
        (walk form))))

(define (expand-source-includes node current-file stack seen root-policy)
  (cond
    [(and (pair? node) (eq? (car node) 'include))
     (unless (and (= (length node) 2) (string? (cadr node)))
       (error 'include "bad include form: ~s" node))
     (define rel (cadr node))
     (define dir (path-only (string->path current-file)))
     (define p (if (absolute-path? rel) (string->path rel) (build-path dir rel)))
     (define target (simplify-path (path->complete-path p)))
     (define target-str (path->string target))
     (unless (file-exists? target)
       (error 'include "include file not found: ~a" rel))
     (when (member target-str stack)
       (error 'include "include cycle detected: ~a" rel))
     (if (hash-has-key? seen target-str)
         '()
         (let* ([_ (hash-set! seen target-str #t)]
                [raw (apply-source-policy (file->sexp target-str)
                                          root-policy
                                          target-str)]
                [expanded
                 (expand-source-includes raw target-str (cons target-str stack)
                                         seen root-policy)])
           (append* (map include-leaf-forms expanded))))]
    [(list? node)
     (list
      (append* (map (lambda (c)
                      (expand-source-includes c current-file stack seen root-policy))
                    node)))]
    [else (list node)]))

;; 读取源文件,返回其程序形式,例如 (:program ...)。
;; 可选 seen 用于多文件构建时对共享 include 去重。
;; #:root-policy 为规则根策略；对每个源码/include 文件应用一次。
(define (read-source path
                     [seen #f]
                     #:root-policy [root-policy #f])
  (define seen* (or seen (make-hash)))
  (define abs (path->string (simplify-path (path->complete-path path))))
  (define raw (apply-source-policy (file->sexp abs) root-policy abs))
  (define expanded (expand-source-includes raw abs (list abs) seen* root-policy))
  (cond
    [(null? expanded) '(:program)]
    [(null? (cdr expanded)) (car expanded)]
    [else (cons ':program expanded)]))

;; 展开规则文件中的顶层 (include "path") 形式。
(define (expand-rule-includes forms current-file stack)
  (append*
   (map (lambda (form)
          (cond
            [(and (pair? form) (eq? (car form) 'include))
             (unless (and (= (length form) 2) (string? (cadr form)))
               (error 'include "bad include form: ~s" form))
             (define rel (cadr form))
             (define dir (path-only (string->path current-file)))
             (define p (if (absolute-path? rel) (string->path rel) (build-path dir rel)))
             (define target (simplify-path (path->complete-path p)))
             (define target-str (path->string target))
             (unless (file-exists? target)
               (error 'include "include file not found: ~a" rel))
             (when (member target-str stack)
               (error 'include "include cycle detected: ~a" rel))
             (expand-rule-includes (file->sexps target-str) target-str
                                   (cons target-str stack))]
            [else (list form)]))
        forms)))

;; 把多个顶层 (rules ...) 形式合并为单个 (rules ...)，放在首位。
(define (merge-rule-forms forms)
  (define children
    (append*
     (map (lambda (f)
            (if (and (pair? f) (eq? (car f) 'rules)) (cdr f) '()))
          forms)))
  (define others
    (filter (lambda (f) (not (and (pair? f) (eq? (car f) 'rules)))) forms))
  (append (list (cons 'rules children)) others))

;; 读取规则文件,返回 translate 所需的规则列表,形如 ((rules ...))。
;; 支持顶层 (include "path")，路径相对于当前规则文件。
(define (read-rules path)
  (define abs (path->string (simplify-path (path->complete-path path))))
  (define forms (expand-rule-includes (file->sexps abs) abs (list abs)))
  (merge-rule-forms forms))


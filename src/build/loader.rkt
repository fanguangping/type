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
         path-string->path)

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

(define (expand-source-includes node current-file stack seen)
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
                [raw (file->sexp target-str)]
                [expanded
                 (expand-source-includes raw target-str (cons target-str stack) seen)])
           (append* (map include-leaf-forms expanded))))]
    [(list? node)
     (list
      (append* (map (lambda (c)
                      (expand-source-includes c current-file stack seen))
                    node)))]
    [else (list node)]))

;; 读取源文件,返回其程序形式,例如 (:program ...)。
;; 可选 seen 用于多文件构建时对共享 include 去重。
(define (read-source path [seen #f])
  (define seen* (or seen (make-hash)))
  (define abs (path->string (simplify-path (path->complete-path path))))
  (define raw (file->sexp abs))
  (define expanded (expand-source-includes raw abs (list abs) seen*))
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


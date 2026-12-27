#lang racket

(provide translate
         eval-atom
         lookup-binding
         handle-list
         preprocess-source
         postprocess-source
         initialize-global-bindings
         rule-selector-from-trie
         *type-version*)

(require racket/runtime-path)
(require "processors.rkt")
(require "../utils/log.rkt")
(require "../utils/base.rkt")
(require "../utils/state.rkt")
(require "plugins.rkt")
(require "../utils/trie.rkt")

;; ============================================================================
;; 版本信息
;; ============================================================================

;; 版本号唯一来源为 src/info.rkt。
;; 使用基础 read 解析 (define version "..."),兼容 Racket 7.5 的 info.rkt 限制。
(define-runtime-path info-file "../info.rkt")

(define (read-version-from-info path)
  (if (file-exists? path)
      (call-with-input-file path
        (lambda (in)
          ;; 跳过 "#lang info" 行
          (read-line in)
          (let loop ()
            (let ([form (read in)])
              (cond
                [(eof-object? form) "0.0.0"]
                [(and (pair? form)
                      (eq? (car form) 'define)
                      (pair? (cdr form))
                      (eq? (cadr form) 'version)
                      (pair? (cddr form))
                      (string? (caddr form)))
                 (caddr form)]
                [else (loop)])))))
      "0.0.0"))

(define *type-version* (read-version-from-info info-file))

;; ============================================================================
;; 辅助函数:规则构建与选择
;; ============================================================================

(define (bind-rule rule-type sexp)
  (case rule-type
    ('processor sexp)
    ('plugin (plugin (second sexp)))
    ('source-transformer (cons 'lambda (cdr sexp)))
    ('mapping (cons global-init-notation sexp))
    ('function (cons 'lambda (cdr sexp)))
    ('macro sexp)))

(define (build-rules sexp)
  (define trie (make-trie))
  (if (equal? (caar sexp) 'rules)
      (map (lambda (r)
             (map (lambda (t)
                    (let ((key (car t))
                          (def (bind-rule (car r) t)))
                      (trie-insert! trie (symbol->string key) (cons (car r) def))))
                  (cdr r)))
           (cdar sexp))
      #f)
  trie)

(define (rule-selector-from-trie trie)
  (lambda (rule-tag)
    (if (symbol? rule-tag)
        (trie-search trie (symbol->string rule-tag))
        (cons #f '()))))

;; ============================================================================
;; 辅助函数:全局初始化
;; ============================================================================

(define (initialize-global-bindings mappings rule-selector)
  (first (global-init-handler mappings rule-selector '() '())))

;; ============================================================================
;; 辅助函数:源文件预处理/后处理
;; ============================================================================

;; upgrade 外提标记:统一保留结构标记,源码中禁止使用。
(define upgrade-tag ':<-)

(define (check-upgrade-rule p)
  (when (and (pair? p) (eq? (first p) 'upgrade))
    (define tag (and (>= (length p) 3) (third p)))
    (unless (eq? tag upgrade-tag)
      (error 'build
             "upgrade 外提标记必须是 ~a,实际为 ~a"
             upgrade-tag tag))))

(define (check-reserved-symbols form)
  (define (walk x)
    (cond
      [(symbol? x)
       (when (eq? x upgrade-tag)
         (error 'translate
                "~a 是保留结构标记,不能出现在源码中" x))]
      [(pair? x)
       (cond
         [(eq? (car x) 'quote) (void)]
         [else (for-each walk x)])]
      [else (void)]))
  (walk form))

(define (process-source-with-rules src tag rules)
  (define ns (make-base-namespace))
  (define ps (get-values rules (list 'rules 'processor tag)))
  (for-each check-upgrade-rule ps)
  (foldr
   (lambda (p source)
     (let ((proc (processor (first p)))
           (s (apply (eval (second p) ns) (list source)))
           (rule (third p)))
       (apply proc
              (list s
                    (if (symbol? rule) rule
                        (eval rule ns))))))
   src
   ps))

(define (preprocess-source source rules)
  (process-source-with-rules source 'pre rules))

(define (postprocess-source source rules)
  (process-source-with-rules source 'post rules))

;; ============================================================================
;; 辅助函数:表达式求值与绑定
;; ============================================================================

;; 绑定项既可能是规则 mapping 产生的正规二元组 (name value),也可能是
;; 链接工序写入的数据符号点对 (name . value)。两种形式都取绑定的值。
(define (binding-value pair)
  (cond ((not pair) #f)
        ((pair? (cdr pair)) (cadr pair))
        (else (cdr pair))))

(define (lookup-binding sym local global)
  (let ((lr (assoc sym local)))
    (if lr (binding-value lr)
        (let ((gr (assoc sym global)))
          (if gr (binding-value gr)
              sym)))))

(define (eval-atom atm local global)
  (cond
    ((null? atm) '())
    ((not (symbol? atm)) atm)
    (else (lookup-binding atm local global))))

;; ============================================================================
;; 辅助函数:列表遍历与规则应用
;; ============================================================================

(define (handle-list walk-fn nodes local global)
  (define res '())
  (define new-local local)
  (define new-global global)
  (for/list ((n nodes))
    (let ((result (walk-fn n new-local new-global 100)))  ; 只传4个参数
      (unless (null? (first result))
        (set! res (append res (list (first result)))))
      (set! new-local (second result))
      (set! new-global (third result))))
  (list res new-local new-global))

(define (apply-plugin-or-rule node rule-selector local global ctrl-num walk-fn original-source)
  (define tag (car node))
  (define plg (plugin tag))
  (define rul (rule-selector tag))
  (define rtp (if rul (car rul) '()))
  
  (if plg
      (apply plg (list node rule-selector local global))
      (if rul
          (case rtp
            ('function
             (eval-handler node rule-selector local global))
            ('source-transformer
             (eval-handler (list (list source-notation node original-source) rule-selector local global)))
            ('macro
             (let ((r (macro-expand-handler node rule-selector local global)))
               (walk-fn (first r) (second r) (third r) (sub1 ctrl-num))))  ; 只传4个参数
            (else
             (handle-list walk-fn node local global)))
          (handle-list walk-fn node local global))))

;; ============================================================================
;; 主遍历函数(递归)
;; ============================================================================

(define (walk-node node local global ctrl-num rule-selector original-source)
  (if (= ctrl-num 0)
      (error "Translation recursion limit exceeded")
      (cond
        ((null? node)
         (list '() local global))
        ((list? node)
         (define (walk-next n l g d) 
           (walk-node n l g d rule-selector original-source))  ; 只接受4个参数,original-source 由闭包捕获
         (apply-plugin-or-rule node rule-selector local global ctrl-num walk-next original-source))
        (else
         ;; 局部绑定值可能是尚未展开的语法列表（由 `:` 计算并通过 `:<-` 插入）。
         ;; 在同一轮递归遍历它，保证同一作用域内的状态标记与宏展开顺序一致。
         (define lr (and (symbol? node) (assoc node local)))
         (if (and lr (pair? (binding-value lr)))
             (let ([res (walk-node (binding-value lr) '() global
                                   (sub1 ctrl-num) rule-selector original-source)])
               (list (first res) local (third res)))
             (list (eval-atom node local global) local global))))))

;; ============================================================================
;; 固定点遍历(直到无变化)
;; ============================================================================

(define (fixed-point-walk source global rule-selector original-source)
  (let loop ((current source) (current-global global))
    (let ((result (walk-node current '() current-global 100 rule-selector original-source)))
      (if (equal? (first result) current)
          result
          (loop (first result) (third result))))))

;; ============================================================================
;; 主翻译函数(对外接口)
;; #:state 为可选的跨阶段状态值；返回值依次为 (最终源码 全局绑定 新状态)。
;; 状态在本次遍历内写入独立状态盒，失败时不会污染调用方持有的旧状态。
(define (translate source global rules #:state [state '()])
  (log-print "[translate]" source)
  (prepare-function-rules! rules)
  (define trie (build-rules rules))
  (define rule-selector (rule-selector-from-trie trie))
  (define mappings (get-values rules '(rules mapping)))
  (define preprocessed (preprocess-source source rules))
  (check-reserved-symbols preprocessed)
  (define global-env (append global (initialize-global-bindings mappings rule-selector)))
  (define state-box (box state))
  (parameterize ([current-stage-state state-box]
                 [current-rule-runtime (box #f)])
    (define walked (fixed-point-walk preprocessed global-env rule-selector source))
    (define final (postprocess-source (first walked) rules))
    (list final (third walked) (unbox state-box))))


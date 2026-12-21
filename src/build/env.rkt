#lang racket

(provide (all-defined-out))

;; 把字符串路径转为 path 值。
(define (path-string->path p)
  (if (path? p) p (string->path p)))

;; 若 p 为相对路径,则以 base-dir 为基准解析;绝对路径原样返回字符串。
(define (relative->path-string base-dir p)
  (define path (path-string->path p))
  (path->string
   (if (absolute-path? path)
       path
       (build-path (path-string->path base-dir) path))))

;; ============================================================================
;; 工序公共工具 (process utilities)
;; ============================================================================
;; 构建环境与工序选项都是关联表,这里提供统一的存取函数。

;; 在关联表中取值。
(define (env-ref env key [default #f])
  (let ([pair (assoc key env)])
    (if pair (cdr pair) default)))

;; 设置关联表中的值(存在则替换,否则追加到头部)。
(define (env-set env key value)
  (let ([pair (assoc key env)])
    (if pair
        (map (lambda (e) (if (eq? (car e) key) (cons key value) e)) env)
        (cons (cons key value) env))))

;; 用函数更新关联表中的值。
(define (env-update env key f [default #f])
  (env-set env key (f (env-ref env key default))))

;; 在工序选项中取值。
(define (options-ref opts key [default #f])
  (let ([pair (assoc key opts)])
    (if pair (cdr pair) default)))

;; 取选项中的路径,并相对 base-dir 解析。
(define (resolve-option-path base-dir opts key [default #f])
  (let ([value (options-ref opts key default)])
    (and value (relative->path-string base-dir value))))

;; 解析 (rules ...) 路径:若声明了 rules-root,相对规则路径以它为基准,
;; 否则相对 base-dir 解析;绝对路径原样使用。rules-root 本身也相对 base-dir。
(define (resolve-rules-path base-dir opts)
  (define value (options-ref opts 'rules))
  (and value
       (let* ([root (options-ref opts 'rules-root #f)]
              [root-dir (if root
                            (relative->path-string base-dir root)
                            base-dir)])
         (relative->path-string root-dir value))))

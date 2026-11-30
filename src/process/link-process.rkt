#lang racket

;; ============================================================================
;; 链接工序 (link process)
;; ============================================================================
;; 先按规则翻译一遍(与翻译工序相同),再从结果中提取符号表与重定位项,
;; 写入构建环境的 'symbols / 'relocs,供后续包装工序使用。
;; 同时支持布局 DSL(layout ...),用于描述段基址/入口/对齐,替代手写 kernel.ld。
;;
;; 本期为最小实现:在单个程序内完成解析;多目标文件的 'targets 已预留。

(require "../translate-system.rkt")
(require "../rule-loader.rkt")
(require "process-utils.rkt")
(require "symbol-tools.rkt")

(provide link-process
         parse-layout-dsl)

;; emit 选项可以是单个符号或一个符号列表。
(define (emit-symbols emit)
  (cond [(null? emit) '()]
        [(symbol? emit) (list emit)]
        [else emit]))

(define (translate-source env rules-path)
  (define rules (read-rules rules-path))
  (define result (translate (env-ref env 'source)
                            (env-ref env 'global '())
                            rules))
  (env-set (env-set env 'source (first result)) 'global (second result)))

;; ---------------------------------------------------------------------------
;; 布局 DSL (layout ...)
;; ---------------------------------------------------------------------------
;; 形式:
;;   (layout
;;     (entry _start)
;;     (base #x08000000)
;;     (align #x1000)
;;     (section .text (align 4) (from code))
;;     (section .rodata (align 4) (from rodata))
;;     (section .data (align 4) (at #x20000000) (from data))
;;     (section .bss (align 4) (from bss)))
;;
;; 语义:
;;   entry/base/align 为顶层属性。
;;   section 描述段顺序与属性;at 指定 VMA(默认沿前一段顺延),from 指定 env 源键。
;;   未声明 layout 时,保持现有 wrap-elf 默认行为。

(define (layout-prop form key [default #f])
  (let ([p (findf (lambda (x) (and (pair? x) (eq? (car x) key))) form)])
    (if (and p (pair? (cdr p))) (cadr p) default)))

(define (parse-section form)
  (unless (and (pair? form) (eq? (car form) 'section) (pair? (cdr form)))
    (error 'link-process "bad layout section: ~s" form))
  (define name (cadr form))
  (define props (cddr form))
  (list (cons 'name name)
        (cons 'align (layout-prop props 'align 4))
        (cons 'at (layout-prop props 'at #f))
        (cons 'from (layout-prop props 'from #f))
        (cons 'flags (layout-prop props 'flags #f))))

(define (parse-layout-dsl form)
  ;; 接受 (layout ...) 或 option-list->alist 解包后的 body ((entry ...) ...)
  (define body
    (cond [(and (pair? form) (eq? (car form) 'layout)) (cdr form)]
          [(and (pair? form) (pair? (car form))) form]
          [else (error 'link-process "expected (layout ...), got: ~s" form)]))
  (define sections
    (map parse-section
         (filter (lambda (x) (and (pair? x) (eq? (car x) 'section))) body)))
  (list (cons 'entry (layout-prop body 'entry #f))
        (cons 'base (layout-prop body 'base #f))
        (cons 'align (layout-prop body 'align #f))
        (cons 'sections sections)))

(define (layout->env env layout)
  (define entry (env-ref (list layout) 'entry #f))
  ;; layout is alist; use assoc directly
  (define e (let ([p (assoc 'entry layout)]) (and p (cdr p))))
  (define b (let ([p (assoc 'base layout)]) (and p (cdr p))))
  (define a (let ([p (assoc 'align layout)]) (and p (cdr p))))
  (let* ([env1 (env-set env 'layout layout)]
         [env2 (if e (env-set env1 'entry e) env1)]
         [env3 (if b (env-set env2 'load-addr b) env2)]
         [env4 (if a (env-set env3 'align a) env3)])
    env4))

(define (link-process env options)
  (define rules-path
    (resolve-option-path (env-ref env 'base-dir) options 'rules))
  (define layout-form (options-ref options 'layout #f))

  (define translated
    (if rules-path
        (translate-source env rules-path)
        env))
  (define program (env-ref translated 'source))
  (define emit (emit-symbols (options-ref options 'emit '())))
  (define with-linked (env-set translated 'linked program))
  (define with-symbols
    (if (memq 'symbols emit)
        (env-set with-linked 'symbols (collect-labels program))
        with-linked))
  (define with-relocs
    (if (memq 'relocs emit)
        (env-set with-symbols 'relocs (collect-relocations program))
        with-symbols))
  (if layout-form
      (layout->env with-relocs (parse-layout-dsl layout-form))
      with-relocs))

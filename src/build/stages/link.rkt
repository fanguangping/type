#lang racket

;; ============================================================================
;; 链接工序 (link process)
;; ============================================================================
;; 先按规则翻译一遍(与翻译工序相同),再从结果中提取符号表与重定位项,
;; 写入构建环境的 'symbols / 'relocs,供后续包装工序使用。
;; 同时支持布局 DSL(layout ...),用于描述段基址/入口/对齐,替代手写 kernel.ld。
;;
;; 多文件源码在进入本工序前已由 build 合并为单个 (:program ...)。本工序会:
;;   - 重定位代码标签;
;;   - 计算 .data / .bss 布局;
;;   - 把数据符号的绝对地址加入 global,供编码层 la 使用;
;;   - 把数据符号写入 ELF 符号表。

(require "../../engine/translate.rkt")
(require "../loader.rkt")
(require "../env.rkt")
(require "../memory.rkt")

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
                            rules
                            #:state (env-ref env 'state '())))
  (env-set (env-set (env-set env 'source (first result))
                    'global (second result))
           'state (third result)))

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
  (define e (let ([p (assoc 'entry layout)]) (and p (cdr p))))
  (define b (let ([p (assoc 'base layout)]) (and p (cdr p))))
  (define a (let ([p (assoc 'align layout)]) (and p (cdr p))))
  (let* ([env1 (env-set env 'layout layout)]
         [env2 (if e (env-set env1 'entry e) env1)]
         [env3 (if b (env-set env2 'load-addr b) env2)]
         [env4 (if a (env-set env3 'align a) env3)])
    env4))

(define (align-up n a)
  (if (or (not (integer? a)) (<= a 1))
      n
      (* a (quotient (+ n a -1) a))))

(define (link-word-size env options)
  (define class (options-ref options 'class (env-ref env 'class 32)))
  (unless (memv class '(32 64))
    (error 'link-process "class must be 32 or 64, got ~s" class))
  (quotient class 8))

(define (program-code-size program)
  (* 4 (length (filter instruction-form? (program-code program)))))

(define (check-duplicate-symbols names who)
  (define seen (make-hash))
  (for ([name (in-list names)])
    (when (hash-has-key? seen name)
      (error who "duplicate symbol across code and data: ~a" name))
    (hash-set! seen name #t)))

(define (link-process env options)
  (define rules-path
    (resolve-rules-path (env-ref env 'base-dir) options))
  (define layout-form (options-ref options 'layout #f))
  (define layout (and layout-form (parse-layout-dsl layout-form)))
  (define base (or (and layout (cdr (assoc 'base layout)))
                   (env-ref env 'load-addr #f)
                   0))

  (define translated
    (if rules-path
        (translate-source env rules-path)
        env))
  (define program (env-ref translated 'source))
  (define emit (emit-symbols (options-ref options 'emit '())))
  (define word-size (link-word-size translated options))
  (define code-size (program-code-size program))
  (define data-offset (align-up code-size word-size))
  (define data-base (+ base data-offset))
  (define data-layout
    (layout-program-data program #:word-size word-size #:who 'link-process))
  (define data-bytes (data-layout-bytes data-layout))
  (define bss-size (cdr (assoc 'bss-size data-layout)))
  (define data-addresses (data-symbol-addresses data-layout data-base))
  (define global (env-ref translated 'global '()))
  (define labels (collect-labels program))
  (define code-addresses
    (map (lambda (p) (cons (strip-offset (car p)) (+ base (cadr p)))) labels))

  (check-duplicate-symbols
   (append (map (lambda (p) (strip-offset (car p))) labels)
           (map car data-addresses))
   'link-process)

  ;; 代码标签与数据符号的绝对地址都写入 global,编码层的 la 据此生成
  ;; 同一个地址的 lui/addi;分支和跳转仍由 relocate-program 生成相对标记。
  (define global-with-data
    (let loop ([g global] [addrs (append code-addresses data-addresses)])
      (if (null? addrs)
          g
          (let ([name (caar addrs)])
            (when (assoc name g)
              (error 'link-process "symbol conflicts with global binding: ~a" name))
            (loop (cons (car addrs) g) (cdr addrs))))))

  (define with-linked (env-set translated 'linked program))
  (define with-data-layout
    (env-set
     (env-set
      (env-set with-linked 'data-layout
               (append data-layout
                       (list (cons 'code-size code-size)
                             (cons 'data-offset data-offset)
                             (cons 'data-addr data-base))))
      'data data-bytes)
     'bss-size bss-size))
  (define with-global (env-set with-data-layout 'global global-with-data))
  (define with-symbols
    (if (memq 'symbols emit)
        (env-set with-global 'symbols
                 (append (collect-labels program)
                         (data-elf-symbols data-layout data-base)))
        with-global))
  (define with-relocs
    (if (memq 'relocs emit)
        (env-set with-symbols 'relocs (collect-relocations program))
        with-symbols))
  (if layout (layout->env with-relocs layout) with-relocs))

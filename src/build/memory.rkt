#lang racket

;; ============================================================================
;; 内存布局与符号提取工具 (memory tools)
;; ============================================================================
;; 从程序提取符号/重定位信息,并完成数据段与 .bss 布局。

(require racket/string
         "source.rkt")

(provide strip-offset
         instruction-form?
         program-code
         collect-labels
         collect-relocations
         program-data-forms
         program-bss-forms
         layout-program-data
         data-layout-bytes
         data-layout-symbols
         data-symbol-addresses
         data-elf-symbols)

;; ============================================================================
;; 符号与重定位提取工具 (symbol tools)
;; ============================================================================
;; 从链接后的 S 表达式程序中提取标签地址与 call 重定位信息。
;; 这些结果是「链接工序」的产物,交给后续「包装工序」序列化,
;; 使包装器无需反向解析源码。

;; 去掉 "label:offset" 中的 ":offset" 后缀。
(define (strip-offset sym)
  (if (symbol? sym)
      (string->symbol (first (string-split (symbol->string sym) ":")))
      sym))

;; label/global/note 不占用指令槽。
(define (instruction-form? form)
  (not (and (list? form) (pair? form)
            (memq (first form) '(label global note)))))

;; 展开源码中可能出现的「文件内代码块」一层包装,但不拆开真正的指令形式。
;; 指令形式的 car 是算符符号(如 label/li/call),代码块的 car 则是另一个列表。
(define (flatten-code-forms forms)
  (cond [(null? forms) '()]
        [(and (pair? (car forms)) (pair? (caar forms)))
         (append (flatten-code-forms (car forms))
                 (flatten-code-forms (cdr forms)))]
        [else
         (cons (car forms) (flatten-code-forms (cdr forms)))]))

;; 取程序中的代码形式列表。程序形如 (:program (:code ...) (:data ...))。
(define (program-code program)
  (if (and (list? program) (>= (length program) 2))
      (flatten-code-forms (second program))
      '()))

;; 收集标签偏移,每条指令 4 字节。
;; 返回 ((name value) ...),name 为符号,value 为字节偏移。
(define (collect-labels program)
  (let loop ([forms (program-code program)] [index 0] [acc '()])
    (cond [(null? forms) (reverse acc)]
          [(and (list? (car forms)) (pair? (car forms))
                (eq? (first (car forms)) 'label))
           (loop (cdr forms) index
                 (cons (list (strip-offset (second (car forms))) (* index 4))
                       acc))]
          [(instruction-form? (car forms))
           (loop (cdr forms) (+ index 1) acc)]
          [else (loop (cdr forms) index acc)])))

;; 收集 call 指令的重定位项。R_RISCV_CALL = 18。
;; 返回 ((offset symbol type addend) ...)。
(define (collect-relocations program #:type [type 18] #:addend [addend 0])
  (let loop ([forms (program-code program)] [index 0] [acc '()])
    (cond [(null? forms) (reverse acc)]
          [(and (list? (car forms)) (pair? (car forms))
                (eq? (first (car forms)) 'call))
           (loop (cdr forms) (+ index 1)
                 (cons (list (* index 4)
                             (strip-offset (second (car forms)))
                             type addend)
                       acc))]
          [(instruction-form? (car forms))
           (loop (cdr forms) (+ index 1) acc)]
          [else (loop (cdr forms) index acc)])))

;; ============================================================================
;; 数据段工具 (data tools)
;; ============================================================================
;; 把 TYPE 源码中的 (:data ...) / (:bss ...) 声明转换为字节串与符号地址。
;;
;; 支持的声明:
;;   (:align n)                  将当前偏移对齐到 n
;;   (:byte name b1 b2 ...)      写入字节,name 为可引用的符号
;;   (:word name w1 w2 ...)      写入 32 位小端字,自动按 word-size 对齐
;;   (:string name "text")       写入 UTF-8 字节及结尾 NUL
;;   (:const forms ...)          只读数据容器,递归展开
;;   (:rodata forms ...)         同上
;;
;; .bss 段声明:
;;   (:space name size)          保留 size 字节零初始化空间,不写入 .bin
;;   (:bss name size)            同 :space
;;
;; 布局约定:
;;   .data 紧跟 code,按 word-size 对齐;
;;   .bss 紧跟 .data,按 word-size 对齐,但不写入 .bin。
;;   所有符号偏移都相对于 .data 起点。

(define (program-data-forms program)
  (program-section program ':data))

(define (program-bss-forms program)
  (program-section program ':bss))

;; 向上对齐 n 到 a 的倍数。
(define (align-up n a)
  (if (or (not (integer? a)) (<= a 1))
      n
      (* a (quotient (+ n a -1) a))))

(define (integer->le-bytes n size who)
  (unless (integer? n)
    (error who "data value must be an integer, got: ~s" n))
  (define mask (sub1 (expt 2 (* 8 size))))
  (define v (bitwise-and n mask))
  (list->bytes
   (for/list ([i (in-range size)])
     (bitwise-and (arithmetic-shift v (- (* 8 i))) #xFF))))

(define (value->byte v who)
  (cond [(char? v) (char->integer v)]
        [(integer? v) v]
        [else (error who "byte value must be an integer or char, got: ~s" v)]))

(define (name-and-values args who)
  (if (and (pair? args) (symbol? (car args)))
      (cons (car args) (cdr args))
      (cons #f args)))

(define (check-name! name seen who)
  (when name
    (when (hash-has-key? seen name)
      (error who "duplicate data symbol: ~a" name))
    (hash-set! seen name #t)))

;; 在给定起始偏移上放置一组已初始化声明。
;; 返回 (values items end-offset)，items 中每项为符号表条目。
(define (layout-initialized forms #:word-size [word-size 4]
                           #:start [start 0] #:who [who 'layout-program-data]
                           #:seen [seen (make-hash)])
  (define offset start)
  (define end start)
  (define items '())
  (define (emit! name size bs)
    (check-name! name seen who)
    (define at offset)
    (set! offset (+ offset size))
    (set! end offset)
    (when name
      (set! items (cons (list (cons 'name name)
                              (cons 'offset at)
                              (cons 'size size)
                              (cons 'initialized? #t)
                              (cons 'bytes bs)
                              (cons 'kind 'data))
                        items))))
  (let loop ([fs forms])
    (unless (null? fs)
      (define form (car fs))
      (cond
        [(and (list? form) (pair? form) (eq? (car form) ':align))
         (unless (and (= (length form) 2) (integer? (cadr form)) (> (cadr form) 0))
           (error who "bad (:align n): ~s" form))
         (set! offset (align-up offset (cadr form)))]
        [(and (list? form) (pair? form) (memq (car form) '(:const :rodata :initialized)))
         (loop (append (cdr form) (cdr fs)))]
        [(and (list? form) (pair? form) (eq? (car form) ':byte))
         (define nv (name-and-values (cdr form) who))
         (define bs (list->bytes (map (lambda (v) (value->byte v who)) (cdr nv))))
         (emit! (car nv) (bytes-length bs) bs)]
        [(and (list? form) (pair? form) (eq? (car form) ':word))
         (set! offset (align-up offset word-size))
         (define nv (name-and-values (cdr form) who))
         (define bs
           (apply bytes-append
                  (map (lambda (v) (integer->le-bytes v word-size who)) (cdr nv))))
         (emit! (car nv) (bytes-length bs) bs)]
        [(and (list? form) (pair? form) (eq? (car form) ':string))
         (define args (cdr form))
         (unless (null? args)
           (define name (if (and (pair? args) (symbol? (car args))) (car args) #f))
           (define text (if name (and (pair? (cdr args)) (cadr args)) (car args)))
           (unless (string? text)
             (error who "bad (:string name \"text\"): ~s" form))
           (define bs (bytes-append (string->bytes/utf-8 text) (bytes 0)))
           (emit! name (bytes-length bs) bs))]
        [else
         (error who "unsupported data declaration: ~s" form)])
      (loop (cdr fs))))
  (values (reverse items) end))

;; 放置 .bss 声明。起始偏移为 .data 结束后的对齐位置。
(define (layout-uninitialized forms #:word-size [word-size 4]
                             #:start [start 0] #:who [who 'layout-program-data]
                             #:seen [seen (make-hash)])
  (define offset start)
  (define items '())
  (let loop ([fs forms])
    (unless (null? fs)
      (define form (car fs))
      (cond
        [(and (list? form) (pair? form) (eq? (car form) ':align))
         (unless (and (= (length form) 2) (integer? (cadr form)) (> (cadr form) 0))
           (error who "bad (:align n): ~s" form))
         (set! offset (align-up offset (cadr form)))]
        [(and (list? form) (pair? form) (memq (car form) '(:space :bss)))
         (unless (and (>= (length form) 3)
                      (symbol? (cadr form))
                      (integer? (caddr form))
                      (>= (caddr form) 0))
           (error who "bad (~a name size): ~s" (car form) form))
         (define name (cadr form))
         (define size (caddr form))
         (check-name! name seen who)
         (set! items (cons (list (cons 'name name)
                                 (cons 'offset offset)
                                 (cons 'size size)
                                 (cons 'initialized? #f)
                                 (cons 'bytes (make-bytes size 0))
                                 (cons 'kind 'bss))
                           items))
         (set! offset (+ offset size))]
        [else
         (error who "unsupported bss declaration: ~s" form)])
      (loop (cdr fs))))
  (values (reverse items) offset))

;; 计算一个程序的完整数据布局。
(define (layout-program-data program #:word-size [word-size 4]
                             #:who [who 'layout-program-data])
  (define data-forms (program-data-forms program))
  (define bss-forms (program-bss-forms program))
  (define seen (make-hash))
  (define-values (data-items data-end)
    (layout-initialized data-forms #:word-size word-size #:who who #:seen seen))
  (define bss-start (align-up data-end word-size))
  (define-values (bss-items bss-end)
    (layout-uninitialized bss-forms #:word-size word-size
                          #:start bss-start #:who who #:seen seen))
  (define bs (make-bytes data-end 0))
  (for ([item (in-list data-items)])
    (bytes-copy! bs (cdr (assoc 'offset item)) (cdr (assoc 'bytes item)) 0
                 (cdr (assoc 'size item))))
  (list (cons 'items (append data-items bss-items))
        (cons 'data-size data-end)
        (cons 'data-bytes bs)
        (cons 'bss-start bss-start)
        (cons 'bss-end bss-end)
        (cons 'bss-size (- bss-end bss-start))
        (cons 'word-size word-size)))

;; 从布局中取字节串。.bss 不进入其中。
(define (data-layout-bytes layout)
  (cdr (assoc 'data-bytes layout)))

;; 符号偏移表 ((name . offset) ...)，相对于 .data 起点。
(define (data-layout-symbols layout)
  (for/list ([item (in-list (cdr (assoc 'items layout)))]
             #:when (cdr (assoc 'name item)))
    (cons (cdr (assoc 'name item)) (cdr (assoc 'offset item)))))

;; 把符号偏移转换为绝对地址。base 是 .data 的加载地址。
(define (data-symbol-addresses layout base)
  (for/list ([p (in-list (data-layout-symbols layout))])
    (cons (car p) (+ base (cdr p)))))

;; 生成 elf-process 可消费的符号条目:
;;   (name value bind type shndx size)
(define (data-elf-symbols layout base)
  (for/list ([item (in-list (cdr (assoc 'items layout)))]
             #:when (cdr (assoc 'name item)))
    (list (cdr (assoc 'name item))
          (+ base (cdr (assoc 'offset item)))
          'global
          'object
          (if (cdr (assoc 'initialized? item)) 'data 'bss)
          (cdr (assoc 'size item)))))

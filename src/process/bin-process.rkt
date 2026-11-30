#lang racket

;; ============================================================================
;; BIN 包装工序 (wrap-bin process)
;; ============================================================================
;; 直接把 TYPE 构建环境中的代码/数据状态包装为原始二进制镜像(.bin)。
;; 不读取 ELF 产物，也不调用任何外部转换工具。
;;
;; 输入状态:
;;   'code       必需，encode 工序产生的代码字节串
;;   'data       可选，已初始化数据字节串；.bss 不写入 .bin
;;   'load-addr  可选，加载地址；通常由 layout DSL 的 base 提供
;;   'layout     可选，布局 DSL 解析结果
;;   'class      可选，32/64；默认 32
;;
;; 输出镜像布局与 ELF 可执行文件的内存布局一致:
;;   [0, text-size)                        code
;;   [text-size, align(text-size, word))   零填充（仅 data 非空时）
;;   [aligned, aligned + data-size)         data
;;
;; 选项:
;;   (output "kernel.bin")    必需，输出路径
;;   (class 32)               可选，覆盖 env 中的 'class
;;   (load-addr #x08000000)   可选，覆盖 env 'load-addr / layout base

(require racket/file
         "process-utils.rkt")

(provide bin-process
         type-code->bin-bytes)

;; 向上对齐 n 到 a 的倍数。
(define (align-up n a)
  (if (or (not (integer? a)) (<= a 1))
      n
      (* a (quotient (+ n a -1) a))))

(define (normalize-class class)
  (unless (integer? class)
    (error 'wrap-bin "class must be an integer, got ~s" class))
  (unless (memv class '(32 64))
    (error 'wrap-bin "class must be 32 or 64, got ~a" class))
  class)

(define (class-word class)
  (quotient class 8))

(define (ensure-bytes who name value)
  (unless (bytes? value)
    (error who "~a must be bytes, got ~s" name value))
  value)

(define (layout-ref env key default)
  (define layout (env-ref env 'layout #f))
  (if (and layout (pair? layout))
      (let ([p (assoc key layout)])
        (if p (cdr p) default))
      default))

(define (bin-load-addr env options)
  (options-ref options 'load-addr
               (or (env-ref env 'load-addr #f)
                   (layout-ref env 'base #f))))

(define (bin-class env options)
  (normalize-class
   (options-ref options 'class
                (or (env-ref env 'class #f) 32))))

;; 从 TYPE 自己的 code/data 状态构造 .bin 字节串。
(define (type-code->bin-bytes code data
                              #:class [class 32]
                              #:load-addr [load-addr #f])
  (define class* (normalize-class class))
  (define code* (ensure-bytes 'type-code->bin-bytes 'code code))
  (define data* (ensure-bytes 'type-code->bin-bytes 'data data))
  (unless (or (not load-addr) (and (integer? load-addr) (>= load-addr 0)))
    (error 'type-code->bin-bytes
           "load-addr must be a non-negative integer or #f, got ~s"
           load-addr))
  (define text-size (bytes-length code*))
  (define data-size (bytes-length data*))
  ;; 没有已初始化数据时不需要补对齐；未初始化的 .bss 不进入 .bin。
  (define data-offset
    (if (zero? data-size) text-size (align-up text-size (class-word class*))))
  (define padding (- data-offset text-size))
  (define bin-bytes (bytes-append code* (make-bytes padding 0) data*))
  (when load-addr
    (define end-addr (+ load-addr (bytes-length bin-bytes)))
    (when (> end-addr (expt 2 class*))
      (error 'type-code->bin-bytes
             "image exceeds ~a-bit address space: ~a..~a"
             class* load-addr end-addr)))
  bin-bytes)

;; 记录镜像的内存布局，便于构建后验证 .bin 与 layout DSL 一致。
(define (make-bin-layout code-size data-size class load-addr)
  (define data-offset
    (if (zero? data-size) code-size (align-up code-size (class-word class))))
  (list (cons 'load-addr load-addr)
        (cons 'text-size code-size)
        (cons 'data-size data-size)
        (cons 'data-offset data-offset)
        (cons 'data-addr (and load-addr (+ load-addr data-offset)))
        (cons 'size (+ data-offset data-size))))

(define (bin-process env options)
  (define output
    (resolve-option-path (env-ref env 'base-dir) options 'output))
  (unless output
    (error 'wrap-bin "missing (output ...) option"))

  (define code (env-ref env 'code #f))
  (unless code
    (error 'wrap-bin "missing 'code bytes in env; run encode before wrap-bin"))
  (define data (env-ref env 'data (bytes)))
  (define class (bin-class env options))
  (define load-addr (bin-load-addr env options))
  (define bin-bytes
    (type-code->bin-bytes code data
                          #:class class
                          #:load-addr load-addr))
  (define layout
    (make-bin-layout (bytes-length code) (bytes-length data) class load-addr))

  (make-directory* (or (path-only output) (current-directory)))
  (with-output-to-file output #:exists 'replace #:mode 'binary
    (lambda ()
      (write-bytes bin-bytes)
      (void)))

  (env-set
   (env-set
    (env-set
     (env-set
      (env-update env 'artifacts (lambda (old) (append old (list output))) '())
      'bin output)
     'bin-bytes bin-bytes)
    'bin-layout layout)
   'bin-load-addr load-addr))

#lang racket

;; ============================================================================
;; 编码工序 (encode process)
;; ============================================================================
;; 把 32 位二进制字符串列表转换为字节串,为包装工序准备 'code。
;; 若构建环境中还没有 'data(例如没有 link 工序),则从源码的
;; (:data ...) / (:bss ...) 声明直接生成数据字节和 .bss 大小。

(require "../wrapper/elf-file-wrapper.rkt")
(require "process-utils.rkt")
(require "symbol-tools.rkt")
(require "data-tools.rkt")

(provide encode-process)

(define (encode-word-size env options)
  (define explicit (options-ref options 'word-size #f))
  (cond [explicit explicit]
        [else
         (define class (options-ref options 'class (env-ref env 'class 32)))
         (unless (memv class '(32 64))
           (error 'encode-process "class must be 32 or 64, got ~s" class))
         (quotient class 8)]))

(define (encode-process env options)
  (define from-key (options-ref options 'from 'source))
  (define to-key (options-ref options 'to 'code))
  (define value (env-ref env from-key '()))
  ;; 若来源是 (:program (code...) ...) 程序形式,取其中的代码段。
  (define program? (and (pair? value) (eq? (car value) ':program)))
  (define code-strings (if program? (program-code value) value))
  (define with-code (env-set env to-key (code-strings->bytes code-strings)))
  (define current-data (env-ref with-code 'data #f))
  (define-values (with-data with-bss)
    (if (or current-data (not program?))
        (values with-code with-code)
        (let* ([layout (layout-program-data value
                                            #:word-size (encode-word-size with-code options)
                                            #:who 'encode-process)]
               [bytes (data-layout-bytes layout)]
               [bss-size (cdr (assoc 'bss-size layout))])
          (values (env-set with-code 'data bytes)
                  (env-set (env-set with-code 'data bytes) 'bss-size bss-size)))))
  with-bss)

#lang racket

(require rackunit
         rackunit/text-ui
         "../src/process/source-tools.rkt"
         "../src/process/data-tools.rkt")

;; ============================================================================
;; 多文件源码合并测试
;; ============================================================================

(define source-tool-tests
  (test-suite
   "source tools tests"

   (test-case "merge-programs 按文件顺序拼接 code/data/bss"
     (define a '(:program (:code (a1 a2)) (:data (:byte x 1)) (:bss)))
     (define b '(:program (:code (b1)) (:data (:word y 2)) (:bss (:space z 4))))
     (check-equal? (merge-programs (list a b))
                   '(:program
                     (:code (a1 a2 b1))
                     (:data (:byte x 1) (:word y 2))
                     (:bss (:space z 4)))))

   (test-case "merge-programs 拒绝非 (:program ...) 源码"
     (check-exn exn:fail?
                (lambda () (merge-programs (list '(x))))))))

;; ============================================================================
;; 数据段布局测试
;; ============================================================================

(define simple-program
  '(:program
    (:code (label start) (li a0 1))
    (:data (:string msg "hi") (:word seed #x12345678))
    (:bss (:space counter 4))))

(define data-layout-tests
  (test-suite
   "data layout tests"

   (test-case "layout-program-data 生成字节串、符号偏移和 bss 大小"
     (define layout (layout-program-data simple-program))
     (check-equal? (data-layout-bytes layout)
                   (bytes (char->integer #\h) (char->integer #\i) 0 0
                          #x78 #x56 #x34 #x12))
     (check-equal? (cdr (assoc 'data-size layout)) 8)
     (check-equal? (cdr (assoc 'bss-start layout)) 8)
     (check-equal? (cdr (assoc 'bss-size layout)) 4)
     (check-equal? (data-layout-symbols layout)
                   '((msg . 0) (seed . 4) (counter . 8))))

   (test-case "data-symbol-addresses 加上 .data 基址"
     (define layout (layout-program-data simple-program))
     (check-equal? (data-symbol-addresses layout #x08000004)
                   '((msg . #x08000004)
                     (seed . #x08000008)
                     (counter . #x0800000C))))

   (test-case "data-elf-symbols 生成 data/bss 符号条目"
     (define layout (layout-program-data simple-program))
     (check-equal? (data-elf-symbols layout 4)
                   (list (list 'msg 4 'global 'object 'data 3)
                         (list 'seed 8 'global 'object 'data 4)
                         (list 'counter 12 'global 'object 'bss 4))))

   (test-case ":align 在数据声明之间插入填充"
     (define program
       '(:program
         (:code)
         (:data (:byte a 1) (:align 8) (:byte b 2))
         (:bss)))
     (define layout (layout-program-data program))
     (check-equal? (data-layout-bytes layout)
                   (bytes 1 0 0 0 0 0 0 0 2))
     (check-equal? (data-layout-symbols layout)
                   '((a . 0) (b . 8))))

   (test-case "重复数据符号报错"
     (define program
       '(:program
         (:code)
         (:data (:byte same 1) (:byte same 2))
         (:bss)))
     (check-exn exn:fail?
                (lambda () (layout-program-data program))))

   (test-case "不支持的数据声明报错"
     (define program
       '(:program
         (:code)
         (:data (:quad bad 1 2 3 4))
         (:bss)))
     (check-exn exn:fail?
                (lambda () (layout-program-data program))))))

(run-tests (test-suite "Data and source tools tests"
                       source-tool-tests
                       data-layout-tests))

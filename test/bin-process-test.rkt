#lang racket

(require rackunit
         rackunit/text-ui
         racket/file
         "../src/process/bin-process.rkt"
         "../src/process/process-utils.rkt")

;; ============================================================================
;; 测试辅助
;; ============================================================================

(define (with-temp-bin thunk)
  (define dir
    (build-path (find-system-path 'temp-dir)
                (format "type-bin-process-test-~a" (random 1000000))))
  (make-directory* dir)
  (dynamic-wind
   void
   (lambda () (thunk dir))
   (lambda () (when (directory-exists? dir) (delete-directory/files dir)))))

;; ============================================================================
;; 纯 TYPE .bin 构造测试
;; ============================================================================

(define bin-builder-tests
  (test-suite
   "type-code->bin-bytes tests"

   (test-case "只有代码时 .bin 与 code 字节完全一致"
     (define code (bytes 1 2 3 4 5 6 7))
     (check-equal? (type-code->bin-bytes code (bytes) #:class 32) code))

   (test-case "有数据时按字长插入零填充"
     (define code (bytes 1 2 3 4 5))
     (define data (bytes #xAA #xBB #xCC))
     (check-equal? (type-code->bin-bytes code data #:class 32)
                   (bytes 1 2 3 4 5 0 0 0 #xAA #xBB #xCC)))

   (test-case "64 位 class 按 8 字节对齐"
     (define code (bytes 1 2 3))
     (define data (bytes 9))
     (check-equal? (type-code->bin-bytes code data #:class 64)
                   (bytes 1 2 3 0 0 0 0 0 9)))

   (test-case "load-addr 越界时报错"
     (check-exn exn:fail?
                (lambda ()
                  (type-code->bin-bytes (bytes 1 2 3 4) (bytes)
                                        #:class 32
                                        #:load-addr #xFFFFFFFF))))))

;; ============================================================================
;; wrap-bin 工序测试
;; ============================================================================

(define bin-process-tests
  (test-suite
   "wrap-bin process tests"

   (test-case "wrap-bin 直接使用 env 的 code/data/layout 生成 .bin"
     (with-temp-bin
      (lambda (dir)
        (define env
          (list (cons 'base-dir (path->string dir))
                (cons 'code (bytes 1 2 3 4 5))
                (cons 'data (bytes #xAA))
                (cons 'layout '((entry . _start)
                                (base . #x08000000)
                                (align . #x1000)
                                (sections . ())))
                (cons 'artifacts '())))
        (define next (bin-process env '((output . "kernel.bin"))))
        (define output (build-path dir "kernel.bin"))
        (define expected (bytes 1 2 3 4 5 0 0 0 #xAA))
        (check-equal? (file->bytes output) expected)
        (check-equal? (env-ref next 'bin-bytes) expected)
        (check-equal? (env-ref next 'bin) (path->string output))
        (check-equal? (env-ref next 'artifacts) (list (path->string output)))
        (check-equal? (env-ref next 'bin-layout)
                      '((load-addr . #x08000000)
                        (text-size . 5)
                        (data-size . 1)
                        (data-offset . 8)
                        (data-addr . #x08000008)
                        (size . 9))))))

   (test-case "wrap-bin 的 load-addr 选项覆盖 layout base"
     (with-temp-bin
      (lambda (dir)
        (define env
          (list (cons 'base-dir (path->string dir))
                (cons 'code (bytes 1 2 3 4))
                (cons 'data (bytes 7 8))
                (cons 'layout '((base . #x08000000) (sections . ())))))
        (define next
          (bin-process env '((output . "kernel.bin") (load-addr . #x20000000))))
        (check-equal? (env-ref next 'bin-load-addr) #x20000000)
        (check-equal? (cdr (assoc 'data-addr (env-ref next 'bin-layout)))
                      #x20000004))))

   (test-case "wrap-bin 缺少 code 时报错"
     (with-temp-bin
      (lambda (dir)
        (check-exn exn:fail?
                   (lambda ()
                     (bin-process
                      (list (cons 'base-dir (path->string dir)))
                      '((output . "kernel.bin"))))))))))

(run-tests (test-suite "BIN process tests"
                       bin-builder-tests
                       bin-process-tests))

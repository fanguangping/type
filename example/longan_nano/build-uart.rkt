#lang racket

;; 构建 Longan Nano UART Hello World 示例，并验证 wrap-bin 的纯 TYPE 输出。

(require rackunit
         racket/runtime-path
         (file "../../src/build-system.rkt"))

(define-runtime-path repo-root-path "../..")
(define repo-root (simplify-path repo-root-path))
(define demo-dir
  (build-path repo-root "example" "longan_nano" "uart_helloworld"))

(define result (build-file (build-path demo-dir "build.scm")))

;; 本示例没有已初始化数据段，因此 .bin 应与最终 code 字节完全一致。
(check-equal? (env-ref result 'bin-bytes) (env-ref result 'code))

(printf "ok ~a~n" (env-ref result 'artifacts '()))
(printf "bin=~a bytes, load=~a~n"
        (bytes-length (env-ref result 'bin-bytes))
        (env-ref result 'bin-load-addr))

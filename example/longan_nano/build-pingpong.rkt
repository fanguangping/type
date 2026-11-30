#lang racket

;; 构建 Longan Nano UART ping/pong 示例，并验证 wrap-bin 的纯 TYPE 输出。

(require rackunit
         racket/list
         racket/runtime-path
         (file "../../src/build-system.rkt"))

(define-runtime-path repo-root-path "../..")
(define repo-root (simplify-path repo-root-path))
(define demo-dir
  (build-path repo-root "example" "longan_nano" "uart_pingpong"))

(define result (build-file (build-path demo-dir "build.scm")))

;; 本示例没有已初始化数据段，因此 .bin 应与最终 code 字节完全一致。
(define code-bytes (env-ref result 'code))
(check-equal? (env-ref result 'bin-bytes) code-bytes)

;; 回归检查：RISC-V B 型指令布局为 imm|rs2|rs1|funct3|imm|opcode。
;; kernel.scm 中的 (branch>= s0 t2 ...) 必须编码成 rs1=s0(8), rs2=t2(7)；
;; 若误写成 rs1=t2, rs2=s0，条件会反转成 4>=s0，导致 ping 被判为 unknown。
(define (word-at bs i)
  (integer-bytes->integer bs #f #f (* 4 i) (* 4 (add1 i))))
(define (bge-word? w)
  (and (= (bitwise-and w #x7f) #b1100011)
       (= (bitwise-and (arithmetic-shift w -12) #b111) #b101)))
(define (bge-rs1 w) (bitwise-and (arithmetic-shift w -15) #x1f))
(define (bge-rs2 w) (bitwise-and (arithmetic-shift w -20) #x1f))
(define words
  (for/list ([i (in-range (quotient (bytes-length code-bytes) 4))])
    (word-at code-bytes i)))
(check-not-false
 (findf (lambda (w)
          (and (bge-word? w) (= (bge-rs1 w) 8) (= (bge-rs2 w) 7)))
        words)
 "branch>= s0 t2 must encode rs1=s0, rs2=t2")

(printf "ok ~a~n" (env-ref result 'artifacts '()))
(printf "bin=~a bytes, load=~a~n"
        (bytes-length (env-ref result 'bin-bytes))
        (env-ref result 'bin-load-addr))

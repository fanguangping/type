(rules
 (processor
  (post
   (upgrade (lambda (x) x) :<-)))
 (function
  (:putc-forms (chars)
               (let loop ([cs chars] [acc '()])
                 (if (null? cs)
                     acc
                     (loop (cdr cs)
                           (append acc
                                   (list (list 'li 'a0 (char->integer (car cs)))
                                         (list 'call 'uart_putc))))))))
 (macro
  (li           (rd imm)
                (: high (arithmetic-shift (+ imm #x800) -12))
                (: low  (- imm (arithmetic-shift high 12)))
                (:<- ((lui rd (arithmetic-shift high 12)) (addi rd rd low))))
  ;; 把字符串展开为逐字节 uart_putc 调用，避免依赖 data 段。
  (puts         (str)
                (: forms (:putc-forms (string->list str)))
                (:<- forms))
  (let          (x imm)       (li x imm))
  (*** Longan Nano/GD32VF103: 无仿真退出设备，直接自旋 ***)
  (:-quit    ()    (:<- ((label mvp-spin)
                          (jump mvp-spin))))))
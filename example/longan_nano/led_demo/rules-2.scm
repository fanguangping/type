(rules
 (processor
  (post
   (upgrade (lambda (x) x) :<-)))
 (macro
  (li           (rd imm)
                (: high (arithmetic-shift (+ imm #x800) -12))
                (: low  (- imm (arithmetic-shift high 12)))
                (:<- ((lui rd (arithmetic-shift high 12)) (addi rd rd low))))
  (let          (x imm)       (li x imm))
  (*** Longan Nano/GD32VF103: 无仿真退出设备，直接自旋 ***)
  (:-quit    ()    (:<- ((label mvp-spin)
                         (jump mvp-spin))))
  (*** Longan Nano/GD32VF103: USART0 DATA @ 0x40013804 (简化: 未做 TXE 轮询/时钟初始化)
       实际冒烟请先按 README 初始化 RCU/GPIO/USART，或使用 LED 闪烁路径。 ***)
  (:-putchar ()    (:<- ((li t0 #x40013804)
                         (sb a0 t0 0))))))
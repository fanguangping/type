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
                         (jump mvp-spin))))))
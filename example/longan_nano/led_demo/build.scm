(build
 (source "kernel.scm")
 (dump-dir "build")

 ;; led_demo - Longan Nano (GD32VF103CBT6) PC13 LED 冒烟构建
 ;; 内存布局(来自 layout DSL, 替代手写 kernel.ld):
 ;;   Flash: 0x08000000, 128KB
 ;;   SRAM : 0x20000000, 32KB
 ;;   Stack: 0x20008000 (SRAM 顶)
 (stages
  (translate (rules "rules-0.scm"))
  (translate (rules "rules-1.scm"))
  (translate (rules "rules-2.scm"))
  (link      (rules "rules-link.scm") (emit symbols relocs)
             (layout (entry _start)
                     (base #x08000000)
                     (align #x1000)))
  (translate (rules "rules-bin.scm"))
  (encode    (from source) (to code))
  (wrap-elf  (kind object)     (output "led_demo.o")   (class 32))
  (wrap-elf  (kind executable) (output "led_demo.elf") (class 32)
             (entry _start))
  (wrap-bin  (output "led_demo.bin"))))

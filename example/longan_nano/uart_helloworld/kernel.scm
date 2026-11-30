(:program
 (*** uart_helloworld - Longan Nano GD32VF103CBT6 裸机 USART0 冒烟 ***)
 (*** Flash 0x08000000 128KB, SRAM 0x20000000 32KB ***)
 (*** USART0 TX=PA9, RX=PA10, 115200-8-N-1 (假设复位后 PCLK2=8MHz) ***)
 (:code
  ((global _start)
   (p _start
      ((note "set stack, write SRAM marker, init USART0, print Hello, spin")
       (li t0 #x20000000)
       (li t1 #x52563332)
       (sw t1 t0 0)
       (:f uart_init (() ()))
       (li a0 #x48) (:f uart_putc (() ()))  ; H
       (li a0 #x65) (:f uart_putc (() ()))  ; e
       (li a0 #x6C) (:f uart_putc (() ()))  ; l
       (li a0 #x6C) (:f uart_putc (() ()))  ; l
       (li a0 #x6F) (:f uart_putc (() ()))  ; o
       (li a0 #x2C) (:f uart_putc (() ()))  ; ,
       (li a0 #x20) (:f uart_putc (() ()))  ; space
       (li a0 #x4C) (:f uart_putc (() ()))  ; L
       (li a0 #x6F) (:f uart_putc (() ()))  ; o
       (li a0 #x6E) (:f uart_putc (() ()))  ; n
       (li a0 #x67) (:f uart_putc (() ()))  ; g
       (li a0 #x61) (:f uart_putc (() ()))  ; a
       (li a0 #x6E) (:f uart_putc (() ()))  ; n
       (li a0 #x20) (:f uart_putc (() ()))  ; space
       (li a0 #x4E) (:f uart_putc (() ()))  ; N
       (li a0 #x61) (:f uart_putc (() ()))  ; a
       (li a0 #x6E) (:f uart_putc (() ()))  ; n
       (li a0 #x6F) (:f uart_putc (() ()))  ; o
       (li a0 #x20) (:f uart_putc (() ()))  ; space
       (li a0 #x55) (:f uart_putc (() ()))  ; U
       (li a0 #x41) (:f uart_putc (() ()))  ; A
       (li a0 #x52) (:f uart_putc (() ()))  ; R
       (li a0 #x54) (:f uart_putc (() ()))  ; T
       (li a0 #x21) (:f uart_putc (() ()))  ; !
       (li a0 #x0D) (:f uart_putc (() ()))  ; CR
       (li a0 #x0A) (:f uart_putc (() ()))  ; LF
       (:-quit)))

  (f uart_init (in) (out)
     ((note "RCU_APB2EN | AFEN(bit0) | PAEN(bit2) | USART0EN(bit14)")
      (li t0 #x40021018)
      (lw t1 t0 0)
      (li t2 #x4005)
      (or t1 t1 t2)
      (sw t1 t0 0)

      (note "GPIOA_CTL1: PA9 AF push-pull 2MHz, PA10 floating input")
      (note "clear mode/cnf bits 11:4, then set 0x4A0")
      (li t0 #x40010804)
      (lw t1 t0 0)
      (li t2 #xFFFFF00F)
      (and t1 t1 t2)
      (li t2 #x4A0)
      (or t1 t1 t2)
      (sw t1 t0 0)

      (note "USART_BAUD=0x45: INTDIV=4, FRADIV=5 => 8MHz/(16*4.3125)=115200")
      (li t0 #x40013808)
      (li t1 #x45)
      (sw t1 t0 0)

      (note "USART_CTL0=0x2008: TEN(bit3) | UEN(bit13), 8 data bits, no parity")
      (li t0 #x4001380C)
      (li t1 #x2008)
      (sw t1 t0 0)
      (return ())))

  (f uart_putc (in) (out)
     ((note "poll USART_STAT TBE(bit7), then write USART_DATA")
      (label uart-putc-wait-tbe)
      (li t0 #x40013800)
      (lw t1 t0 0)
      (li t2 #x80)
      (and t2 t1 t2)
      (beqz t2 uart-putc-wait-tbe)
      (li t0 #x40013804)
      (sb a0 t0 0)
      (return ())))))
 (:data
  (:const)))

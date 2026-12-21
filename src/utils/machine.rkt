#lang racket

(provide (all-defined-out))

;; ============================================================================
;; 基础位操作函数(整数与字符串转换、位提取)
;; ============================================================================

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将整数转换为指定位宽的二进制字符串,左补零
; Input:
;   n     -> 整数
;   width -> 目标宽度(位数)
; Output: 长度为 width 的二进制字符串
; Example:
;   (bits->string 42 8) => "00101010"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (bits->string n width)
  (let* ([s (~r (bitwise-and n (sub1 (arithmetic-shift 1 width)))
                #:base 2 #:min-width width #:pad-string "0")]
         [len (string-length s)])
    (if (> len width) (substring s (- len width)) s)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将二进制字符串转换为整数
; Input:
;   str -> 由 '0' 和 '1' 组成的字符串
; Output: 对应的整数
; Example:
;   (string->bits "1010") => 10
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (string->bits str)
  (string->number str 2))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 从整数中提取连续的位段
;   start 为最低位索引(0 表示最低位),len 为要提取的位数
; Input:
;   n     -> 整数
;   start -> 起始位索引(0 为最低位)
;   len   -> 要提取的位数
; Output: 提取出的位段所表示的整数(已右移对齐到最低位)
; Example:
;   (bits-extract #b110110 2 3) => 提取位 2-4(即 101)=> 5
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (bits-extract n start len)
  (bitwise-and (arithmetic-shift n (- start))
               (- (expt 2 len) 1)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将整数按指定的分割方案拆分为多个部分,每个部分可命名
;   splits 是一个列表,每个元素为 (name start len) 或 (start len)
;   若提供 name,则返回的关联列表中键为 name,否则使用分割索引
; Input:
;   n      -> 整数
;   splits -> 分割描述列表
; Output: 关联列表,每个元素为 (键 . 值整数)
; Example:
;   (bits-split #b110110 '((low 0 2) (mid 2 2) (high 4 2)))
;   => '((low . 2) (mid . 1) (high . 3))   ; 因为 bits: 11 01 10
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (bits-split n splits)
  (let loop ([splits splits] [idx 0] [result '()])
    (if (null? splits)
        (reverse result)
        (let* ([spec (car splits)]
               [name (if (symbol? (car spec)) (car spec) idx)]
               [start (if (symbol? (car spec)) (cadr spec) (car spec))]
               [len   (if (symbol? (car spec)) (caddr spec) (cadr spec))])
          (loop (cdr splits)
                (+ idx 1)
                (cons (cons name (bits-extract n start len)) result))))))

;; ============================================================================
;; 高级二进制构造函数
;; ============================================================================

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 根据位模式从二进制字符串中提取字段(字符串操作,机器无关)
;   pattern 格式如 "3:0|5|7:4",竖线分隔字段,每个字段可以是单个位或范围(高位:低位)
; Input:
;   off    -> 二进制字符串(如 "10101010")
;   pattern -> 提取模式
; Output: 拼接后的二进制字符串
; Example:
;   (mcode "11001010" "7:4|3:0") => "11001010"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (mcode off pattern)
  ;; 获取第i位的字符表示(i 从0开始为最低位)
  (define (get-bit i)
    (string-ref off (- (string-length off) (+ i 1))))

  ;; 处理单个字段(可能是单一位或范围)
  (define (process-field field)
    (define parts (string-split field ":"))
    (if (= (length parts) 1)
        ;; 单一位
        (let ([i (string->number (car parts))])
          (string (get-bit i)))
        ;; 范围:高位到低位
        (let ([high (string->number (car parts))]
              [low  (string->number (cadr parts))])
          (list->string
           (for/list ([i (in-range high (sub1 low) -1)])
             (get-bit i))))))

  ;; 按竖线分割模式,处理每个字段后拼接
  (string-append* (map process-field (string-split pattern "|"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将整数 n 转换为指定宽度的二进制字符串(默认32位)
; Input:
;   n     -> 整数或字符串(如果是字符串则直接返回)
;   width -> 目标宽度(可选,默认32)
; Output: width 位二进制字符串
; Example:
;   (immcode 42) => "00000000000000000000000000101010"
;   (immcode 42 16) => "0000000000101010"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (immcode n [width 32])
  (if (string? n) n
      (bits->string (bitwise-and n (- (expt 2 width) 1)) width)))

(define immcode32 immcode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将整数 n 转换为长度为 byte-count 的大端序字节串
; Input:
;   n         -> 整数
;   byte-count -> 字节数
; Output: 字节串
; Example:
;   (int->bytes 4660 2) => #"\x12\x34"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (int->bytes n byte-count)
  (list->bytes
   (for/list ([i (in-range byte-count)])
     ;; 从最高字节开始提取(大端序)
     (bitwise-and (arithmetic-shift n (* -8 (- byte-count i 1))) #xFF))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将整数 n 转换为长度为 byte-count 的小端序字节串
; Input:
;   n         -> 整数
;   byte-count -> 字节数
; Output: 字节串
; Example:
;   (int->bytes/little 4660 2) => #"\x34\x12"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (int->bytes/little n byte-count)
  (list->bytes
   (for/list ([i (in-range byte-count)])
     (bitwise-and (arithmetic-shift n (* -8 i)) #xFF))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 在字符串左侧补零至指定长度
; Input:
;   str -> 字符串
;   n   -> 目标长度
; Output: 补零后的字符串
; Example:
;   (pad-left-zero "101" 5) => "00101"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (pad-left-zero str n)
  (let ([len (string-length str)])
    (if (>= len n)
        str
        (string-append (make-string (- n len) #\0) str))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将多个字符串拼接成一个字符串(用于构建二进制码)
; Input:
;   lst -> 多个字符串参数
; Output: 拼接后的字符串
; Example:
;   (write-bits "1010" "1100") => "10101100"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (write-bits . lst)
  (string-append* lst))

;; 为保持向后兼容,保留旧名称 write-bits-32
(define write-bits-32 write-bits)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 将寄存器编号转换为指定宽度的二进制字符串
; Input:
;   r  -> 整数寄存器号
;   sz -> 宽度(位数)
; Output: 二进制字符串,左补零
; Example:
;   (reg 3 5) => "00011"
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define reg bits->string)   ; reg 是 bits->string 的别名

;; ============================================================================
;; 特定架构辅助函数(示例,非通用,但保留以供参考)
;; 若需机器无关,请使用上述通用函数自行组合
;; ============================================================================

;; 以下两个函数是针对 RISC-V 32 位地址的特定分割(高20位和低12位)
;; 它们返回整数,而非二进制字符串,若需字符串请结合 bits->string 使用
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 返回地址的高 20 位(用于 RISC-V U-type 立即数)
; Input:
;   addr -> 整数地址
; Output: 高20位(右移12位后的值)
; Example:
;   (offsetHi 0x12345) => 0x12
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (offsetHi addr)
  (arithmetic-shift addr -12))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Description: 返回地址的低 12 位(用于 RISC-V I-type 立即数)
; Input:
;   addr -> 整数地址
; Output: 低12位
; Example:
;   (offsetLo 0x12345) => 0x345
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (offsetLo addr)
  (bitwise-and addr #xFFF))

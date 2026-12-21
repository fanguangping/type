#lang racket

(require rackunit
         rackunit/text-ui
         racket/file
         "../src/utils/all.rkt"
         "../src/utils/base.rkt"
         "../src/utils/machine.rkt"
         "../src/utils/location.rkt"
         "../src/build/env.rkt"
         "../src/build/loader.rkt"
         "../src/build/source.rkt"
         "../src/build/memory.rkt"
         "../src/utils/trie.rkt")

;; ============================================================================
;; 测试辅助
;; ============================================================================

;; 定义标签识别谓词:判断是否为 (label name) 形式
(define (label-def? x)
  (and (pair? x) (eq? (car x) 'label)))

(define (make-temp-dir)
  (build-path (find-system-path 'temp-dir)
              (format "type-utils-test-~a" (random 1000000))))

(define (write-text path text)
  (make-directory* (path-only path))
  (with-output-to-file path #:exists 'replace
    (lambda () (display text) (void))))

(define (with-temp-dir thunk)
  (define dir (make-temp-dir))
  (make-directory* dir)
  (dynamic-wind
   void
   (lambda () (thunk dir))
   (lambda () (when (directory-exists? dir) (delete-directory/files dir)))))

;; ============================================================================
;; 基础列表、S 表达式与嵌套关联列表 (base.rkt)
;; ============================================================================

(define base-forms-tests
  (test-suite
   "基础列表与 S 表达式"

   (test-suite
    "基础辅助"

    (test-case "atom?"
               (check-true (atom? 'a))
               (check-true (atom? 42))
               (check-true (atom? "hello"))
               (check-false (atom? '(a b)))
               (check-false (atom? '())))

    (test-case "safe"
               (check-equal? (safe car '(a b c)) 'a)
               (check-equal? (safe car '()) '()))

    (test-case "tag?"
               (check-true (tag? '(in x) 'in))
               (check-false (tag? '(out y) 'in))
               (check-false (tag? '() 'in)))

    (test-case "sym-seqs"
               (check-equal? (sym-seqs 'x 3) '(x0 x1 x2))
               (check-equal? (sym-seqs 'reg 0) '()))

    (test-case "flatmap"
               (check-equal? (flatmap (lambda (x) (list x x)) '(1 2 3))
                             '(1 1 2 2 3 3))
               (check-equal? (flatmap (lambda (x) '()) '(1 2)) '())
               (check-equal? (flatmap list '()) '()))

    (test-case "flatmap2"
               (check-equal? (flatmap2 list '(a b) '(1 2))
                             '(a 1 b 2))
               (check-equal? (flatmap2 (lambda (x y) (list x y)) '() '()) '())))

   (test-suite
    "S 表达式遍历与替换"

    (test-case "collect-tagged-code"
               (let ()
                 (define test-tree '((in x) (out y) (in (z (in w))) (foo (in bar))))
                 (check-equal? (collect-tagged-code 'in test-tree)
                               '((in x) (in (z (in w))) (in w) (in bar)))
                 (check-equal? (collect-tagged-code 'in '()) '())
                 (check-equal? (collect-tagged-code 'missing test-tree) '())))

    (test-case "walk"
               (define (id x) x)
               (check-equal? (walk '(a (b c)) atom? id identity 10) '(a (b c)))
               (define (replace-leaf s) (if (symbol? s) 1 s))
               (check-equal? (walk '(a (b c)) atom? replace-leaf identity 10) '(1 (1 1)))
               (check-exn exn:fail?
                          (lambda () (walk 'a atom? identity identity 0))))

    (test-case "walk-replace"
               (let ()
                 (define test-sexp '(f x y (g x)))
                 (define bindings '((x a) (y b)))
                 (check-equal? (walk-replace test-sexp bindings) '(f a b (g a)))
                 (check-equal? (walk-replace test-sexp '()) test-sexp)))

    (test-case "symbol-replace"
               (check-equal? (symbol-replace 'foo-bar "bar" 'baz) 'foo-baz)
               (check-equal? (symbol-replace 'abc "x" 'y) 'abc)
               (check-equal? (symbol-replace 'a-b-a "a" 'x) 'x-b-x)))))

;; ============================================================================
;; 嵌套关联列表 (base.rkt)
;; ============================================================================

(define nested-tests
  (test-suite
   "嵌套关联列表"

   (test-case "get-values"
              (let ()
                (define test-nested '((a (b 1 2) (c 3)) (d 4)))
                (check-equal? (get-values test-nested '(a b)) '(1 2))
                (check-equal? (get-values test-nested '(a c)) '(3))
                (check-equal? (get-values test-nested '(d)) '(4))
                (check-equal? (get-values test-nested '(a x)) '())
                (check-equal? (get-values test-nested '()) '())
                (check-equal? (get-values '() '(a)) '())
                (check-equal? (get-values '((a (b 1)) (a (b 2))) '(a b)) '(1 2))))

   (test-case "set-value"
              (check-equal? (set-value '((a (b 1))) '(a b) 2) '((a (b 2))))
              (check-equal? (set-value '((a (b 1))) '(a) 99) '((a 99)))
              (check-equal? (set-value '((a (b 1))) '(a b) '(2 3)) '((a (b (2 3)))))
              (check-equal? (set-value '((a (b 1))) '(c) 5) '((a (b 1))))
              (check-equal? (set-value '() '(a) 1) '())
              (check-equal? (set-value '((a 1)) '() 2) '((a 1))))

   (test-case "append-value"
              (check-equal? (append-value '((a (b 1))) '(a b) 2) '((a (b (1 2)))))
              (check-equal? (append-value '((a (b 1))) '(a b) '(3 4)) '((a (b (1 (3 4))))))
              (check-equal? (append-value '((a (b 1 2))) '(a b) 3) '((a (b (1 2 3))))))

   (test-case "rename"
              (let ()
                (define rename-data '((a x y) (b p q)))
                (define rename-schema '(((a) new-a) ((b) new-b)))
                (define renamed (rename rename-data rename-schema))
                (check-equal? (car renamed) '((a new-a0 new-a1) (b new-b0 new-b1)))
                (check-equal? (cadr renamed) '((x new-a0) (y new-a1) (p new-b0) (q new-b1)))
                (check-equal? (rename '() '(((a) z))) '(() ()))))))

(define base-tests
  (test-suite
   "base.rkt"
   base-forms-tests
   nested-tests))

;; ============================================================================
;; 位操作与二进制构造 (machine.rkt)
;; ============================================================================

(define machine-tests
  (test-suite
   "machine.rkt"

   (test-suite
    "位操作"

    (test-case "bits->string"
               (check-equal? (bits->string 42 8) "00101010")
               (check-equal? (bits->string 0 4) "0000")
               (check-equal? (bits->string 15 4) "1111")
               (check-equal? (bits->string #b1010 2) "10")
               (check-equal? (bits->string -1 4) "1111"))

    (test-case "string->bits"
               (check-equal? (string->bits "1010") 10)
               (check-equal? (string->bits "00101010") 42)
               (check-equal? (string->bits "0") 0)
               (check-equal? (string->bits "1111") 15))

    (test-case "bits-extract"
               (check-equal? (bits-extract #b110110 2 3) 5)
               (check-equal? (bits-extract #b1111 0 2) 3)
               (check-equal? (bits-extract #b1010 3 1) 1)
               (check-equal? (bits-extract #b1111 0 0) 0)
               (check-equal? (bits-extract #b1010 10 2) 0))

    (test-case "bits-split"
               (let ()
                 (define num #b110110)
                 (check-equal? (bits-split num '((low 0 2) (mid 2 2) (high 4 2)))
                               '((low . 2) (mid . 1) (high . 3)))
                 (check-equal? (bits-split num '((0 2) (2 2) (4 2)))
                               '((0 . 2) (1 . 1) (2 . 3)))
                 (check-equal? (bits-split num '()) '()))))

   (test-suite
    "二进制构造"

    (test-case "mcode"
               (check-equal? (mcode "11001010" "7:4|3:0") "11001010")
               (check-equal? (mcode "1010" "3:2|1:0") "1010")
               (check-equal? (mcode "1010" "0") "0")
               (check-equal? (mcode "1010" "3|1|0") "110")
               (check-equal? (mcode "1010" "2:1") "01"))

    (test-case "immcode"
               (check-equal? (immcode 42) "00000000000000000000000000101010")
               (check-equal? (immcode 42 16) "0000000000101010")
               (check-equal? (immcode "1010") "1010")
               (check-equal? (immcode -1 4) "1111")
               (check-equal? (immcode32 42) (immcode 42)))

    (test-case "int->bytes"
               (check-equal? (int->bytes #x1234 2) #"\x12\x34")
               (check-equal? (int->bytes #x12 1) #"\x12")
               (check-equal? (int->bytes 0 4) #"\x00\x00\x00\x00")
               (check-equal? (int->bytes #x1234 4) #"\x00\x00\x12\x34")
               (check-equal? (int->bytes #x123 0) #""))

    (test-case "int->bytes/little"
               (check-equal? (int->bytes/little #x1234 2) #"\x34\x12")
               (check-equal? (int->bytes/little #x12 1) #"\x12")
               (check-equal? (int->bytes/little #x1234 4) #"\x34\x12\x00\x00"))

    (test-case "pad-left-zero"
               (check-equal? (pad-left-zero "101" 5) "00101")
               (check-equal? (pad-left-zero "101" 3) "101")
               (check-equal? (pad-left-zero "101" 2) "101")
               (check-equal? (pad-left-zero "" 2) "00"))

    (test-case "write-bits"
               (check-equal? (write-bits "1010" "1100") "10101100")
               (check-equal? (write-bits "1") "1")
               (check-equal? (write-bits) "")
               (check-equal? (write-bits-32 "1" "0") "10"))

    (test-case "reg"
               (check-equal? (reg 3 5) "00011")
               (check-equal? (reg 0 3) "000")
               (check-equal? (reg 9 3) "001")))

   (test-suite
    "架构地址辅助"

    (test-case "offsetHi / offsetLo"
               (check-equal? (offsetHi #x12345) #x12)
               (check-equal? (offsetHi #xFFFFF) #xFF)
               (check-equal? (offsetHi 0) 0)
               (check-equal? (offsetLo #x12345) #x345)
               (check-equal? (offsetLo #xFFFFF) #xFFF)
               (check-equal? (offsetLo #x1000) 0)))))

;; ============================================================================
;; 扫描器与定位器 (location.rkt)
;; ============================================================================

(define location-tests
  (test-suite
   "location.rkt"

   (test-suite
    "符号路径扫描"

    (test-case "扫描特定符号"
               (let ()
                 (define test-sexp '(a (b c) (d (a e)) a))
                 (define result-hash (scanner test-sexp (lambda (x) (eq? x 'a))))
                 (define paths (hash-ref result-hash 'a))
                 (check-not-false (member '(0) paths))
                 (check-not-false (member '(2 1 0) paths))
                 (check-not-false (member '(3) paths))
                 (check-equal? (length paths) 3)))

    (test-case "扫描不存在的符号"
               (let ()
                 (define empty-hash (scanner '(x y) (lambda (x) (eq? x 'z))))
                 (check-false (hash-has-key? empty-hash 'z))))

    (test-case "扫描空表达式与非符号"
               (check-equal? (hash-count (scanner '() (lambda (x) #t))) 0)
               (check-equal? (hash-count (scanner '(1 "a" #t) (lambda (x) #t))) 0)
               (define sym-hash (scanner '(a (b)) symbol?))
               (check-equal? (hash-ref sym-hash 'a) '((0)))
               (check-equal? (hash-ref sym-hash 'b) '((1 0)))))

   (test-suite
    "相对定位"

    (test-case "相对路径计算(含占位符)"
               (let ()
                 (define tree '(a (b c) hole (d e)))
                 (define (hole? x) (eq? x 'hole))
                 (check-equal? (location tree '(0) '(3 0) hole?) '(up 2 0))
                 (check-equal? (location tree '(0) '(2) hole?) '(up (phys 2)))
                 (check-equal? (location tree '(1) '(3) hole?) '(up 2))
                 (check-equal? (location tree '(2) '(0) hole?) '(up 0))))

    (test-case "公共前缀与空路径"
               (let ()
                 (define tree '(a (b c) d))
                 (define (never? x) #f)
                 (check-equal? (location tree '(1 0) '(1 1) never?) '(up 1))
                 (check-equal? (location tree '() '() never?) '())))

    (test-case "占位符在路径中间或索引越界时报错"
               (let ()
                 (define tree '(a hole (b)))
                 (define (hole? x) (eq? x 'hole))
                 (check-exn exn:fail?
                            (lambda () (location tree '(0) '(1 0) hole?)))
                 (check-exn exn:fail?
                            (lambda () (location '(a) '(0) '(2) (lambda (x) #f)))))))))

;; ============================================================================
;; 函数调用匹配 (signature.rkt)
;; ============================================================================

(define signature-tests
  (test-suite
   "函数调用匹配"

   (test-suite
    "bind-call"

    (let ()
      (define func-no-params '(function foo body))
      (define func-in-only '(function foo (in (x y)) body))
      (define func-out-only '(function foo (out (a b)) body))
      (define func-both '(function foo (in (x y)) (out (r s)) body))

      (test-case "无参数调用"
                 (check-equal? (bind-call func-no-params '(call foo)) '())
                 (check-exn exn:fail? (lambda () (bind-call func-no-params '(call foo (1 2))))))

      (test-case "只有输入参数"
                 (check-equal? (bind-call func-in-only '(call foo (1 2))) '((x . 1) (y . 2)))
                 (check-exn exn:fail? (lambda () (bind-call func-in-only '(call foo (1)))))
                 (check-exn exn:fail? (lambda () (bind-call func-in-only '(call foo (1 2) (r))))))

      (test-case "只有输出参数"
                 (check-equal? (bind-call func-out-only '(call foo (r s))) '((a . r) (b . s)))
                 (check-exn exn:fail? (lambda () (bind-call func-out-only '(call foo)))))

      (test-case "既有输入又有输出"
                 (check-equal? (bind-call func-both '(call foo (1 2) (r s)))
                               '((x . 1) (y . 2) (r . r) (s . s)))
                 (check-exn exn:fail? (lambda () (bind-call func-both '(call foo (1 2))))))

      (test-case "函数名不匹配"
                 (check-exn exn:fail? (lambda () (bind-call func-both '(call bar (1 2) (r s))))))

      (test-case "支持平铺的 in/out 参数形式"
                 (check-equal? (bind-call '(function foo (in x y) body) '(call foo (1 2)))
                               '((x . 1) (y . 2)))
                 (check-equal? (bind-call '(function foo (out a b) body) '(call foo (r s)))
                               '((a . r) (b . s))))

      (test-case "拒绝重复子句与无效形式"
                 (check-exn exn:fail?
                            (lambda () (bind-call '(function foo (in (x)) (in (y)) body)
                                                  '(call foo (1)))))
                 (check-exn exn:fail?
                            (lambda () (bind-call '(function foo (out (x)) (out (y)) body)
                                                  '(call foo (1)))))
                 (check-exn exn:fail?
                            (lambda () (bind-call '(function foo (in (x))) '(call foo (1)))))
                 (check-exn exn:fail?
                            (lambda () (bind-call '(not-a-function) '(call foo))))
                 (check-exn exn:fail?
                            (lambda () (bind-call '(function foo body) '(not-call foo)))))))

   (test-suite
    "match-signature"

    (let ()
      (define sig1 '(foo #:in in-var #:out out-var body-var))
      (define sig2 '(bar #:in in-var body-var))
      (define sig3 '(baz #:out out-var body-var))
      (define sig4 '(qux body-var))

      (define inst1 '(foo (in (1 2)) (out (3 4)) (add 1 2) (sub 3 4)))
      (define inst2 '(bar (in (a b)) (add a b)))
      (define inst3 '(baz (out (r s)) (mul r s)))
      (define inst4 '(qux (halt)))

      (test-case "完整签名匹配"
                 (check-equal? (match-signature sig1 inst1)
                               '((in-var (in (1 2))) (out-var (out (3 4))) (body-var ((add 1 2) (sub 3 4))))))

      (test-case "只有 in 的签名"
                 (check-equal? (match-signature sig2 inst2)
                               '((in-var (in (a b))) (body-var ((add a b))))))

      (test-case "只有 out 的签名"
                 (check-equal? (match-signature sig3 inst3)
                               '((out-var (out (r s))) (body-var ((mul r s))))))

      (test-case "无 in/out 的签名"
                 (check-equal? (match-signature sig4 inst4)
                               '((body-var ((halt))))))

      (test-case "函数名不匹配"
                 (check-exn exn:fail? (lambda () (match-signature sig1 inst2))))

      (test-case "缺少 in 子句"
                 (define inst-missing-in '(foo (out (3 4)) (add 1 2)))
                 (check-exn exn:fail? (lambda () (match-signature sig1 inst-missing-in))))

      (test-case "body 部分允许多个表达式"
                 (define inst-extra '(foo (in (1 2)) (out (3 4)) (extra) (add 1 2)))
                 (check-equal? (match-signature sig1 inst-extra)
                               '((in-var (in (1 2))) (out-var (out (3 4))) (body-var ((extra) (add 1 2))))))

      (test-case "支持自定义关键字"
                 (check-equal? (match-signature '(bar #:arg a #:opt b body)
                                                '(bar (arg (1 2)) (opt (3)) (display a) (display b)))
                               '((a (arg (1 2))) (b (opt (3))) (body ((display a) (display b))))))

      (test-case "拒绝无效签名与缺失关键字"
                 (check-exn exn:fail?
                            (lambda () (match-signature '(foo #:in x) '(foo (in (1))))))
                 (check-exn exn:fail?
                            (lambda () (match-signature '(foo #:in) '(foo (in (1))))))
                 (check-exn exn:fail?
                            (lambda () (match-signature '(foo #:in x body1 body2) '(foo (in (1))))))
                 (check-exn exn:fail?
                            (lambda () (match-signature '(foo #:in x body) '(bar (in (1))))))
                 (check-exn exn:fail?
                            (lambda () (match-signature '(foo #:in x body) '(foo))))
                 (check-exn exn:fail?
                            (lambda () (match-signature 'not-a-list '(foo))))
                 (check-exn exn:fail?
                            (lambda () (match-signature '(foo body) 'not-a-list))))))))

;; ============================================================================
;; 标签重定位 (relocate.rkt)
;; ============================================================================

(define relocate-tests
  (test-suite
   "relocate-program 测试"

   (test-case "基本向后引用"
              (define program '((label label)
                                (add x1 x2 x3)
                                (beq x1 x0 label)
                                (sub x4 x5 x6)))
              (check-equal? (relocate-program program label-def?)
                            '((label label)
                              (add x1 x2 x3)
                              (beq x1 x0 label:-1)
                              (sub x4 x5 x6))))

   (test-case "前向引用(标签在后)"
              (define program '((beq x1 x0 forward)
                                (add x2 x3 x4)
                                (label forward)))
              (check-equal? (relocate-program program label-def?)
                            '((beq x1 x0 forward:2)
                              (add x2 x3 x4)
                              (label forward))))

   (test-case "多个标签定义和引用"
              (define program '((label start)
                                (beq x1 x0 start)
                                (add x2 x3 x4)
                                (beq x5 x0 end)
                                (sub x6 x7 x8)
                                (label end)))
              (check-equal? (relocate-program program label-def?)
                            '((label start)
                              (beq x1 x0 start:0)
                              (add x2 x3 x4)
                              (beq x5 x0 end:2)
                              (sub x6 x7 x8)
                              (label end))))

   (test-case "连续标签定义(占位符相邻)"
              (define program '((label label1)
                                (label label2)
                                (add x1 x2 x3)
                                (beq x1 x0 label1)
                                (beq x2 x0 label2)))
              ;; 两个标签都指向 add,但引用位置不同,偏移也不同。
              (check-equal? (relocate-program program label-def?)
                            '((label label1)
                              (label label2)
                              (add x1 x2 x3)
                              (beq x1 x0 label1:-1)
                              (beq x2 x0 label2:-2))))

   (test-case "连续标签被远距离引用时共享同一目标"
              (define program '((label loop)
                                (label alias)
                                (add x1 x2 x3)
                                (add x4 x5 x6)
                                (beq x1 x0 loop)
                                (beq x2 x0 alias)))
              ;; alias 与 loop 必须指向同一条 add;旧实现会把 alias 顺延到下一条。
              (check-equal? (relocate-program program label-def?)
                            '((label loop)
                              (label alias)
                              (add x1 x2 x3)
                              (add x4 x5 x6)
                              (beq x1 x0 loop:-2)
                              (beq x2 x0 alias:-3))))

   (test-case "标签定义后有多个指令,引用正确偏移"
              (define program '((label label)
                                (add x1 x2 x3)
                                (add x4 x5 x6)
                                (beq x1 x0 label)
                                (beq x4 x5 label)))
              (check-equal? (relocate-program program label-def?)
                            '((label label)
                              (add x1 x2 x3)
                              (add x4 x5 x6)
                              (beq x1 x0 label:-2)
                              (beq x4 x5 label:-3))))

   (test-case "嵌套结构中的引用"
              (define program '((label label)
                                (add x1 x2 x3)
                                ((beq x1 x0 label))   ; 保留外层括号以测试嵌套
                                (sub x4 x5 x6)))
              (check-equal? (relocate-program program label-def?)
                            '((label label)
                              (add x1 x2 x3)
                              ((beq x1 x0 label:-1))
                              (sub x4 x5 x6))))

   (test-case "skip-tags 保留取地址包装中的目标符号"
              (define program '((label target)
                                (add x1 x2 x3)
                                (:la-hi target)
                                (:la-lo target)
                                (beq x1 x0 target)))
              ;; :la-hi/:la-lo 内部符号必须保持原样,由链接后的 global 绝对地址
              ;; 统一解析;否则两条指令会各自按所在位置得到不同偏移。
              (check-equal? (relocate-program program label-def? '(:la-hi :la-lo))
                            '((label target)
                              (add x1 x2 x3)
                              (:la-hi target)
                              (:la-lo target)
                              (beq x1 x0 target:-3))))

   (test-case "skip-tags 在嵌套结构中同样生效"
              (define program '((label target)
                                (add x1 x2 x3)
                                ((:la-hi target))
                                (beq x1 x0 target)))
              (check-equal? (relocate-program program label-def? '(:la-hi :la-lo))
                            '((label target)
                              (add x1 x2 x3)
                              ((:la-hi target))
                              (beq x1 x0 target:-2))))

   (test-case "同一标签多次引用"
              (define program '((label loop)
                                (add x1 x2 x3)
                                (beq x1 x0 loop)
                                (sub x4 x5 x6)
                                (beq x7 x8 loop)))
              (check-equal? (relocate-program program label-def?)
                            '((label loop)
                              (add x1 x2 x3)
                              (beq x1 x0 loop:-1)
                              (sub x4 x5 x6)
                              (beq x7 x8 loop:-3))))

   (test-case "标签定义后无有效指令(应报错)"
              (define program '((label label) (label label2)))
              (check-exn exn:fail? (lambda () (relocate-program program label-def?)))
              (check-exn exn:fail?
                         (lambda () (relocate-program '((label only)) label-def?))))

   (test-case "标签引用出现在定义之前,但定义后仍有有效指令"
              (define program '((beq x1 x0 later)
                                (add x2 x3 x4)
                                (label later)
                                (sub x5 x6 x7)))
              (check-equal? (relocate-program program label-def?)
                            '((beq x1 x0 later:2)
                              (add x2 x3 x4)
                              (label later)
                              (sub x5 x6 x7))))

   (test-case "标签位于末尾且之后无指令"
              (define program '((beq x1 x0 end)
                                (add x1 x2 x3)
                                (label end)))
              (check-equal? (relocate-program program label-def?)
                            '((beq x1 x0 end:2)
                              (add x1 x2 x3)
                              (label end))))

   (test-case "无标签时程序保持不变"
              (define program '((add x1 x2 x3) (sub x4 x5 x6)))
              (check-equal? (relocate-program program label-def?) program))

   (test-case "无效标签定义格式报错"
              (check-exn exn:fail?
                         (lambda () (relocate-program '((label)) label-def?))))))

;; ============================================================================
;; 阶段状态与日志 (state.rkt / log.rkt)
;; ============================================================================

(define runtime-tests
  (test-suite
   "阶段状态与日志"

   (test-suite
    "state.rkt"

    (test-case "默认无状态盒时读取为空列表"
               (check-false (current-stage-state))
               (check-equal? (stage-state) '()))

    (test-case "参数化状态盒读写"
               (parameterize ([current-stage-state (box '())])
                 (check-equal? (stage-state) '())
                 (check-equal? (stage-state-set! 42) 42)
                 (check-equal? (stage-state) 42)
                 (stage-state-set! '(a b))
                 (check-equal? (stage-state) '(a b))))

    (test-case "无状态盒时 set! 不报错"
               (check-equal? (stage-state-set! 'x) 'x)
               (check-equal? (stage-state) '())))

   (test-suite
    "log.rkt"

    (test-case "log-print 默认不输出"
               (check-equal? (with-output-to-string
                               (lambda () (log-print "value:" 42)))
                             "")
               (check-equal? (log-print "value:" 42) (void))))))

;; ============================================================================
;; 路径、构建环境与工序选项 (env.rkt)
;; ============================================================================

(define env-tests
  (test-suite
   "env.rkt"

   (test-suite
    "路径解析"

    (test-case "path-string->path 接受字符串与 path"
               (define p (string->path "a/b"))
               (check-equal? (path-string->path p) p)
               (check-equal? (path-string->path "a/b") (string->path "a/b")))

    (test-case "relative->path-string 解析相对与绝对路径"
               (define base (path->string (build-path (find-system-path 'temp-dir)
                                                      "type-utils-base")))
               (check-equal? (relative->path-string base "child.scm")
                             (path->string (build-path base "child.scm")))
               (check-equal? (relative->path-string base (string->path "child.scm"))
                             (path->string (build-path base "child.scm")))
               (define abs (path->string (path->complete-path "child.scm")))
               (check-equal? (relative->path-string base abs) abs)))

   (test-suite
    "构建环境"

    (test-case "env-ref / env-set / env-update"
               (define env '((a . 1) (b . 2)))
               (check-equal? (env-ref env 'a) 1)
               (check-equal? (env-ref env 'missing) #f)
               (check-equal? (env-ref env 'missing 9) 9)
               (check-equal? (env-set env 'a 3) '((a . 3) (b . 2)))
               (check-equal? (env-set env 'c 3) '((c . 3) (a . 1) (b . 2)))
               (check-equal? (env-update env 'a add1) '((a . 2) (b . 2)))
               (check-equal? (env-update env 'c add1 10) '((c . 11) (a . 1) (b . 2)))))

   (test-suite
    "工序选项"

    (test-case "options-ref"
               (define opts '((rules . "r.scm") (verbose . #t)))
               (check-equal? (options-ref opts 'rules) "r.scm")
               (check-true (options-ref opts 'verbose))
               (check-false (options-ref opts 'missing))
               (check-equal? (options-ref opts 'missing 'default) 'default))

    (test-case "resolve-option-path"
               (define base (path->string (build-path (find-system-path 'temp-dir)
                                                      "type-utils-base")))
               (check-equal? (resolve-option-path base '((output . "x.bin")) 'output)
                             (path->string (build-path base "x.bin")))
               (check-equal? (resolve-option-path base '() 'output "default.bin")
                             (path->string (build-path base "default.bin")))
               (check-false (resolve-option-path base '() 'output))
               (define abs (path->string (build-path base "abs.bin")))
               (check-equal? (resolve-option-path base (list (cons 'output abs)) 'output)
                             abs))

    (test-case "resolve-rules-path 无 rules 时返回 #f"
               (check-false (resolve-rules-path "base" '())))

    (test-case "resolve-rules-path 默认相对 base-dir"
               (define base (path->string (build-path (find-system-path 'temp-dir)
                                                      "type-utils-base")))
               (check-equal? (resolve-rules-path base '((rules . "r.scm")))
                             (path->string (build-path base "r.scm")))
               (define abs (path->string (build-path base "abs.scm")))
               (check-equal? (resolve-rules-path base (list (cons 'rules abs)))
                             abs))

    (test-case "resolve-rules-path 使用 rules-root"
               (define base (path->string (build-path (find-system-path 'temp-dir)
                                                      "type-utils-base")))
               (define opts '((rules . "r.scm") (rules-root . "rules")))
               (check-equal? (resolve-rules-path base opts)
                             (path->string
                              (build-path (path->string (build-path base "rules"))
                                          "r.scm")))
               (define abs-root (path->string (build-path base "abs-rules")))
               (check-equal? (resolve-rules-path
                              base
                              (list (cons 'rules "r.scm")
                                    (cons 'rules-root abs-root)))
                             (path->string (build-path abs-root "r.scm")))))))

;; ============================================================================
;; 规则/源码加载与合并 (loader.rkt / source.rkt)
;; ============================================================================

(define loading-tests
  (test-suite
   "规则/源码加载与合并"

   (test-suite
    "loader.rkt"

    (test-case "remove-comments 剥离顶层与嵌套注释"
               (check-equal? (remove-comments '(a (*** note ***) b)) '(a b))
               (check-equal? (remove-comments '(a (b (*** x ***) c))) '(a (b c)))
               (check-equal? (remove-comments 'x) 'x)
               (check-equal? (remove-comments '()) '())
               (check-exn exn:fail?
                          (lambda () (remove-comments '((*** x ***)) 0))))

    (test-case "file->sexps / file->sexp 读取并剥离注释"
               (with-temp-dir
                (lambda (dir)
                  (define f (build-path dir "forms.scm"))
                  (write-text f "(a)\n(*** comment ***)\n(b)\n")
                  (check-equal? (file->sexps f) '((a) (b)))
                  (check-equal? (file->sexp f) '(a))
                  (define empty-file (build-path dir "empty.scm"))
                  (write-text empty-file "")
                  (check-equal? (file->sexps empty-file) '())
                  (check-exn exn:fail? (lambda () (file->sexp empty-file))))))

    (test-case "read-source 读取程序与单表达式"
               (with-temp-dir
                (lambda (dir)
                  (define program-file (build-path dir "program.scm"))
                  (write-text program-file
                              "(:program (:code (a)) (:data) (:bss))")
                  (check-equal? (read-source program-file)
                                '(:program (:code (a)) (:data) (:bss)))
                  (define form-file (build-path dir "form.scm"))
                  (write-text form-file "(x)")
                  (check-equal? (read-source form-file) '(x)))))

    (test-case "read-source 展开 include 并对重复 include 去重"
               (with-temp-dir
                (lambda (dir)
                  (define inc (build-path dir "inc.scm"))
                  (write-text inc "(:program (:code (b) (c)) (:data) (:bss))")
                  (define main (build-path dir "main.scm"))
                  (write-text main
                              "(:program (:code (include \"inc.scm\")))")
                  (check-equal? (read-source main)
                                '(:program (:code (b) (c))))
                  (define dup (build-path dir "dup.scm"))
                  (write-text dup
                              "(:program (:code (include \"inc.scm\") (include \"inc.scm\")))")
                  (check-equal? (read-source dup)
                                '(:program (:code (b) (c)))))))

    (test-case "read-source 拒绝缺失 include 与循环 include"
               (with-temp-dir
                (lambda (dir)
                  (define missing (build-path dir "missing.scm"))
                  (write-text missing
                              "(:program (:code (include \"nope.scm\")))")
                  (check-exn exn:fail? (lambda () (read-source missing)))
                  (define a (build-path dir "a.scm"))
                  (define b (build-path dir "b.scm"))
                  (write-text a "(:program (:code (include \"b.scm\")))")
                  (write-text b "(:program (:code (include \"a.scm\")))")
                  (check-exn exn:fail? (lambda () (read-source a))))))

    (test-case "read-rules 读取、合并并保留其他顶层形式"
               (with-temp-dir
                (lambda (dir)
                  (define simple (build-path dir "simple.scm"))
                  (write-text simple "(rules (mapping (x y)))")
                  (check-equal? (read-rules simple)
                                '((rules (mapping (x y)))))
                  (define multi (build-path dir "multi.scm"))
                  (write-text multi "(rules (a)) (rules (b))")
                  (check-equal? (read-rules multi)
                                '((rules (a) (b))))
                  (define mixed (build-path dir "mixed.scm"))
                  (write-text mixed "(meta x) (rules (a))")
                  (check-equal? (read-rules mixed)
                                '((rules (a)) (meta x))))))

    (test-case "read-rules 展开 include 并拒绝缺失/循环"
               (with-temp-dir
                (lambda (dir)
                  (define inc (build-path dir "inc.scm"))
                  (write-text inc "(rules (mapping (x y)))")
                  (define main (build-path dir "main.scm"))
                  (write-text main "(include \"inc.scm\")")
                  (check-equal? (read-rules main)
                                '((rules (mapping (x y)))))
                  (define missing (build-path dir "missing.scm"))
                  (write-text missing "(include \"nope.scm\")")
                  (check-exn exn:fail? (lambda () (read-rules missing)))
                  (define a (build-path dir "a.scm"))
                  (define b (build-path dir "b.scm"))
                  (write-text a "(include \"b.scm\")")
                  (write-text b "(include \"a.scm\")")
                  (check-exn exn:fail? (lambda () (read-rules a)))))))

   (test-suite
    "source.rkt"

    (test-case "program-section 提取命名段"
               (define program
                 '(:program
                   (:code (a))
                   (:data (:byte x 1))
                   (:bss (:space y 4))))
               (check-equal? (program-section program ':code) '((a)))
               (check-equal? (program-section program ':data) '((:byte x 1)))
               (check-equal? (program-section program ':bss) '((:space y 4)))
               (check-equal? (program-section program ':missing) '())
               (check-equal? (program-section '(:program) ':code) '())
               (check-equal? (program-section '(x) ':code) '()))

    (test-case "merge-programs 按文件顺序拼接 code/data/bss"
               (define a '(:program (:code (a1 a2)) (:data (:byte x 1)) (:bss)))
               (define b '(:program (:code (b1)) (:data (:word y 2)) (:bss (:space z 4))))
               (check-equal? (merge-programs (list a b))
                             '(:program
                               (:code (a1 a2 b1))
                               (:data (:byte x 1) (:word y 2))
                               (:bss (:space z 4)))))

    (test-case "merge-programs 拒绝空列表与非 (:program ...) 源码"
               (check-exn exn:fail? (lambda () (merge-programs '())))
               (check-exn exn:fail? (lambda () (merge-programs (list '(x))))))

    (test-case "read-source-programs 读取多个文件并合并"
               (with-temp-dir
                (lambda (dir)
                  (define a (build-path dir "a.scm"))
                  (define b (build-path dir "b.scm"))
                  (write-text a "(:program (:code (a)) (:data (:byte x 1)) (:bss))")
                  (write-text b "(:program (:code (b)) (:data (:byte y 2)) (:bss (:space z 4)))")
                  (check-equal? (read-source-programs (list a b))
                                '(:program
                                  (:code (a b))
                                  (:data (:byte x 1) (:byte y 2))
                                  (:bss (:space z 4))))
                  (check-exn exn:fail?
                             (lambda () (read-source-programs '())))))))))

;; ============================================================================
;; 符号提取与数据段布局 (build/memory.rkt)
;; ============================================================================

(define memory-tests
  (test-suite
   "memory.rkt"

   (test-suite
    "符号与重定位提取"

    (test-case "strip-offset 去掉标签偏移后缀"
               (check-equal? (strip-offset 'main:17) 'main)
               (check-equal? (strip-offset 'spin:0) 'spin)
               (check-equal? (strip-offset "main:17") "main:17")
               (check-equal? (strip-offset 42) 42))

    (test-case "instruction-form? 区分指令与伪形式"
               (check-false (instruction-form? '(label main)))
               (check-false (instruction-form? '(global _start)))
               (check-false (instruction-form? '(note "x")))
               (check-true (instruction-form? '(call main)))
               (check-true (instruction-form? '()))
               (check-true (instruction-form? 'x)))

    (test-case "program-code 取代码形式并展开文件内代码块"
               (check-equal? (program-code
                              '(:program ((label x) (li a 1)) (:data)))
                             '((label x) (li a 1)))
               (check-equal? (program-code
                              '(:program (((label x) (li a 1)) (call f)) (:data)))
                             '((label x) (li a 1) (call f)))
               (check-equal? (program-code '(:program)) '())
               (check-equal? (program-code '(x)) '()))

    (test-case "collect-labels 记录标签字节偏移"
               (define program
                 '(:program
                   (((label start) (li a 1)) ((label loop) (call f)))
                   (:data) (:bss)))
               (check-equal? (collect-labels program)
                             '((start 0) (loop 4))))

    (test-case "collect-relocations 记录 call 重定位并支持自定义 type/addend"
               (define program
                 '(:program
                   (((label start) (li a 1)) ((label loop) (call f)))
                   (:data) (:bss)))
               (check-equal? (collect-relocations program)
                             '((4 f 18 0)))
               (check-equal? (collect-relocations program #:type 99 #:addend 4)
                             '((4 f 99 4)))))

   (test-suite
    "数据段布局"

    (let ()
      (define simple-program
        '(:program
          (:code (label start) (li a0 1))
          (:data (:string msg "hi") (:word seed #x12345678))
          (:bss (:space counter 4))))

      (test-case "program-data-forms / program-bss-forms"
                 (check-equal? (program-data-forms simple-program)
                               '((:string msg "hi") (:word seed #x12345678)))
                 (check-equal? (program-bss-forms simple-program)
                               '((:space counter 4)))
                 (check-equal? (program-data-forms '(x)) '())
                 (check-equal? (program-bss-forms '(x)) '()))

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

      (test-case ":const / :rodata 递归展开"
                 (define program
                   '(:program
                     (:code)
                     (:data (:const (:byte a 1) (:rodata (:byte b 2))))
                     (:bss)))
                 (define layout (layout-program-data program))
                 (check-equal? (data-layout-bytes layout) (bytes 1 2))
                 (check-equal? (data-layout-symbols layout)
                               '((a . 0) (b . 1))))

      (test-case "命名 :string 与字符 :byte"
                 (define program
                   '(:program
                     (:code)
                     (:data (:string s "hi") (:byte chars #\A #\B))
                     (:bss)))
                 (define layout (layout-program-data program))
                 (check-equal? (data-layout-bytes layout)
                               (bytes (char->integer #\h) (char->integer #\i) 0
                                      (char->integer #\A) (char->integer #\B)))
                 (check-equal? (data-layout-symbols layout)
                               '((s . 0) (chars . 3))))

      (test-case "空 (:string) 占位不产生数据字节"
                 (define program
                   '(:program (:code) (:data (:string)) (:bss)))
                 (define layout (layout-program-data program))
                 (check-equal? (data-layout-bytes layout) #"")
                 (check-equal? (data-layout-symbols layout) '()))

      (test-case ":word 支持自定义 word-size"
                 (define program
                   '(:program (:code) (:data (:word w #x1234)) (:bss)))
                 (define layout (layout-program-data program #:word-size 2))
                 (check-equal? (data-layout-bytes layout) #"\x34\x12")
                 (check-equal? (data-layout-symbols layout) '((w . 0))))

      (test-case ":bss 别名声明写入未初始化段"
                 (define program
                   '(:program (:code) (:data) (:bss (:bss z 2))))
                 (define layout (layout-program-data program))
                 (check-equal? (data-layout-bytes layout) #"")
                 (check-equal? (data-layout-symbols layout) '((z . 0)))
                 (check-equal? (cdr (assoc 'bss-size layout)) 2)
                 (check-equal? (data-elf-symbols layout 0)
                               '((z 0 global object bss 2))))

      (test-case "重复数据符号与非法声明报错"
                 (define duplicate-program
                   '(:program
                     (:code)
                     (:data (:byte same 1) (:byte same 2))
                     (:bss)))
                 (define duplicate-across-sections
                   '(:program
                     (:code)
                     (:data (:byte same 1))
                     (:bss (:space same 2))))
                 (define bad-align
                   '(:program (:code) (:data (:align 0)) (:bss)))
                 (define bad-bss-size
                   '(:program (:code) (:data) (:bss (:space x -1))))
                 (define bad-bss-decl
                   '(:program (:code) (:data) (:bss (:quad x 1))))
                 (define bad-data-decl
                   '(:program (:code) (:data (:quad bad 1 2 3 4)) (:bss)))
                 (for ([program (list duplicate-program
                                      duplicate-across-sections
                                      bad-align
                                      bad-bss-size
                                      bad-bss-decl
                                      bad-data-decl)])
                   (check-exn exn:fail?
                              (lambda () (layout-program-data program)))))))))

;; ============================================================================
;; 规则 trie (trie.rkt)
;; ============================================================================

(define trie-tests
  (test-suite
   "trie.rkt"

   (test-case "trie 插入、覆盖与查找"
              (define t (make-trie))
              (check-false (trie-search t "hello"))
              (trie-insert! t "hello" 42)
              (trie-insert! t "world" 100)
              (check-equal? (trie-search t "hello") 42)
              (check-equal? (trie-search t "world") 100)
              (check-false (trie-search t "hell"))
              (trie-insert! t "hello" 99)
              (check-equal? (trie-search t "hello") 99))))

;; ============================================================================
;; 规则求值命名空间 (all.rkt)
;; ============================================================================

(define namespace-tests
  (test-suite
   "utils-namespace"

   (test-case "eval 基本功能"
              (define ns (utils-namespace))
              (check-equal? (eval '(cons 1 2) ns) '(1 . 2))
              (check-equal? (eval '(atom? 'a) ns) #t)
              (check-equal? (eval '(bits->string 42 8) ns) "00101010"))

   (test-case "命名空间包含阶段状态与寄存器分配器绑定"
              (define ns (utils-namespace))
              (check-equal? (eval '(stage-state) ns) '())
              (check-equal? (eval '(stage-state-set! 7) ns) 7)
              (check-equal? (eval '(register-pool '((a x y)) 'a) ns) '(x y))
              (check-equal? (eval '(unique '(a b a c b)) ns) '(a b c)))))

;; ============================================================================
;; 运行所有测试
;; ============================================================================

(run-tests
 (test-suite
  "translate-utils 单元测试"
  base-tests
  machine-tests
  location-tests
  signature-tests
  relocate-tests
  runtime-tests
  env-tests
  loading-tests
  memory-tests
  trie-tests
  namespace-tests))

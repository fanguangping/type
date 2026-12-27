#lang racket

(require rackunit
         rackunit/text-ui
         "../src/utils/shuttle.rkt")

;; ============================================================================
;; shuttle 单元测试
;; ============================================================================
(define shuttle-tests
  (test-suite
   "shuttle"

   (test-case "单层列表原样输出"
     (check-equal? (shuttle '(a t0 c d))
                   '((a t0 c d))))

   (test-case "子列表主变量替换到父列表"
     (check-equal? (shuttle '(a (d t0 e f) c d))
                   '((d t0 e f) (a t0 c d))))

   (test-case "多个子列表按从左到右后序输出"
     (check-equal? (shuttle '(a (d t0 e f) (g t1 h i) d))
                   '((d t0 e f) (g t1 h i) (a t0 t1 d))))

   (test-case "递归嵌套保持后序与主变量传播"
     (check-equal? (shuttle '(A (a (d t0 e f) (g t1 h i) d) B C))
                   '((d t0 e f) (g t1 h i) (a t0 t1 d) (A t0 B C))))

   (test-case "多层嵌套逐级传播主变量"
     (check-equal? (shuttle '(p (q (r x y) z) w))
                   '((r x y) (q x z) (p x w))))

   (test-case "只有第 2 个元素决定当前节点主变量"
     (check-equal? (shuttle '(p q (r x y) z))
                   '((r x y) (p q x z))))

   (test-case "长度不足 2 的列表不产生输出"
     (check-equal? (shuttle '()) '())
     (check-equal? (shuttle '(a)) '())
     (check-equal? (shuttle '(a b)) '((a b))))

   (test-case "非列表输入不产生输出"
     (check-equal? (shuttle 'a) '())
     (check-equal? (shuttle 42) '())
     (check-equal? (shuttle "x") '())
     (check-equal? (shuttle #f) '())
     (check-equal? (shuttle '#(a b)) '())
     (check-equal? (shuttle '(a . b)) '()))

   (test-case "无主变量的子列表保留原样"
     (check-equal? (shuttle '(a (b) c))
                   '((a (b) c)))
     (check-equal? (shuttle '(a () c d))
                   '((a () c d))))

   (test-case "有主变量与无主变量子列表混合"
     (check-equal? (shuttle '(a (b) (c d) e))
                   '((c d) (a (b) d e))))

   (test-case "点对作为非列表原子保留"
     (check-equal? (shuttle '((a . b) c))
                   '(((a . b) c))))

   (test-case "列表元素均为子列表时逐个替换为主变量"
     (check-equal? (shuttle '((a b) c (d e)))
                   '((a b) (d e) (b c e))))

   (test-case "不修改输入并支持重复符号与 #f"
     (define expr '(a (d x y) x #f))
     (define result (shuttle expr))
     (check-equal? result '((d x y) (a x x #f)))
     (check-equal? expr '(a (d x y) x #f)))))

(run-tests shuttle-tests)

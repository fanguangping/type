#lang racket

(require rackunit
         rackunit/text-ui
         racket/file
         racket/string
         "../src/build/loader.rkt"
         "../src/build/system.rkt")

;; ============================================================================
;; 规则根与源码符号策略测试
;; ============================================================================

(define (make-temp-dir)
  (build-path (find-system-path 'temp-dir)
              (format "type-root-policy-test-~a" (random 1000000))))

(define (write-text path . texts)
  (make-directory* (path-only path))
  (with-output-to-file path #:exists 'replace
    (lambda () (display (apply string-append texts)) (void))))

(define (with-temp-dir thunk)
  (define dir (make-temp-dir))
  (make-directory* dir)
  (dynamic-wind
   void
   (lambda () (thunk dir))
   (lambda () (when (directory-exists? dir) (delete-directory/files dir)))))

(define root-policy-test
  (test-suite
   "root-policy tests"

   (test-case "read-root-config 解析 allow-symbol 与 escape，并检查禁用符号"
     (with-temp-dir
      (lambda (dir)
        (define root-file (build-path dir "root.scm"))
        (write-text root-file
                    "(root (version 1)\n"
                    " (source-symbols\n"
                    "  (forbid-prefix \"%\")\n"
                    "  (allow-symbol \"%=\" \"%check-point%\")\n"
                    "  (escape \"%%\" \"%\")))\n")
        (define policy (read-root-config root-file))
        (check-true (root-policy? policy))
        (check-equal? (apply-source-policy
                       '(%= %check-point% %%foo %%%bar)
                       policy
                       "src.scm")
                      '(%= %check-point% %foo %%bar))
        (check-equal? (apply-source-policy '(quote %%foo) policy "src.scm")
                      '(quote %foo))
        (check-exn
         (lambda (e)
           (and (exn:fail? e)
                (string-contains? (exn-message e) "%foo")
                (string-contains? (exn-message e) "forbid-prefix")))
         (lambda ()
           (apply-source-policy '(a (%foo b)) policy "src.scm"))))))

   (test-case "forbid-symbol 与 allow-symbol 精确匹配"
     (with-temp-dir
      (lambda (dir)
        (define root-file (build-path dir "root.scm"))
        (write-text root-file
                    "(root (version 1)\n"
                    " (source-symbols\n"
                    "  (forbid-symbol \"%exact\")\n"
                    "  (allow-symbol \"%exact-allowed\")))\n")
        (define policy (read-root-config root-file))
        (check-equal? (apply-source-policy '%exact-allowed policy "src.scm")
                      '%exact-allowed)
        (check-equal? (apply-source-policy '%other policy "src.scm")
                      '%other)
        (check-exn
         (lambda (e)
           (and (exn:fail? e)
                (string-contains? (exn-message e) "%exact")
                (string-contains? (exn-message e) "forbid-symbol")))
         (lambda ()
           (apply-source-policy '%exact policy "src.scm"))))))

   (test-case "规则根配置格式错误会报错"
     (with-temp-dir
      (lambda (dir)
        (define (bad-root text)
          (define f (build-path dir "bad-root.scm"))
          (write-text f text)
          (check-exn exn:fail? (lambda () (read-root-config f))))
        (bad-root "(root (version 2) (source-symbols (forbid-prefix \"%\")))")
        (bad-root "(root (version 1) (unknown x))")
        (bad-root "(root (version 1) (source-symbols (unknown x)))")
        (bad-root "(root (version 1) (source-symbols (escape \"%%\")))")
        (bad-root "(root (version 1) (source-symbols (forbid-prefix \"\")))")
        (bad-root "(not-root (version 1))"))))

   (test-case "read-source 对字符串、注释不误报，并处理 include 中的转义"
     (with-temp-dir
      (lambda (dir)
        (define root-file (build-path dir "root.scm"))
        (write-text root-file
                    "(root (version 1)\n"
                    " (source-symbols\n"
                    "  (forbid-prefix \"%\")\n"
                    "  (allow-symbol \"%=\" \"%check-point%\")\n"
                    "  (escape \"%%\" \"%\")))\n")
        (define policy (read-root-config root-file))
        (define inc (build-path dir "inc.scm"))
        (write-text inc
                    "(:program (:code (%%from-inc) (%=)) (:data) (:bss))")
        (define main (build-path dir "main.scm"))
        (write-text main
                    "(:program (:code (include \"inc.scm\")\n"
                    "                  (*** %ignored ***)\n"
                    "                  \"%literal %foo\")\n"
                    " (:data) (:bss))")
        (check-equal?
         (read-source main #:root-policy policy)
         '(:program (:code (%from-inc) (%=) "%literal %foo")
                    (:data) (:bss)))
        (define bad-inc (build-path dir "bad-inc.scm"))
        (write-text bad-inc
                    "(:program (:code (%forbidden)) (:data) (:bss))")
        (define bad-main (build-path dir "bad-main.scm"))
        (write-text bad-main
                    "(:program (:code (include \"bad-inc.scm\")) (:data) (:bss))")
        (check-exn
         (lambda (e)
           (and (exn:fail? e)
                (string-contains? (exn-message e) "bad-inc.scm")
                (string-contains? (exn-message e) "%forbidden")))
         (lambda ()
           (read-source bad-main #:root-policy policy))))))

   (test-case "build-file 通过 rules-root 自动加载 root.scm 并校验源码"
     (with-temp-dir
      (lambda (dir)
        (write-text (build-path dir "ruleset" "root.scm")
                    "(root (version 1)\n"
                    " (source-symbols\n"
                    "  (forbid-prefix \"%\")\n"
                    "  (allow-symbol \"%=\" \"%check-point%\")\n"
                    "  (escape \"%%\" \"%\")))\n")
        (write-text (build-path dir "ruleset" "rules.scm")
                    "(rules (mapping (%x y)))")
        (write-text (build-path dir "src" "main.scm") "(%%x)")
        (write-text (build-path dir "build.scm")
                    "(build (source \"src/main.scm\")\n"
                    " (rules-root \"ruleset\")\n"
                    " (stages (translate (rules \"rules.scm\"))))\n")
        (define env (build-file (build-path dir "build.scm")))
        (check-equal? (env-ref env 'source) '(y))
        (write-text (build-path dir "src" "bad.scm") "(%bad)")
        (write-text (build-path dir "bad-build.scm")
                    "(build (source \"src/bad.scm\")\n"
                    " (rules-root \"ruleset\")\n"
                    " (stages (translate (rules \"rules.scm\"))))\n")
        (check-exn
         (lambda (e)
           (and (exn:fail? e)
                (string-contains? (exn-message e) "%bad")))
         (lambda () (build-file (build-path dir "bad-build.scm"))))))

   (test-case "未声明 rules-root 时保持旧构建行为，显式 root-config 可启用"
     (with-temp-dir
      (lambda (dir)
        (write-text (build-path dir "source.scm") "(%old)")
        (write-text (build-path dir "rules.scm") "(rules)")
        (define env
          (build "source.scm"
                 '((translate (rules "rules.scm")))
                 #:base-dir (path->string dir)))
        (check-equal? (env-ref env 'source) '(%old))
        (write-text (build-path dir "root.scm")
                    "(root (version 1)\n"
                    " (source-symbols (forbid-prefix \"%\")))\n")
        (check-exn exn:fail?
                   (lambda ()
                     (build "source.scm"
                            '((translate (rules "rules.scm")))
                            #:base-dir (path->string dir)
                            #:root-config (build-path dir "root.scm"))))))))))

(run-tests root-policy-test)

#lang racket

;; ============================================================================
;; 翻译工序 (translate process)
;; ============================================================================
;; 默认工序。读取规则文件,调用 src/engine/translate.rkt 的 translate,
;; 把结果写回构建环境的 'source、'global 与 'state。

(require "../../engine/translate.rkt")
(require "../loader.rkt")
(require "../env.rkt")

(provide translate-process)

(define (translate-process env options)
  (define rules-path
    (resolve-rules-path (env-ref env 'base-dir) options))
  (unless rules-path
    (error 'translate-process "missing (rules ...) option"))
  (define rules (read-rules rules-path))
  (define source (env-ref env 'source))
  (define global (env-ref env 'global '()))
  (define state (env-ref env 'state '()))
  (define result (translate source global rules #:state state))
  (env-set (env-set (env-set env 'source (first result)) 'global (second result))
           'state (third result)))

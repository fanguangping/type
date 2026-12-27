#lang racket

;; ============================================================================
;; 构建系统 (build system)
;; ============================================================================
;; type 的构建入口。把「源码 + 工序清单」交给一组统一接口的工序依次执行,
;; 输出最终成品。每道工序是 (env options) -> env 的过程,env 为关联表,
;; 约定键见 src/build/env.rkt。

(require racket/file)
(require "loader.rkt")
(require "env.rkt")
(require "source.rkt")
(require "stages/translate.rkt")
(require "stages/link.rkt")
(require "stages/encode.rkt")
(require "stages/wrap-elf.rkt")
(require "stages/wrap-bin.rkt")

(provide build
         build-file
         read-build-declaration
         (struct-out build-decl)
         process
         process-name
         process-handler
         available-processes
         option-list->alist
         env-ref)

;; 工序描述:name 为工序清单中使用的名字,handler 为实际过程。
(struct process (name handler) #:transparent)

;; 构建声明解析结果:记录 build.scm 中的源码、工序清单与全局选项。
(struct build-decl (path base-dir source stages dump-dir global-options)
  #:transparent)

;; 内置工序注册表。新增工序只需在此登记。
(define available-processes
  (list (process 'translate translate-process)
        (process 'link link-process)
        (process 'encode encode-process)
        (process 'wrap-elf elf-process)
        (process 'wrap-bin bin-process)))

;; 按名字查找工序处理器。
(define (lookup-process name)
  (let ([found
         (let loop ([ps available-processes])
           (cond [(null? ps) #f]
                 [(eq? (process-name (car ps)) name) (car ps)]
                 [else (loop (cdr ps))]))])
    (if found
        (process-handler found)
        (error 'build "unknown process: ~a" name))))

;; 把工序清单中的选项 ((key val ...) ...) 转为关联表。
;; 单值选项取 cadr,多值选项取整个 cdr,无值选项记为 #t。
;; stages 特殊:其值本身是一组工序声明,即使只有一个也要保持为列表。
(define (option-list->alist options)
  (map (lambda (option)
         (unless (and (pair? option) (symbol? (car option)))
           (error 'build "bad option: ~s" option))
         (cons (car option)
               (cond [(eq? (car option) 'stages) (cdr option)]
                     [(null? (cdr option)) #t]
                     [(null? (cddr option)) (cadr option)]
                     [else (cdr option)])))
       options))

;; 把当前 env 的源程序、全局绑定与阶段状态转储为 build-stageN.txt。
(define (dump-stage env dump-dir index)
  (make-directory* dump-dir)
  (with-output-to-file
   (build-path dump-dir
               (string-append "build-stage" (number->string index) ".txt"))
   #:exists 'replace
   (lambda ()
     (pretty-display
      (list (env-ref env 'source)
            (env-ref env 'global '())
            (env-ref env 'state '())))
     (void))))

;; 把 (source "...") / (sources "..." "...") 的值统一为路径列表。
(define (normalize-source-files source-file who)
  (define files (if (list? source-file) source-file (list source-file)))
  (when (null? files)
    (error who "no source files declared"))
  files)

;; 解析可选的显式规则根参数：支持路径或已读取的 root-policy。
(define (resolve-root-config base-dir root-config)
  (cond
    [(not root-config) #f]
    [(or (string? root-config) (path? root-config))
     (define p (path-string->path root-config))
     (read-root-config
      (if (absolute-path? p)
          p
          (build-path (path-string->path base-dir) p)))]
    [(root-policy? root-config) root-config]
    [else (error 'build "bad root config: ~s" root-config)]))

;; 若全局选项声明了 rules-root 且目录下存在 root.scm，则自动加载规则根。
(define (discover-root-config base-dir options)
  (define root (options-ref options 'rules-root #f))
  (and root
       (let* ([root-dir (relative->path-string base-dir root)]
              [root-file (build-path root-dir "root.scm")])
         (and (file-exists? root-file)
              (read-root-config root-file)))))

;; 依次执行工序清单。
;; source-file : 单个源文件路径,或源文件路径列表(相对 base-dir)
;; stages      : 工序声明列表,形如 '((translate (rules "...")) ...)
;; on-init  : (env -> any), 在读取源码后、执行首个工序前调用。
;; on-stage : (index name decl options before-env after-env -> any),
;;            每个工序成功完成后调用，供 GUI 等调用方记录阶段输出。
;; #:root-config : 可选规则根策略或 root.scm 路径；未提供时若 rules-root
;;                 目录下存在 root.scm 则自动加载。
(define (build source-file stages
               #:base-dir [base-dir (current-directory)]
               #:dump-dir [dump-dir #f]
               #:global-options [global-options '()]
               #:root-config [root-config #f]
               #:on-init [on-init #f]
               #:on-stage [on-stage #f])
  (define source-files (normalize-source-files source-file 'build))
  (define source-paths
    (map (lambda (p) (relative->path-string base-dir p)) source-files))
  (define root-policy
    (or (resolve-root-config base-dir root-config)
        (discover-root-config base-dir global-options)))
  (define include-seen (make-hash))
  (define programs
    (map (lambda (p) (read-source p include-seen #:root-policy root-policy))
         source-paths))
  (define initial-source
    (if (null? (cdr programs))
        (car programs)
        (merge-programs programs 'build)))
  (define resolved-dump-dir
    (and dump-dir
         (relative->path-string base-dir dump-dir)))
  (define initial-env
    (list (cons 'source initial-source)
          (cons 'sources source-paths)
          (cons 'global '())
          (cons 'state '())
          (cons 'targets '())
          (cons 'artifacts '())
          (cons 'base-dir base-dir)
          (cons 'options global-options)))
  (when on-init (on-init initial-env))
  (let loop ([env initial-env] [rest stages] [index 0])
    (if (null? rest)
        env
        (let* ([decl (car rest)]
               [name (car decl)]
               [handler (lookup-process name)])
          (when resolved-dump-dir
            (dump-stage env resolved-dump-dir index))
          (when (options-ref global-options 'verbose #f)
            (fprintf (current-output-port) "[stage ~a] ~a~n" index name))
          (define stage-options (option-list->alist (cdr decl)))
          (define options
            (append stage-options
                    global-options
                    (list (cons 'base-dir base-dir)
                          (cons 'stage-index index)
                          (cons 'stage-name name))))
          (define next-env
            (with-handlers
                ([exn:fail?
                  (lambda (e)
                    (error 'build "stage ~a (~a) failed: ~a"
                           index name (exn-message e)))])
              (handler env options)))
          (when on-stage
            (on-stage index name decl options env next-env))
          (loop next-env (cdr rest) (add1 index))))))

;; 读取构建声明文件，返回 build-decl 结构而不执行工序。
;; 声明文件格式:
;;   (build (source "...") (rules-root "...") (stages (translate ...) ...))
(define (read-build-declaration path)
  (define path-str (if (path? path) (path->string path) path))
  (define form (file->sexp path-str))
  (unless (and (pair? form) (eq? (car form) 'build))
    (error 'build-file "expected (build ...) in ~a" path-str))
  (define decls (option-list->alist (cdr form)))
  (define (decl-value key)
    (let ([pair (assoc key decls)])
      (and pair (cdr pair))))
  (define source (or (decl-value 'source) (decl-value 'sources)))
  (define stages (decl-value 'stages))
  (unless (and source stages)
    (error 'build-file "missing (source ...)/(sources ...) or (stages ...) in ~a" path-str))
  (define rules-root (decl-value 'rules-root))
  (when (and rules-root (not (string? rules-root)) (not (path? rules-root)))
    (error 'build-file "bad (rules-root ...) in ~a" path-str))
  (define base-dir
    (let ([declared (decl-value 'base-dir)]
          [from-path (path-only path-str)])
      (cond [declared (if (string? declared) declared (path->string declared))]
            [from-path (path->string from-path)]
            [else (current-directory)])))
  (define reserved '(source sources stages base-dir dump-dir))
  (define global-options
    (filter (lambda (entry) (not (memq (car entry) reserved))) decls))
  (build-decl path-str base-dir source stages (decl-value 'dump-dir) global-options))

;; 从构建声明文件中读取源码与工序清单并执行。
(define (build-file path
                    #:dump-dir [dump-dir #f]
                    #:options [options '()]
                    #:root-config [root-config #f]
                    #:on-init [on-init #f]
                    #:on-stage [on-stage #f])
  (define decl (read-build-declaration path))
  (build (build-decl-source decl)
         (build-decl-stages decl)
         #:base-dir (build-decl-base-dir decl)
         #:dump-dir (or dump-dir (build-decl-dump-dir decl))
         #:global-options (append (build-decl-global-options decl) options)
         #:root-config root-config
         #:on-init on-init
         #:on-stage on-stage))

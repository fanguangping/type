#lang racket

;; ============================================================================
;; TYPE GUI
;; ----------------------------------------------------------------------------
;; 简洁的构建查看器：选择 build.scm 与规则集，运行构建并查看每个阶段的输出，
;; 以及相邻阶段的左右对照。支持：
;;   racket src/type-gui.rkt [build.scm]
;;   racket src/type.rkt --gui [build.scm]
;; ============================================================================

(require racket/gui/base
         racket/class
         racket/file
         racket/list
         racket/path
         racket/string
         racket/runtime-path
         "build/system.rkt"
         "build/env.rkt")

(provide run-gui)

(define-runtime-path this-file "type-gui.rkt")

;; ============================================================================
;; 通用小工具
;; ============================================================================

(define (pad-left s width)
  (string-append (make-string (max 0 (- width (string-length s))) #\space) s))

(define (pad-right s width)
  (string-append s (make-string (max 0 (- width (string-length s))) #\space)))

(define (slashify s)
  (string-join (string-split s "\\") "/"))

(define (absolute-path-string p)
  (path->string
   (simplify-path
    (path->complete-path (if (path? p) p (string->path p))))))

(define (resolve-under base p)
  (define base-str (absolute-path-string base))
  (define p* (if (path? p) p (string->path p)))
  (if (absolute-path? p*)
      (absolute-path-string p*)
      (absolute-path-string (build-path base-str p*))))

(define (display-rules-path p root)
  (define abs (resolve-under root p))
  (define root-abs (absolute-path-string root))
  (define abs-s (slashify abs))
  (define root-s (slashify root-abs))
  (define abs-low (string-downcase abs-s))
  (define root-low (string-downcase root-s))
  (define prefix (string-append root-low "/"))
  (cond
    [(string=? abs-low root-low) "."]
    [(string-prefix? abs-low prefix)
     (substring abs-s (string-length root-s))]
    [else abs-s]))

(define (format-extra-options decl)
  (define extras
    (filter (lambda (opt)
              (and (pair? opt) (not (eq? (car opt) 'rules))))
            (cdr decl)))
  (string-join (map (lambda (opt) (format "~a" opt)) extras) " "))

(define (format-seconds seconds)
  (define hundredths (inexact->exact (round (* seconds 100))))
  (format "~a.~a"
          (quotient hundredths 100)
          (pad-left (number->string (remainder hundredths 100)) 2)))

;; ============================================================================
;; 阶段与快照数据
;; ============================================================================

(struct stage-item (index name decl rules rules-display display) #:transparent)
(struct snapshot (index title text) #:transparent)
(struct diff-op (kind left right) #:transparent)

(define (stage-default-rules decl)
  (define opts (option-list->alist (cdr decl)))
  (define pair (assoc 'rules opts))
  (and pair (cdr pair)))

(define (stage-effective-rules decl override)
  (or override (stage-default-rules decl)))

(define (make-stage-item index name decl rules rules-display override? display)
  (stage-item index name decl rules rules-display display))

(define (format-stage-item index name decl rules rules-display override?)
  (define extras (format-extra-options decl))
  (define rules-text (or rules-display ""))
  (string-append
   (pad-left (number->string index) 2)
   "  "
   (pad-right (symbol->string name) 9)
   "  "
   rules-text
   (if override? " *" "")
   (if (string=? extras "") "" (string-append "  " extras))))

(define (stage-item-title item)
  (if (= (stage-item-index item) -1)
      "输入（初始源码）"
      (let ([rules (stage-item-rules-display item)])
        (format "阶段 ~a  ~a~a"
                (stage-item-index item)
                (stage-item-name item)
                (if rules (format "  (~a)" rules) "")))))

;; ============================================================================
;; 构建环境输出格式化
;; ============================================================================

(define env-hidden-keys '(base-dir options))
(define env-key-order
  '(source state global sources code data bss-size layout data-layout symbols relocs
    linked targets artifacts class word-size bin bin-bytes bin-layout
    bin-load-addr elf-executable elf-object elf-executable-path elf-object-path))

(define (ordered-env env)
  (define visible
    (filter (lambda (kv) (not (memq (car kv) env-hidden-keys))) env))
  (define known
    (let loop ([keys env-key-order] [acc '()])
      (cond
        [(null? keys) (reverse acc)]
        [else
         (define pair (assoc (car keys) visible))
         (loop (cdr keys) (if pair (cons pair acc) acc))])))
  (define rest
    (filter (lambda (kv) (not (memq (car kv) env-key-order))) visible))
  (append known
          (sort rest
                (lambda (a b)
                  (string<? (symbol->string (car a))
                            (symbol->string (car b)))))))

(define (u8->hex n)
  (let ([s (number->string n 16)])
    (if (< (string-length s) 2) (string-append "0" s) s)))

(define (format-bytes-summary b [limit 128])
  (define n (bytes-length b))
  (define m (min n limit))
  (define lines
    (let loop ([off 0] [acc '()])
      (if (>= off m)
          (reverse acc)
          (let* ([end (min (+ off 16) m)]
                 [hex (string-join
                       (for/list ([i (in-range off end)])
                         (u8->hex (bytes-ref b i)))
                       " ")])
            (loop (+ off 16)
                  (cons (format "  ~a: ~a"
                                (pad-left (number->string off 16) 4)
                                hex)
                        acc))))))
  (string-join
   (append (list (format "#bytes(~a)" n))
           lines
           (if (> n limit)
               (list (format "  ... 共 ~a 字节（仅预览前 ~a 字节）" n limit))
               '()))
   "\n"))

(define (pretty-to-string v)
  (with-output-to-string (lambda () (pretty-print v))))

(define (truncate-output text limit)
  (if (> (string-length text) limit)
      (string-append (substring text 0 limit)
                     (format "\n... [输出过长，已截断；原长度 ~a 字符]\n"
                             (string-length text)))
      text))

(define (format-env-value v)
  (cond
    [(bytes? v) (format-bytes-summary v)]
    [else (truncate-output (pretty-to-string v) 200000)]))

(define (format-env env)
  (define sections
    (append*
     (for/list ([kv (in-list (ordered-env env))])
       (list (format "[~a]" (car kv))
             (format-env-value (cdr kv))
             ""))))
  (string-join (append (list "; 阶段输出（构建环境）" "") sections) "\n"))

;; ============================================================================
;; 行级差异（Myers）与左右对齐
;; ============================================================================

(define (split-lines text)
  (define parts (regexp-split #rx"\n" text))
  (if (and (pair? parts) (string=? (last parts) ""))
      (reverse (cdr (reverse parts)))
      parts))

(define (myers-diff a b)
  (define n (length a))
  (define m (length b))
  (cond
    [(zero? n)
     (for/list ([x (in-list b)]) (diff-op 'insert #f x))]
    [(zero? m)
     (for/list ([x (in-list a)]) (diff-op 'delete x #f))]
    [else
     (let ()
       (define av (list->vector a))
       (define bv (list->vector b))
       (define max-d (+ n m))
       (define offset max-d)
       (define v (make-vector (add1 (* 2 max-d)) 0))
       (define trace (make-hash))
       (define final-d
         (let outer ([d 0])
           (define snap (vector-copy v))
           (define done
             (let inner ([k (- d)])
               (cond
                 [(> k d) #f]
                 [else
                  (let* ([x
                          (if (or (= k (- d))
                                  (and (not (= k d))
                                       (< (vector-ref v (+ offset k -1))
                                          (vector-ref v (+ offset k 1)))))
                              (vector-ref v (+ offset k 1))
                              (add1 (vector-ref v (+ offset k -1))))]
                         [y (- x k)])
                    (define-values (x2 y2)
                      (let snake ([sx x] [sy y])
                        (if (and (< sx n) (< sy m)
                                 (equal? (vector-ref av sx) (vector-ref bv sy)))
                            (snake (add1 sx) (add1 sy))
                            (values sx sy))))
                    (vector-set! v (+ offset k) x2)
                    (if (and (>= x2 n) (>= y2 m))
                        #t
                        (inner (+ k 2))))])))
           (hash-set! trace d snap)
           (if done d (outer (add1 d)))))
       (let loop ([d final-d] [x n] [y m] [ops '()])
         (if (< d 0)
             ops
             (let* ([v (hash-ref trace d)]
                    [k (- x y)]
                    [prev-k
                     (if (or (= k (- d))
                             (and (not (= k d))
                                  (< (vector-ref v (+ offset k -1))
                                     (vector-ref v (+ offset k 1)))))
                         (+ k 1)
                         (- k 1))]
                    [prev-x (vector-ref v (+ offset prev-k))]
                    [prev-y (- prev-x prev-k)])
               (define-values (x1 y1 ops1)
                 (let snake ([sx x] [sy y] [acc ops])
                   (if (and (> sx prev-x) (> sy prev-y))
                       (snake (sub1 sx) (sub1 sy)
                              (cons (diff-op 'equal
                                             (vector-ref av (sub1 sx))
                                             (vector-ref bv (sub1 sy)))
                                    acc))
                       (values sx sy acc))))
               (cond
                 [(zero? d) ops1]
                 [(= x1 prev-x)
                  (loop (sub1 d) x1 (sub1 y1)
                        (cons (diff-op 'insert #f (vector-ref bv (sub1 y1))) ops1))]
                 [else
                  (loop (sub1 d) (sub1 x1) y1
                        (cons (diff-op 'delete (vector-ref av (sub1 x1)) #f) ops1))])))))]))

(define (ops->rows ops)
  (define rows '())
  (define dels '())
  (define inss '())
  (define (flush!)
    (let loop ([ds (reverse dels)] [is (reverse inss)])
      (cond
        [(and (null? ds) (null? is)) (void)]
        [(and (pair? ds) (pair? is))
         (set! rows (cons (list (car ds) (car is) 'changed) rows))
         (loop (cdr ds) (cdr is))]
        [(pair? ds)
         (set! rows (cons (list (car ds) "" 'deleted) rows))
         (loop (cdr ds) '())]
        [else
         (set! rows (cons (list "" (car is) 'added) rows))
         (loop '() (cdr is))]))
    (set! dels '())
    (set! inss '()))
  (for ([op (in-list ops)])
    (cond
      [(eq? (diff-op-kind op) 'equal)
       (flush!)
       (set! rows (cons (list (diff-op-left op) (diff-op-right op) 'same) rows))]
      [(eq? (diff-op-kind op) 'delete)
       (set! dels (cons (diff-op-left op) dels))]
      [else
       (set! inss (cons (diff-op-right op) inss))]))
  (flush!)
  (reverse rows))

(define (rows->text rows which)
  (define lines
    (map (lambda (row) (if (eq? which 'left) (car row) (cadr row))) rows))
  (define text
    (if (null? lines)
        ""
        (string-append (string-join lines "\n") "\n")))
  (define spans
    (let loop ([rs rows] [offset 0] [acc '()])
      (if (null? rs)
          (reverse acc)
          (let* ([row (car rs)]
                 [kind (caddr row)]
                 [line (if (eq? which 'left) (car row) (cadr row))]
                 [len (string-length line)]
                 [highlight?
                  (if (eq? which 'left)
                      (memq kind '(changed deleted))
                      (memq kind '(changed added)))]
                 [acc1 (if (and highlight? (> len 0))
                           (cons (list offset (+ offset len)) acc)
                           acc)])
            (loop (cdr rs) (+ offset len 1) acc1)))))
  (values text spans))

(define (count-row-kind rows kind)
  (let loop ([rs rows] [n 0])
    (if (null? rs)
        n
        (loop (cdr rs)
              (if (eq? (caddr (car rs)) kind) (add1 n) n)))))

;; ============================================================================
;; GUI 状态
;; ============================================================================

(define frame #f)
(define build-file-field #f)
(define rules-root-field #f)
(define browse-build-button #f)
(define load-button #f)
(define reset-root-button #f)
(define run-button #f)
(define stage-list #f)
(define stage-rules-field #f)
(define choose-rules-button #f)
(define reset-rules-button #f)
(define tabs #f)
(define view-container #f)
(define output-title #f)
(define output-editor #f)
(define compare-title #f)
(define compare-summary #f)
(define compare-left-title #f)
(define compare-right-title #f)
(define compare-left-editor #f)
(define compare-right-editor #f)
(define log-editor #f)
(define status-msg #f)
(define views '())
(define active-view 0)
(define base-font-delta #f)
(define red-delta #f)
(define green-delta #f)

(define current-decl #f)
(define loaded-build-path #f)
(define default-rules-root #f)
(define stage-overrides (make-hash))
(define stage-items '())
(define snapshots (make-hash))
(define failure-info #f)
(define current-selection #f)
(define building? #f)
(define build-thread #f)
(define log-buffer "")

;; ============================================================================
;; 状态与视图更新
;; ============================================================================

(define (set-status msg)
  (when status-msg (send status-msg set-label msg)))

(define (set-editor-text editor text [highlights '()])
  (send editor lock #f)
  (send editor erase)
  (when (and text (not (string=? text "")))
    (send editor insert text))
  (define end (send editor last-position))
  (when (> end 0)
    (send editor change-style base-font-delta 0 end)
    (for ([h (in-list highlights)])
      (when (< (car h) (cadr h))
        (send editor change-style (caddr h) (car h) (cadr h)))))
  (send editor lock #t))

(define (update-log-editor)
  (when log-editor
    (set-editor-text log-editor log-buffer)))

(define (log-append line)
  (set! log-buffer (string-append log-buffer line "\n"))
  (update-log-editor))

(define (current-item)
  (and current-selection
       (< current-selection (length stage-items))
       (list-ref stage-items current-selection)))

(define (item-for-index idx)
  (and (>= idx -1)
       (< (add1 idx) (length stage-items))
       (list-ref stage-items (add1 idx))))

(define (current-root-path)
  (define raw (string-trim (send rules-root-field get-value)))
  (define base (if current-decl
                   (build-decl-base-dir current-decl)
                   (absolute-path-string (current-directory))))
  (if (string=? raw "")
      (absolute-path-string base)
      (resolve-under base raw)))

(define (declared-rules-root decl)
  (define pair (assoc 'rules-root (build-decl-global-options decl)))
  (resolve-under (build-decl-base-dir decl)
                 (if pair (cdr pair) "")))

(define (update-stage-buttons)
  (define item (current-item))
  (define idx (and item (stage-item-index item)))
  (define has-stage (and idx (>= idx 0)))
  (send choose-rules-button enable (and (not building?) has-stage))
  (send reset-rules-button
        enable (and (not building?) has-stage (hash-has-key? stage-overrides idx))))

(define (update-selected-stage-controls)
  (define item (current-item))
  (define idx (and item (stage-item-index item)))
  (cond
    [(and item (>= idx 0))
     (define override? (hash-has-key? stage-overrides idx))
     (define text (or (stage-item-rules-display item) "(该阶段没有规则集)"))
     (send stage-rules-field set-value
           (if override? (string-append text "  [自定义]") text))
     (update-stage-buttons)]
    [else
     (send stage-rules-field set-value "")
     (send choose-rules-button enable #f)
     (send reset-rules-button enable #f)]))

(define (refresh-output)
  (define item (current-item))
  (cond
    [(not item)
     (send output-title set-label "阶段输出")
     (set-editor-text output-editor "; 请选择左侧阶段。\n")]
    [else
     (define idx (stage-item-index item))
     (define snap (hash-ref snapshots idx #f))
     (define title (string-append "阶段输出：" (stage-item-title item)))
     (send output-title set-label title)
     (cond
       [snap
        (set-editor-text output-editor (snapshot-text snap))]
       [(and failure-info (equal? idx (car failure-info)))
        (set-editor-text
         output-editor
         (format "; 该阶段构建失败\n\n~a\n" (cdr failure-info)))]
       [else
        (set-editor-text
         output-editor
         "; 尚无输出。点击“运行构建”后查看该阶段结果。\n")])]))

(define (refresh-compare)
  (define item (current-item))
  (cond
    [(or (not item) (= (stage-item-index item) -1))
     (send compare-title set-label "相邻阶段对照")
     (send compare-summary set-label "请选择左侧的构建阶段查看与上一阶段的对照。")
     (send compare-left-title set-label "上一阶段")
     (send compare-right-title set-label "当前阶段")
     (set-editor-text compare-left-editor "")
     (set-editor-text compare-right-editor "")]
    [else
     (define idx (stage-item-index item))
     (define prev-idx (sub1 idx))
     (define prev-item (item-for-index prev-idx))
     (define curr-snap (hash-ref snapshots idx #f))
     (define prev-snap (hash-ref snapshots prev-idx #f))
     (define prev-label (if prev-item (stage-item-title prev-item) (format "阶段 ~a" prev-idx)))
     (define curr-label (stage-item-title item))
     (send compare-title
           set-label (format "相邻阶段对照：~a  →  ~a" prev-label curr-label))
     (send compare-left-title set-label (format "上一阶段：~a" prev-label))
     (send compare-right-title set-label (format "当前阶段：~a" curr-label))
     (cond
       [(not curr-snap)
        (define prev-text (if prev-snap (snapshot-text prev-snap) ""))
        (set-editor-text compare-left-editor prev-text)
        (if (and failure-info (equal? idx (car failure-info)))
            (begin
              (send compare-summary
                    set-label (format "当前阶段构建失败：~a" (cdr failure-info)))
              (set-editor-text
               compare-right-editor
               (format "; 该阶段构建失败\n\n~a\n" (cdr failure-info))))
            (begin
              (send compare-summary set-label "当前阶段尚无输出。")
              (set-editor-text compare-right-editor "; 尚未生成当前阶段输出。\n")))]
       [(not prev-snap)
        (send compare-summary set-label "上一阶段没有可用输出，仅显示当前阶段。")
        (set-editor-text compare-left-editor "; 上一阶段没有可用输出。\n")
        (set-editor-text compare-right-editor (snapshot-text curr-snap))]
       [else
        (define prev-text (snapshot-text prev-snap))
        (define curr-text (snapshot-text curr-snap))
        (define rows (ops->rows (myers-diff (split-lines prev-text)
                                            (split-lines curr-text))))
        (define-values (ltext lspans) (rows->text rows 'left))
        (define-values (rtext rspans) (rows->text rows 'right))
        (define (make-highlights spans delta)
          (for/list ([sp (in-list spans)])
            (list (car sp) (cadr sp) delta)))
        (set-editor-text compare-left-editor ltext
                         (make-highlights lspans red-delta))
        (set-editor-text compare-right-editor rtext
                         (make-highlights rspans green-delta))
        (define added (count-row-kind rows 'added))
        (define deleted (count-row-kind rows 'deleted))
        (define changed (count-row-kind rows 'changed))
        (send compare-summary
              set-label
              (if (and (zero? added) (zero? deleted) (zero? changed))
                  "两个阶段输出完全相同。"
                  (format "新增 ~a 行，删除 ~a 行，修改 ~a 行。" added deleted changed)))])]))

(define (refresh-views)
  (refresh-output)
  (refresh-compare)
  (update-log-editor))

(define (switch-view n)
  (set! active-view n)
  (when (and view-container (pair? views))
    (define active (list-ref views n))
    (send view-container change-children (lambda (children) (list active))))
  (refresh-views))

(define (select-stage pos)
  (set! current-selection pos)
  (when stage-list
    (send stage-list set-selection pos))
  (update-selected-stage-controls)
  (refresh-views))

(define (rebuild-stage-list)
  (define decl current-decl)
  (define old-item (current-item))
  (define old-idx (and old-item (stage-item-index old-item)))
  (define root (current-root-path))
  (define input-item
    (stage-item -1 'input '() #f #f "输入  初始源码"))
  (define stage-entries
    (if decl
        (let ([stages (build-decl-stages decl)])
          (for/list ([st (in-list stages)] [i (in-naturals)])
            (define name (car st))
            (define override (hash-ref stage-overrides i #f))
            (define rules (stage-effective-rules st override))
            (define rules-display
              (and rules (display-rules-path rules root)))
            (define display
              (format-stage-item i name st rules rules-display (and override #t)))
            (stage-item i name st rules rules-display display)))
        '()))
  (set! stage-items (cons input-item stage-entries))
  (define labels (map stage-item-display stage-items))
  (when (pair? labels)
    (send stage-list set labels))
  ;; 保持原先选择的阶段；否则优先选中第一个构建阶段。
  (define pos
    (cond
      [(and old-idx
            (>= old-idx -1)
            (< (add1 old-idx) (length stage-items)))
       (add1 old-idx)]
      [(> (length stage-items) 1) 1]
      [else 0]))
  (select-stage pos))

;; ============================================================================
;; 声明读取与规则集选择
;; ============================================================================

(define (read-declaration-or-report path)
  (with-handlers
      ([exn:fail?
        (lambda (e)
          (define msg (string-append "载入失败：" (exn-message e)))
          (set-status msg)
          (log-append msg)
          #f)])
    (read-build-declaration path)))

(define (load-build-file)
  (define raw (string-trim (send build-file-field get-value)))
  (cond
    [(string=? raw "")
     (set-status "请先选择 build 文件。")
     #f]
    [else
     (define abs (absolute-path-string raw))
     (send build-file-field set-value abs)
     (define decl (read-declaration-or-report abs))
     (cond
       [decl
        (set! snapshots (make-hash))
        (set! failure-info #f)
        (set! log-buffer "")
        (set! stage-overrides (make-hash))
        (set! current-decl decl)
        (set! loaded-build-path abs)
        (set! default-rules-root (declared-rules-root decl))
        (send rules-root-field set-value (slashify default-rules-root))
        (rebuild-stage-list)
        (refresh-views)
        (set-status (format "已载入 ~a 个阶段：~a"
                            (length (build-decl-stages decl)) abs))
        (log-append (format "载入构建文件：~a" abs))
        (update-log-editor)
        #t]
       [else #f])]))

(define (reload-declaration-preserving-choices abs)
  (with-handlers
      ([exn:fail?
        (lambda (e)
          (define msg (string-append "读取构建文件失败：" (exn-message e)))
          (set-status msg)
          (log-append msg)
          #f)])
    (define decl (read-build-declaration abs))
    (set! current-decl decl)
    (rebuild-stage-list)
    #t))

(define (choose-build-file)
  (define current (string-trim (send build-file-field get-value)))
  (define start-dir
    (let ([dir (and (not (string=? current "")) (path-only current))])
      (if (and dir (directory-exists? dir))
          (path->string dir)
          (path->string (current-directory)))))
  (define chosen
    (get-file "选择 build.scm" frame start-dir "build.scm" #f '()
              (list (list "Build 文件 (build.scm)" "build.scm")
                    (list "Scheme 文件 (*.scm)" "*.scm")
                    (list "所有文件" "*.*"))))
  (when chosen
    (send build-file-field set-value (absolute-path-string chosen))
    (load-build-file)))

(define (choose-stage-rules)
  (define item (current-item))
  (define idx (and item (stage-item-index item)))
  (when (and idx (>= idx 0))
    (define root (current-root-path))
    (define start-dir (if (directory-exists? root) root (current-directory)))
    (define chosen
      (get-file (format "为阶段 ~a 选择规则集文件" idx)
                frame (path->string start-dir) #f #f '()
                (list (list "规则文件 (*.scm)" "*.scm")
                      (list "所有文件" "*.*"))))
    (when chosen
      (define abs (absolute-path-string chosen))
      (hash-set! stage-overrides idx abs)
      (rebuild-stage-list)
      (select-stage (add1 idx))
      (set-status (format "阶段 ~a 使用规则集：~a" idx (slashify abs))))))

(define (reset-stage-rules)
  (define item (current-item))
  (define idx (and item (stage-item-index item)))
  (when (and idx (>= idx 0))
    (hash-remove! stage-overrides idx)
    (rebuild-stage-list)
    (select-stage (add1 idx))
    (set-status (format "阶段 ~a 已恢复默认规则集。" idx))))

(define (reset-rules-root)
  (when current-decl
    (send rules-root-field set-value (slashify default-rules-root))
    (rebuild-stage-list)
    (set-status "规则集根目录已恢复为 build 声明中的默认值。")))

;; ============================================================================
;; 构建执行（后台线程）
;; ============================================================================

(define (replace-stage-rules decl rules-path)
  (define name (car decl))
  (define (replace opts)
    (cond
      [(null? opts) (list (list 'rules rules-path))]
      [(and (pair? (car opts)) (eq? (caar opts) 'rules))
       (cons (list 'rules rules-path) (cdr opts))]
      [else (cons (car opts) (replace (cdr opts)))]))
  (cons name (replace (cdr decl))))

(define (set-busy busy?)
  (set! building? busy?)
  (send run-button enable (not busy?))
  (send browse-build-button enable (not busy?))
  (send load-button enable (not busy?))
  (send reset-root-button enable (not busy?))
  (update-stage-buttons))

(define (handle-snapshot snap)
  (hash-set! snapshots (snapshot-index snap) snap)
  (when (>= (snapshot-index snap) 0)
    (log-append (format "阶段 ~a 完成" (snapshot-index snap)))
    (set-status (format "构建中…… 已完成阶段 ~a" (snapshot-index snap))))
  (refresh-views)
  (define item (current-item))
  (when (and item (not (= (stage-item-index item) -1))
             (= (stage-item-index item) (snapshot-index snap)))
    (refresh-output)
    (refresh-compare)))

(define (finish-build-ok collected start-ms total)
  (for ([snap (in-list collected)])
    (hash-set! snapshots (snapshot-index snap) snap))
  (set-busy #f)
  (define elapsed (/ (- (current-milliseconds) start-ms) 1000.0))
  (define msg (format "构建成功：~a 个阶段，耗时 ~a 秒。"
                      total (format-seconds elapsed)))
  (set-status msg)
  (log-append msg)
  (update-log-editor)
  (when (or (not current-selection)
            (>= current-selection (length stage-items)))
    (select-stage (if (> (length stage-items) 1) 1 0)))
  (refresh-views))

(define (finish-build-failed collected e start-ms total)
  (for ([snap (in-list collected)])
    (hash-set! snapshots (snapshot-index snap) snap))
  (set-busy #f)
  (define completed (max 0 (sub1 (length collected))))
  (define fail-index (if (< completed total) completed #f))
  (set! failure-info (cons fail-index (exn-message e)))
  (define elapsed (/ (- (current-milliseconds) start-ms) 1000.0))
  (define msg (format "构建失败（耗时 ~a 秒）：~a"
                      (format-seconds elapsed) (exn-message e)))
  (set-status msg)
  (log-append msg)
  (update-log-editor)
  (when fail-index
    (select-stage (add1 fail-index)))
  (refresh-views))

(define (start-build)
  (define decl current-decl)
  (define base-dir (build-decl-base-dir decl))
  (define root-path (current-root-path))
  (define stages0 (build-decl-stages decl))
  (define stages*
    (for/list ([st (in-list stages0)] [i (in-naturals)])
      (define override (hash-ref stage-overrides i #f))
      (if override (replace-stage-rules st override) st)))
  (define global-options
    (cons (cons 'rules-root root-path)
          (build-decl-global-options decl)))
  (set! snapshots (make-hash))
  (set! failure-info #f)
  (set! log-buffer "")
  (set-busy #t)
  (set-status "构建中……")
  (log-append (format "开始构建：~a" (build-decl-path decl)))
  (log-append (format "规则集根目录：~a" (slashify root-path)))
  (update-log-editor)
  (refresh-views)
  (define start-ms (current-milliseconds))
  (define total (length stages*))
  (define collected '())
  (define (record! snap)
    (set! collected (cons snap collected)))
  (set! build-thread
        (thread
         (lambda ()
           (with-handlers
               ([exn:fail?
                 (lambda (e)
                   (queue-callback
                    (lambda ()
                      (finish-build-failed collected e start-ms total))))])
             (build (build-decl-source decl)
                    stages*
                    #:base-dir base-dir
                    #:dump-dir (build-decl-dump-dir decl)
                    #:global-options global-options
                    #:on-init
                    (lambda (env)
                      (define snap
                        (snapshot -1 "输入（初始源码）" (format-env env)))
                      (record! snap)
                      (queue-callback (lambda () (handle-snapshot snap))))
                    #:on-stage
                    (lambda (index name stage-decl options before after)
                      (declare-stage-callback
                       index name stage-decl options before after
                       record!)))
             (queue-callback
              (lambda ()
                (finish-build-ok collected start-ms total)))))))
  (void))

(define (declare-stage-callback index name stage-decl options before after record!)
  (define snap
    (snapshot index
              (format "~a ~a" index name)
              (format-env after)))
  (record! snap)
  (queue-callback (lambda () (handle-snapshot snap))))

(define (run-build)
  (unless building?
    (define raw (string-trim (send build-file-field get-value)))
    (cond
      [(string=? raw "")
       (set-status "请先选择 build 文件。")]
      [else
       (define abs (absolute-path-string raw))
       (cond
         [(or (not loaded-build-path)
              (not (string=? abs loaded-build-path)))
          (when (load-build-file)
            (start-build))]
         [else
          (when (reload-declaration-preserving-choices abs)
            (start-build))])])))

;; ============================================================================
;; 界面构造
;; ============================================================================

(define (default-build-file)
  (define cwd (current-directory))
  (define repo-root
    (path->complete-path (build-path (path-only this-file) "..")))
  (define candidates
    (list (build-path cwd "example" "stdrule" "smoke" "build.scm")
          (build-path repo-root "example" "stdrule" "smoke" "build.scm")
          (build-path cwd "example" "rv32_elf" "build.scm")
          (build-path repo-root "example" "rv32_elf" "build.scm")))
  (let loop ([cs candidates])
    (cond
      [(null? cs) ""]
      [(file-exists? (car cs)) (absolute-path-string (car cs))]
      [else (loop (cdr cs))])))

(define (make-code-editor parent [min-height 160])
  (define ed (new text%))
  (define cv (new editor-canvas%
                 [parent parent]
                 [min-height min-height]
                 [stretchable-width #t]
                 [stretchable-height #t]))
  (send cv set-editor ed)
  (send ed lock #t)
  (values ed cv))

(define (build-gui)
  (set! frame
        (new frame%
             [label "TYPE GUI"]
             [width 1180]
             [height 780]
             [min-width 860]
             [min-height 560]))
  (define main-panel
    (new vertical-panel% [parent frame] [spacing 6]))

  ;; 顶部：构建文件与规则集根目录
  (define top-panel
    (new vertical-panel% [parent main-panel]
         [stretchable-width #t] [stretchable-height #f] [spacing 4]))
  (define build-row
    (new horizontal-panel% [parent top-panel]
         [alignment '(left center)] [stretchable-width #t]
         [stretchable-height #f] [spacing 6]))
  (new message% [parent build-row] [label "构建文件"])
  (set! build-file-field
        (new text-field% [parent build-row] [label ""] [style '(single)]
             [min-width 260] [stretchable-width #t]))
  (set! browse-build-button
        (new button% [parent build-row] [label "浏览..."]
             [callback (lambda (b e) (choose-build-file))]))
  (set! load-button
        (new button% [parent build-row] [label "载入"]
             [callback (lambda (b e) (load-build-file))]))

  (define rules-row
    (new horizontal-panel% [parent top-panel]
         [alignment '(left center)] [stretchable-width #t]
         [stretchable-height #f] [spacing 6]))
  (new message% [parent rules-row] [label "规则集根目录"])
  (set! rules-root-field
        (new text-field% [parent rules-row] [label ""] [style '(single)]
             [min-width 260] [stretchable-width #t]))
  (set! reset-root-button
        (new button% [parent rules-row] [label "恢复默认"]
             [callback (lambda (b e) (reset-rules-root))]))
  (set! run-button
        (new button% [parent rules-row] [label "运行构建"]
             [callback (lambda (b e) (run-build))]))

  ;; 中部：左侧阶段列表，右侧输出/对照/日志
  (define middle
    (new horizontal-panel% [parent main-panel]
         [alignment '(left top)] [stretchable-width #t]
         [stretchable-height #t] [spacing 8]))
  (define left-panel
    (new vertical-panel% [parent middle]
         [min-width 330] [stretchable-width #f]
         [stretchable-height #t] [spacing 4]))
  (new message% [parent left-panel] [label "阶段列表"])
  (set! stage-list
        (new list-box% [parent left-panel] [label ""] [choices '()]
             [style '(single)] [min-width 320]
             [stretchable-width #t] [stretchable-height #t]
             [callback (lambda (lb e)
                         (define sel (send lb get-selection))
                         (when sel (select-stage sel)))]))
  (new message% [parent left-panel] [label "所选阶段规则集"])
  (set! stage-rules-field
        (new text-field% [parent left-panel] [label ""] [style '(single)]
             [min-width 280] [stretchable-width #t]))
  (send stage-rules-field enable #f)
  (define rules-button-row
    (new horizontal-panel% [parent left-panel]
         [alignment '(left center)] [stretchable-width #t]
         [stretchable-height #f] [spacing 6]))
  (set! choose-rules-button
        (new button% [parent rules-button-row] [label "选择规则..."]
             [callback (lambda (b e) (choose-stage-rules))]))
  (set! reset-rules-button
        (new button% [parent rules-button-row] [label "恢复默认"]
             [callback (lambda (b e) (reset-stage-rules))]))

  (define right-panel
    (new vertical-panel% [parent middle]
         [stretchable-width #t] [stretchable-height #t] [spacing 2]))
  (set! tabs
        (new tab-panel% [parent right-panel]
             [choices '("阶段输出" "相邻对照" "构建日志")]
             [stretchable-width #t] [stretchable-height #f]
             [callback (lambda (tp e)
                         (define sel (send tp get-selection))
                         (when sel (switch-view sel)))]))
  (set! view-container
        (new panel% [parent right-panel]
             [stretchable-width #t] [stretchable-height #t]))

  ;; 视图 1：阶段输出
  (define output-panel
    (new vertical-panel% [parent view-container]
         [stretchable-width #t] [stretchable-height #t] [spacing 4]))
  (set! output-title
        (new message% [parent output-panel] [label "阶段输出"]))
  (define-values (out-ed out-cv) (make-code-editor output-panel 200))
  (set! output-editor out-ed)

  ;; 视图 2：相邻阶段对照（左右并排）
  (define compare-panel
    (new vertical-panel% [parent view-container]
         [stretchable-width #t] [stretchable-height #t] [spacing 4]))
  (set! compare-title
        (new message% [parent compare-panel] [label "相邻阶段对照"]))
  (set! compare-summary
        (new message% [parent compare-panel] [label ""]))
  (define compare-columns
    (new horizontal-panel% [parent compare-panel]
         [alignment '(left top)] [stretchable-width #t]
         [stretchable-height #t] [spacing 6]))
  (define left-col
    (new vertical-panel% [parent compare-columns]
         [stretchable-width #t] [stretchable-height #t] [spacing 2]))
  (define right-col
    (new vertical-panel% [parent compare-columns]
         [stretchable-width #t] [stretchable-height #t] [spacing 2]))
  (set! compare-left-title
        (new message% [parent left-col] [label "上一阶段"]))
  (define-values (cl-ed cl-cv) (make-code-editor left-col 180))
  (set! compare-left-editor cl-ed)
  (set! compare-right-title
        (new message% [parent right-col] [label "当前阶段"]))
  (define-values (cr-ed cr-cv) (make-code-editor right-col 180))
  (set! compare-right-editor cr-ed)

  ;; 视图 3：构建日志
  (define log-panel
    (new vertical-panel% [parent view-container]
         [stretchable-width #t] [stretchable-height #t] [spacing 4]))
  (new message% [parent log-panel] [label "构建日志"])
  (define-values (lg-ed lg-cv) (make-code-editor log-panel 200))
  (set! log-editor lg-ed)

  ;; 底部状态栏
  (define status-row
    (new horizontal-panel% [parent main-panel]
         [alignment '(left center)] [stretchable-width #t]
         [stretchable-height #f] [spacing 6]))
  (set! status-msg
        (new message% [parent status-row] [label "就绪"]
             [stretchable-width #t]))

  ;; 字体与差异高亮样式（Racket 7.5 使用 style-delta% 设置方法）
  (set! base-font-delta (new style-delta%))
  (send base-font-delta set-family 'modern)
  (set! red-delta (new style-delta%))
  (send red-delta set-delta-background (make-color 255 232 232))
  (set! green-delta (new style-delta%))
  (send green-delta set-delta-background (make-color 232 255 232))

  (set! views (list output-panel compare-panel log-panel))
  (switch-view 0)

  ;; 初始值
  (define default-file (default-build-file))
  (send build-file-field set-value default-file)
  (when (not (string=? default-file ""))
    (set-status "已选择默认示例，点击“载入”读取阶段列表。"))
  (send load-button enable #t)
  (update-selected-stage-controls)
  (void))

(define (run-gui [build-path-arg #f])
  (build-gui)
  (when build-path-arg
    (send build-file-field set-value (absolute-path-string build-path-arg)))
  (send frame show #t)
  (define selected (string-trim (send build-file-field get-value)))
  (when (not (string=? selected ""))
    (load-build-file))
  (void))

(module+ main
  (define args (vector->list (current-command-line-arguments)))
  (define smoke? (and (member "--smoke" args) #t))
  (define clean-args (remove "--smoke" args))
  (define path-arg
    (and (pair? clean-args)
         (not (string-prefix? (car clean-args) "--"))
         (car clean-args)))
  (run-gui path-arg)
  (when smoke?
    (define smoke-timer #f)
    (set! smoke-timer
          (new timer%
               [interval 100]
               [notify-callback
                (lambda ()
                  (unless building?
                    (send smoke-timer stop)
                    (define label (send status-msg get-label))
                    (printf "~a\n" label)
                    (send frame show #f)
                    (exit (if (and (string-prefix? label "构建成功") #t) 0 1))))]))
    (queue-callback (lambda () (run-build)))))

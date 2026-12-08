;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tests/smoke-ai.lsp — 跨包 AI 入口 smoke 测试
;; 用法: (load "tests/smoke-ai.lsp") 然后 (@tests:run-smoke)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @tests:call (fn args / r)
  "内部：调用函数并返回 OK/NIL/ERR。"
  "字符串"
  "(@tests:call 'at-edit:ai-square (list '(0 0) 10 0 nil))"
  (setq r (vl-catch-all-apply fn args))
  (cond
    ((vl-catch-all-error-p r)
     (strcat "ERR:" (vl-catch-all-error-message r)))
    ((null r) "NIL")
    ((listp r) (strcat "OK(" (itoa (length r)) ")"))
    (t "OK")))

(defun @tests:run-smoke (/ cases res)
  "运行内置 smoke 用例，返回 ((名称 结果) ...)。"
  "list"
  "(@tests:run-smoke)"
  (setq cases
        (list
          (list "square" 'at-edit:ai-square (list '(0.0 0.0) 100.0 0.0 nil))
          (list "rect-grid" '@arch:ai-rect-grid (list '(0.0 0.0) '(3000.0 2000.0) 3 2))
          (list "stairs" '@arch:ai-stairs (list '(0.0 0.0) 1200.0 3000.0 10 0.0 nil))
          (list "opening" '@arch:ai-opening (list '(0.0 0.0) '(1200.0 600.0) nil))
          (list "table" '@text:ai-table (list '(0.0 0.0) 2 2 300.0 1200.0 nil nil))
          (list "vertical-text" '@text:ai-vertical-text (list '(0.0 0.0) "测试" 100.0 nil))
          (list "mline" 'at-edit:ai-mline (list '((0.0 0.0) (1000.0 0.0)) 50.0 nil))
          (list "ai-road" 'road-cross:ai-road
                (list '((0.0 0.0) (5000.0 0.0) (5000.0 3000.0)) 4000.0 800.0 nil))
          (list "sprocket" '@cnc:ai-sprocket (list '(0.0 0.0) 12.7 19 7.92))
          (list "attrib-increment" '@block:ai-attrib-increment (list nil "NO" 1 1))))
  (setq res nil)
  (foreach c cases
    (setq res (cons (list (car c) (@tests:call (cadr c) (caddr c))) res)))
  (reverse res))

;; at-math/test.lsp — 纯逻辑自测（不绘图、不点选）
;; 用法（CAD 中）:
;;   (load "at-math/test.lsp")
;;   (@math:test-run)
;;
;; 只测四则算式解析/求值/格式化，全部是纯函数；可在任何平台重复跑。
;; 返回值：T 全部通过 / nil 有失败。

(setq @math:*test-pass* 0
      @math:*test-fail* 0
      @math:*test-fails* nil)

(defun @math:test-check (name cond)
  (if cond
    (progn (setq @math:*test-pass* (1+ @math:*test-pass*)) T)
    (progn
      (setq @math:*test-fail* (1+ @math:*test-fail*)
            @math:*test-fails* (cons name @math:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun @math:test-near (name got exp tol)
  (@math:test-check name
    (and (numberp got) (<= (abs (- got exp)) tol))))

(defun @math:test-run (/ r)
  (setq @math:*test-pass* 0
        @math:*test-fail* 0
        @math:*test-fails* nil)
  (princ "\n=== at-math 纯逻辑自测 ===")

  ;; tokenize
  (@math:test-check "tokenize 括号/运算符"
    (equal '("(" 2.0 "+" 3.0 ")" "*" 4.0)
           (@math:cale-tokenize "(2+3)*4")))
  (@math:test-check "tokenize 小数"
    (equal '(12.5 "*" 2.0) (@math:cale-tokenize "12.5*2")))
  (@math:test-check "tokenize 全角括号"
    (equal '("(" 1.0 "+" 2.0 ")") (@math:cale-tokenize "（1+2）")))

  ;; eval
  (@math:test-near "eval 加法" (@math:cale-eval "1200+3600") 4800.0 1e-9)
  (@math:test-near "eval 优先级" (@math:cale-eval "(2+3)*4") 20.0 1e-9)
  (@math:test-near "eval 除法" (@math:cale-eval "10/4") 2.5 1e-9)
  (@math:test-near "eval 一元负号" (@math:cale-eval "-3+5") 2.0 1e-9)
  (@math:test-near "eval 嵌套括号" (@math:cale-eval "((1+2)*(3+4))") 21.0 1e-9)
  (@math:test-check "eval 除零返回 nil" (null (@math:cale-eval "10/0")))
  (@math:test-check "eval 空串返回 nil" (null (@math:cale-eval "")))
  (@math:test-check "eval 非法返回 nil" (null (@math:cale-eval "1++")))

  ;; format
  (@math:test-check "format 整数" (equal "4800" (@math:cale-format 4800.0)))
  (@math:test-check "format 小数" (equal "2.5" (@math:cale-format 2.5)))
  (@math:test-check "format 整数化" (equal "20" (@math:cale-format 20.0)))

  (setq r (zerop @math:*test-fail*))
  (princ (strcat "\n结果: " (itoa @math:*test-pass*) " 通过 / "
                 (itoa @math:*test-fail*) " 失败"))
  (if (not r)
    (progn (princ "\n失败项: ") (foreach x (reverse @math:*test-fails*) (princ (strcat x " ")))))
  (princ)
  r)

(princ "\n;; at-math tests loaded. Run (@math:test-run).\n")

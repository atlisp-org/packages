;; test.lsp — at-arch 纯逻辑自测（不绘图）
(setq at-arch:*test-pass* 0
      at-arch:*test-fail* 0
      at-arch:*test-fails* nil)

(defun at-arch:test-check (name cond)
  (if cond
      (progn (setq at-arch:*test-pass* (1+ at-arch:*test-pass*)) T)
      (progn
        (setq at-arch:*test-fail* (1+ at-arch:*test-fail*)
              at-arch:*test-fails* (cons name at-arch:*test-fails*))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun at-arch:test-near (name got exp tol)
  (at-arch:test-check name
    (and (numberp got) (<= (abs (- got exp)) tol))))

(defun at-arch:test-run (/ p xs pieces lens pair cell)
  (setq at-arch:*test-pass* 0
        at-arch:*test-fail* 0
        at-arch:*test-fails* nil)
  (princ "\n=== at-arch 纯逻辑自测 ===")

  (setq cell (at-arch:room-pad 5 2))
  (at-arch:test-check "room-pad 5 2" (= "05" cell))
  (setq pair (at-arch:room-name-by-rule "prefix" "办公室" 3 "1" 2))
  (at-arch:test-check "prefix 规则名称" (= "办公室03" (car pair)))
  (at-arch:test-check "prefix 规则编号" (= "03" (cdr pair)))
  (setq pair (at-arch:room-name-by-rule "floor" "" 7 "3" 2))
  (at-arch:test-check "floor 规则名称" (= "3-07" (car pair)))
  (at-arch:test-check "floor 规则编号" (= "3-07" (cdr pair)))
  (setq pair (at-arch:room-name-by-rule "floor" "办公室" 7 "3" 2))
  (at-arch:test-check "floor 前缀名称" (= "办公室07" (car pair)))
  (at-arch:test-check "floor 前缀编号" (= "3-07" (cdr pair)))
  (at-arch:test-check "未知规则返回 nil"
    (null (at-arch:room-name-by-rule "bad" "x" 1 "1" 2)))

  (setq p (at-arch:hole-points '(0 0) 900 240 "RECT" 0.0))
  (at-arch:test-check "hole-points 4 点" (= 4 (length p)))
  (at-arch:test-near "hole-points 右上 X" (car (car p)) 450.0 1e-9)
  (at-arch:test-near "hole-points 右上 Y" (cadr (car p)) 120.0 1e-9)
  (at-arch:test-check "hole-points CIRCLE= nil"
    (null (at-arch:hole-points '(0 0) 600 240 "CIRCLE" 0.0)))

  (setq xs (mapcar 'car p))
  (at-arch:test-near "hole-points 宽" (- (apply 'max xs) (apply 'min xs)) 900.0 1e-9)

  (setq pieces (at-arch:split-poly
                 '((0 0) (6000 0))
                 '(1350 -500) '(1350 500)
                 '(2250 -500) '(2250 500)))
  (at-arch:test-check "split-poly 2 段" (= 2 (length pieces)))
  (setq lens (mapcar (function (lambda (r) (distance (car r) (car (reverse r))))) pieces))
  (at-arch:test-near "split-poly 短段" (apply 'min lens) 1350.0 1e-6)
  (at-arch:test-near "split-poly 长段" (apply 'max lens) 3750.0 1e-6)

  (princ (strcat "\n结果: " (itoa at-arch:*test-pass*) " 通过 / "
                 (itoa at-arch:*test-fail*) " 失败"))
  (zerop at-arch:*test-fail*))

(princ "\n;; at-arch tests loaded. Run (at-arch:test-run).\n")

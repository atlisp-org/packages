;; test.lsp — at-stat 纯逻辑自测（不绘图）
(setq at-stat:*test-pass* 0
      at-stat:*test-fail* 0
      at-stat:*test-fails* nil)

(defun at-stat:test-check (name cond)
  (if cond
      (progn (setq at-stat:*test-pass* (1+ at-stat:*test-pass*)) T)
      (progn
        (setq at-stat:*test-fail* (1+ at-stat:*test-fail*)
              at-stat:*test-fails* (cons name at-stat:*test-fails*))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun at-stat:test-run (/ )
  (setq at-stat:*test-pass* 0
        at-stat:*test-fail* 0
        at-stat:*test-fails* nil)
  (princ "\n=== at-stat 纯逻辑自测 ===")

  (at-stat:test-check "cell-str 3.0" (equal "3" (at-stat:cell-str 3.0)))
  (at-stat:test-check "cell-str 2.5" (equal "2.5" (at-stat:cell-str 2.5)))
  (at-stat:test-check "cell-str nil" (equal "" (at-stat:cell-str nil)))
  (at-stat:test-check "last1" (= 3 (at-stat:last1 '(1 2 3))))
  (at-stat:test-check "last1 empty" (null (at-stat:last1 nil)))
  (at-stat:test-check "excel-number 12.5" (= 12.5 (at-stat:excel-number 12.5)))
  (at-stat:test-check "excel-number nil" (null (at-stat:excel-number nil)))
  (at-stat:test-check "ext csv" (equal "CSV" (at-stat:ext "a.csv")))
  (at-stat:test-check "ext xlsx" (equal "XLSX" (at-stat:ext "b.xlsx")))
  (at-stat:test-check "column-widths nil" (null (at-stat:excel-column-widths nil)))

  (princ (strcat "\n结果: " (itoa at-stat:*test-pass*) " 通过 / "
                 (itoa at-stat:*test-fail*) " 失败"))
  (zerop at-stat:*test-fail*))

(princ "\n;; at-stat tests loaded. Run (at-stat:test-run).\n")

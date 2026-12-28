;; at-lab/test.lsp — 纯逻辑自测（不绘图、不点选）
;; 用法（CAD 中）:
;;   (load "at-lab/test.lsp")
;;   (@lab:test-run)
;;
;; 覆盖梅花阵列点表、文本拆分/对齐/结果汇总与结果表列/数据构造，全部是纯函数；
;; 返回值：T 全部通过 / nil 有失败。

(setq @lab:*test-pass* 0
      @lab:*test-fail* 0
      @lab:*test-fails* nil)

(defun @lab:test-check (name cond)
  "记录单项自测结果：cond 为真则通过，否则记录失败项并打印 FAIL。"
  (if cond
    (progn (setq @lab:*test-pass* (1+ @lab:*test-pass*)) T)
    (progn
      (setq @lab:*test-fail* (1+ @lab:*test-fail*)
            @lab:*test-fails* (cons name @lab:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun @lab:test-has-pt (pts pt tol / found)
  "判断点表 pts 中是否存在与 pt 在容差 tol 内相等的点。"
  (if (null tol) (setq tol 1e-9))
  (foreach p pts
    (if (and (car p) (cadr p)
             (equal (car p) (car pt) tol)
             (equal (cadr p) (cadr pt) tol))
      (setq found T)))
  found)

(defun @lab:test-run (/ pts sm tbl)
  "运行 at-lab 纯逻辑自测并打印结果，全部通过返回 T，否则返回 nil。
示例: (@lab:test-run)"
  (setq @lab:*test-pass* 0
        @lab:*test-fail* 0
        @lab:*test-fails* nil)
  (princ "\n=== at-lab 纯逻辑自测 ===")

  ;; 数组：梅花形阵列点表
  (setq pts (@lab:array-circle-points '(0 0) '(10 10) 10 10))
  (@lab:test-check "array 点数" (= 5 (length pts)))
  (@lab:test-check "array 左下角" (@lab:test-has-pt pts '(0 0) 1e-9))
  (@lab:test-check "array 右上角" (@lab:test-has-pt pts '(10 10) 1e-9))
  (@lab:test-check "array 梅花中心点" (@lab:test-has-pt pts '(5 5) 1e-9))
  (@lab:test-check "array 无多余点" (not (@lab:test-has-pt pts '(5 0) 1e-9)))

  ;; 拆分：按分隔符解析与删减首尾字符
  (@lab:test-check "split 基本解析"
    (equal '("A" "100" "B") (@lab:split-text-parse-row "A-100-B" "-" "")))
  (@lab:test-check "split 忽略空字段"
    (equal '("A" "B") (@lab:split-text-parse-row "A--B" "-" "")))
  (@lab:test-check "split 删减首尾空白"
    (equal '("A" "100" "B") (@lab:split-text-parse-row " A - 100 - B " "-" " ")))
  (@lab:test-check "split 空输入返回空表"
    (equal nil (@lab:split-text-parse-row nil "-" "")))

  ;; 拆分：对齐补齐与结果汇总
  (@lab:test-check "split 对齐补齐"
    (equal "  AB  " (@lab:split-text-align 6 "AB")))
  (@lab:test-check "split 已够宽不变"
    (equal "AB" (@lab:split-text-align 0 "AB")))
  (setq sm (@lab:split-text-summary '("x" "y" "z")
                                   '(("A" "B") ("A" "B" "C") nil)))
  (@lab:test-check "summary 行数" (= 3 (length sm)))
  (@lab:test-check "summary 警告行"
    (equal "警告" (nth 3 (nth 0 sm))))
  (@lab:test-check "summary 成功行"
    (equal "成功" (nth 3 (nth 1 sm))))
  (@lab:test-check "summary 失败行"
    (equal "失败" (nth 3 (nth 2 sm))))
  (@lab:test-check "summary 失败说明"
    (equal "无有效字段" (nth 4 (nth 2 sm))))

  ;; 表格：结果表列名与补齐数据
  (setq tbl (@lab:split-text-table-data '(("A" "B") ("C" "D" "E") nil)))
  (@lab:test-check "table 列名"
    (equal '("A" "B" "C") (car tbl)))
  (@lab:test-check "table 数据补齐"
    (equal '(("A" "B" "") ("C" "D" "E") ("" "" "")) (cadr tbl)))
  (@lab:test-check "table 空表返回 nil"
    (equal '(nil nil) (@lab:split-text-table-data nil)))

  (princ (strcat "\n结果: " (itoa @lab:*test-pass*) " 通过 / "
                 (itoa @lab:*test-fail*) " 失败"))
  (if (not (zerop @lab:*test-fail*))
    (progn
      (princ "\n失败项: ")
      (foreach x (reverse @lab:*test-fails*)
        (princ (strcat x " ")))))
  (princ)
  (zerop @lab:*test-fail*))

(princ "\n;; at-lab tests loaded. Run (@lab:test-run).\n")

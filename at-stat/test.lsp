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

(defun at-stat:test-run (/ rows)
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

  (setq rows (at-stat:area-alloc-rows '(("A" 200.0) ("B" 100.0)) 40.0 "area" nil))
  (at-stat:test-check "alloc area A"
                      (and rows (equal 226.6667 (caddr (car rows)) 0.001)))
  (at-stat:test-check "alloc area total"
                      (and rows (equal 340.0 (cadr (car (reverse rows))) 0.001)))
  (setq rows (at-stat:area-alloc-rows '(("A" 200.0) ("B" 100.0)) 40.0 "households" '(1 3)))
  (at-stat:test-check "alloc households A"
                      (and rows (equal 210.0 (caddr (car rows)) 0.001)))
  (at-stat:test-check "alloc households B"
                      (and rows (equal 130.0 (caddr (cadr rows)) 0.001)))
  (setq rows (at-stat:area-alloc-rows '(("A" 200.0) ("B" 100.0)) 40.0 "户数比" '(1 3)))
  (at-stat:test-check "alloc mode alias"
                      (and rows (equal 210.0 (caddr (car rows)) 0.001)))
  (setq rows (at-stat:area-alloc-rows '(("A" 200.0) ("B" 100.0)) 40.0 "custom" '(3 1)))
  (at-stat:test-check "alloc custom A"
                      (and rows (equal 230.0 (caddr (car rows)) 0.001)))
  (at-stat:test-check "alloc custom B"
                      (and rows (equal 110.0 (caddr (cadr rows)) 0.001)))
  (at-stat:test-check "alloc zero weights"
                      (null (at-stat:area-alloc-rows '(("A" 200.0) ("B" 100.0)) 40.0 "custom" '(0 0))))
  (at-stat:test-check "alloc mode normalize"
                      (and (equal "households" (at-stat:area-mode-normalize "户数比"))
                           (equal "custom" (at-stat:area-mode-normalize 'custom))
                           (equal "area" (at-stat:area-mode-normalize nil))))

  ;; 苗木规格分组纯函数
  (at-stat:test-check "mmtj str-cmp lt"
                      (= -1 (at-stat:mmtj-str-cmp "A" "B")))
  (at-stat:test-check "mmtj str-cmp eq"
                      (= 0 (at-stat:mmtj-str-cmp "香樟" "香樟")))
  (at-stat:test-check "mmtj str-cmp gt"
                      (= 1 (at-stat:mmtj-str-cmp "B" "A")))
  (at-stat:test-check "mmtj tags normalize"
                      (and (null (at-stat:mmtj-tags-normalize nil))
                           (equal '("规格") (at-stat:mmtj-tags-normalize "规格"))
                           (equal 'all (at-stat:mmtj-tags-normalize 'all))
                           (equal 'all (at-stat:mmtj-tags-normalize t))
                           (equal '("规格" "胸径") (at-stat:mmtj-tags-normalize '(" 规格 " "胸径" "")))))
  (at-stat:test-check "mmtj attr val"
                      (and (equal "Φ15" (at-stat:mmtj-attr-val '(("规格" . " Φ15 ")) "规格"))
                           (equal "" (at-stat:mmtj-attr-val '(("规格" . "Φ15")) "胸径"))
                           (equal "" (at-stat:mmtj-attr-val nil "规格"))))
  (setq rows '(("香樟" (("规格" . "Φ15") ("胸径" . "15")))
               ("银杏" (("规格" . "Φ10") ("胸径" . "10")))
               ("香樟" (("规格" . "Φ15") ("胸径" . "15")))
               ("香樟" (("规格" . "Φ10") ("胸径" . "10")))))
  (at-stat:test-check "mmtj group by name"
                      (equal '(("香樟" 2) ("银杏" 1))
                             (at-stat:mmtj-group rows nil)))
  (at-stat:test-check "mmtj group by spec"
                      (equal '(("香樟" "Φ10" "10" 1)
                               ("香樟" "Φ15" "15" 2)
                               ("银杏" "Φ10" "10" 1))
                             (at-stat:mmtj-group rows '("规格" "胸径"))))
  (at-stat:test-check "mmtj group missing attr"
                      (equal '(("香樟" "Φ15" "" 1))
                             (at-stat:mmtj-group
                              '(("香樟" (("规格" . "Φ15"))))
                              '("规格" "胸径"))))
  (at-stat:test-check "mmtj group all tags"
                      (equal '(("香樟" "Φ15" "15" 2))
                             (at-stat:mmtj-group
                              '(("香樟" (("规格" . "Φ15") ("胸径" . "15")))
                                ("香樟" (("胸径" . "15") ("规格" . "Φ15"))))
                              'all)))
  (at-stat:test-check "mmtj area row pad"
                      (equal '("指定面积" "" "" 1.5)
                             (at-stat:mmtj-area-row "指定面积" 1.5 4)))
  (at-stat:test-check "mmtj area row 2col"
                      (equal '("指定面积" 1.5)
                             (at-stat:mmtj-area-row "指定面积" 1.5 2)))

  ;; 字段联动纯函数
  (at-stat:test-check "field fmt area"
                      (equal "%lu2%pr4%ct8[0.0001]"
                             (at-stat:field-fmt 4 0.0001)))
  (at-stat:test-check "field fmt default"
                      (equal "%lu2%pr2" (at-stat:field-fmt nil nil)))
  (at-stat:test-check "field build area"
                      (equal "%<\\AcObjProp Object(%<\\_ObjId 12345>%).Area \\f \"%lu2%pr4%ct8[0.0001]\">%"
                             (at-stat:field-build "12345" "Area"
                                                  "%lu2%pr4%ct8[0.0001]")))
  (at-stat:test-check "field build no fmt"
                      (equal "%<\\AcObjProp Object(%<\\_ObjId 77>%).Layer>%"
                             (at-stat:field-build 77 "Layer" nil)))
  (at-stat:test-check "field build invalid"
                      (null (at-stat:field-build "" "Area" nil)))
  (at-stat:test-check "field kind normalize"
                      (and (equal "area" (at-stat:field-kind-normalize "面积"))
                           (equal "length" (at-stat:field-kind-normalize 'LEN))
                           (equal "layer" (at-stat:field-kind-normalize "图层"))))
  (at-stat:test-check "field prop name"
                      (and (equal "Area" (at-stat:field-prop-name "LWPOLYLINE" "area"))
                           (equal "Circumference" (at-stat:field-prop-name "CIRCLE" "length"))
                           (null (at-stat:field-prop-name "LINE" "area"))))

  (princ (strcat "\n结果: " (itoa at-stat:*test-pass*) " 通过 / "
                 (itoa at-stat:*test-fail*) " 失败"))
  (zerop at-stat:*test-fail*))

(princ "\n;; at-stat tests loaded. Run (at-stat:test-run).\n")

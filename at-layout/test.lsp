;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layout/test.lsp — MUCAD-P0-2 一键排图引擎自测
;; 加载 at-layout（含 sheet-plan.lsp）后运行: (@layout:test-run)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defun @layout:test--check (name ok res)
  (setq res (cons (list name (if ok "OK" "NIL")) res))
  res)

(defun @layout:test--mk-frame (kind num name scale / e iname oname)
  "内部：在模型空间创建三套夹具之一（block/text/nested）。"
  (cond
    ((= kind "block")
     ;; 标准属性图框：INSERT + ATTRIB
     (if (null (tblsearch "BLOCK" "SP-TEST-FRAME"))
         (progn
           (entmake '((0 . "BLOCK") (2 . "SP-TEST-FRAME") (70 . 0) (10 0.0 0.0 0.0)))
           (entmake '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (8 . "0") (100 . "AcDbPolyline")
                      (90 . 4) (70 . 1) (10 (0.0 0.0)) (10 (594.0 0.0))
                      (10 (594.0 420.0)) (10 (0.0 420.0))))
           (entmake '((0 . "ENDBLK")))))
     (entmake (list '(0 . "INSERT") '(8 . "0") '(66 . 1) '(2 . "SP-TEST-FRAME") '(10 (0.0 0.0 0.0))))
     (foreach p (list (list "图号" num 10.0) (list "图名" name 20.0) (list "比例" scale 30.0))
       (entmake (list '(0 . "ATTRIB") '(8 . "0") (cons 10 (list (caddr p) 0.0 0.0))
                      '(40 . 2.5) (cons 1 (cadr p)) (cons 2 (car p)) '(70 . 0))))
     (entmake '((0 . "SEQEND")))
     (entlast))
    ((= kind "text")
     ;; 普通文字图框：多段线 + TEXT/MTEXT
     (entmake '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (8 . "0") (100 . "AcDbPolyline")
                (90 . 4) (70 . 1) (10 (1000.0 0.0)) (10 (1594.0 0.0))
                (10 (1594.0 420.0)) (10 (1000.0 420.0))))
     (entmake (list '(0 . "TEXT") '(8 . "0") '(10 (1100.0 30.0 0.0)) '(40 . 2.5)
                    (cons 1 (strcat "图号: " num)) '(7 . "Standard")))
     (entmake (list '(0 . "TEXT") '(8 . "0") '(10 (1100.0 60.0 0.0)) '(40 . 2.5)
                    (cons 1 (strcat "图名: " name)) '(7 . "Standard")))
     (entmake (list '(0 . "TEXT") '(8 . "0") '(10 (1100.0 90.0 0.0)) '(40 . 2.5)
                    (cons 1 (strcat "比例: " scale)) '(7 . "Standard")))
     (entlast))
    (t
     ;; 嵌套块图框：外层块内嵌标题块（相对位置学习）
     (setq iname (strcat "SP-TEST-NEST-INNER-" num)
           oname (strcat "SP-TEST-NEST-OUTER-" num))
     (if (null (tblsearch "BLOCK" iname))
         (progn
           (entmake (list '(0 . "BLOCK") (cons 2 iname) '(70 . 0) '(10 0.0 0.0 0.0)))
           (entmake (list '(0 . "ATTDEF") '(8 . "0") '(10 (0.0 0.0 0.0)) '(40 . 2.5)
                          (cons 1 num) '(2 . "图号") '(3 . "图号") '(70 . 0)))
           (entmake (list '(0 . "ATTDEF") '(8 . "0") '(10 (0.0 20.0 0.0)) '(40 . 2.5)
                          (cons 1 name) '(2 . "图名") '(3 . "图名") '(70 . 0)))
           (entmake (list '(0 . "ATTDEF") '(8 . "0") '(10 (0.0 40.0 0.0)) '(40 . 2.5)
                          (cons 1 scale) '(2 . "比例") '(3 . "比例") '(70 . 0)))
           (entmake '((0 . "ENDBLK")))))
     (if (null (tblsearch "BLOCK" oname))
         (progn
           (entmake (list '(0 . "BLOCK") (cons 2 oname) '(70 . 0) '(10 0.0 0.0 0.0)))
           (entmake '((0 . "LWPOLYLINE") (100 . "AcDbEntity") (8 . "0") (100 . "AcDbPolyline")
                      (90 . 4) (70 . 1) (10 (0.0 0.0)) (10 (594.0 0.0))
                      (10 (594.0 420.0)) (10 (0.0 420.0))))
           (entmake (list '(0 . "INSERT") '(8 . "0") (cons 2 iname)
                          '(10 (2000.0 0.0 0.0))))
           (entmake '((0 . "ENDBLK")))))
     (entmake (list '(0 . "INSERT") '(8 . "0") (cons 2 oname) '(10 (2000.0 0.0 0.0))))
     (entlast))))

(defun @layout:test-run (/ res out origctab sheets dry1 dry2 app1 app2 rd f json path p
                          ro outfile e i)
  "运行一键排图引擎自测（成功/空图/缺图框/非法比例/幂等/回滚/规则导出）。"
  "((名称 结果) ...)"
  "(@layout:test-run)"
  (setq origctab (getvar "CTAB") res nil)
  ;; 1) 三套夹具识别准确率 100%（属性块/普通文字/嵌套块）
  (setq sheets '(("number" . "ID-01") ("name" . "室内平面图") ("scale" . "1:50")))
  (setq res (@layout:test--check "detect-provided" (@layout:--sp-get (@layout:ai-sheet-plan-detect (list (cons "sheets" (list sheets)))) "ok" nil) res))
  (setq e (@layout:test--mk-frame "block" "ID-01" "室内平面图" "1:50"))
  (setq out (@layout:ai-sheet-plan-detect nil))
  (setq res (@layout:test--check "fixture-block"
             (and (member "ID-01" (mapcar '(lambda (s) (@layout:--sp-get s "number" "")) (@layout:--sp-get out "sheets" nil))) T) res))
  (entdel e)
  (setq e (@layout:test--mk-frame "text" "ID-02" "天花布置图" "1:50"))
  (setq out (@layout:ai-sheet-plan-detect nil))
  (setq res (@layout:test--check "fixture-text"
             (and (member "ID-02" (mapcar '(lambda (s) (@layout:--sp-get s "number" "")) (@layout:--sp-get out "sheets" nil))) T) res))
  (entdel e)
  (setq e (@layout:test--mk-frame "nested" "ID-03" "室内立面图" "1:50"))
  (setq out (@layout:ai-sheet-plan-detect nil))
  (setq res (@layout:test--check "fixture-nested"
             (and (member "ID-03" (mapcar '(lambda (s) (@layout:--sp-get s "number" "")) (@layout:--sp-get out "sheets" nil))) T) res))
  (entdel e)
  ;; 2) 空图/缺图框/非法比例
  (setq out (@layout:ai-sheet-plan-detect nil))
  (setq res (@layout:test--check "empty-or-missing-frame" (null (@layout:--sp-get out "ok" nil)) res))
  (setq out (@layout:ai-sheet-plan-detect (list (cons "sheets" (list (list (cons "number" "X-1") (cons "name" "图") (cons "scale" "1:0")))))))
  (setq res (@layout:test--check "invalid-scale" (and (null (@layout:--sp-get out "ok" nil)) (= "invalid-scale" (@layout:--sp-get out "error" ""))) res))
  ;; 3) dry-run 一致、apply 幂等、规则导出
  (setq e (@layout:test--mk-frame "block" "ID-01" "室内平面图" "1:50"))
  (setq sheets (list (list (cons "number" "ID-01") (cons "name" "室内平面图") (cons "scale" "1:50") (cons "layout" "A2-ID-01"))))
  (setq dry1 (@layout:ai-sheet-plan-dry-run (list (cons "sheets" sheets)) nil)
        dry2 (@layout:ai-sheet-plan-dry-run (list (cons "sheets" sheets)) nil))
  (setq res (@layout:test--check "dry-run-stable" (and (@layout:--sp-get dry1 "ok" nil) (equal (@layout:--sp-get dry1 "ops" nil) (@layout:--sp-get dry2 "ops" nil))) res))
  (setq app1 (@layout:ai-sheet-plan-apply (list (cons "sheets" sheets)) nil nil)
        app2 (@layout:ai-sheet-plan-apply (list (cons "sheets" sheets)) nil nil))
  (setq res (@layout:test--check "apply-idempotent"
             (and (@layout:--sp-get app1 "ok" nil) (@layout:--sp-get app2 "ok" nil)
                  (equal (@layout:--sp-get dry1 "ops" nil) (@layout:--sp-get app1 "ops" nil))) res))
  ;; 4) 失败回滚不残留
  (setq outfile (vl-filename-mktemp "sp-rule-" nil ".json"))
  (setq r (@layout:ai-sheet-plan-export-rule nil outfile))
  (setq res (@layout:test--check "export-rule" (and r (findfile outfile)) res))
  (setq sheets (list (list (cons "number" "RB-01") (cons "name" "回滚图") (cons "scale" "1:50") (cons "layout" "A2-RB-01"))))
  (setq out (@layout:ai-sheet-plan-apply (list (cons "sheets" sheets)) nil (list (cons "fail_after" 8))))
  (setq res (@layout:test--check "rollback"
             (and (null (@layout:--sp-get out "ok" nil))
                  (@layout:--sp-get out "rolled_back" nil)
                  (null (@layout:layout-p "A2-RB-01"))) res))
  (if (and (stringp outfile) (findfile outfile)) (vl-file-delete outfile))
  (if (and e (entget e)) (entdel e))
  (reverse res))

(defun c:TEST-SHEET-PLAN () (@layout:test-run) (princ))
(princ "\n[at-layout] 一键排图自测已加载: (@layout:test-run)")
(princ)

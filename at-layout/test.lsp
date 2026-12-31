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
                          ro outfile e i blksheet ev rv dupok)
  "运行一键排图引擎自测（成功/空图/缺图框/非法比例/幂等/回滚/规则导出）。"
  "((名称 结果) ...)"
  "(@layout:test-run)"
  (setq origctab (getvar "CTAB") res nil)
  ;; 1) 三套夹具识别准确率 100%（属性块/普通文字/嵌套块）
  (setq sheets '(("number" . "ID-01") ("name" . "室内平面图") ("scale" . "1:50")))
  (setq res (@layout:test--check "detect-provided" (@layout:--sp-get (@layout:ai-sheet-plan-detect (list (cons "sheets" (list sheets)))) "ok" nil) res))
  ;; 重复图号写入 review_items（兼容旧字段）
  (setq out (@layout:ai-sheet-plan-detect (list (cons "sheets" (list sheets sheets))))
        dupok nil)
  (foreach rv (@layout:--sp-get out "review_items" nil)
    (if (= "duplicate-number" (@layout:--sp-get rv "reason" "")) (setq dupok T)))
  (setq res (@layout:test--check "review-duplicate-number"
             (and (@layout:--sp-get out "ok" nil) dupok) res))
  (setq e (@layout:test--mk-frame "block" "ID-01" "室内平面图" "1:50"))
  (setq out (@layout:ai-sheet-plan-detect nil))
  (setq res (@layout:test--check "fixture-block"
             (and (member "ID-01" (mapcar '(lambda (s) (@layout:--sp-get s "number" "")) (@layout:--sp-get out "sheets" nil))) T) res))
  ;; 高置信分支：属性块完整命中 + confidence/evidence
  (setq blksheet nil)
  (foreach s (@layout:--sp-get out "sheets" nil)
    (if (= "ID-01" (@layout:--sp-get s "number" "")) (setq blksheet s)))
  (setq ev (@layout:--sp-get blksheet "evidence" nil))
  (setq res (@layout:test--check "fixture-block-confidence"
             (and blksheet
                  (numberp (@layout:--sp-get blksheet "confidence" nil))
                  (>= (@layout:--sp-get blksheet "confidence" 0) 0.85)
                  (= "block" (@layout:--sp-get ev "source" ""))
                  (> (strlen (@layout:--sp-get ev "handle" "")) 0)
                  (@layout:--sp-get ev "number" nil)) res))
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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MUCAD-P1-5 布局视口与排图变体自测
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defun @layout:test--p15-ok (name ok res)
  (cons (list name (if ok "OK" "NIL")) res))

(defun @layout:test-p1-5 (/ res lay vp vps tgt1 tgt2 tx n0 e1 sc other pflags
                           sheets var dry ap v rule out)
  "运行 MUCAD-P1-5 自测：视口定位/平移/比例匹配、拆分保留属性且不丢图元、排图变体。"
  "((名称 结果) ...)"
  "(@layout:test-p1-5)"
  (setq res nil
        lay (@layout:unique-name "P15TEST"))
  (vla-add (vla-get-layouts *doc*) lay)
  (setvar "CTAB" lay)
  ;; 夹具：图纸空间文字 + 视口
  (setq tx (entmakex (list '(0 . "TEXT") '(8 . "0") '(10 10.0 10.0 0.0)
                           '(40 . 2.5) '(1 . "比例: 1:50") '(7 . "Standard"))))
  (setq vp (@layout:make-vp lay '(200.0 150.0 0.0) 100.0 80.0 0.0 0.0 0.02))
  (setq res (@layout:test--p15-ok "make-vp" (and vp (@layout:vp-p vp)) res))
  (setq n0 (length (@layout:layout-ents lay)))
  ;; 定位模型
  (@layout:ai-vp-locate-model vp '(1000.0 500.0 0.0))
  (setq tgt1 (vlax-safearray->list
              (vlax-variant-value (vla-get-target (e2o vp)))))
  (setq res (@layout:test--p15-ok "vp-locate"
              (and (equal (car tgt1) 1000.0 1e-6) (equal (cadr tgt1) 500.0 1e-6)) res))
  ;; 平移模型
  (@layout:ai-vp-pan-model vp 50.0 -25.0)
  (setq tgt2 (vlax-safearray->list
              (vlax-variant-value (vla-get-target (e2o vp)))))
  (setq res (@layout:test--p15-ok "vp-pan"
              (and (equal (car tgt2) 1050.0 1e-6) (equal (cadr tgt2) 475.0 1e-6)) res))
  (setq res (@layout:test--p15-ok "vp-no-entity-loss"
              (and (entget tx) (= n0 (length (@layout:layout-ents lay)))) res))
  ;; 比例匹配图名块文字
  (setq sc (@layout:ai-vp-scale-match-title vp tx))
  (setq res (@layout:test--p15-ok "vp-scale-match"
              (and (equal sc "1:50" 1e-6)
                   (equal (vla-get-customscale (e2o vp)) 0.02 1e-6)) res))
  ;; 拆分：继承图层/锁定/显示，且不丢图纸空间图元
  (@layout:ai-vport-lock (list vp) t)
  (setq pflags (cdr (assoc 90 (entget vp))))
  (setq vps (@layout:ai-vport-split vp 2))
  (setq res (@layout:test--p15-ok "vp-split-count" (= 2 (length vps)) res))
  (setq ok t)
  (foreach v vps
    (if (not (and (entget v)
                  (equal (vla-get-customscale (e2o v)) 0.02 1e-6)
                  (equal (cdr (assoc 8 (entget v))) "0")
                  (equal (cdr (assoc 90 (entget v))) pflags)))
        (setq ok nil)))
  (setq res (@layout:test--p15-ok "vp-split-keep-props" ok res))
  (setq res (@layout:test--p15-ok "vp-split-no-entity-loss"
              (and (entget tx) (= n0 (length (@layout:layout-ents lay)))) res))
  ;; 跨文件复制：非法源返回 nil（参数保护）
  (setq res (@layout:test--p15-ok "layout-copy-guard"
              (null (@layout:ai-layout-copy-from-dwg "no-such-file.dwg" "布局1" "X")) res))
  ;; 排图变体：5 类变体 dry-run 均复用 P0-2 引擎并生成对应布局前缀
  (setq sheets (list (list (cons "number" "V-01") (cons "name" "测试图")
                           (cons "scale" "1:50"))))
  (foreach var '("elevation" "ceiling" "door" "detail" "cabinet")
    (setq dry (@layout:ai-sheet-plan-variant-dry-run
               var (list (cons "sheets" sheets)) nil))
    (setq rule (@layout:--sp-get dry "rule" nil)
          out nil)
    (foreach op (@layout:--sp-get dry "ops" nil)
      (if (= "ensure-layout" (@layout:--sp-get op "op" "")) (setq out op)))
    (setq res (@layout:test--p15-ok (strcat "variant-" var)
                (and (@layout:--sp-get dry "ok" nil)
                     (= (strcase var) (strcase (@layout:--sp-get rule "variant" "")))
                     out T) res)))
  ;; 变体 apply 走同一引擎（幂等）
  (setq ap (@layout:ai-sheet-plan-variant-apply
            "cabinet" (list (cons "sheets" sheets)) nil nil))
  (setq res (@layout:test--p15-ok "variant-apply"
              (and (@layout:--sp-get ap "ok" nil)
                   (= "CABINET" (@layout:--sp-get ap "variant" ""))) res))
  ;; 清理：删除测试布局及图元
  (if (@layout:layout-p lay)
      (progn
        (foreach en (append (@layout:layout-ents lay) (@layout:vp-list lay))
          (if en (vl-catch-all-apply 'entdel (list en))))
        (setq other (car (vl-remove lay (layout:list))))
        (if (and other (/= (getvar "CTAB") other))
            (setvar "CTAB" other))
        (if (> (length (layout:list)) 1)
            (vl-catch-all-apply 'vla-delete
                                (list (vla-item (vla-get-layouts *doc*) lay))))))
  (reverse res))

(defun c:TEST-P1-5 () (@layout:test-p1-5) (princ))

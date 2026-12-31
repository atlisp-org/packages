;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / interop-selftest.lsp — MUCAD-P2-2 三维协同导入最小切片自测
;; 覆盖：SU 材质/图层 -> CAD 图层/颜色/填充映射（含幂等、未命中、BIM 构件）、
;;       简单空间 -> 平面/立面/剖面（含非法输入拒绝）。测试后清理新建图元。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "协同导入自测" "(princ (at-bim:ai-interop-selftest))")

(defvar '*at-bim:interop-version* "1" "协同导入自测报告格式版本")

(defun at-bim:new-ents-since (old / e h ne out)
  "返回句柄不在 old 快照中的新建图元列表（用于统计测试产物）。"
  "ename 列表"
  "示例: (at-bim:new-ents-since (at-bim:compat-handles))"
  (setq e (entnext)
        out nil)
  (while e
    (setq h (cdr (assoc 5 (entget e)))
          ne (entnext e))
    (if (and h (not (member h old)))
        (setq out (cons e out)))
    (setq e ne))
  (reverse out))

(defun at-bim:interop-layer-count (ents layer / n e)
  "统计图元表中位于 layer 图层的数量。"
  "整数"
  "示例: (at-bim:interop-layer-count (at-bim:new-ents-since old) \"BIM-ELEV\")"
  (if (null ents)
      0
      (progn
        (setq n 0)
        (foreach e ents
          (if (and (entget e) (equal (cdr (assoc 8 (entget e))) layer))
              (setq n (1+ n))))
        n)))

(defun at-bim:interop-checks (/ checks old ent r hatch1 hatch2 line2 line col
                              data sp views new nplan nelev nsect layer)
  "执行协同导入最小切片检查（不清理），返回 (检查名 . 是否通过) 列表。"
  "list"
  "示例: (at-bim:interop-checks)"
  (setq checks nil
        old (at-bim:compat-handles))
  ;; 1. 映射表解析：简写 pair / 大小写不敏感
  (setq r (at-bim:material-map-find
           (at-bim:material-map-parse '(("wood" . "BIM-MAT-WOOD")))
           "WOOD"))
  (setq checks (cons (cons "material-map-spec"
                           (and r (equal (cadr r) "BIM-MAT-WOOD")))
                     checks))
  ;; 2. SU 图层名/闭合曲线 -> CAD 材质图层/颜色/填充
  (at-bim:ensure-layer "SU-WOOD" 7)
  (setq ent (at-bim:make-pline '((0 0) (500 0) (500 500) (0 500)) 0.0))
  (if ent
      (entmod (append (entget ent) (list (cons 8 "SU-WOOD")))))
  (setq r (at-bim:ai-map-materials
           (list ent)
           '(("SU-WOOD" "BIM-MAT-WOOD" 32 "ANSI33"))
           nil))
  (setq hatch1 (at-bim:entity-hatch ent))
  (setq checks
        (cons (cons "material-map-layer-hatch"
                    (and ent (= r 1)
                         (equal (cdr (assoc 8 (entget ent))) "BIM-MAT-WOOD")
                         (equal (cdr (assoc 62 (entget ent))) 32)
                         hatch1
                         (equal (cdr (assoc 8 (entget hatch1))) "BIM-MAT-WOOD")))
              checks))
  ;; 3. 重复映射幂等：复用同一填充句柄，不重复生成
  (setq r (at-bim:ai-map-materials
           (list ent)
           '(("BIM-MAT-WOOD" "BIM-MAT-WOOD" 32 "ANSI33"))
           nil))
  (setq hatch2 (at-bim:entity-hatch ent))
  (setq checks
        (cons (cons "material-map-idempotent"
                    (and (= r 1) hatch1 hatch2
                         (equal (cdr (assoc 5 (entget hatch1)))
                                (cdr (assoc 5 (entget hatch2))))))
              checks))
  ;; 4. 未命中映射：不改图层，返回 0
  (setq line2 (entmakex (list '(0 . "LINE") '(8 . "NO-MATCH")
                              '(10 0.0 0.0 0.0) '(11 100.0 0.0 0.0))))
  (setq r (at-bim:ai-map-materials
           (list line2) '(("ONLY-X" "BIM-X" 1 "ANSI31")) nil))
  (setq checks
        (cons (cons "material-map-miss"
                    (and line2 (= r 0)
                         (equal (cdr (assoc 8 (entget line2))) "NO-MATCH")))
              checks))
  ;; 5. BIM 构件 MATERIAL 映射 + 元数据回写
  (setq col (at-bim:ai-column '(1000 1000) "RECT" 400 400 3000 0.0
                              '(("MATERIAL" . "CONCRETE"))))
  (setq r (at-bim:ai-map-materials (list col) nil nil))
  (setq data (at-bim:get-data col))
  (setq checks
        (cons (cons "material-map-bim"
                    (and col (= r 1)
                         (equal (cdr (assoc 8 (entget col))) "BIM-MAT-CONCRETE")
                         (equal (cdr (assoc "MAT-LAYER" data)) "BIM-MAT-CONCRETE")))
              checks))
  ;; 6. 简单空间 -> 平面/立面/剖面
  (setq sp (at-bim:ai-space-pts
            '((0 0) (6000 0) (6000 4000) (0 4000))
            2900.0 0.0 "T-ROOM" nil))
  (setq views (at-bim:ai-space-views
               sp '(0 -20000) '(("DIRS" . ("S" "N")))))
  (setq new (at-bim:new-ents-since old))
  (setq nplan (at-bim:interop-layer-count new "BIM-PLAN")
        nelev (at-bim:interop-layer-count new "BIM-ELEV")
        nsect (at-bim:interop-layer-count new "BIM-SECT"))
  (setq checks
        (cons (cons "space-views"
                    (and sp views (= views 4)
                         (>= nplan 1) (= nelev 2) (= nsect 1)))
              checks))
  ;; 7. 非法输入拒绝：非 SPACE 图元 / 空 ename
  (setq line (entmakex (list '(0 . "LINE") '(8 . "0")
                             '(10 0.0 0.0 0.0) '(11 100.0 0.0 0.0))))
  (setq r (at-bim:ai-space-views line '(0 0) nil))
  (setq layer (at-bim:ai-space-views "not-an-entity" '(0 0) nil))
  (setq checks
        (cons (cons "space-views-invalid"
                    (and line (null r) (null layer)))
              checks))
  (reverse checks))

(defun at-bim:ai-interop-selftest (/ old-env old-ents old-proj res checks
                                   msg npass nfail c errmsg)
  "AI 入口：在当前图形内运行协同导入（材质映射 + 空间平立剖）自测并返回单行报告。
测试后删除新建图元并恢复项目 LData；建议在空图形中运行。"
  "string"
  "示例: (at-bim:ai-interop-selftest)"
  (setq old-env (at-bim:env-save)
        old-ents (at-bim:compat-handles)
        old-proj (at-bim:proj-all))
  (setq res (vl-catch-all-apply 'at-bim:interop-checks nil))
  (if (vl-catch-all-error-p res)
      (setq errmsg (vl-catch-all-error-message res)
            checks (list (cons "checks" nil)))
      (setq checks res))
  (at-bim:compat-cleanup old-ents)
  (at-bim:env-restore old-env)
  (at-bim:compat-proj-restore old-proj)
  (setq msg ""
        npass 0
        nfail 0)
  (foreach c checks
    (if (cdr c)
        (setq npass (1+ npass))
        (setq nfail (1+ nfail)))
    (setq msg (strcat msg (if (= msg "") "" " ")
                      (car c) "=" (if (cdr c) "OK" "FAIL"))))
  (strcat "interop=" *at-bim:interop-version*
          " pass=" (itoa npass) " fail=" (itoa nfail)
          " | " msg
          (if errmsg (strcat " | error=" errmsg) "")))

(princ)

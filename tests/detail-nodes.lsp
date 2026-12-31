;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tests/detail-nodes.lsp — MUCAD-P1-2 剖面节点构造生成器自测
;; 用法（CAD 中，加载 at-interior / std-details / at-library / at-arch 后）:
;;   (load "tests/detail-nodes.lsp")
;;   (@tests:detail-nodes-run)
;; 会创建测试图元并在结束时清理；请在临时图纸中运行。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq @tests:detail-pass 0
      @tests:detail-fail 0
      @tests:detail-fails nil)

(defun @tests:detail-check (name cond)
  "内部：记录一条节点生成器断言。"
  "T 或 nil"
  "(@tests:detail-check \"x\" T)"
  (if cond
      (progn (setq @tests:detail-pass (1+ @tests:detail-pass)) T)
      (progn
        (setq @tests:detail-fail (1+ @tests:detail-fail)
              @tests:detail-fails (cons name @tests:detail-fails))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun @tests:detail-opt (alist key / pair)
  "内部：取字符串键 alist 字段。"
  "值或 nil"
  "(@tests:detail-opt '((\"ok\" . T)) \"ok\")"
  (setq pair (assoc key alist))
  (if pair (cdr pair) nil))

(defun @tests:detail-del (ents / lst e lst2)
  "内部：删除测试创建的图元（兼容传入 ai-node 结果 alist）。"
  "删除数量"
  "(@tests:detail-del ents)"
  (if (and (listp ents) (consp (car ents)) (stringp (car (car ents))))
      (setq ents (cdr (assoc "entities" ents))))
  (setq lst nil)
  (cond
    ((null ents) (setq lst nil))
    ((= 'ename (type ents)) (setq lst (list ents)))
    ((listp ents)
     (foreach e ents
       (if (and e (= 'ename (type e))) (setq lst (append lst (list e)))))))
  (setq lst2 (length lst))
  (foreach e lst
    (if (entget e) (vl-catch-all-apply 'entdel (list e))))
  lst2)

(defun @tests:detail-kind-test (kind opts / res ents audit labels layer-ok
                                anns txts)
  "内部：生成单个节点并校验几何/图层/标注/图例。"
  "T 或 nil"
  "(@tests:detail-kind-test \"stone\" nil)"
  (setq res (at-interior:ai-node kind '(0 0) '(1200 0) opts))
  (if res (setq ents (@tests:detail-opt res "entities")
                audit (@tests:detail-opt res "validation"))
      (setq ents nil audit nil))
  (@tests:detail-check (strcat kind ": 生成成功") (and res (= T (@tests:detail-opt res "ok"))))
  (@tests:detail-check (strcat kind ": 图元非空")
    (and (listp ents) (> (length ents) 0)))
  (@tests:detail-check (strcat kind ": 校验通过")
    (and audit (= T (@tests:detail-opt audit "geometry_ok"))
         (= T (@tests:detail-opt audit "layer_ok"))
         (= T (@tests:detail-opt audit "annotation_ok"))
         (> (@tests:detail-opt audit "entity_count") 0)))
  (@tests:detail-check (strcat kind ": 图层有效")
    (and (member "mi-sec" (@tests:detail-opt audit "layers"))
         (member "mi-annot" (@tests:detail-opt audit "layers"))))
  (@tests:detail-check (strcat kind ": 自动材料标注")
    (and (listp (@tests:detail-opt res "annotations"))
         (> (length (@tests:detail-opt res "annotations")) 0)
         (listp (@tests:detail-opt res "materials"))
         (> (length (@tests:detail-opt res "materials")) 0)))
  (@tests:detail-check (strcat kind ": 自动图例")
    (and (listp (@tests:detail-opt res "legend"))
         (> (length (@tests:detail-opt res "legend")) 0)))
  (setq anns (@tests:detail-opt res "annotations")
        txts (@tests:detail-opt audit "annotations")
        layer-ok nil)
  (if (listp txts)
      (foreach s txts
        (if (and (stringp s) (vl-string-search "图例" s)) (setq layer-ok T))))
  (@tests:detail-check (strcat kind ": 标注文本可回读")
    (and (listp txts) (> (length txts) 1) layer-ok))
  (@tests:detail-del res)
  (if (and res (= T (@tests:detail-opt res "ok"))) T nil))

(defun @tests:detail-reject (name kind opts / before res same)
  "内部：校验参数越界/非法类型被拒绝且不产生图元。"
  "T 或 nil"
  "(@tests:detail-reject \"bad\" \"wood\" '((\"thk\" . 0)))"
  (setq before (entlast))
  (setq res (at-interior:ai-node kind '(0 0) '(1200 0) opts))
  (setq same (eq before (entlast)))
  (@tests:detail-check (strcat "拒绝越界: " name)
    (and (null res) same))
  (if (and (null res) same) T nil))

(defun @tests:detail-nodes-run (/ kinds k res scale-res txt data a1 a2 old-res
                                old2 old3 old4 old5 old6 old7 old8 old9 old10
                                hits hit-std ins miss link a0 line0 aud)
  "运行 MUCAD-P1-2 剖面节点生成器自测，返回 ((pass . n) (fail . n) (fails . ...))。"
  "alist"
  "(@tests:detail-nodes-run)"
  (setq @tests:detail-pass 0
        @tests:detail-fail 0
        @tests:detail-fails nil)
  (princ "\n=== MUCAD-P1-2 剖面节点构造生成器自测 ===")

  ;; 1) 12 类节点全部生成并通过几何/图层/标注/图例校验
  (setq kinds
        (list
          (list "glass" '(("typ" . 2)))
          (list "stone" '(("thk" . 20)))
          (list "wood" '(("thk" . 18) ("kind" . "ply")))
          (list "hard-pack" '(("thk" . 12) ("base-thk" . 18)
                              ("spacing" . 600) ("gap" . 5)))
          (list "keel" '(("height" . 3000) ("thk" . 100)
                         ("board-thk" . 12) ("spacing" . 600)
                         ("stud-w" . 50)))
          (list "steel" '(("typ" . "h") ("a" . 200) ("b" . 100)
                          ("c" . 10) ("d" . 6)))
          (list "angle" '(("leg-a" . 50) ("leg-b" . 50) ("thk" . 5)))
          (list "weld" '(("typ" . "fillet") ("leg" . 6)))
          (list "drawer" '(("height" . 800) ("n" . 3) ("depth" . 500)))
          (list "linear-light" '(("w" . 50) ("h" . 40) ("thk" . 3)
                                 ("led-w" . 10)))
          (list "embed-plate" '(("thk" . 10) ("spacing" . 300)
                                ("anchor-len" . 150) ("bolt-d" . 12)))
          (list "layers" '(("layers" . (20 30 50))
                           ("materials" . ("stone" "conc" "ply"))))))
  (foreach row kinds
    (@tests:detail-kind-test (car row) (cadr row)))

  ;; 2) 参数越界/非法类型拒绝且不生成图元
  (@tests:detail-reject "wood thk<=0" "wood" '(("thk" . 0)))
  (@tests:detail-reject "stone thk>200" "stone" '(("thk" . 500)))
  (@tests:detail-reject "glass typ=3" "glass" '(("typ" . 3)))
  (@tests:detail-reject "hard-pack gap>thk" "hard-pack" '(("thk" . 10) ("gap" . 15)))
  (@tests:detail-reject "keel thk too small" "keel"
    '(("thk" . 50) ("board-thk" . 12) ("stud-w" . 50)))
  (@tests:detail-reject "steel d>=b" "steel" '(("typ" . "h") ("a" . 200) ("b" . 100)
                                               ("c" . 10) ("d" . 120)))
  (@tests:detail-reject "angle thk>=leg" "angle" '(("leg-a" . 10) ("leg-b" . 10)
                                                   ("thk" . 12)))
  (@tests:detail-reject "linear-light w too small" "linear-light"
    '(("w" . 10) ("h" . 40) ("thk" . 3) ("led-w" . 2)))
  (@tests:detail-reject "embed-plate bolt-d>=spacing" "embed-plate"
    '(("spacing" . 20) ("bolt-d" . 30)))
  (@tests:detail-reject "layers empty" "layers" '(("layers" . nil)))
  (@tests:detail-reject "layers negative" "layers" '(("layers" . (20 -5 30))))
  (@tests:detail-reject "scale=0" "stone" '(("scale" . 0)))
  (@tests:detail-reject "drawer n=0" "drawer" '(("n" . 0)))
  (@tests:detail-reject "unknown kind" "no-such-kind" nil)

  ;; 3) 字高随出图比例（1:1 vs 1:5）
  (setq a1 (at-interior:ai-node "stone" '(0 0) '(800 0) '(("scale" . 1.0)))
        a2 (at-interior:ai-node "stone" '(0 0) '(800 0) '(("scale" . 5.0))))
  (@tests:detail-check "比例 1:1 字高=2.5"
    (and a1 (equal (@tests:detail-opt a1 "text_height") 2.5 1e-6)))
  (@tests:detail-check "比例 1:5 字高=12.5"
    (and a2 (equal (@tests:detail-opt a2 "text_height") 12.5 1e-6)))
  (setq txt (car (@tests:detail-opt a2 "annotations"))
        data (if txt (entget txt) nil))
  (@tests:detail-check "标注 TEXT 组码40随比例"
    (and data (equal (cdr (assoc 40 data)) 12.5 1e-6)))
  (@tests:detail-del a1)
  (@tests:detail-del a2)

  ;; 4) 图层校验：0 层图元应判 layer_ok=nil
  (setq line0 (entmakex '((0 . "LINE") (8 . "0")
                          (10 0.0 0.0 0.0) (11 100.0 0.0 0.0))))
  (setq aud (at-interior:ai-node-audit (list line0) nil))
  (@tests:detail-check "audit 检出非法图层"
    (and aud (null (@tests:detail-opt aud "layer_ok"))
         (null (@tests:detail-opt aud "ok"))))
  (if line0 (entdel line0))

  ;; 5) 旧 sec-* 行为回归（未改动旧函数）
  (setq old-res (at-interior:ai-sec-wood '(0 0) '(1200 0) 18 "ply"))
  (@tests:detail-check "旧 ai-sec-wood 回归" (and old-res (= 2 (length old-res))))
  (@tests:detail-del old-res)
  (setq old2 (at-interior:ai-sec-glass '(0 0) '(1500 0) 1))
  (@tests:detail-check "旧 ai-sec-glass 单片回归" (and old2 (= 2 (length old2))))
  (@tests:detail-del old2)
  (setq old3 (at-interior:ai-sec-glass '(0 0) '(1500 0) 2))
  (@tests:detail-check "旧 ai-sec-glass 双片回归" (and old3 (= 4 (length old3))))
  (@tests:detail-del old3)
  (setq old4 (at-interior:ai-sec-stone '(0 0) '(800 0) 20 600))
  (@tests:detail-check "旧 ai-sec-stone 回归" (and old4 (= 6 (length old4))))
  (@tests:detail-del old4)
  (setq old5 (at-interior:ai-sec-steel '(0 0) '(200 0) "h" 200 100 10 6))
  (@tests:detail-check "旧 ai-sec-steel 回归" (and old5 (= 2 (length old5))))
  (@tests:detail-del old5)
  (setq old6 (at-interior:ai-sec-steel-frame '(0 0) '(1500 0) 150 8))
  (@tests:detail-check "旧 ai-sec-steel-frame 回归" (and old6 (= 3 (length old6))))
  (@tests:detail-del old6)
  (setq old7 (at-interior:ai-sec-stone-wall '(0 0) '(3000 0) 20 20 1000))
  (@tests:detail-check "旧 ai-sec-stone-wall 回归" (and old7 (> (length old7) 10)))
  (@tests:detail-del old7)
  (setq old8 (at-interior:ai-weld '(0 0) '(2000 0) "fillet" 6))
  (@tests:detail-check "旧 ai-weld 回归" (and old8 (> (length old8) 0)))
  (@tests:detail-del old8)
  (setq old9 (at-interior:ai-drawer-sec '(0 0) '(600 0) 800 3 500))
  (@tests:detail-check "旧 ai-drawer-sec 回归" (and old9 (> (length old9) 5)))
  (@tests:detail-del old9)
  (setq old10 (at-interior:ai-wall-pad '(0 0) '(3000 0) 200 400 600 18))
  (@tests:detail-check "旧 ai-wall-pad 回归" (and old10 (> (length old10) 3)))
  (@tests:detail-del old10)

  ;; 6) 标准节点库/图库检索与插入
  (setq hits (at-interior:ai-node-search "玻璃" '(("limit" . 10))))
  (setq a0 nil)
  (foreach it hits
    (if (= "glass" (cdr (assoc "id" it))) (setq a0 T)))
  (@tests:detail-check "检索命中内置节点" (and hits a0))
  (setq hits (at-interior:ai-node-search "铺装" '(("limit" . 20))))
  (setq hit-std nil)
  (foreach it hits
    (if (= "std-details" (cdr (assoc "source" it))) (setq hit-std T)))
  (@tests:detail-check "检索命中 std-details 标准节点" hit-std)
  (setq ins (at-interior:ai-node-insert "PAV-TPZ-PED-001" '(0 0 0) 1.0 nil))
  (@tests:detail-check "插入 std-details 节点"
    (and ins (= T (@tests:detail-opt ins "ok"))
         (null (@tests:detail-opt ins "degraded"))
         (> (length (@tests:detail-opt ins "entities")) 0)))
  (@tests:detail-del ins)
  (setq miss (at-interior:ai-node-insert "NO-SUCH-NODE-XYZ" '(0 0 0) 1.0 nil))
  (@tests:detail-check "缺失标准节点显式降级"
    (and miss (= T (@tests:detail-opt miss "degraded"))
         (= "template-missing" (@tests:detail-opt miss "reason"))))

  ;; 7) 与平面/剖面剖切联动
  (setq link (at-interior:ai-node-section-link
              "stone" '(0 0) '(3000 0) '(0 5000)
              '(("thk" . 20) ("scale" . 2.0) ("section-id" . "1-1"))))
  (@tests:detail-check "剖切联动生成成功"
    (and link (= T (@tests:detail-opt link "ok"))
         (= "1-1" (@tests:detail-opt link "section_id"))
         (> (length (@tests:detail-opt link "section_entities")) 0)
         (= T (@tests:detail-opt (@tests:detail-opt link "node") "ok"))))
  (@tests:detail-check "剖切联动校验通过"
    (and (@tests:detail-opt link "validation")
         (= T (@tests:detail-opt (@tests:detail-opt link "validation") "ok"))))
  (@tests:detail-del link)

  (list (cons "pass" @tests:detail-pass)
        (cons "fail" @tests:detail-fail)
        (cons "fails" (reverse @tests:detail-fails))))

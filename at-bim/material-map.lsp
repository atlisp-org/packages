;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / material-map.lsp — MUCAD-P2-2 SU 材质 -> CAD 图层/颜色/填充映射
;; 面向 SketchUp 导出的 DXF（材质常落在图层名/颜色）以及 BIM 构件的
;; MATERIAL 字段：按映射表把图元归到 CAD 材质图层，并给闭合曲线配图案填充。
;; 不读取、不逆向 SKP 二进制；SKP 原生导入见 docs/SU-INTEROP-FEASIBILITY.md。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "材质映射图层填充" "(at-bim:map-materials-ui)")

(defvar '*at-bim:hatch-key* "ATBIM-MATHATCH"
  "实体扩展字典中记录材质填充句柄的键（用于幂等重跑）")

(defun at-bim:material-map-default ()
  "默认 SU/常见材质映射表，每项 (材质名 目标图层 颜色索引 填充图案)。
匹配时大小写不敏感；填充图案为 nil 表示只归层不改填充。"
  "(list (list 材质名 图层名 颜色 图案) ...)"
  "示例: (at-bim:material-map-default)"
  (list (list "CONCRETE" "BIM-MAT-CONCRETE" 8 "ANSI31")
        (list "混凝土" "BIM-MAT-CONCRETE" 8 "ANSI31")
        (list "BRICK" "BIM-MAT-BRICK" 1 "ANSI32")
        (list "砖" "BIM-MAT-BRICK" 1 "ANSI32")
        (list "WOOD" "BIM-MAT-WOOD" 32 "ANSI33")
        (list "木材" "BIM-MAT-WOOD" 32 "ANSI33")
        (list "木" "BIM-MAT-WOOD" 32 "ANSI33")
        (list "GLASS" "BIM-MAT-GLASS" 4 "ANSI34")
        (list "玻璃" "BIM-MAT-GLASS" 4 "ANSI34")
        (list "STEEL" "BIM-MAT-STEEL" 2 "ANSI35")
        (list "METAL" "BIM-MAT-STEEL" 2 "ANSI35")
        (list "钢" "BIM-MAT-STEEL" 2 "ANSI35")
        (list "金属" "BIM-MAT-STEEL" 2 "ANSI35")
        (list "INSULATION" "BIM-MAT-INSULATION" 3 "ANSI36")
        (list "保温" "BIM-MAT-INSULATION" 3 "ANSI36")
        (list "PLASTER" "BIM-MAT-PLASTER" 9 "ANSI37")
        (list "涂料" "BIM-MAT-PLASTER" 9 "ANSI37")
        (list "TILE" "BIM-MAT-TILE" 6 "ANSI38")
        (list "瓷砖" "BIM-MAT-TILE" 6 "ANSI38")))

(defun at-bim:material-map-parse (spec / out item mat lay col pat)
  "把映射表规范化为 ((材质 图层 颜色 图案) ...)。
spec 支持 nil（用默认表）、简写 alist ((\"WOOD\" . \"BIM-MAT-WOOD\") ...)、
或完整列表 ((\"WOOD\" \"BIM-MAT-WOOD\" 32 \"ANSI33\") ...)；非法项跳过。"
  "list"
  "示例: (at-bim:material-map-parse '((\"WOOD\" . \"BIM-MAT-WOOD\")))"
  (if (null spec) (setq spec (at-bim:material-map-default)))
  (setq out nil)
  (foreach item spec
    (cond
      ((and (consp item) (stringp (cdr item)))
       (if (and (stringp (car item)) (/= (car item) "")
                (/= (cdr item) ""))
           (setq out (cons (list (car item) (cdr item) nil nil) out))))
      ((and (listp item) (>= (length item) 2))
       (setq mat (car item)
             lay (cadr item)
             col (nth 2 item)
             pat (nth 3 item))
       (if (and (stringp mat) (/= mat "")
                (stringp lay) (/= lay ""))
           (setq out (cons (list mat lay
                                 (if (numberp col) col nil)
                                 (if (and (stringp pat) (/= pat "")) pat nil))
                           out))))))
  (reverse out))

(defun at-bim:material-map-find (map name / key hit rec)
  "在规范化映射表中按材质/图层名查找（大小写不敏感），返回映射项或 nil。"
  "list 或 nil"
  "示例: (at-bim:material-map-find (at-bim:material-map-parse nil) \"WOOD\")"
  (if (and map (stringp name) (/= name ""))
      (progn
        (setq key (strcase name))
        (foreach rec map
          (if (and (null hit) (equal (strcase (car rec)) key))
              (setq hit rec)))
        hit)))

(defun at-bim:material-map-of-ent (map ent / d mat lay rec)
  "解析图元的映射项：先查 BIM 数据的 MATERIAL，再查图元所在图层名。"
  "list 或 nil"
  "示例: (at-bim:material-map-of-ent (at-bim:material-map-parse nil) (entlast))"
  (setq d (at-bim:get-data ent)
        mat (if d (cdr (assoc "MATERIAL" d)) nil))
  (setq rec (at-bim:material-map-find map mat))
  (if (null rec)
      (progn
        (setq lay (cdr (assoc 8 (entget ent))))
        (setq rec (at-bim:material-map-find map lay))))
  rec)

(defun at-bim:set-ent-layer-color (ent layer color / d)
  "把图元改到 layer 图层，并在 color 为合法索引（1..255）时写 62 组码。"
  "ename"
  "示例: (at-bim:set-ent-layer-color (entlast) \"BIM-MAT-WOOD\" 32)"
  (setq d (vl-remove-if (function (lambda (p) (member (car p) '(8 62))))
                        (entget ent)))
  (setq d (append d (list (cons 8 layer))))
  (if (and (numberp color) (>= color 1) (<= color 255))
      (setq d (append d (list (cons 62 (fix color))))))
  (vl-catch-all-apply 'entmod (list d))
  ent)

(defun at-bim:closed-curve-p (ent / d typ flag)
  "判断图元是否为可填充的闭合二维曲线（LWPOLYLINE/POLYLINE/CIRCLE/ELLIPSE）。"
  "T / nil"
  "示例: (at-bim:closed-curve-p (entlast))"
  (setq d (entget ent)
        typ (cdr (assoc 0 d)))
  (cond
    ((member typ '("LWPOLYLINE" "POLYLINE"))
     (setq flag (cdr (assoc 70 d)))
     (and (numberp flag) (= 1 (logand 1 flag))))
    ((member typ '("CIRCLE" "ELLIPSE")) T)
    (T nil)))

(defun at-bim:entity-hatch (ent / h e)
  "读取实体上由材质映射创建的填充图元（句柄失效返回 nil）。"
  "ename 或 nil"
  "示例: (at-bim:entity-hatch (entlast))"
  (setq h (vl-catch-all-apply 'vlax-ldata-get
                              (list (at-bim:->obj ent) *at-bim:hatch-key*)))
  (if (or (vl-catch-all-error-p h) (null h) (not (stringp h)))
      nil
      (progn
        (setq e (vl-catch-all-apply 'handent (list h)))
        (if (or (vl-catch-all-error-p e) (null e) (null (entget e)))
            nil
            e))))

(defun at-bim:add-material-hatch (ent pat layer color / old h obj en)
  "给闭合曲线按 pat 建填充（已存在则复用），并同步到 layer/color；失败 nil。"
  "ename 或 nil"
  "示例: (at-bim:add-material-hatch (entlast) \"ANSI31\" \"BIM-MAT-WOOD\" 32)"
  (setq old (at-bim:entity-hatch ent))
  (if old
      (progn
        (at-bim:set-ent-layer-color old layer color)
        old)
      (progn
        (if (null entity:addhatch) (require 'entity:*))
        (if (and entity:addhatch (stringp pat) (/= pat ""))
            (progn
              (setq h (vl-catch-all-apply 'entity:addhatch
                                          (list (list ent) nil pat)))
              (if (vl-catch-all-error-p h)
                  nil
                  (progn
                    (if (= (type h) 'VLA-OBJECT)
                        (setq obj (vl-catch-all-apply 'vlax-vla-object->ename (list h)))
                        (setq obj h))
                    (if (or (vl-catch-all-error-p obj) (null obj)
                            (null (entget obj)))
                        nil
                        (progn
                          (setq en obj)
                          (at-bim:set-ent-layer-color en layer color)
                          (vl-catch-all-apply
                           'vlax-ldata-put
                           (list (at-bim:->obj ent) *at-bim:hatch-key*
                                 (cdr (assoc 5 (entget en)))))
                          en)))))
            nil))))

(defun at-bim:set-mat-meta (ent layer pat / d)
  "把材质映射结果回写到 BIM 构件的 LData（MAT-LAYER / MAT-HATCH），非构件不改。"
  "ename"
  "示例: (at-bim:set-mat-meta (entlast) \"BIM-MAT-WOOD\" \"ANSI33\")"
  (setq d (at-bim:get-data ent))
  (if d
      (progn
        (setq d (cons (cons "MAT-LAYER" layer)
                      (vl-remove-if (function (lambda (p) (equal (car p) "MAT-LAYER")))
                                    d)))
        (if (and (stringp pat) (/= pat ""))
            (setq d (cons (cons "MAT-HATCH" pat)
                          (vl-remove-if (function (lambda (p) (equal (car p) "MAT-HATCH")))
                                        d))))
        (at-bim:set-data ent d)))
  ent)

(defun at-bim:as-ent-list (sel / ss)
  "把选择集/ename/ename 列表统一成 ename 列表（nil 返回 nil）。"
  "ename 列表"
  "示例: (at-bim:as-ent-list (ssget))"
  (cond ((null sel) nil)
        ((listp sel) sel)
        ((= (type sel) 'ENAME) (list sel))
        (T (setq ss (at-bim:ss-to-list sel))
           ss)))

(defun at-bim:ai-map-materials (sel mapping opts / map targets dohatch e rec layer color pat n nh)
  "AI 入口：按映射表把图元映射到 CAD 材质图层/颜色/填充，返回映射图元数。
sel: 选择集 / ename / ename 列表 / nil=全图；mapping: nil=默认表或自定义映射表；
opts 可带 (\"HATCH\" . nil) 关闭填充创建。闭合曲线会建图案填充并记录句柄，重复调用复用同一填充。"
  "整数"
  "示例: (at-bim:ai-map-materials (ssget) nil nil)"
  (setq map (at-bim:material-map-parse mapping)
        dohatch T)
  (if opts
      (if (assoc "HATCH" opts)
          (setq dohatch (cdr (assoc "HATCH" opts)))))
  (if (= (length map) 0)
      (progn (princ "\nat-bim:ai-map-materials: 映射表为空。") 0)
      (progn
        (if (null sel)
            (setq targets (at-bim:as-ent-list (ssget "X")))
            (setq targets (at-bim:as-ent-list sel)))
        (setq n 0 nh 0)
        (foreach e targets
          (if (and e (entget e))
              (progn
                (setq rec (at-bim:material-map-of-ent map e))
                (if rec
                    (progn
                      (setq layer (cadr rec)
                            color (caddr rec)
                            pat (cadddr rec))
                      (at-bim:ensure-layer layer (if (numberp color) color 7))
                      (at-bim:set-ent-layer-color e layer color)
                      (if (and dohatch (stringp pat) (/= pat "")
                               (at-bim:closed-curve-p e))
                          (if (at-bim:add-material-hatch e pat layer color)
                              (setq nh (1+ nh))))
                      (at-bim:set-mat-meta e layer pat)
                      (setq n (1+ n)))))))
        (princ (strcat "\n材质映射：" (itoa n) " 个图元，" (itoa nh) " 个填充。"))
        n)))

(defun at-bim:map-materials-ui (/ sel)
  "交互：选择图元（可用默认映射）→ 归材质图层/颜色/填充。"
  "nil"
  "示例: (at-bim:map-materials-ui)"
  (@:help '("SU/BIM 材质映射：选择图元，按材质名/图层名映射到 CAD 图层与填充"))
  (setq sel (ssget))
  (if (null sel)
      (princ "\n未选择图元。")
      (at-bim:ai-map-materials sel nil nil))
  (princ))

(princ)

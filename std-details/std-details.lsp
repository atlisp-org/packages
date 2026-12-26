;; std-details.lsp — 室外标准节点图库（@lisp 包）
;; 命令：STDLIB（列出节点）/ STDSEARCH（搜索）/ STDINFO（查看参数）/ STDINSERT（插入节点）
;; 纯 AutoLISP，无外部依赖；加载 std-details.lsp / std-catalog.lsp / std-geometry.lsp 即可。
(vl-load-com)

(setq *std-layers*
  '(("STD-OUTLINE" 7 35) ("STD-HATCH" 8 13) ("STD-DIM" 2 18) ("STD-TEXT" 7 18)
    ("STD-TITLE" 2 25) ("STD-CENTER" 4 13) ("STD-GREEN" 3 18) ("STD-WATER" 5 18)
    ("STD-STEEL" 6 25) ("STD-MATERIAL" 30 18) ("STD-FRAME" 7 18)))

(defun std:ensure-layer (name color lw / e)
  (if (not (tblsearch "LAYER" name))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord")
                   (cons 2 name) (cons 70 0) (cons 62 color) (cons 6 "Continuous")
                   (cons 370 (if lw lw 25))))))

(defun std:ensure-style ()
  (if (not (tblsearch "STYLE" "HZ"))
    (entmake '((0 . "STYLE") (100 . "AcDbSymbolTableRecord") (100 . "AcDbTextStyleTableRecord")
               (2 . "HZ") (70 . 0) (40 . 0.0) (41 . 1.0) (50 . 0.0) (71 . 0) (42 . 2.5)
               (3 . "txt.shx") (4 . "gbcbig.shx")))))

(setq *std-pt* '(0.0 0.0 0.0) *std-scale* 1.0)

(defun std:begin (pt sc / item)
  (setq *std-pt* (list (float (car pt)) (float (cadr pt)) 0.0)
        *std-scale* (if (and sc (> sc 0.0)) (float sc) 1.0))
  (foreach item *std-layers* (std:ensure-layer (car item) (cadr item) (caddr item)))
  (std:ensure-style)
  T)

(defun std:p (x y)
  (list (+ (car *std-pt*) (* x *std-scale*)) (+ (cadr *std-pt*) (* y *std-scale*)) 0.0))

(defun std:line (x1 y1 x2 y2 layer)
  (entmake (list '(0 . "LINE") (cons 8 layer) (cons 10 (std:p x1 y1)) (cons 11 (std:p x2 y2)))))

(defun std:poly (pts closed layer / data)
  (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 layer)
                   '(100 . "AcDbPolyline") (cons 90 (length pts)) (cons 70 (if closed 1 0))))
  (foreach p pts
    (setq data (append data (list (cons 10 (list (+ (car *std-pt*) (* (car p) *std-scale*))
                                                (+ (cadr *std-pt*) (* (cadr p) *std-scale*))))))))
  (entmake data))

(defun std:circle (cx cy r layer)
  (entmake (list '(0 . "CIRCLE") (cons 8 layer) (cons 10 (std:p cx cy)) (cons 40 (* r *std-scale*)))))

(defun std:arc (cx cy r a1 a2 layer)
  (entmake (list '(0 . "ARC") (cons 8 layer) (cons 10 (std:p cx cy)) (cons 40 (* r *std-scale*))
                 (cons 50 (* pi (/ a1 180.0))) (cons 51 (* pi (/ a2 180.0))))))

(defun std:text (x y h s layer align valign / pt ent)
  (setq pt (std:p x y))
  (setq ent (list '(0 . "TEXT") (cons 8 layer) (cons 10 pt) (cons 40 (* h *std-scale*))
                  (cons 1 s) '(7 . "HZ") '(50 . 0.0)))
  (cond
    ((= align "center")
     (setq ent (append ent (list '(72 . 1) (cons 11 pt)
                                 (cons 73 (cond ((= valign "top") 3) ((= valign "bottom") 1) (T 2)))))))
    ((= align "right")
     (setq ent (append ent (list '(72 . 2) (cons 11 pt)
                                 (cons 73 (cond ((= valign "top") 3) ((= valign "bottom") 1) (T 2)))))))
    ((= valign "middle")
     (setq ent (append ent (list '(72 . 0) (cons 11 pt) '(73 . 2)))))
    ((= valign "top")
     (setq ent (append ent (list '(72 . 0) (cons 11 pt) '(73 . 3))))))
  (entmake ent))

(defun std:find (id / row)
  (setq row (assoc (strcase id) *std-catalog*))
  (if (null row)
    (setq row (vl-some '(lambda (r) (if (= (strcase (car r)) (strcase id)) r)) *std-catalog*)))
  row)

(defun std:list ( / )
  (princ (strcat "\n室外标准节点图库 v" *std-version* "（" (itoa (length *std-catalog*)) " 个节点）"))
  (princ "\n----------------------------------------")
  (foreach row *std-catalog*
    (princ (strcat "\n" (car row) "  [" (caddr row) "/" (cadddr row) "]  " (cadr row))))
  (princ "\n----------------------------------------")
  (princ "\n命令：STDINFO 查看参数；STDINSERT 插入节点；STDSEARCH 搜索关键词。")
  (princ))

(defun std:search (kw / k count)
  (setq k (strcase (if kw kw "")) count 0)
  (foreach row *std-catalog*
    (if (vl-some '(lambda (s) (wcmatch (strcase s) (strcat "*" k "*")))
                 (list (car row) (cadr row) (caddr row) (cadddr row) (nth 4 row) (nth 5 row)))
      (progn (setq count (1+ count))
             (princ (strcat "\n" (car row) "  " (cadr row))))))
  (princ (strcat "\n匹配 " (itoa count) " 个节点。"))
  (princ))

(defun std:info (id / row)
  (setq row (std:find id))
  (if (null row)
    (princ (strcat "\n未找到节点：" id "（输入 STDLIB 查看全部）"))
    (progn
      (princ (strcat "\n编号：" (car row)))
      (princ (strcat "\n名称：" (cadr row)))
      (princ (strcat "\n专业/类别：" (caddr row) " / " (cadddr row)))
      (princ (strcat "\n说明：" (nth 5 row)))
      (princ (strcat "\n参数：" (nth 6 row)))
      (princ (strcat "\n计量：" (nth 7 row)))
      (princ (strcat "\n状态：候选标准节点 v" *std-version* "，施工前须专业负责人复核。"))))
  (princ))

(defun std:insert (id pt sc / row fn n0)
  (setq row (std:find id))
  (if (null row)
    (progn (princ (strcat "\n未找到节点：" id)) nil)
    (progn
      (setq fn (cdr (assoc (car row) *std-nodes*)))
      (if (null fn)
        (progn (princ (strcat "\n节点几何未加载：" (car row))) nil)
        (progn
          (setq n0 (entlast))
          (apply fn (list pt (if (and sc (> sc 0.0)) sc 1.0)))
          (princ (strcat "\n已插入标准节点 " (car row) " " (cadr row) "；比例 " (rtos (if sc sc 1.0) 2 2)))
          T)))))

(defun c:STDLIB () (std:list) (princ))
(defun c:STDSEARCH ( / kw)
  (setq kw (getstring T "\n输入搜索关键词（ID/名称/类别/标签）: "))
  (std:search kw)
  (princ))
(defun c:STDINFO ( / id)
  (setq id (getstring T "\n输入标准节点编号: "))
  (std:info id)
  (princ))
(defun c:STDINSERT ( / id pt sc)
  (setq id (getstring T "\n输入标准节点编号（STDLIB 查看）: "))
  (if (not (std:find id))
    (progn (princ "\n未找到节点，请先 STDLIB 查看编号。") (exit)))
  (setq pt (getpoint "\n指定插入点: "))
  (if pt
    (progn
      (setq sc (getreal "\n输入比例 <1.0>: "))
      (if (null sc) (setq sc 1.0))
      (std:insert id pt sc)))
  (princ))

(setq *std-packs*
  '(
    ("entrance-gate" "主入口大门" "LND-WALL-001" "LND-BARRIER-001" "PAV-TPZ-PED-001" "GRN-TREE-PIT-001" "ELE-LIGHT-FDN-001" "ELE-CCTV-FDN-001")
    ("shade-parking" "林荫停车区" "GRN-SHADE-PARK-001" "PAV-GRASS-PAVE-001" "PAV-ASPH-PERM-001" "PAV-CURB-001" "ELE-LIGHT-FDN-001")
    ("garden-plaza" "庭院广场" "LND-PLANTER-001" "LND-BENCH-001" "LND-STONE-001" "PAV-TPZ-PED-001" "GRN-TREE-PIT-001" "GRN-TREE-SUPPORT-001")
    ("water-feature" "水景节点" "WS-POOL-001" "WS-PUMP-001" "PAV-CURB-001" "ELE-LIGHT-FDN-001")
    ("utility-corridor" "管网综合带" "UTL-HANDHOLE-001" "UTL-CASING-001" "PAV-ASPH-CONV-001" "PAV-CURB-001")
    ("campus-gate" "校园/园区入口" "LND-WALL-001" "LND-BARRIER-001" "LND-SHED-001" "ELE-CCTV-FDN-001" "PAV-TPZ-PED-001" "ELE-LIGHT-FDN-001")
  ))
(defun std:pack-find (pid / hit)
  (setq hit (vl-some '(lambda (r) (if (or (= (strcase (car r)) (strcase pid))
                                          (= (strcase (cadr r)) (strcase pid)))
                                      r)) *std-packs*))
  (if (null hit)
    (setq hit (vl-some '(lambda (r) (if (vl-some '(lambda (s) (wcmatch (strcase s) (strcat "*" (strcase pid) "*"))) r) r)) *std-packs*)))
  hit)

(defun std:insert-pack (pid pt sc / pk ids i x y gap col n)
  (setq pk (std:pack-find pid))
  (if (null pk)
    (progn (princ (strcat "\n未找到场景包：" pid "（输入 STDPACK 不加参数可查看列表）")) nil)
    (progn
      (setq ids (cddr pk) i 0 gap (* 6500.0 (if (and sc (> sc 0.0)) sc 1.0)))
      (foreach id ids
        (setq col (rem i 3)
              x (+ (car pt) (* col gap))
              y (- (cadr pt) (* (floor (/ i 3.0)) (* gap 0.78))))
        (if (std:find id)
          (progn (std:insert id (list x y 0.0) sc) (setq i (1+ i))))
      )
      (princ (strcat "\n已插入场景包 " (car pk) " " (cadr pk) "，共 " (itoa i) " 个节点。"))
      i)))

(defun c:STDPACK ( / pid pt sc)
  (princ "\n可用场景包：")
  (foreach pk *std-packs* (princ (strcat "\n  " (car pk) "  " (cadr pk) "  (" (itoa (length (cddr pk))) " 节点)")))
  (setq pid (getstring T "\n输入场景包 ID <entrance-gate>: "))
  (if (= pid "") (setq pid "entrance-gate"))
  (setq pt (getpoint "\n指定场景包插入点: "))
  (if pt
    (progn
      (setq sc (getreal "\n输入缩放比例 <1.0>: "))
      (if (null sc) (setq sc 1.0))
      (std:insert-pack pid pt sc)))
  (princ))

(princ "\nstd-details 已加载：STDLIB / STDSEARCH / STDINFO / STDINSERT / STDPACK")
(princ)

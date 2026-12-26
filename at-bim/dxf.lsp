;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / dxf.lsp — DXF（含天正 TCH_* 自定义对象）分析与导入
;;
;; 目标：拿到一张真实建筑 DXF 后，先看清它有什么、能不能进 BIM，再按楼层批量
;; 生成 at-bim 构件（柱 / 墙 / 门窗洞 / 房间空间）。
;;
;; 已覆盖（arch.dxf 实测，天正 TCH_* 对象）：
;;   TCH_WALL      组码 300（base64 + UTF-16LE）里的起点/厚度/墙高
;;   TCH_COLUMN    10/20 多段线轮廓（矩形/异形）
;;   TCH_OPENING   10/20 插入点、11/21 法向、40/41 宽高、302 门窗编号
;;   TCH_SPACE     10/20 中心、40 净高、41 面积(m²)、42 周长、1 房间名
;;   TCH_ELEVATION 1 标高文字（用于自动推断楼层表）
;;
;; 说明：天正 DXF 的 TCH_WALL 在部分导出器里只保留了水平墙段的完整端点
;; （x1/x2 不同、y1=y2），竖向墙只剩零长度墙节点。dxf 导入会跳过这些节点，
;; 并在报告中给出“可导入墙段 / 未解析节点 / 可挂洞口”的数量，不静默造假。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "DXF 分析" "(at-bim:dxf-report-ui)")
(@:add-menu "BIM" "导入 DXF(天正)" "(at-bim:dxf-import-ui)")

(defvar '*at-bim:dxf-force-layer* nil
  "内部：为 MEP 图层临时绕过 T3 墙图层过滤器。")

(defvar '*at-bim:dxf-gap* 8000.0
  "按 Y 间距识别楼层带：相邻构件中心差超过此值（mm）视为另一层图纸。")

(defvar '*at-bim:dxf-keep*
  '("TCH_WALL" "TCH_COLUMN" "TCH_OPENING" "TCH_SPACE" "TCH_ELEVATION"
    "TCH_CURTAIN_WALL" "TCH_SLAB" "TCH_LINESTAIR" "TCH_RECTSTAIR"
    "LINE" "LWPOLYLINE" "CIRCLE" "ARC"
    "TEXT" "MTEXT" "TCH_TEXT" "TCH_MTEXT" "INSERT")
  "扫描 DXF 时保留的实体类型；其余类型只计数不占内存。")

;;; ---------------------------------------------------------------- 字符串 / 编码

(defun at-bim:dxf-clean (s)
  "去掉 DXF 组码值两端的空白。"
  "字符串"
  "示例: (at-bim:dxf-clean \"  TCH_WALL \")"
  (vl-string-trim " \t\r\n" s))

(defun at-bim:dxf-split (s sep / out pos)
  "按单字符/多字符分隔符切分字符串，返回字符串表。"
  "字符串表"
  "示例: (at-bim:dxf-split \"a,b,c\" \",\") => (\"a\" \"b\" \"c\")"
  (setq out nil)
  (while (setq pos (vl-string-search sep s))
    (setq out (cons (substr s 1 pos) out))
    (setq s (substr s (+ pos (strlen sep) 1))))
  (reverse (cons s out)))

(defun at-bim:dxf-b64-val (c)
  "base64 单字符的 6 位值。"
  "整数"
  "示例: (at-bim:dxf-b64-val 65) => 0"
  (cond ((and (>= c 65) (<= c 90)) (- c 65))
        ((and (>= c 97) (<= c 122)) (+ (- c 97) 26))
        ((and (>= c 48) (<= c 57)) (+ (- c 48) 52))
        ((= c 43) 62)
        ((= c 47) 63)
        (T 0)))

(defun at-bim:dxf-b64-decode (s / out buf bits c p)
  "标准 base64 解码为字节表；忽略换行和 = 填充。"
  "整数表（0..255）"
  "示例: (at-bim:dxf-b64-decode \"TANK\")"
  (setq out nil
        buf 0
        bits 0)
  (foreach c (vl-string->list s)
    (if (and (/= c 61) (/= c 10) (/= c 13) (/= c 32))
        (progn
          (setq buf (+ (* buf 64) (at-bim:dxf-b64-val c)))
          (setq bits (+ bits 6))
          (while (>= bits 8)
            (setq bits (- bits 8))
            (setq p (fix (expt 2 bits)))
            (setq out (cons (fix (/ buf p)) out))
            (setq buf (fix (rem buf p)))))))
  (reverse out))

(defun at-bim:dxf-utf16le-ascii (bytes / out i n c)
  "UTF-16LE 字节表转 ASCII 字符串；只取低字节（天正 300 组是 ASCII 数字串）。"
  "字符串"
  "示例: (at-bim:dxf-utf16le-ascii '(49 0 50 0)) => \"12\""
  (setq out ""
        n (length bytes)
        i 0)
  (while (< i n)
    (setq c (nth i bytes))
    (if (and c (/= c 0)) (setq out (strcat out (chr c))))
    (setq i (+ i 2)))
  out)

(defun at-bim:dxf-num-list (s / out item)
  "逗号分隔的数字串转实数表。"
  "实数表"
  "示例: (at-bim:dxf-num-list \"1,2.5,-3\") => (1.0 2.5 -3.0)"
  (setq out nil)
  (foreach item (at-bim:dxf-split s ",")
    (setq item (at-bim:dxf-clean item))
    (if (/= item "") (setq out (cons (atof item) out))))
  (reverse out))

(defun at-bim:dxf-ascii (s / out c)
  "把字符串压成 ASCII：非打印字符替换为 ?，避免 IFC 写中文时编码不确定。"
  "字符串"
  "示例: (at-bim:dxf-ascii \"M1甲\") => \"M1?\""
  (if (null s)
      ""
      (progn
        (setq out "")
        (foreach c (vl-string->list s)
          (setq out (strcat out (if (and (>= c 32) (<= c 126)) (chr c) "?"))))
        out)))

(defun at-bim:dxf-has-bytes (s bytes /)
  "字符串里是否含指定字节序列（用于匹配 UTF-8 的“窗/门”等）。"
  "T / nil"
  "示例: (at-bim:dxf-has-bytes layer '(231 170 151))"
  (and s (vl-string-search (vl-list->string bytes) s)))

(defun at-bim:dxf-alist-inc (pairs ky / hit)
  "计数 alist 里 ky 的计数 +1。"
  "alist"
  "示例: (at-bim:dxf-alist-inc '(('A . 1)) \"A\")"
  (setq hit (assoc ky pairs))
  (if hit
      (cons (cons ky (1+ (cdr hit))) (vl-remove hit pairs))
      (cons (cons ky 1) pairs)))

;;; ---------------------------------------------------------------- DXF 扫描

(defun at-bim:dxf-scan (path / fp line val code sec pending ents cur ty types layers done)
  "只扫描 DXF 的 ENTITIES 节，返回 ((TYPE . 计数) ...) / ((LAYER . 计数) ...) / 实体表。
实体表每项是 ((组码 . 值) ...)，组码为整数；只为 *at-bim:dxf-keep* 里的类型保留。
读到 ENTITIES 的 ENDSEC 就停止，不读 OBJECTS/ACDSDATA，省一半以上时间。"
  "alist 或 nil"
  "示例: (at-bim:dxf-scan \"C:/tmp/arch.dxf\")"
  (setq fp (open path "r"))
  (if (null fp)
      (progn (princ (strcat "\nat-bim:dxf-scan: 无法打开 " path)) nil)
      (progn
        (setq sec nil pending nil ents nil cur nil types nil layers nil done nil)
        (while (and (not done) (setq line (read-line fp)))
          (setq val (read-line fp))
          (if val
              (progn
                (setq code (atoi (at-bim:dxf-clean line))
                      val (at-bim:dxf-clean val))
                (cond
                  ((and (= code 0) (= (strcase val) "SECTION"))
                   (setq pending T cur nil))
                  ((and pending (= code 2))
                   (setq sec (strcase val) pending nil))
                  ((and (= code 0) (= (strcase val) "ENDSEC"))
                   (if cur (setq ents (cons cur ents)))
                   (if (equal sec "ENTITIES") (setq done T))
                   (setq sec nil cur nil))
                  ((equal sec "ENTITIES")
                   (if (= code 0)
                       (progn
                         (if cur (setq ents (cons cur ents)))
                         (setq ty val)
                         (setq types (at-bim:dxf-alist-inc types ty))
                         (setq cur (if (member ty *at-bim:dxf-keep*)
                                       (list (cons 0 ty)))))
                       (if cur
                           (progn
                             (setq cur (append cur (list (cons code val))))
                             (if (= code 8)
                                 (setq layers
                                       (at-bim:dxf-alist-inc layers val)))))))
                  (T nil)))))
        (close fp)
        (list (cons "ENTITIES" (reverse ents))
              (cons "TYPES" types)
              (cons "LAYERS" layers)))))

(defun at-bim:dxf-v (e cd / p)
  "取实体第一个组码 cd 的值。"
  "字符串或 nil"
  "示例: (at-bim:dxf-v e 8)"
  (setq p (assoc cd e))
  (if p (cdr p)))

(defun at-bim:dxf-vs (e cd / out p)
  "取实体所有组码 cd 的值（按出现顺序）。"
  "字符串表"
  "示例: (at-bim:dxf-vs e 10)"
  (setq out nil)
  (foreach p e
    (if (= (car p) cd) (setq out (cons (cdr p) out))))
  (reverse out))

(defun at-bim:dxf-num (v)
  "DXF 文本值或 entget 数值统一转实数；nil/非数字返回 nil。"
  "实数或 nil"
  "示例: (at-bim:dxf-num 3000.0) / (at-bim:dxf-num \"3000.0\")"
  (cond ((numberp v) v)
        ((stringp v) (atof v))
        (T nil)))

(defun at-bim:dxf-int (v)
  "DXF 文本值或 entget 整数统一转整数；nil 返回 0。"
  "整数"
  "示例: (at-bim:dxf-int \"70\")"
  (cond ((numberp v) (fix v))
        ((stringp v) (atoi v))
        (T 0)))

(defun at-bim:dxf-f (e cd / v)
  "取实体组码 cd 的实数（兼容 DXF 字符串与 entget 数值）。"
  "实数或 nil"
  "示例: (at-bim:dxf-f e 40)"
  (setq v (at-bim:dxf-v e cd))
  (if v (at-bim:dxf-num v)))

(defun at-bim:dxf-px (info)
  "取 alist 中 PT 的 X。"
  "实数"
  "示例: (at-bim:dxf-px info)"
  (cadr (assoc "PT" info)))

(defun at-bim:dxf-py (info)
  "取 alist 中 PT 的 Y。"
  "实数"
  "示例: (at-bim:dxf-py info)"
  (caddr (assoc "PT" info)))

;;; ---------------------------------------------------------------- 实体解析

(defun at-bim:dxf-t3-layer-p (lay /)
  "T3 墙线图层判断：含 WALL（含 A-WALL/S-WALL）或“墙”字。"
  "T / nil"
  "示例: (at-bim:dxf-t3-layer-p \"A-WALL\")"
  (and lay
       (or (vl-string-search "WALL" (strcase lay))
           (at-bim:dxf-has-bytes lay '(231 162 153))
           (at-bim:dxf-has-bytes lay '(199 189)))))

(defun at-bim:dxf-column-layer-p (lay /)
  "通用柱图层判断：含 COLUMN/KZ 或“柱”字。"
  "T / nil"
  "示例: (at-bim:dxf-column-layer-p \"S-COLUMN\")"
  (and lay
       (or (vl-string-search "COLUMN" (strcase lay))
           (vl-string-search "KZ" (strcase lay))
           (at-bim:dxf-has-bytes lay '(230 159 177)))))

(defun at-bim:dxf-insert (e / x y sx sy rot)
  "解析 INSERT：名称/图层/插入点/比例/旋转。"
  "alist 或 nil"
  "示例: (at-bim:dxf-insert ent)"
  (setq x (at-bim:dxf-f e 10)
        y (at-bim:dxf-f e 20)
        sx (at-bim:dxf-f e 41)
        sy (at-bim:dxf-f e 42)
        rot (at-bim:dxf-f e 50))
  (if (and x y)
      (list (cons "NAME" (at-bim:dxf-v e 2))
            (cons "LAYER" (at-bim:dxf-v e 8))
            (cons "PT" (list x y))
            (cons "XSCALE" (if (and sx (> sx 0.0)) sx 1.0))
            (cons "YSCALE" (if (and sy (> sy 0.0)) sy 1.0))
            (cons "ROT" (if rot rot 0.0)))
      nil))

(defun at-bim:dxf-insert-kind (ins / lay nm)
  "判断 INSERT 是门/窗：先看图层，再看块名；不是门窗返回 nil。"
  "字符串或 nil"
  "示例: (at-bim:dxf-insert-kind ins) => \"DOOR\""
  (setq lay (strcase (if (cdr (assoc "LAYER" ins)) (cdr (assoc "LAYER" ins)) ""))
        nm (strcase (if (cdr (assoc "NAME" ins)) (cdr (assoc "NAME" ins)) "")))
  (cond
    ((or (vl-string-search "WINDOW" lay)
         (at-bim:dxf-has-bytes lay '(231 170 151))
         (at-bim:dxf-has-bytes lay '(180 176))
         (vl-string-search "WINDOW" nm))
     "WINDOW")
    ((or (vl-string-search "DOOR" lay)
         (at-bim:dxf-has-bytes lay '(233 151 168))
         (at-bim:dxf-has-bytes lay '(195 197))
         (vl-string-search "DOOR" nm))
     "DOOR")
    (T nil)))

(defun at-bim:dxf-insert-size (ins kind / nm ds i c w h sx sy)
  "从块名数字（M0921/C1515）推断门窗宽高；失败用默认值。"
  "list (宽 高 窗台)"
  "示例: (at-bim:dxf-insert-size ins \"DOOR\")"
  (setq nm (strcase (if (cdr (assoc "NAME" ins)) (cdr (assoc "NAME" ins)) ""))
        ds ""
        i 1)
  (while (<= i (strlen nm))
    (setq c (substr nm i 1))
    (if (and (>= c "0") (<= c "9")) (setq ds (strcat ds c)))
    (setq i (1+ i)))
  (setq w nil h nil)
  (if (>= (strlen ds) 4)
      (progn
        (setq w (* (atoi (substr ds 1 2)) 100.0)
              h (* (atoi (substr ds 3 2)) 100.0))))
  (if (or (null w) (< w 300.0)) (setq w (if (equal kind "WINDOW") 1500.0 1000.0)))
  (if (or (null h) (< h 300.0)) (setq h (if (equal kind "WINDOW") 1500.0 2100.0)))
  (setq sx (cdr (assoc "XSCALE" ins))
        sy (cdr (assoc "YSCALE" ins)))
  (if (and sx (> sx 0.0) (/= sx 1.0)) (setq w (* w sx)))
  (if (and sy (> sy 0.0) (/= sy 1.0)) (setq h (* h sy)))
  (list w h (if (equal kind "WINDOW") 900.0 0.0)))

(defun at-bim:dxf-gcolumn (e / xs ys pts n xmin ymin xmax ymax lay)
  "把 COLUMN 图层上的闭合 LWPOLYLINE 解析成通用柱，返回 alist 或 nil。"
  "alist 或 nil"
  "示例: (at-bim:dxf-gcolumn ent)"
  (setq lay (at-bim:dxf-v e 8)
        xs (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 10))
        ys (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 20))
        pts (mapcar (function (lambda (x y) (list x y))) xs ys)
        n (length pts))
  (if (or (< n 3)
          (and (/= 1 (logand 1 (at-bim:dxf-int (at-bim:dxf-v e 70))))
               (> (distance (car pts) (car (reverse pts))) 1.0)))
      nil
      (progn
        (setq xmin (apply 'min (mapcar 'car pts))
              xmax (apply 'max (mapcar 'car pts))
              ymin (apply 'min (mapcar 'cadr pts))
              ymax (apply 'max (mapcar 'cadr pts)))
        (if (or (<= (- xmax xmin) 1.0) (<= (- ymax ymin) 1.0)
                (> (- xmax xmin) 5000.0) (> (- ymax ymin) 5000.0))
            nil
            (list (cons "PT" (list (/ (+ xmin xmax) 2.0) (/ (+ ymin ymax) 2.0)))
                  (cons "W" (- xmax xmin))
                  (cons "D" (- ymax ymin))
                  (cons "LAYER" lay)
                  (cons "SHAPE" "RECT"))))))

(defun at-bim:dxf-room-layer-p (lay /)
  "房间边界图层判断：含 ROOM/SPACE 或“房间”字。"
  "T / nil"
  "示例: (at-bim:dxf-room-layer-p \"ROOM\")"
  (and lay
       (or (vl-string-search "ROOM" (strcase lay))
           (vl-string-search "SPACE" (strcase lay))
           (at-bim:dxf-has-bytes lay '(230 136 191 233 151 180))
           (at-bim:dxf-has-bytes lay '(183 191 188 228)))))

(defun at-bim:dxf-groom (e / xs ys pts n xmin ymin xmax ymax)
  "把 ROOM/房间 图层上的闭合 LWPOLYLINE 解析为房间边界。"
  "alist 或 nil"
  "示例: (at-bim:dxf-groom ent)"
  (setq xs (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 10))
        ys (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 20))
        pts (mapcar (function (lambda (x y) (list x y))) xs ys)
        n (length pts))
  (if (or (< n 3)
          (and (/= 1 (logand 1 (at-bim:dxf-int (at-bim:dxf-v e 70))))
               (> (distance (car pts) (car (reverse pts))) 1.0)))
      nil
      (progn
        (setq xmin (apply 'min (mapcar 'car pts))
              xmax (apply 'max (mapcar 'car pts))
              ymin (apply 'min (mapcar 'cadr pts))
              ymax (apply 'max (mapcar 'cadr pts)))
        (if (or (<= (- xmax xmin) 50.0) (<= (- ymax ymin) 50.0))
            nil
            (list (cons "OUTLINE" pts)
                  (cons "PT" (list (/ (+ xmin xmax) 2.0)
                                   (/ (+ ymin ymax) 2.0)))
                  (cons "W" (- xmax xmin))
                  (cons "D" (- ymax ymin))
                  (cons "AREA" (abs (at-bim:poly-area pts)))
                  (cons "PERIM" (at-bim:path-len (append pts (list (car pts)))))
                  (cons "LAYER" (at-bim:dxf-v e 8)))))))

(defun at-bim:dxf-gcircle (e / x y r)
  "把 COLUMN 图层上的 CIRCLE 解析成通用圆柱。"
  "alist 或 nil"
  "示例: (at-bim:dxf-gcircle ent)"
  (setq x (at-bim:dxf-f e 10)
        y (at-bim:dxf-f e 20)
        r (at-bim:dxf-f e 40))
  (if (and x y r (> r 1.0) (< r 5000.0))
      (list (cons "PT" (list x y))
            (cons "W" (* 2.0 r))
            (cons "D" (* 2.0 r))
            (cons "LAYER" (at-bim:dxf-v e 8))
            (cons "SHAPE" "CIRCLE"))
      nil))

(defun at-bim:dxf-arc-pts (cx cy r a1 a2 / n i out step a)
  "把圆弧按约 10° 采样成点表（含终点）。"
  "点表"
  "示例: (at-bim:dxf-arc-pts 0.0 0.0 1000.0 0.0 pi)"
  (setq step (/ pi 18.0)
        n (max 2 (fix (+ 0.5 (/ (abs (- a2 a1)) step))))
        i 1
        out nil)
  (while (<= i n)
    (setq a (+ a1 (* (- a2 a1) (/ (float i) n))))
    (setq out (append out (list (list (+ cx (* r (cos a)))
                                      (+ cy (* r (sin a)))))))
    (setq i (1+ i)))
  out)

(defun at-bim:dxf-bulge-pts (p1 p2 b / dx dy c th r m ux uy nx ny d cx cy a1 a2)
  "LWPOLYLINE 凸度 bulge → 圆弧采样点（不含 p1，含 p2）。"
  "点表"
  "示例: (at-bim:dxf-bulge-pts '(0 0) '(1000 0) 1.0)"
  (setq dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        c (sqrt (+ (* dx dx) (* dy dy))))
  (if (or (null b) (< (abs b) 1e-6) (< c 1.0))
      (list p2)
      (progn
        (setq th (* 4.0 (atan b))
              r (/ c (* 2.0 (sin (/ (abs th) 2.0))))
              m (list (/ (+ (car p1) (car p2)) 2.0)
                      (/ (+ (cadr p1) (cadr p2)) 2.0))
              ux (/ dx c) uy (/ dy c)
              nx (- uy) ny ux
              half (/ th 2.0))
        (if (< (abs (cos half)) 1e-9)
            (setq d 0.0)
            (setq d (/ c (* 2.0 (/ (sin half) (cos half))))))
        (setq cx (+ (car m) (* d nx))
              cy (+ (cadr m) (* d ny))
              a1 (atan (- (cadr p1) cy) (- (car p1) cx))
              a2 (+ a1 th))
        (at-bim:dxf-arc-pts cx cy r a1 a2))))

(defun at-bim:mep-layer-kind (lay / s)
  "MEP 图层分类：PIPE/DUCT/CABLE/TRAY/EQUIPMENT/LIGHT；不是 MEP 返回 nil。"
  "字符串或 nil"
  "示例: (at-bim:mep-layer-kind \"DUCT-新风管\")"
  (setq s (strcase (if lay lay "")))
  (cond
    ((or (vl-string-search "CABLETRAY" s) (vl-string-search "TRAY" s)) "TRAY")
    ((or (vl-string-search "WIRE" s) (vl-string-search "LWIRE" s)
         (vl-string-search "CABLE" s)) "CABLE")
    ((or (vl-string-search "DUCT" s)
         (at-bim:dxf-has-bytes s '(183 231 185 220))
         (at-bim:dxf-has-bytes s '(233 163 142 231 174 161))) "DUCT")
    ((or (vl-string-search "PIPE" s) (vl-string-search "VPIPE" s)
         (vl-string-search "VRV" s)
         (at-bim:dxf-has-bytes s '(185 220 181 192))
         (at-bim:dxf-has-bytes s '(231 174 161 233 129 147))) "PIPE")
    ((or (vl-string-search "LIGHT" s) (vl-string-search "LAMP" s)
         (at-bim:dxf-has-bytes s '(181 198 190 223))
         (at-bim:dxf-has-bytes s '(231 129 175 229 133 183))) "LIGHT")
    ((or (vl-string-search "EQUIP" s) (vl-string-search "EQ-" s)
         (vl-string-search "ELEMENT" s) (vl-string-search "DIAN" s)
         (at-bim:dxf-has-bytes s '(201 232 177 184))
         (at-bim:dxf-has-bytes s '(232 174 190 229 164 135))) "EQUIPMENT")
    (T nil)))

(defun at-bim:dxf-t3-seg (e / ty lay p1 p2 x1 y1 x2 y2 xs ys bs pts bul i n s out)
  "把 LINE / LWPOLYLINE / ARC 拆成线段表：((p1 p2 layer) ...)。
LWPOLYLINE 的 bulge 和 ARC 会按约 10° 采样成折线，供双线墙识别。"
  "list"
  "示例: (at-bim:dxf-t3-seg e)"
  (setq ty (at-bim:dxf-v e 0)
        lay (at-bim:dxf-v e 8)
        out nil)
  (if (or *at-bim:dxf-force-layer* (at-bim:dxf-t3-layer-p lay))
      (cond
        ((equal ty "LINE")
         (setq x1 (at-bim:dxf-f e 10) y1 (at-bim:dxf-f e 20)
               x2 (at-bim:dxf-f e 11) y2 (at-bim:dxf-f e 21))
         (if (and x1 y1 x2 y2
                  (> (distance (list x1 y1) (list x2 y2)) 50.0))
             (setq out (list (list (list x1 y1) (list x2 y2) lay)))))
        ((equal ty "ARC")
         (setq x1 (at-bim:dxf-f e 10) y1 (at-bim:dxf-f e 20)
               p1 (at-bim:dxf-f e 40)
               p2 (at-bim:dxf-f e 50)
               p2 (if p2 (* p2 (/ pi 180.0)) 0.0)
               x2 (at-bim:dxf-f e 51))
         (if (and x1 y1 p1 x2)
             (progn
               (setq x2 (* x2 (/ pi 180.0)))
               (if (< x2 p2) (setq x2 (+ x2 (* 2.0 pi))))
               (setq pts (at-bim:dxf-arc-pts x1 y1 p1 p2 x2)
                     s (cons (list x1 y1) pts)
                     i 0)
               (while (< i (1- (length s)))
                 (if (> (distance (nth i s) (nth (1+ i) s)) 20.0)
                     (setq out (cons (list (nth i s) (nth (1+ i) s) lay) out)))
                 (setq i (1+ i)))
               (setq out (reverse out)))))
        ((equal ty "LWPOLYLINE")
         (setq xs (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 10))
               ys (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 20))
               bs (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 42))
               pts (mapcar (function (lambda (x y) (list x y))) xs ys)
               n (length pts)
               i 0)
         (while (< i (1- n))
           (setq bul (if bs (nth i bs) 0.0))
           (setq s (cons (nth i pts) (at-bim:dxf-bulge-pts (nth i pts) (nth (1+ i) pts) bul)))
           (setq p1 (car s))
           (foreach p2 (cdr s)
             (if (> (distance p1 p2) 20.0)
                 (setq out (cons (list p1 p2 lay) out)))
             (setq p1 p2))
           (setq i (1+ i)))
         (if (and (> n 2)
                  (= 1 (logand 1 (at-bim:dxf-int (at-bim:dxf-v e 70)))))
             (progn
               (setq bul (if bs (nth (1- n) bs) 0.0))
               (setq s (cons (nth (1- n) pts)
                             (at-bim:dxf-bulge-pts (nth (1- n) pts) (car pts) bul)))
               (setq p1 (car s))
               (foreach p2 (cdr s)
                 (if (> (distance p1 p2) 20.0)
                     (setq out (cons (list p1 p2 lay) out)))
                 (setq p1 p2))))
         (setq out (reverse out)))
        (T nil))
      nil))

(defun at-bim:dxf-wall (e / raw txt nums x1 x2 y1 y2 w1 w2 hh rot)
  "解析 TCH_WALL：返回 X1/X2/Y1/W1/W2/H/ROT/HANDLE 等 alist；无法解析返回 nil。
天正 300 组是 base64 的 UTF-16LE 字符串：x1,x2,y1,y2,z1,z2,左宽,右宽。"
  "alist 或 nil"
  "示例: (at-bim:dxf-wall e)"
  (setq raw (at-bim:dxf-v e 300))
  (if (null raw)
      nil
      (progn
        (setq txt (at-bim:dxf-utf16le-ascii (at-bim:dxf-b64-decode raw)))
        (setq nums (at-bim:dxf-num-list txt))
        (if (< (length nums) 8)
            nil
            (progn
              (setq x1 (nth 0 nums)
                    x2 (nth 1 nums)
                    y1 (nth 2 nums)
                    y2 (nth 3 nums)
                    w1 (nth 6 nums)
                    w2 (nth 7 nums))
              (setq hh (at-bim:dxf-f e 39))
              (if (or (null hh) (<= hh 0.0)) (setq hh 3000.0))
              (setq rot (at-bim:dxf-f e 50))
              (if (null rot) (setq rot 0.0))
              (list (cons "X1" x1) (cons "X2" x2) (cons "Y1" y1) (cons "Y2" y2)
                    (cons "W1" w1) (cons "W2" w2) (cons "H" hh) (cons "ROT" rot)
                    (cons "HANDLE" (at-bim:dxf-v e 5))
                    (cons "LAYER" (at-bim:dxf-v e 8))))))))

(defun at-bim:dxf-column (e / xs ys pts i cx cy xmin xmax ymin ymax ww dd hh shp)
  "解析 TCH_COLUMN：10/20 为轮廓顶点；返回 PT/W/D/H/PTS/SHAPE。"
  "alist 或 nil"
  "示例: (at-bim:dxf-column e)"
  (setq xs (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 10))
        ys (mapcar 'at-bim:dxf-num (at-bim:dxf-vs e 20)))
  (if (or (null xs) (null ys) (< (length xs) 3) (/= (length xs) (length ys)))
      nil
      (progn
        (setq xmin (car xs) xmax (car xs) ymin (car ys) ymax (car ys) i 0)
        (while (< i (length xs))
          (setq xmin (min xmin (nth i xs)) xmax (max xmax (nth i xs)))
          (setq ymin (min ymin (nth i ys)) ymax (max ymax (nth i ys)))
          (setq i (1+ i)))
        (setq cx (/ (+ xmin xmax) 2.0)
              cy (/ (+ ymin ymax) 2.0)
              ww (- xmax xmin)
              dd (- ymax ymin))
        (setq pts (mapcar (function (lambda (x y) (list x y))) xs ys))
        (setq hh (at-bim:dxf-f e 149))
        (setq shp (if (and (= (length pts) 4)
                           (< (abs (- (at-bim:poly-area pts) (* ww dd))) 1.0))
                      "RECT"
                      pts))
        (list (cons "PT" (list cx cy)) (cons "W" ww) (cons "D" dd)
              (cons "H" hh) (cons "PTS" pts) (cons "SHAPE" shp)
              (cons "HANDLE" (at-bim:dxf-v e 5))))))

(defun at-bim:dxf-opening (e / x y x2 y2 ww hh lay blk lbl win)
  "解析 TCH_OPENING：位置、法向、宽高、编号、门窗类型。"
  "alist 或 nil"
  "示例: (at-bim:dxf-opening e)"
  (setq x (at-bim:dxf-f e 10)
        y (at-bim:dxf-f e 20)
        x2 (at-bim:dxf-f e 11)
        y2 (at-bim:dxf-f e 21)
        ww (at-bim:dxf-f e 40)
        hh (at-bim:dxf-f e 41))
  (if (or (null x) (null y) (null ww) (<= ww 0.0))
      nil
      (progn
        (if (or (null hh) (<= hh 0.0)) (setq hh 1500.0))
        (setq lay (if (at-bim:dxf-v e 8) (at-bim:dxf-v e 8) "")
              blk (if (at-bim:dxf-v e 2) (at-bim:dxf-v e 2) "")
              lbl (at-bim:dxf-ascii (at-bim:dxf-v e 302)))
        (setq win (or (vl-string-search "WINDOW" (strcase lay))
                      (vl-string-search "WIN" (strcase blk))
                      (vl-string-search "LDOOR" (strcase blk))
                      (at-bim:dxf-has-bytes lay '(231 170 151))))
        (list (cons "PT" (list x y))
              (cons "NX" (if x2 (- x2 x) 0.0))
              (cons "NY" (if y2 (- y2 y) 0.0))
              (cons "W" ww) (cons "H" hh)
              (cons "KIND" (if win "WINDOW" "DOOR"))
              (cons "LABEL" lbl) (cons "LAYER" lay) (cons "BLOCK" blk)
              (cons "HANDLE" (at-bim:dxf-v e 5))))))

(defun at-bim:dxf-space (e / x y area perim hh name)
  "解析 TCH_SPACE：中心、面积 m²、周长 mm、净高 m、房间名。"
  "alist 或 nil"
  "示例: (at-bim:dxf-space e)"
  (setq x (at-bim:dxf-f e 10)
        y (at-bim:dxf-f e 20)
        area (at-bim:dxf-f e 41)
        perim (at-bim:dxf-f e 42)
        hh (at-bim:dxf-f e 40)
        name (at-bim:dxf-ascii (at-bim:dxf-v e 1)))
  (if (or (null x) (null y) (null area) (<= area 0.0))
      nil
      (list (cons "PT" (list x y))
            (cons "AREA" (* area 1000000.0))
            (cons "PERIM" (if perim perim 0.0))
            (cons "H" (if (and hh (> hh 0.0)) (* hh 1000.0) 3000.0))
            (cons "NAME" name)
            (cons "HANDLE" (at-bim:dxf-v e 5)))))

(defun at-bim:dxf-elev (e / x y v)
  "解析 TCH_ELEVATION 的标高文字（米），返回 mm。"
  "alist 或 nil"
  "示例: (at-bim:dxf-elev e)"
  (setq x (at-bim:dxf-f e 10)
        y (at-bim:dxf-f e 20)
        v (at-bim:dxf-f e 1))
  (if (and x y v (< (abs v) 300.0))
      (list (cons "PT" (list x y)) (cons "V" (* v 1000.0)))))

;;; ---------------------------------------------------------------- 楼层识别

(defun at-bim:dxf-round1 (x / y)
  "实数四舍五入到 0.1（负数也正确）。"
  "实数"
  "示例: (at-bim:dxf-round1 3.649) => 3.6"
  (setq y (* 10.0 x))
  (if (>= y 0.0)
      (/ (fix (+ y 0.5)) 10.0)
      (/ (fix (- y 0.5)) 10.0)))

(defun at-bim:dxf-uniq (lst / out item)
  "已排序实数表去重。"
  "实数表"
  "示例: (at-bim:dxf-uniq '(1.0 1.0 2.0))"
  (setq out nil)
  (foreach item lst
    (if (or (null out) (/= item (car out)))
        (setq out (cons item out))))
  (reverse out))

(defun at-bim:dxf-bands (ys / sorted y0 prev out item)
  "把一组 Y 坐标按 *at-bim:dxf-gap* 聚成楼层带，返回 ((y0 y1) ...) 升序。"
  "list"
  "示例: (at-bim:dxf-bands '(0.0 1000.0 60000.0))"
  (if (null ys)
      nil
      (progn
        (setq sorted (vl-sort ys (function <)))
        (setq y0 (car sorted) prev (car sorted) out nil)
        (foreach item (cdr sorted)
          (if (> (- item prev) *at-bim:dxf-gap*)
              (progn
                (setq out (cons (list y0 prev) out))
                (setq y0 item)))
          (setq prev item))
        (setq out (cons (list y0 prev) out))
        (reverse out))))

(defun at-bim:dxf-band-idx (y bands / i hit)
  "Y 落在第几个楼层带；没有返回 nil。"
  "整数或 nil"
  "示例: (at-bim:dxf-band-idx 0.0 '((0.0 1000.0)))"
  (setq i 0
        hit nil)
  (while (and (< i (length bands)) (null hit))
    (if (and (>= y (car (nth i bands))) (<= y (cadr (nth i bands))))
        (setq hit i))
    (setq i (1+ i)))
  hit)

(defun at-bim:dxf-level-chain (bands elevs
                               / per b e vc c i start bestc best p dv score prev out)
  "按楼层带逐个挑标高：首层取该带最常见的负标高（无负值取众数），
之后每层取“比上一层高 2.5~4.6m、最接近 3.6m、出现次数最多”的标高。
返回 mm 升序表。"
  "实数表"
  "示例: (at-bim:dxf-level-chain bands elevs)"
  (setq per nil)
  (foreach b bands
    (setq c nil)
    (foreach e elevs
      (if (and (>= (at-bim:dxf-py e) (car b))
               (<= (at-bim:dxf-py e) (cadr b)))
          (progn
            (setq vc (at-bim:dxf-round1 (/ (cdr (assoc "V" e)) 1000.0)))
            (setq c (at-bim:dxf-alist-inc c vc)))))
    (setq per (append per (list c))))
  ;; 首层：负标高里出现次数最多的；没有负值就取众数
  (setq start nil
        bestc 0)
  (foreach p (car per)
    (if (and (< (car p) 0.0) (> (cdr p) bestc))
        (setq start (car p) bestc (cdr p))))
  (if (null start)
      (foreach p (car per)
        (if (> (cdr p) bestc) (setq start (car p) bestc (cdr p)))))
  (if (null start) (setq start 0.0))
  (setq out (list start)
        i 1)
  (while (< i (length bands))
    (setq prev (car (reverse out))
          best nil)
    (foreach p (nth i per)
      (setq dv (- (car p) prev))
      (if (and (>= dv 2.5) (<= dv 4.6))
          (progn
            (setq score (- (abs (- dv 3.6)) (* 0.05 (cdr p))))
            (if (or (null best) (< score (car best)))
                (setq best (list score (car p)))))))
    (if best
        (setq out (append out (list (cadr best))))
        (setq out (append out (list (at-bim:dxf-round1 (+ prev 3.6))))))
    (setq i (1+ i)))
  (mapcar (function (lambda (v) (* v 1000.0))) out))

(defun at-bim:dxf-level-id (i nb has-base)
  "按序号生成楼层 ID：B1/L1..L5/RF。"
  "字符串"
  "示例: (at-bim:dxf-level-id 0 7 T)"
  (cond ((and (zerop i) has-base) "B1")
        ((= i (1- nb)) "RF")
        (T (strcat "L" (itoa (- i (if has-base 0 -1)))))))

(defun at-bim:dxf-levels (bands elevs / chain nb i elev next hh has-base out id)
  "由楼层带与标高文字生成 ((ID 名称 标高mm 层高mm) ...)。"
  "list"
  "示例: (at-bim:dxf-levels '((0.0 1000.0)) elevs)"
  (setq chain (at-bim:dxf-level-chain bands elevs)
        nb (length bands)
        i 0
        out nil)
  (if (null chain) (setq chain (list 0.0)))
  (setq has-base (< (car chain) 0.0))
  (while (< i nb)
    (cond ((< i (length chain)) (setq elev (nth i chain)))
          ((> nb 1)
           (setq elev (+ (car (reverse chain)) (* 3600.0 (- i (1- (length chain)))))))
          (T (setq elev (car chain))))
    (setq next (if (< (1+ i) (length chain)) (nth (1+ i) chain)))
    (setq hh (if next (- next elev) 3900.0))
    (if (or (<= hh 0.0) (> hh 6000.0)) (setq hh 3900.0))
    (setq id (at-bim:dxf-level-id i nb has-base))
    (setq out (cons (list id id elev hh) out))
    (setq i (1+ i)))
  (reverse out))

;;; ---------------------------------------------------------------- 分析

(defun at-bim:dxf-acc (px py xmin xmax ymin ymax first)
  "把一点并入包围盒；返回 (xmin xmax ymin ymax first)。"
  "list"
  "示例: (at-bim:dxf-acc 0.0 0.0 0.0 0.0 0.0 0.0 T)"
  (if first
      (list px px py py nil)
      (list (min xmin px) (max xmax px) (min ymin py) (max ymax py) nil)))

(defun at-bim:dxf-origin (walls cols ops sps
                          / xmin xmax ymin ymax first px py hw hd r)
  "由构件坐标求测量原点与包围盒：返回 (原点 (xmin xmax ymin ymax))。"
  "list"
  "示例: (at-bim:dxf-origin walls cols ops sps)"
  (setq xmin 0.0 xmax 0.0 ymin 0.0 ymax 0.0 first T)
  (foreach w walls
    (setq r (at-bim:dxf-acc (cdr (assoc "X1" w)) (cdr (assoc "Y1" w))
                            xmin xmax ymin ymax first))
    (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r))
    (setq r (at-bim:dxf-acc (cdr (assoc "X2" w)) (cdr (assoc "Y2" w))
                            xmin xmax ymin ymax first))
    (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r)))
  (foreach c cols
    (setq px (at-bim:dxf-px c) py (at-bim:dxf-py c)
          hw (/ (cdr (assoc "W" c)) 2.0)
          hd (/ (cdr (assoc "D" c)) 2.0))
    (setq r (at-bim:dxf-acc (- px hw) (- py hd) xmin xmax ymin ymax first))
    (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r))
    (setq r (at-bim:dxf-acc (+ px hw) (+ py hd) xmin xmax ymin ymax first))
    (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r)))
  (foreach o ops
    (setq r (at-bim:dxf-acc (at-bim:dxf-px o) (at-bim:dxf-py o)
                            xmin xmax ymin ymax first))
    (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r)))
  (foreach s sps
    (setq r (at-bim:dxf-acc (at-bim:dxf-px s) (at-bim:dxf-py s)
                            xmin xmax ymin ymax first))
    (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r)))
  (if first
      (list (list 0.0 0.0) (list 0.0 0.0 0.0 0.0))
      (list (list xmin ymin) (list xmin xmax ymin ymax))))

(defun at-bim:dxf-room-label-layer-p (lay / s)
  "判断房间名称文本图层：ROOM-LABEL / AD-NAME-ROOM。"
  "T / nil"
  "示例: (at-bim:dxf-room-label-layer-p \"ROOM-LABEL\")"
  (setq s (strcase (if lay lay "")))
  (or (equal s "ROOM-LABEL") (equal s "AD-NAME-ROOM")))

(defun at-bim:dxf-room-label (e / s x y lay pri)
  "解析房间名称 TEXT/MTEXT，返回 (名称 x y 优先) 或 nil。
ROOM-LABEL 图层为预生成房间名的优先标签。"
  "list 或 nil"
  "示例: (at-bim:dxf-room-label ent)"
  (setq s (at-bim:dxf-v e 1)
        x (at-bim:dxf-f e 10)
        y (at-bim:dxf-f e 20)
        lay (strcase (if (at-bim:dxf-v e 8) (at-bim:dxf-v e 8) ""))
        pri (equal lay "ROOM-LABEL"))
  (if (and s (/= s "") x y)
      (list s x y pri)
      nil))

(defun at-bim:dxf-analyze (path / scan ents e ty info walls nodes cols ops sps elevs
                           segs ys bands plan origin bbox aligns gcols inserts grooms
                           mepsegs mepins lay kind roomlabels)
  "分析 DXF：返回 TYPES/LAYERS/WALLS/NODES/COLUMNS/GCOLUMNS/OPENINGS/SPACES/
ELEVS/BANDS/PLAN/LEVELS/ORIGIN/BBOX 的 alist；打不开返回 nil。"
  "alist 或 nil"
  "示例: (at-bim:dxf-analyze \"C:/tmp/arch.dxf\")"
  (setq scan (at-bim:dxf-scan path))
  (if (null scan)
      nil
      (progn
        (setq ents (cdr (assoc "ENTITIES" scan)))
        (setq walls nil nodes nil cols nil ops nil sps nil elevs nil segs nil
              gcols nil inserts nil grooms nil mepsegs nil mepins nil
              roomlabels nil)
        (foreach e ents
          (setq ty (at-bim:dxf-v e 0))
          (cond
            ((equal ty "TCH_WALL")
             (setq info (at-bim:dxf-wall e))
             (if info
                 (if (and (equal (cdr (assoc "X1" info)) (cdr (assoc "X2" info)))
                          (equal (cdr (assoc "Y1" info)) (cdr (assoc "Y2" info))))
                     (setq nodes (cons info nodes))
                     (setq walls (cons info walls)))))
            ((equal ty "TCH_COLUMN")
             (setq info (at-bim:dxf-column e))
             (if info (setq cols (cons info cols))))
            ((equal ty "TCH_OPENING")
             (setq info (at-bim:dxf-opening e))
             (if info (setq ops (cons info ops))))
            ((equal ty "TCH_SPACE")
             (setq info (at-bim:dxf-space e))
             (if info (setq sps (cons info sps))))
            ((equal ty "TCH_ELEVATION")
             (setq info (at-bim:dxf-elev e))
             (if info (setq elevs (cons info elevs))))
            ((and (member ty '("TEXT" "MTEXT"))
                  (at-bim:dxf-room-label-layer-p (at-bim:dxf-v e 8)))
             (setq info (at-bim:dxf-room-label e))
             (if info (setq roomlabels (cons info roomlabels))))
            ((and (equal ty "LWPOLYLINE")
                  (at-bim:dxf-room-layer-p (at-bim:dxf-v e 8)))
             (setq info (at-bim:dxf-groom e))
             (if info (setq grooms (cons info grooms))))
            ((equal ty "INSERT")
             (setq info (at-bim:dxf-insert e))
             (if info
                 (progn
                   (setq inserts (cons info inserts))
                   (setq kind (at-bim:mep-layer-kind (cdr (assoc "LAYER" info))))
                   (if kind (setq mepins (cons (cons kind info) mepins))))))
            ((and (equal ty "CIRCLE")
                  (at-bim:dxf-column-layer-p (at-bim:dxf-v e 8)))
             (setq info (at-bim:dxf-gcircle e))
             (if info (setq gcols (cons info gcols))))
            ((and (equal ty "LWPOLYLINE")
                  (at-bim:dxf-column-layer-p (at-bim:dxf-v e 8)))
             (setq info (at-bim:dxf-gcolumn e))
             (if info (setq gcols (cons info gcols))))
            ((or (equal ty "LINE") (equal ty "LWPOLYLINE") (equal ty "ARC"))
             (setq lay (at-bim:dxf-v e 8)
                   kind (at-bim:mep-layer-kind lay))
             (if (at-bim:dxf-t3-layer-p lay)
                 (setq segs (append segs (at-bim:dxf-t3-seg e)))
                 (if kind
                     (progn
                       (setq *at-bim:dxf-force-layer* T)
                       (setq mepsegs (append mepsegs (at-bim:dxf-t3-seg e)))
                       (setq *at-bim:dxf-force-layer* nil)))))))
        (setq walls (reverse walls) nodes (reverse nodes)
              cols (reverse cols) ops (reverse ops) sps (reverse sps)
              gcols (reverse gcols) inserts (reverse inserts)
              grooms (reverse grooms) mepsegs (reverse mepsegs)
              mepins (reverse mepins) roomlabels (reverse roomlabels))
        (setq ys nil)
        (foreach w walls
          (setq ys (cons (cdr (assoc "Y1" w)) ys))
          (setq ys (cons (cdr (assoc "Y2" w)) ys)))
        (foreach c cols (setq ys (cons (at-bim:dxf-py c) ys)))
        (foreach o ops (setq ys (cons (at-bim:dxf-py o) ys)))
        (foreach s sps (setq ys (cons (at-bim:dxf-py s) ys)))
        (foreach c gcols (setq ys (cons (at-bim:dxf-py c) ys)))
        (foreach i inserts (setq ys (cons (cadr (assoc "PT" i)) ys)))
        (foreach r grooms (setq ys (cons (cadr (assoc "PT" r)) ys)))
        (foreach s mepsegs (setq ys (cons (cadr (cadr s)) ys)))
        (setq bands (at-bim:dxf-bands ys))
        (setq plan nil)
        (foreach b bands
          (setq info nil)
          (foreach w walls
            (if (and (>= (cdr (assoc "Y1" w)) (car b))
                     (<= (cdr (assoc "Y1" w)) (cadr b)))
                (setq info T)))
          (if info (setq plan (append plan (list b)))))
        (setq origin (at-bim:dxf-origin walls cols ops sps))
        (setq bbox (cadr origin))
        (setq aligns nil)
        (foreach b plan
          (setq aligns (append aligns
                               (list (at-bim:dxf-band-align b cols walls "COLUMNS")))))
        (list (cons "TYPES" (cdr (assoc "TYPES" scan)))
              (cons "LAYERS" (cdr (assoc "LAYERS" scan)))
              (cons "WALLS" walls)
              (cons "NODES" nodes)
              (cons "LINES" segs)
              (cons "COLUMNS" cols)
              (cons "GCOLUMNS" gcols)
              (cons "INSERTS" inserts)
              (cons "GROOMS" grooms)
              (cons "ROOMLABELS" roomlabels)
              (cons "MEPLINES" mepsegs)
              (cons "MEPINSERTS" mepins)
              (cons "OPENINGS" ops)
              (cons "SPACES" sps)
              (cons "ELEVS" elevs)
              (cons "BANDS" bands)
              (cons "PLAN" plan)
              (cons "ALIGNS" aligns)
              (cons "LEVELS" (at-bim:dxf-levels plan elevs))
              (cons "ORIGIN" (car origin))
              (cons "BBOX" bbox)))))

(defun at-bim:dxf-band-align (b cols walls mode
                               / first xmin xmax ymin ymax px py hw hd r in)
  "计算楼层带 b 的对齐点：默认用本层柱的包围盒中心，否则用墙端点包围盒中心。
mode 为 \"WALLS\" 时只用墙；\"ALL\" 时柱和墙一起取包围盒。
返回 (x y)（源图世界坐标）。"
  "二维点"
  "示例: (at-bim:dxf-band-align 0 cols walls \"COLUMNS\")"
  (setq first T)
  (if (not (equal mode "WALLS"))
      (foreach c cols
    (setq py (at-bim:dxf-py c))
    (if (and (>= py (car b)) (<= py (cadr b)))
        (progn
          (setq px (at-bim:dxf-px c)
                hw (/ (cdr (assoc "W" c)) 2.0)
                hd (/ (cdr (assoc "D" c)) 2.0))
          (setq r (at-bim:dxf-acc (- px hw) (- py hd) xmin xmax ymin ymax first))
          (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r))
          (setq r (at-bim:dxf-acc (+ px hw) (+ py hd) xmin xmax ymin ymax first))
          (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r))))))
  (if (or first (equal mode "ALL"))
      (foreach w walls
        (setq py (cdr (assoc "Y1" w)))
        (if (and (>= py (car b)) (<= py (cadr b)))
            (progn
              (setq r (at-bim:dxf-acc (cdr (assoc "X1" w)) (cdr (assoc "Y1" w))
                                      xmin xmax ymin ymax first))
              (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r))
              (setq r (at-bim:dxf-acc (cdr (assoc "X2" w)) (cdr (assoc "Y2" w))
                                      xmin xmax ymin ymax first))
              (setq xmin (nth 0 r) xmax (nth 1 r) ymin (nth 2 r) ymax (nth 3 r) first (nth 4 r))))))
  (if first
      (list 0.0 0.0)
      (list (/ (+ xmin xmax) 2.0) (/ (+ ymin ymax) 2.0))))

(defun at-bim:dxf-align-raw (b aligns levels / id)
  "取第 b 带的显式对齐点，不做旧原点回退；没有返回 nil。"
  "二维点或 nil"
  "示例: (at-bim:dxf-align-raw 0 aligns levels)"
  (setq id (if (nth b levels) (car (nth b levels)) nil))
  (cond ((null aligns) nil)
        ((and id (assoc id aligns)) (cdr (assoc id aligns)))
        ;; 平行表形式：元素必须是二维点；按 ID 的 alist 缺当前层时不能误取别层
        ((and (nth b aligns) (numberp (car (nth b aligns))))
         (nth b aligns))
        (T nil)))

(defun at-bim:dxf-align-of (b aligns levels plan origin / a)
  "取楼层带 b 的对齐点：ALIGNS 可以是按 ID 的 alist，也可以是按带的平行表；
缺失时退回旧的带下限原点。"
  "二维点"
  "示例: (at-bim:dxf-align-of 0 aligns levels plan origin)"
  (setq a (at-bim:dxf-align-raw b aligns levels))
  (if a a
      (at-bim:dxf-band-origin b plan origin)))

(defun at-bim:dxf-first-align (aligns levels plan origin / i n a)
  "取第一个已定义的对齐点，用作项目测量原点；都没有时返回旧原点。"
  "二维点"
  "示例: (at-bim:dxf-first-align aligns levels plan origin)"
  (setq i 0 n (length levels) a nil)
  (while (and (< i n) (null a))
    (setq a (at-bim:dxf-align-raw i aligns levels))
    (setq i (1+ i)))
  (if a a origin))

(defun at-bim:dxf-aligns (plan cols walls mode / b out)
  "按模式逐楼层带计算对齐点（COLUMNS/WALLS/ALL）。"
  "list"
  "示例: (at-bim:dxf-aligns plan cols walls \"COLUMNS\")"
  (setq out nil)
  (foreach b plan
    (setq out (append out (list (at-bim:dxf-band-align b cols walls mode)))))
  out)

;;; ---------------------------------------------------------------- 栅格自动对齐
;; 旧「层带下限」对齐会因各层图纸外轮廓不同而整体错位；这里用柱心/墙轴线/
;; 门窗洞口做一维投票求 (参考带 - 本带) 的平移量，只用同一物理结构对齐。

(defun at-bim:dxf-features (b walls cols ops / fx fy ncol w c o r py)
  "提取楼层带 b 的 DXF 对齐特征（源图世界坐标）。
柱心权重 3，墙轴线 2，门窗洞口与端点 1；返回 ((\"X\" . feats) (\"Y\" . feats)
(\"COLUMNS\" . n))。"
  "alist"
  "示例: (at-bim:dxf-features '(0.0 1000.0) walls cols ops)"
  (setq fx nil fy nil ncol 0)
  (foreach c cols
    (setq py (at-bim:dxf-py c))
    (if (and (>= py (car b)) (<= py (cadr b)))
        (setq fx (at-bim:align-add-feature fx (at-bim:dxf-px c) 3.0)
              fy (at-bim:align-add-feature fy py 3.0)
              ncol (1+ ncol))))
  (foreach w walls
    (setq py (cdr (assoc "Y1" w)))
    (if (and (>= py (car b)) (<= py (cadr b)))
        (setq r (at-bim:align-add-seg fx fy
                                       (list (cdr (assoc "X1" w)) (cdr (assoc "Y1" w)))
                                       (list (cdr (assoc "X2" w)) (cdr (assoc "Y2" w)))
                                       2.0)
              fx (car r) fy (cadr r))))
  (foreach o ops
    (setq py (at-bim:dxf-py o))
    (if (and (>= py (car b)) (<= py (cadr b)))
        (setq fx (at-bim:align-add-feature fx (at-bim:dxf-px o) 1.0)
              fy (at-bim:align-add-feature fy py 1.0))))
  (list (cons "X" fx) (cons "Y" fy) (cons "COLUMNS" ncol)))

(defun at-bim:grid-aligns-core (plan rows origin / ref refa refband i out b row dx dy)
  "由 ((带号 . 特征) ...) 计算各带对齐点（源图坐标），参考带取柱最多的一带。
某轴吻合度不足时退回该带的旧带下限原点，保证不产生新的错位。"
  "点表列表"
  "示例: (at-bim:grid-aligns-core plan rows origin)"
  (setq ref (at-bim:align-pick-ref rows))
  (if (null ref)
      nil
      (progn
        (setq refa (cdr ref)
              refband (nth (car ref) plan)
              i 0
              out nil)
        (foreach b plan
          (setq row (nth i rows)
                dx (at-bim:align-axis (cdr (assoc "X" refa))
                                      (cdr (assoc "X" (cdr row))) 0.0)
                dy (at-bim:align-axis (cdr (assoc "Y" refa))
                                      (cdr (assoc "Y" (cdr row)))
                                      (- (car refband) (car b))))
          (setq out (append out
                            (list (list (if dx (- (car origin) (car dx)) (car origin))
                                        (if dy (- (car refband) (car dy)) (car b))))))
          (setq i (1+ i)))
        out)))

(defun at-bim:dxf-grid-aligns (plan walls cols ops origin
                               / rows i b)
  "用结构栅格计算各楼层带的源图对齐点，返回与 PLAN 等长的点表（AUTO/GRID 模式）。
参考带取柱最多的一带；跨层柱网/墙轴线/门窗吻合度不足时该轴退回旧带下限。"
  "点表列表"
  "示例: (at-bim:dxf-grid-aligns plan walls cols ops origin)"
  (setq rows nil
        i 0)
  (foreach b plan
    (setq rows (append rows (list (cons i (at-bim:dxf-features b walls cols ops))))
          i (1+ i)))
  (at-bim:grid-aligns-core plan rows origin))

(defun at-bim:dxf-match (op walls y0 y1 / best bestd w p1 p2 sc u nx ny nl dot)
  "在 Y 带内找洞口最可能依附的墙：要求方向近似垂直且距离 <=800mm。
返回墙 alist 或 nil。"
  "alist 或 nil"
  "示例: (at-bim:dxf-match op walls -500000.0 -450000.0)"
  (setq best nil bestd nil)
  (foreach w walls
    (if (and (>= (cdr (assoc "Y1" w)) y0)
             (<= (cdr (assoc "Y1" w)) y1))
        (progn
          (setq p1 (list (cdr (assoc "X1" w)) (cdr (assoc "Y1" w)))
                p2 (list (cdr (assoc "X2" w)) (cdr (assoc "Y2" w))))
          (setq sc (at-bim:seg-closest (cdr (assoc "PT" op)) p1 p2))
          (if sc
              (progn
                (setq u (at-bim:unit-vec p1 p2))
                (setq nx (cdr (assoc "NX" op))
                      ny (cdr (assoc "NY" op))
                      nl (sqrt (+ (* nx nx) (* ny ny))))
                (if (and u (> nl 1e-9))
                    (progn
                      (setq dot (abs (+ (* (/ nx nl) (car u))
                                        (* (/ ny nl) (cadr u)))))
                      (if (and (< dot 0.35)
                               (< (nth 3 sc) 800.0)
                               (or (null bestd) (< (nth 3 sc) bestd)))
                          (setq best w bestd (nth 3 sc))))))))))
  best)

(defun at-bim:dxf-count-matches (ops walls bands / i b n)
  "统计能挂到水平墙上的洞口数。"
  "整数"
  "示例: (at-bim:dxf-count-matches ops walls bands)"
  (setq i 0 n 0)
  (foreach o ops
    (setq b (at-bim:dxf-band-idx (at-bim:dxf-py o) bands))
    (if (and b (at-bim:dxf-match o walls (car (nth b bands)) (cadr (nth b bands))))
        (setq n (1+ n)))
    (setq i (1+ i)))
  n)

(defun at-bim:dxf-thickness (walls / dist w th hit)
  "墙厚统计 alist（按数量降序）。"
  "alist"
  "示例: (at-bim:dxf-thickness walls)"
  (setq dist nil)
  (foreach w walls
    (setq th (fix (+ 0.5 (+ (abs (cdr (assoc "W1" w))) (abs (cdr (assoc "W2" w)))))))
    (setq hit (assoc th dist))
    (if hit
        (setq dist (cons (cons th (1+ (cdr hit))) (vl-remove hit dist)))
        (setq dist (cons (cons th 1) dist))))
  (vl-sort dist (function (lambda (a b) (> (cdr a) (cdr b))))))

;;; ---------------------------------------------------------------- 报告

(defun at-bim:dxf-top-types (types n / out i)
  "取数量最多的 n 种实体类型，拼成 T:计数 的字符串。"
  "字符串"
  "示例: (at-bim:dxf-top-types types 6)"
  (setq out nil
        i 0)
  (foreach p (vl-sort types (function (lambda (a b) (> (cdr a) (cdr b)))))
    (if (< i n) (setq out (cons (strcat (car p) ":" (itoa (cdr p))) out)))
    (setq i (1+ i)))
  (at-bim:join (reverse out) " "))

(defun at-bim:ai-dxf-report (path / ana plan levels walls nodes cols ops sps origin bbox
                             matched th i lv b ld wc cc oc sc)
  "AI 入口：分析 DXF（天正 TCH_*）并返回一行式报告；打不开返回 FAIL。
不创建任何实体。"
  "string"
  "示例: (at-bim:ai-dxf-report \"C:/tmp/arch.dxf\")"
  (setq ana (at-bim:dxf-analyze path))
  (if (null ana)
      (strcat "FAIL: 无法读取 " path)
      (progn
        (setq plan (cdr (assoc "PLAN" ana))
              levels (cdr (assoc "LEVELS" ana))
              walls (cdr (assoc "WALLS" ana))
              nodes (cdr (assoc "NODES" ana))
              cols (cdr (assoc "COLUMNS" ana))
              ops (cdr (assoc "OPENINGS" ana))
              sps (cdr (assoc "SPACES" ana))
              origin (cdr (assoc "ORIGIN" ana))
              bbox (cdr (assoc "BBOX" ana))
              matched (at-bim:dxf-count-matches ops walls plan))
        (setq th (at-bim:dxf-thickness walls))
        (setq i 0
              ld "")
        (foreach lv levels
          (setq b (nth i plan))
          (if b
              (progn
                (setq wc 0 cc 0 oc 0 sc 0)
                (foreach w walls
                  (if (and (>= (cdr (assoc "Y1" w)) (car b))
                           (<= (cdr (assoc "Y1" w)) (cadr b)))
                      (setq wc (1+ wc))))
                (foreach c cols
                  (if (and (>= (at-bim:dxf-py c) (car b))
                           (<= (at-bim:dxf-py c) (cadr b)))
                      (setq cc (1+ cc))))
                (foreach o ops
                  (if (and (>= (at-bim:dxf-py o) (car b))
                           (<= (at-bim:dxf-py o) (cadr b)))
                      (setq oc (1+ oc))))
                (foreach s sps
                  (if (and (>= (at-bim:dxf-py s) (car b))
                           (<= (at-bim:dxf-py s) (cadr b)))
                      (setq sc (1+ sc))))
                (setq ld (strcat ld (if (= ld "") "" " | ")
                                 (car lv) "@" (rtos (caddr lv) 2 0)
                                 "(" (rtos (cadddr lv) 2 0) ")"
                                 " w" (itoa wc) " c" (itoa cc)
                                 " o" (itoa oc) " s" (itoa sc)))))
          (setq i (1+ i)))
        (strcat "file=" path
                " types=" (at-bim:dxf-top-types (cdr (assoc "TYPES" ana)) 6)
                " levels=" ld
                " walls=" (itoa (length walls))
                " nodes=" (itoa (length nodes))
                " columns=" (itoa (length cols))
                " openings=" (itoa (length ops))
                " matched=" (itoa matched)
                " spaces=" (itoa (length sps))
                " thickness=" (at-bim:join
                               (mapcar (function (lambda (p)
                                                   (strcat (itoa (car p)) ":" (itoa (cdr p)))))
                                       (if (> (length th) 5) (at-bim:dxf-take th 5) th))
                               ",")
                " origin=(" (rtos (car origin) 2 0) "," (rtos (cadr origin) 2 0) ")"
                " bbox=(" (rtos (car bbox) 2 0) "," (rtos (cadr bbox) 2 0) ","
                (rtos (caddr bbox) 2 0) "," (rtos (cadddr bbox) 2 0) ")"))))

(defun at-bim:dxf-take (lst n / out i)
  "取表的前 n 项。"
  "list"
  "示例: (at-bim:dxf-take '(1 2 3) 2)"
  (setq out nil i 0)
  (foreach x lst
    (if (< i n) (setq out (cons x out)))
    (setq i (1+ i)))
  (reverse out))

;;; ---------------------------------------------------------------- 导入

(defun at-bim:dxf-local (x y origin)
  "世界坐标转局部坐标（减去测量原点）。"
  "二维点"
  "示例: (at-bim:dxf-local 5000000.0 -500000.0 '(5000000.0 -500000.0))"
  (list (- x (car origin)) (- y (cadr origin))))

(defun at-bim:dxf-band-origin (b plan origin)
  "楼层带 b 的局部原点：X 用全局测量原点，Y 用该带的下边界。
DXF 里各层平面是沿 Y 排开的，直接减全局原点会把楼层摊平成一条长带；
按层减去本带 Y 下限，所有楼层才会在 X/Y 上对齐，只靠 Z 区分。"
  "二维点"
  "示例: (at-bim:dxf-band-origin 0 plan origin)"
  (list (car origin) (car (nth b plan))))

(defun at-bim:dxf-wall-corners (w origin
                                / x1 x2 y1 y2 w1 w2 rot dx dy len aa ux uy p1 p2 nx ny off)
  "把天正墙参数转成 at-bim 的中心线两点（局部坐标），返回 (P1 P2 厚)。
支持水平墙、竖向墙（x1=x2、y1≠y2）和带 50 组旋转角度的斜墙。"
  "list"
  "示例: (at-bim:dxf-wall-corners w '(0.0 0.0))"
  (setq x1 (cdr (assoc "X1" w))
        x2 (cdr (assoc "X2" w))
        y1 (cdr (assoc "Y1" w))
        y2 (cdr (assoc "Y2" w))
        w1 (cdr (assoc "W1" w))
        w2 (cdr (assoc "W2" w))
        rot (cdr (assoc "ROT" w)))
  (setq dx (- x2 x1)
        dy (- y2 y1)
        len (sqrt (+ (* dx dx) (* dy dy))))
  (setq aa (* pi (/ rot 180.0)))
  (cond
    ((< len 1e-9)
     ;; 退化墙（节点）：用 50 组旋转角给一个方向，长度按厚度
     (setq ux (cos aa) uy (sin aa) len (+ (abs w1) (abs w2))))
    ((and (= dy 0.0) (/= rot 0.0))
     ;; 天正的水平基线 + 50 组旋转角
     (setq ux (cos aa) uy (sin aa)))
    (T
     (setq ux (/ dx len) uy (/ dy len))))
  (setq p1 (at-bim:dxf-local x1 y1 origin)
        p2 (list (+ (car p1) (* len ux)) (+ (cadr p1) (* len uy))))
  ;; 左/右厚度不等时，中心线向较厚一侧偏移 (w1-w2)/2
  (setq nx (- uy) ny ux
        off (/ (- w1 w2) 2.0))
  (list (list (+ (car p1) (* off nx)) (+ (cadr p1) (* off ny)))
        (list (+ (car p2) (* off nx)) (+ (cadr p2) (* off ny)))
        (+ (abs w1) (abs w2))))

(defun at-bim:dxf-wall-map (wmap handle / hit)
  "按天正句柄查已创建墙的 (ENAME P1 P2 TH H Z)。"
  "list 或 nil"
  "示例: (at-bim:dxf-wall-map wmap \"3B\")"
  (setq hit (assoc handle wmap))
  (if hit (cdr hit)))

(defun at-bim:ai-import-dxf (path opts
                             / ana levels plan walls nodes cols ops sps origin origin0 aligns
                             auto-aligns align-mode
                             wmap winfo b lv lvlist p nwall ncol nopen nspace nfail limit only-level
                             w th hh z p1 p2 corners en opts2 id ps kind sill
                             label ww hwall hit handle area perim name)
  "AI 入口：把 DXF（天正 TCH_*）导入为 at-bim 构件，返回报告字符串；失败 FAIL。
opts 可带：
  (\"DRY\" . T)          只分析不创建
  (\"LEVELS\" . 自定义)   覆盖自动楼层表，格式 ((ID 名称 标高 层高) ...)
  (\"ORIGIN\" . (x y))    覆盖自动测量原点（mm）
  (\"WALLS\" . T/nil)    默认 T
  (\"COLUMNS\" . T/nil)  默认 T
  (\"OPENINGS\" . T/nil) 默认 T
  (\"SPACES\" . T/nil)   默认 T
  (\"LIMIT\" . n)        每类最多创建 n 个（按层过滤后计数，冒烟/分批用）
  (\"LEVEL\" . \"L3\")     只导入指定楼层（推荐按层批量导入）
  (\"ALIGN-MODE\" . \"AUTO\") 逐层对齐：AUTO/GRID(默认，结构栅格投票)/
                          NONE(旧带下限)/COLUMNS/WALLS/ALL(旧包围盒中心)
  (\"ALIGNS\" . ((\"L1\" x y) ...)) 显式源图对齐点（按楼层 ID 或按 PLAN 顺序）
导入前会 proj-init；楼层写入项目，测量原点写入项目 ORIGIN（IFC 导出写进 IfcSite）。
默认 ALIGN-MODE=AUTO：用柱心/墙轴线/门窗洞口投票求各层与参考层（柱最多）的
平移量，上下层按同一结构栅格对齐；某层吻合度不足时该轴退回旧带下限。NONE 可
完全保留旧行为（各层减本层 Y 带下限）。"
  "string"
  "示例: (at-bim:ai-import-dxf \"C:/tmp/arch.dxf\" nil)"
  (setq ana (at-bim:dxf-analyze path))
  (if (null ana)
      (strcat "FAIL: 无法读取 " path)
      (progn
        (setq plan (cdr (assoc "PLAN" ana))
              levels (at-bim:opt opts "LEVELS" (cdr (assoc "LEVELS" ana)))
              walls (cdr (assoc "WALLS" ana))
              nodes (cdr (assoc "NODES" ana))
              cols (cdr (assoc "COLUMNS" ana))
              ops (cdr (assoc "OPENINGS" ana))
              sps (cdr (assoc "SPACES" ana))
              auto-aligns (cdr (assoc "ALIGNS" ana))
              align-mode (strcase (at-bim:opt opts "ALIGN-MODE" "AUTO"))
              aligns (at-bim:opt opts "ALIGNS" nil)
              origin0 (at-bim:opt opts "ORIGIN" (cdr (assoc "ORIGIN" ana))))
        ;; AUTO/GRID：柱心+墙轴线+门窗栅格投票逐层对齐；NONE 保留旧带下限
        (if (and (null aligns) (not (equal align-mode "NONE")))
            (setq aligns
                  (cond
                    ((member align-mode '("AUTO" "GRID"))
                     (at-bim:dxf-grid-aligns plan walls cols ops origin0))
                    ((member align-mode '("COLUMNS" "WALLS" "ALL"))
                     (at-bim:dxf-aligns plan cols walls align-mode))
                    (T auto-aligns))))
        (setq origin (if (and aligns (null (assoc "ORIGIN" opts)))
                         (at-bim:dxf-first-align aligns levels plan origin0)
                         origin0))
        (if (at-bim:opt opts "DRY" nil)
            (strcat "DRY " (at-bim:ai-dxf-report path))
            (progn
              (at-bim:proj-init)
              (setq lvlist nil)
              (foreach lv levels
                (setq lvlist (cons (list (cons "ID" (car lv))
                                         (cons "NAME" (cadr lv))
                                         (cons "ELEV" (float (caddr lv)))
                                         (cons "HEIGHT" (float (cadddr lv)))
                                         (cons "ALIGN" (list 0.0 0.0)))
                                   lvlist)))
              (at-bim:proj-set "LEVELS" (reverse lvlist))
              (at-bim:proj-set "ORIGIN" origin)
              (if (null (at-bim:proj-get "NAME"))
                  (at-bim:proj-set "NAME" (vl-filename-base path)))
              (setq limit (at-bim:opt opts "LIMIT" nil)
                    only-level (at-bim:opt opts "LEVEL" nil))
              (setq wmap nil nwall 0 ncol 0 nopen 0 nspace 0 nfail 0)
              ;; 墙
              (if (at-bim:opt opts "WALLS" T)
                  (progn
                    (foreach w walls
                      (setq b (at-bim:dxf-band-idx (cdr (assoc "Y1" w)) plan))
                      (if (and b (nth b levels)
                                 (or (null only-level) (equal (car (nth b levels)) only-level))
                                 (or (null limit) (< nwall limit)))
                          (progn
                            (setq lv (nth b levels)
                                  z (caddr lv)
                                  corners (at-bim:dxf-wall-corners
                                           w (at-bim:dxf-align-of b aligns levels plan origin))
                                  p1 (car corners)
                                  p2 (cadr corners)
                                  th (caddr corners)
                                  hh (cdr (assoc "H" w)))
                            (if (or (null th) (<= th 0.0)) (setq th 200.0))
                            (if (or (null hh) (<= hh 0.0)) (setq hh (cadddr lv)))
                            ;; 比半墙厚还短的墙段，轮廓偏移会自交、region 会退化，直接跳过
                            (if (< (distance p1 p2) (max 1.0 (* 0.5 th)))
                                (setq nfail (1+ nfail))
                                (progn
                                  (setq opts2 (list (cons "LEVEL" (car lv))
                                                    (cons "TYPE" (strcat "WALL-" (itoa (fix th))))
                                                    (cons "PSET" (list (cons "Source" "TCH_WALL")
                                                                       (cons "TianzhengHandle"
                                                                             (if (cdr (assoc "HANDLE" w))
                                                                                 (cdr (assoc "HANDLE" w)) ""))))
                                                    (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30"))))
                                  (setq en (at-bim:ai-wall (list p1 p2) th hh z opts2))
                                  (if en
                                      (progn
                                        (setq nwall (1+ nwall))
                                        (setq wmap (cons (cons (cdr (assoc "HANDLE" w))
                                                               (list en p1 p2 th hh z))
                                                         wmap)))
                                      (setq nfail (1+ nfail))))))))))
              ;; 柱
              (if (at-bim:opt opts "COLUMNS" T)
                  (progn
                    (foreach c cols
                      (setq b (at-bim:dxf-band-idx (at-bim:dxf-py c) plan))
                      (if (and b (nth b levels)
                                 (or (null only-level) (equal (car (nth b levels)) only-level))
                                 (or (null limit) (< ncol limit)))
                          (progn
                            (setq lv (nth b levels)
                                  z (caddr lv)
                                  hh (cdr (assoc "H" c)))
                            (if (or (null hh) (<= hh 0.0)) (setq hh (cadddr lv)))
                            (setq p (at-bim:dxf-local (at-bim:dxf-px c)
                                                      (at-bim:dxf-py c)
                                                      (at-bim:dxf-align-of b aligns levels plan origin)))
                            (setq opts2 (list (cons "LEVEL" (car lv))
                                              (cons "PSET" (list (cons "Source" "TCH_COLUMN")))
                                              (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30"))))
                            (if (equal (cdr (assoc "SHAPE" c)) "RECT")
                                (setq en (at-bim:ai-column p "RECT"
                                                           (cdr (assoc "W" c))
                                                           (cdr (assoc "D" c))
                                                           hh z opts2))
                                (setq en (at-bim:ai-column p
                                                           (mapcar (function (lambda (pt)
                                                                               (at-bim:dxf-local (car pt) (cadr pt)
                                                                                                 (at-bim:dxf-align-of b aligns levels plan origin))))
                                                                   (cdr (assoc "PTS" c)))
                                                           (cdr (assoc "W" c))
                                                           (cdr (assoc "D" c))
                                                           hh z opts2)))
                            (if en (setq ncol (1+ ncol)) (setq nfail (1+ nfail))))))))
              ;; 洞口：只挂在本层可导入的水平墙上
              (if (at-bim:opt opts "OPENINGS" T)
                  (progn
                    (foreach o ops
                      (setq b (at-bim:dxf-band-idx (at-bim:dxf-py o) plan))
                      (if (and b (nth b levels)
                               (or (null only-level)
                                   (equal (car (nth b levels)) only-level))
                               (or (null limit) (< nopen limit)))
                          (progn
                            (setq hit (at-bim:dxf-match o walls
                                                        (car (nth b plan))
                                                        (cadr (nth b plan))))
                            (if hit
                                (progn
                                  (setq handle (cdr (assoc "HANDLE" hit))
                                        winfo (at-bim:dxf-wall-map wmap handle))
                                  (if (and winfo (nth b levels))
                                      (progn
                                        (setq lv (nth b levels)
                                              ww (cdr (assoc "W" o))
                                              hh (cdr (assoc "H" o))
                                              kind (cdr (assoc "KIND" o))
                                              hwall (nth 4 winfo))
                                        (if (or (null hh) (<= hh 0.0)) (setq hh 2100.0))
                                        (setq sill 0.0)
                                        (if (and (equal kind "WINDOW")
                                                 (<= hh (- hwall 900.0)))
                                            (setq sill 900.0))
                                        (if (<= (+ sill hh) hwall)
                                            (progn
                                              (setq p (at-bim:dxf-local
                                                       (at-bim:dxf-px o)
                                                       (at-bim:dxf-py o)
                                                       (at-bim:dxf-align-of b aligns levels plan origin)))
                                              (setq label (cdr (assoc "LABEL" o)))
                                              (setq ps (list (cons "TypeMark" label)
                                                             (cons "Width" ww)
                                                             (cons "Height" hh)))
                                              (if (or (vl-string-search "FM" (strcase label))
                                                      (at-bim:dxf-has-bytes label '(231 148 178))
                                                      (at-bim:dxf-has-bytes label '(228 185 153))
                                                      (at-bim:dxf-has-bytes label '(228 184 153)))
                                                  (setq ps (cons (cons "FireRating" "FIRE") ps)))
                                              (setq id (at-bim:ai-opening-ex
                                                        (car winfo) p ww hh sill kind
                                                        (list (cons "PSET" ps))))
                                              (if id (setq nopen (1+ nopen))
                                                  (setq nfail (1+ nfail))))
                                            (setq nfail (1+ nfail))))))))))))
              ;; 房间
              (if (at-bim:opt opts "SPACES" T)
                  (progn
                    (foreach s sps
                      (setq b (at-bim:dxf-band-idx (at-bim:dxf-py s) plan))
                      (if (and b (nth b levels)
                                 (or (null only-level) (equal (car (nth b levels)) only-level))
                                 (or (null limit) (< nspace limit)))
                          (progn
                            (setq lv (nth b levels)
                                  area (cdr (assoc "AREA" s))
                                  perim (cdr (assoc "PERIM" s))
                                  hh (cdr (assoc "H" s))
                                  name (cdr (assoc "NAME" s))
                                  p (at-bim:dxf-local (at-bim:dxf-px s)
                                                      (at-bim:dxf-py s)
                                                      (at-bim:dxf-align-of b aligns levels plan origin)))
                            (setq opts2 (list (cons "LEVEL" (car lv))
                                              (cons "PSET" (list (cons "Source" "TCH_SPACE")))))
                            (setq en (at-bim:ai-space p area perim hh (caddr lv) name opts2))
                            (if en (setq nspace (1+ nspace)) (setq nfail (1+ nfail))))))))
              (strcat "file=" path
                      " levels=" (itoa (length levels))
                      " walls=" (itoa nwall)
                      " columns=" (itoa ncol)
                      " openings=" (itoa nopen)
                      " spaces=" (itoa nspace)
                      " failed=" (itoa nfail)
                      " skipped-walls=" (itoa (length nodes))
                      " align=" align-mode))))))

;;; ---------------------------------------------------------------- 交互

(defun at-bim:dxf-report-ui (/ path)
  "交互：选择 DXF，打印分析与可导入构件统计。"
  "nil"
  "示例: (at-bim:dxf-report-ui)"
  (@:help '("选择 DXF，统计天正墙/柱/门窗洞/房间与自动楼层"))
  (setq path (getfiled "选择 DXF 文件" "" "dxf" 8))
  (if path
      (princ (strcat "\n" (at-bim:ai-dxf-report path))))
  (princ))

(defun at-bim:dxf-import-ui (/ path)
  "交互：选择 DXF，按自动楼层导入墙/柱/门窗洞/房间。"
  "nil"
  "示例: (at-bim:dxf-import-ui)"
  (@:help '("把天正 DXF 导入 at-bim：墙/柱/门窗洞/房间 + 自动楼层"))
  (setq path (getfiled "选择 DXF 文件" "" "dxf" 8))
  (if path
      (princ (strcat "\n" (at-bim:guard 'at-bim:ai-import-dxf (list path nil)))))
  (princ))

(princ)

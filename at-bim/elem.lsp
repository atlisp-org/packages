;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / elem.lsp — M1-2 柱 / M1-3 梁 / M1-4 板 / M1-7 楼梯
;; 统一管线：底面轮廓 → 竖向拉伸 → 3DSOLID → XData 索引 + LData 参数。
;; 所有构件都存 OUTLINE（实体轮廓），供导出/平面重绘/碰撞检查复用。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun at-bim:class-code (cls / c)
  "构件类型码（XData 1070）。"
  "整数"
  "示例: (at-bim:class-code \"WALL\") => 1"
  (setq c (cdr (assoc cls *at-bim:class-codes*)))
  (if c c 0))

(defun at-bim:register-element (en cls level params outline inner opts
                                / id data typ pset mat)
  "给实体写入构件身份：XData 索引 + LData 参数，返回构件 ID。"
  "构件 ID"
  "示例: (at-bim:register-element en \"COLUMN\" \"L1\" params outline nil opts)"
  (setq id (at-bim:new-id cls level))
  (at-bim:tag en id (at-bim:class-code cls))
  (setq typ (at-bim:opt opts "TYPE"
                        (strcat cls "-" (itoa (at-bim:class-code cls)))))
  (setq pset (at-bim:opt opts "PSET" nil))
  (if (at-bim:type-get typ) (setq pset (append pset (at-bim:type-get typ))))
  (setq data (list (cons "VERSION" 1)
                   (cons "ID" id)
                   (cons "CLASS" cls)
                   (cons "TYPE" typ)
                   (cons "LEVEL" level)
                   (cons "PARAMS" params)
                   (cons "OUTLINE" outline)
                   (cons "PSET" pset)))
  (if inner (setq data (cons (cons "INNER" inner) data)))
  (setq mat (at-bim:opt opts "MATERIAL" nil))
  (if mat (setq data (cons (cons "MATERIAL" mat) data)))
  (at-bim:set-data en data)
  id)

(defun at-bim:rect-pts (center w d / cx cy hw hd)
  "以 center 为中心的轴对齐矩形四角。"
  "二维点表"
  "示例: (at-bim:rect-pts '(0 0) 400.0 600.0)"
  (setq cx (car center) cy (cadr center)
        hw (/ w 2.0) hd (/ d 2.0))
  (list (list (- cx hw) (- cy hd))
        (list (+ cx hw) (- cy hd))
        (list (+ cx hw) (+ cy hd))
        (list (- cx hw) (+ cy hd))))

(defun at-bim:circle-pts (center r n / i a out)
  "圆的正 n 边形近似（n 默认 24）。"
  "二维点表"
  "示例: (at-bim:circle-pts '(0 0) 200.0 24)"
  (if (null n) (setq n 24))
  (setq i 0 out nil)
  (while (< i n)
    (setq a (/ (* 2.0 pi i) n))
    (setq out (append out (list (list (+ (car center) (* r (cos a)))
                                      (+ (cadr center) (* r (sin a)))))))
    (setq i (1+ i)))
  out)

(defun at-bim:ai-column (pt shape w d h z opts / pts en level ww dd typ)
  "AI 入口：创建柱（矩形/圆形/异形轮廓），返回 ename；失败 nil。
pt: 中心点；shape: \"RECT\" / \"CIRCLE\" / 异形轮廓点表；
w/d: 矩形宽/深或圆形直径；h: 柱高；z: 柱底标高。"
  "ename 或 nil"
  "示例: (at-bim:ai-column '(0 0) \"RECT\" 400 400 3000 0.0 nil)"
  (if (or (null pt) (null h) (<= h 0.0) (null z))
      (progn (princ "\nat-bim:ai-column: 参数不合法。") nil)
      (progn
        (setq ww (if w w 400.0)
              dd (if d d ww))
        (cond ((listp shape) (setq pts shape))
              ((= shape "CIRCLE") (setq pts (at-bim:circle-pts pt (/ ww 2.0) 24)))
              (T (setq pts (at-bim:rect-pts pt ww dd))))
        (setq en (if (equal shape "RECT")
                     (at-bim:make-box pt ww dd h z "BIM-COLUMN")
                     (at-bim:make-solid pts (float z) (float h) "BIM-COLUMN")))
        (if (null en)
            nil
            (progn
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (setq typ (at-bim:opt opts "TYPE"
                                    (strcat "COLUMN-" (itoa (fix ww))
                                            (if (= shape "CIRCLE") "R" ""))))
              (at-bim:register-element
               en "COLUMN" level
               (list (cons "PTS" pts) (cons "W" (float ww)) (cons "D" (float dd))
                     (cons "H" (float h)) (cons "Z" (float z)))
               pts nil
               (cons (cons "TYPE" typ) opts))
              (princ (strcat "\n柱已生成（" (itoa (length pts)) " 边，高 " (rtos h 2 0) "）。"))
              en)))))

(defun at-bim:ai-beam (p1 p2 b h z opts / dir nrm hb en level)
  "AI 入口：创建水平梁（沿 p1→p2，截面 b×h），返回 ename；失败 nil。
p1/p2: 两端点（中心线）；b: 梁宽；h: 梁高；z: 梁底标高。"
  "ename 或 nil"
  "示例: (at-bim:ai-beam '(0 0) '(6000 0) 300 600 2400.0 nil)"
  (setq dir (at-bim:unit-vec p1 p2))
  (if (or (null dir) (null b) (<= b 0.0) (null h) (<= h 0.0) (null z))
      (progn (princ "\nat-bim:ai-beam: 参数不合法或两端点重合。") nil)
      (progn
        (setq nrm (list (- (cadr dir)) (car dir)))
        (setq hb (/ (float b) 2.0))
        (setq en (at-bim:make-solid
                  (list (at-bim:pt-add2 p1 0.0 dir (- hb) nrm)
                        (at-bim:pt-add2 p2 0.0 dir (- hb) nrm)
                        (at-bim:pt-add2 p2 0.0 dir hb nrm)
                        (at-bim:pt-add2 p1 0.0 dir hb nrm))
                  (float z) (float h) "BIM-BEAM"))
        (if (null en)
            nil
            (progn
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (at-bim:register-element
               en "BEAM" level
               (list (cons "P1" p1) (cons "P2" p2)
                     (cons "B" (float b)) (cons "H" (float h)) (cons "Z" (float z)))
               (list (at-bim:pt-add2 p1 0.0 dir (- hb) nrm)
                     (at-bim:pt-add2 p2 0.0 dir (- hb) nrm)
                     (at-bim:pt-add2 p2 0.0 dir hb nrm)
                     (at-bim:pt-add2 p1 0.0 dir hb nrm))
               nil opts)
              (princ (strcat "\n梁已生成（" (rtos b 2 0) "×" (rtos h 2 0) "）。"))
              en)))))

(defun at-bim:ai-slab (pts th z opts / data p2 closed top en level)
  "AI 入口：创建板（闭合边界 + 厚度），返回 ename；失败 nil。
pts: 边界点表；th: 板厚；z: 板底标高（也可在 opts 用 (\"TOP\" . 标高) 指定板顶）。"
  "ename 或 nil"
  "示例: (at-bim:ai-slab '((0 0) (6000 0) (6000 4000) (0 4000)) 120 3480.0 nil)"
  (if (or (null pts) (< (length pts) 3) (null th) (<= th 0.0))
      (progn (princ "\nat-bim:ai-slab: 参数不合法。") nil)
      (progn
        (setq data (at-bim:closed-pts pts)
              p2 (car data)
              closed (cadr data))
        (if (and (null closed) (< (length p2) 3))
            (progn (princ "\nat-bim:ai-slab: 边界点不足。") nil)
            (progn
              (setq top (at-bim:opt opts "TOP" nil))
              (if top (setq z (- (float top) (float th))))
              (if (null z) (setq z 0.0))
              (setq en (at-bim:make-solid p2 (float z) (float th) "BIM-SLAB"))
              (if (null en)
                  nil
                  (progn
                    (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
                    (at-bim:register-element
                     en "SLAB" level
                     (list (cons "PTS" p2) (cons "TH" (float th))
                           (cons "H" (float th)) (cons "Z" (float z)))
                     p2 nil opts)
                    (princ (strcat "\n板已生成（厚 " (rtos th 2 0) "）。"))
                    en)))))))

(defun at-bim:ai-stair (p1 p2 width steps rise z opts
                        / dir nrm seg en e2 i hw hs base cur)
  "AI 入口：创建直跑楼梯（踏步实体逐级并集），返回 ename；失败 nil。
p1/p2: 梯段起止（沿走向）；width: 梯段宽；steps: 踏步数；
rise: 单级高（nil 时按 opts 的 \"TOTAL\" 均分，默认 150）。"
  "ename 或 nil"
  "示例: (at-bim:ai-stair '(0 0) '(3000 0) 1200 10 150.0 0.0 nil)"
  (setq dir (at-bim:unit-vec p1 p2))
  (if (or (null dir) (null width) (<= width 0.0) (null steps) (< steps 1))
      (progn (princ "\nat-bim:ai-stair: 参数不合法。") nil)
      (progn
        (setq seg (distance p1 p2))
        (setq nrm (list (- (cadr dir)) (car dir)))
        (setq hs (/ seg steps))
        (setq hw (/ (float width) 2.0))
        (if (null rise) (setq rise 150.0))
        (setq en nil
              i 0)
        (while (< i steps)
          (setq cur (at-bim:make-solid
                     (list (at-bim:pt-add2 p1 (* i hs) dir (- hw) nrm)
                           (at-bim:pt-add2 p1 (* (1+ i) hs) dir (- hw) nrm)
                           (at-bim:pt-add2 p1 (* (1+ i) hs) dir hw nrm)
                           (at-bim:pt-add2 p1 (* i hs) dir hw nrm))
                     (float z) (* (float rise) (1+ i)) "BIM-STAIR"))
          (cond
            ((null cur) (setq i steps))
            ((null en) (setq en cur))
            (T (if (null (at-bim:bool "UNION" en cur))
                   (progn (vl-catch-all-apply 'entdel (list cur))
                          (princ "\nat-bim:ai-stair: 踏步并集失败，保留已合并部分。")))))
          (setq i (1+ i)))
        (if (null en)
            nil
            (progn
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (at-bim:register-element
               en "STAIR" level
               (list (cons "P1" p1) (cons "P2" p2) (cons "WIDTH" (float width))
                     (cons "STEPS" steps) (cons "RISE" (float rise))
                     (cons "H" (* (float rise) steps)) (cons "Z" (float z)))
               (list (at-bim:pt-add2 p1 0.0 dir (- hw) nrm)
                     (at-bim:pt-add2 p2 0.0 dir (- hw) nrm)
                     (at-bim:pt-add2 p2 0.0 dir hw nrm)
                     (at-bim:pt-add2 p1 0.0 dir hw nrm))
               nil opts)
              (princ (strcat "\n楼梯已生成（" (itoa steps) " 级，总高 "
                             (rtos (* rise steps) 2 0) "）。"))
              en)))))

(defun at-bim:ai-space (pt area perim h z name opts
                        / disc w d outline en level pset)
  "AI 入口：创建房间空间（IfcSpace 用的占位轮廓），返回 ename；失败 nil。
pt: 房间中心点；area: 面积 mm²；perim: 周长 mm（area/perim 任一为 0 时按正方形近似）；
h: 空间净高 mm；z: 地面标高 mm；name: 房间名（建议 ASCII）。
opts 可带 (\"LEVEL\" . \"L1\") / (\"PSET\" . ((\"k\" . v)...))。
注：DXF 中的天正 TCH_SPACE 只有中心/面积/周长，没有房间多边形，
这里按面积+周长反算一个轴对齐矩形作为占位轮廓，用于 IFC 面积统计与空间归属。"
  "ename 或 nil"
  "示例: (at-bim:ai-space '(3000 2000) 12000000.0 14000.0 3000.0 0.0 \"ROOM-01\" nil)"
  (if (or (null pt) (null h) (<= h 0.0) (null z))
      (progn (princ "\nat-bim:ai-space: 参数不合法（需要 pt/h/z）。") nil)
      (progn
        (if (null area) (setq area 0.0))
        (if (null perim) (setq perim 0.0))
        (setq disc (- (* perim perim) (* 16.0 area)))
        (if (and (> area 0.0) (> perim 0.0) (>= disc 0.0))
            (setq w (/ (+ perim (sqrt disc)) 4.0)
                  d (/ (- perim (sqrt disc)) 4.0))
            (progn
              (setq w (if (> area 0.0) (sqrt area) 1000.0))
              (setq d w)))
        (if (or (null w) (<= w 0.0)) (setq w 1000.0))
        (if (or (null d) (<= d 0.0)) (setq d w))
        (setq outline (at-bim:rect-pts pt w d))
        (setq en (at-bim:make-pline outline (float z)))
        (if (null en)
            nil
            (progn
              (at-bim:ensure-layer "BIM-SPACE" 8)
              (entmod (append (entget en) (list (cons 8 "BIM-SPACE"))))
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (setq pset (at-bim:opt opts "PSET" nil))
              (at-bim:register-element
               en "SPACE" level
               (list (cons "PT" pt) (cons "W" (float w)) (cons "D" (float d))
                     (cons "AREA" (float area)) (cons "PERIM" (float perim))
                     (cons "H" (float h)) (cons "Z" (float z))
                     (cons "NAME" (if name name "")))
               outline nil
               (list (cons "TYPE" "SPACE") (cons "PSET" pset)
                     (cons "MATERIAL" (at-bim:opt opts "MATERIAL" nil))))
              (princ (strcat "\n空间 " (if name name "") " 已生成"
                             (if area (strcat "（面积 " (rtos (/ area 1000000.0) 2 2)
                                              " m²）") "") "。"))
              en)))))

(defun at-bim:ai-space-pts (pts h z name opts
                            / en level pset area perim cx cy w d i p xmin ymin xmax ymax)
  "AI 入口：按给定闭合边界创建 SPACE（IfcSpace），返回 ename；失败 nil。
与 ai-space 的区别：使用真实房间多边形，而不是面积/周长反算矩形。"
  "ename 或 nil"
  "示例: (at-bim:ai-space-pts '((0 0) (6000 0) (6000 4000) (0 4000)) 2900.0 0.0 \"ROOM1\" nil)"
  (if (or (null pts) (< (length pts) 3) (null h) (<= h 0.0) (null z))
      (progn (princ "\nat-bim:ai-space-pts: 参数不合法。") nil)
      (progn
        (setq en (at-bim:make-pline pts (float z)))
        (if (null en)
            nil
            (progn
              (at-bim:ensure-layer "BIM-SPACE" 8)
              (entmod (append (entget en) (list (cons 8 "BIM-SPACE"))))
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (setq pset (at-bim:opt opts "PSET" nil))
              (setq area (abs (at-bim:poly-area pts)))
              (setq perim (at-bim:path-len (append pts (list (car pts)))))
              (setq i 0)
              (foreach p pts
                (if (= i 0)
                    (setq xmin (car p) xmax (car p) ymin (cadr p) ymax (cadr p))
                    (setq xmin (min xmin (car p)) xmax (max xmax (car p))
                          ymin (min ymin (cadr p)) ymax (max ymax (cadr p))))
                (setq i (1+ i)))
              (setq cx (/ (+ xmin xmax) 2.0)
                    cy (/ (+ ymin ymax) 2.0)
                    w (- xmax xmin)
                    d (- ymax ymin))
              (at-bim:register-element
               en "SPACE" level
               (list (cons "PT" (list cx cy)) (cons "W" (float w)) (cons "D" (float d))
                     (cons "AREA" (float area)) (cons "PERIM" (float perim))
                     (cons "H" (float h)) (cons "Z" (float z))
                     (cons "NAME" (if name name "")))
               pts nil
               (list (cons "TYPE" "SPACE") (cons "PSET" pset)
                     (cons "MATERIAL" (at-bim:opt opts "MATERIAL" nil))))
              (princ (strcat "\n空间 " (if name name "") " 已生成（"
                             (rtos (/ area 1000000.0) 2 2) " m²）。"))
              en)))))

(defun at-bim:level-elems (level / e d out)
  "返回某楼层的全部构件 ename；level 为 nil 时返回全部。"
  "ename 列表"
  "示例: (at-bim:level-elems \"L1\")"
  (setq out nil)
  (foreach e (at-bim:elems nil)
    (setq d (at-bim:get-data e))
    (if (or (null level) (equal (cdr (assoc "LEVEL" d)) level))
        (setq out (cons e out))))
  (reverse out))

(defun at-bim:level-bbox (level / first xmin ymin xmax ymax e d cls pts p)
  "某楼层墙/柱/房间的平面包围盒 (xmin ymin xmax ymax)；不含已有楼板/地面。"
  "list 或 nil"
  "示例: (at-bim:level-bbox \"L1\")"
  (setq first T)
  (foreach e (at-bim:level-elems level)
    (setq d (at-bim:get-data e)
          cls (cdr (assoc "CLASS" d))
          pts (cdr (assoc "OUTLINE" d)))
    (if (and pts (not (member cls '("FLOOR" "SLAB"))))
        (foreach p pts
          (if first
              (setq xmin (car p) xmax (car p) ymin (cadr p) ymax (cadr p) first nil)
              (setq xmin (min xmin (car p)) xmax (max xmax (car p))
                    ymin (min ymin (cadr p)) ymax (max ymax (cadr p)))))))
  (if first nil (list xmin ymin xmax ymax)))

(defun at-bim:floor-z (level th opts / top bottom)
  "楼地面底/顶标高：返回 (z top)；opts 可给 TOP/BOTTOM。"
  "list"
  "示例: (at-bim:floor-z \"L1\" 100.0 nil)"
  (setq top (at-bim:opt opts "TOP" (at-bim:level-elev level)))
  (if (null top) (setq top 0.0))
  (setq bottom (at-bim:opt opts "BOTTOM" nil))
  (if bottom
      (list (float bottom) (+ (float bottom) (float th)))
      (list (- (float top) (float th)) (float top))))

(defun at-bim:ai-floor-pts (pts level th opts
                            / en z top ps m)
  "AI 入口：按给定闭合边界生成楼地面（FLOOR），返回 ename；失败 nil。
pts: 边界点表（mm）；level: 楼层；th: 厚度（默认 100）；opts 可带 TOP/BOTTOM/PSET。"
  "ename 或 nil"
  "示例: (at-bim:ai-floor-pts '((0 0) (10000 0) (10000 8000) (0 8000)) \"L1\" 100.0 nil)"
  (setq level (if level level (at-bim:default-level)))
  (if (or (null pts) (< (length pts) 3))
      (progn (princ "\nat-bim:ai-floor-pts: 边界点不足。") nil)
      (progn
        (if (or (null th) (<= th 0.0)) (setq th 100.0))
        (setq z (car (at-bim:floor-z level th opts))
              top (cadr (at-bim:floor-z level th opts)))
        (setq en (at-bim:make-solid pts z th "BIM-FLOOR"))
        (if (null en)
            nil
            (progn
              (setq ps (list (cons "Category" "楼地面")
                             (cons "FloorTop" top)
                             (cons "Thickness" (float th))))
              (setq ps (append ps (at-bim:opt opts "PSET" nil)))
              (at-bim:register-element
               en "FLOOR" level
               (list (cons "PTS" pts) (cons "TH" (float th))
                     (cons "H" (float th)) (cons "Z" z)
                     (cons "TOP" top))
               pts nil
               (list (cons "TYPE" "FLOOR") (cons "PSET" ps)
                     (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30"))))
              (princ (strcat "\n楼地面已生成（" level "，厚 "
                             (rtos th 2 0) "，顶标高 " (rtos top 2 0) "）。"))
              en)))))

(defun at-bim:ai-floor (level th opts / bb pts x0 y0 x1 y1 m)
  "AI 入口：按本层墙/柱/房间的包围盒自动生成一块楼地面，返回 ename；失败 nil。
level: 楼层；th: 厚度（默认 100）；opts 可带 TOP/BOTTOM/MARGIN/PSET。"
  "ename 或 nil"
  "示例: (at-bim:ai-floor \"L1\" 100.0 nil)"
  (setq level (if level level (at-bim:default-level)))
  (setq bb (at-bim:level-bbox level))
  (if (null bb)
      (progn (princ (strcat "\nat-bim:ai-floor: 楼层 " level " 没有可用轮廓。")) nil)
      (progn
        (setq m (at-bim:opt opts "MARGIN" 0.0))
        (setq x0 (- (car bb) m) y0 (- (cadr bb) m)
              x1 (+ (caddr bb) m) y1 (+ (cadddr bb) m))
        (setq pts (list (list x0 y0) (list x1 y0) (list x1 y1) (list x0 y1)))
        (at-bim:ai-floor-pts pts level th opts))))

(defun at-bim:ai-floor-rooms (level th opts
                              / e d p pts z top made ps name area en)
  "AI 入口：按本层每个 SPACE 的房间轮廓生成楼地面，返回生成数量。
没有房间时退回 at-bim:ai-floor 生成一块整层地面。"
  "整数"
  "示例: (at-bim:ai-floor-rooms \"L1\" 80.0 nil)"
  (setq level (if level level (at-bim:default-level)))
  (if (or (null th) (<= th 0.0)) (setq th 80.0))
  (setq made 0)
  (foreach e (at-bim:elems 11)
    (setq d (at-bim:get-data e))
    (if (equal (cdr (assoc "LEVEL" d)) level)
        (progn
          (setq p (cdr (assoc "PARAMS" d))
                pts (cdr (assoc "OUTLINE" d))
                name (cdr (assoc "NAME" p))
                area (cdr (assoc "AREA" p)))
          (if pts
              (progn
                (setq z (car (at-bim:floor-z level th opts))
                      top (cadr (at-bim:floor-z level th opts)))
                (setq ps (list (cons "Category" "楼地面")
                               (cons "Thickness" (float th))
                               (cons "FloorTop" top)))
                (if (and name (/= name "")) (setq ps (cons (cons "RoomName" name) ps)))
                (if (and area (> area 0.0))
                    (setq ps (cons (cons "RoomArea" (/ area 1000000.0)) ps)))
                (setq en (at-bim:make-solid pts z th "BIM-FLOOR"))
                (if en
                    (progn
                      (at-bim:register-element
                       en "FLOOR" level
                       (list (cons "PTS" pts) (cons "TH" (float th))
                             (cons "H" (float th)) (cons "Z" z) (cons "TOP" top))
                       pts nil
                       (list (cons "TYPE" "FLOOR") (cons "PSET" ps)
                     (cons "MATERIAL" (at-bim:opt opts "MATERIAL" "C30"))))
                      (setq made (1+ made)))))))))
  (if (= made 0)
      (progn
        (setq en (at-bim:ai-floor level th opts))
        (if en 1 0))
      made))

(princ)

;;; ---------------------------------------------------------------- 交互入口

(@:add-menu "BIM" "画柱" "(at-bim:column-ui)")
(@:add-menu "BIM" "画梁" "(at-bim:beam-ui)")
(@:add-menu "BIM" "画板" "(at-bim:slab-ui)")
(@:add-menu "BIM" "画楼梯" "(at-bim:stair-ui)")
(@:add-menu "BIM" "楼地面(自动)" "(at-bim:floor-ui)")
(@:add-menu "BIM" "按房间楼地面" "(at-bim:floor-rooms-ui)")

(defun at-bim:level-z (/ z)
  "当前默认楼层的标高（没有则 0）。"
  "实数"
  "示例: (at-bim:level-z)"
  (setq z (at-bim:level-elev (at-bim:default-level)))
  (if z z 0.0))

(defun at-bim:column-ui (/ p w d h z)
  "插入矩形柱（交互）。"
  "nil"
  "示例: (at-bim:column-ui)"
  (@:help '("插入矩形柱"))
  (setq p (getpoint "\n柱中心点:"))
  (if p
      (progn
        (setq p (trans p 1 0))
        (setq w (getdist "\n柱宽<400>:"))
        (if (null w) (setq w 400.0))
        (setq d (getdist (strcat "\n柱深<" (rtos w 2 0) ">:")))
        (if (null d) (setq d w))
        (setq h (getdist "\n柱高<3000>:"))
        (if (null h) (setq h 3000.0))
        (at-bim:ai-column p "RECT" w d h (at-bim:level-z) nil)))
  (princ))

(defun at-bim:beam-ui (/ p1 p2 b h z)
  "插入水平梁（交互）。"
  "nil"
  "示例: (at-bim:beam-ui)"
  (@:help '("插入水平梁"))
  (setq p1 (getpoint "\n梁起点:"))
  (if p1
      (progn
        (setq p2 (getpoint (trans p1 1 0) "\n梁终点:"))
        (if p2
            (progn
              (setq p1 (trans p1 1 0)
                    p2 (trans p2 1 0))
              (setq b (getdist "\n梁宽<300>:"))
              (if (null b) (setq b 300.0))
              (setq h (getdist "\n梁高<600>:"))
              (if (null h) (setq h 600.0))
              (setq z (getdist "\n梁底标高<2400>:"))
              (if (null z) (setq z (+ (at-bim:level-z) 2400.0)))
              (at-bim:ai-beam p1 p2 b h z nil)))))
  (princ))

(defun at-bim:slab-ui (/ pts p th)
  "插入板（交互，闭合边界）。"
  "nil"
  "示例: (at-bim:slab-ui)"
  (@:help '("插入板：拾取闭合边界，按板厚与当前层顶生成"))
  (setq p (getpoint "\n板边界起点:"))
  (if p
      (progn
        (setq pts (list (at-bim:pt-2d (trans p 1 0))))
        (while (setq p (getpoint "\n下一点(回车结束):"))
          (setq pts (append pts (list (at-bim:pt-2d (trans p 1 0))))))
        (if (< (length pts) 3)
            (princ "\n至少需要三个点。")
            (progn
              (setq th (getdist "\n板厚<120>:"))
              (if (null th) (setq th 120.0))
              (at-bim:ai-slab pts th nil
                              (list (cons "TOP" (at-bim:level-z))))))))
  (princ))

(defun at-bim:stair-ui (/ p1 p2 w steps rise z)
  "插入直跑楼梯（交互）。"
  "nil"
  "示例: (at-bim:stair-ui)"
  (@:help '("插入直跑楼梯"))
  (setq p1 (getpoint "\n梯段起点:"))
  (if p1
      (progn
        (setq p2 (getpoint (trans p1 1 0) "\n梯段终点:"))
        (if p2
            (progn
              (setq p1 (trans p1 1 0)
                    p2 (trans p2 1 0))
              (setq w (getdist "\n梯段宽<1200>:"))
              (if (null w) (setq w 1200.0))
              (setq steps (getint "\n踏步数<10>:"))
              (if (null steps) (setq steps 10))
              (setq rise (getdist "\n单级高<150>:"))
              (if (null rise) (setq rise 150.0))
              (setq z (at-bim:level-z))
              (at-bim:ai-stair p1 p2 w steps rise z nil)))))
  (princ))


(defun at-bim:floor-ui (/ level th)
  "交互：选择楼层，按墙/柱/房间包围盒生成整层楼地面。"
  "nil"
  "示例: (at-bim:floor-ui)"
  (@:help '("按本层墙/柱/房间包围盒生成楼地面"))
  (at-bim:proj-init)
  (princ (strcat "\n楼层：" (at-bim:ai-level-list)))
  (setq level (getstring "\n楼层 ID <L1>:"))
  (if (= level "") (setq level (at-bim:default-level)))
  (setq th (getdist "\n楼地面厚度<100>:"))
  (if (null th) (setq th 100.0))
  (at-bim:guard 'at-bim:ai-floor (list level th nil))
  (princ))

(defun at-bim:floor-rooms-ui (/ level th)
  "交互：选择楼层，按每个房间轮廓生成楼地面。"
  "nil"
  "示例: (at-bim:floor-rooms-ui)"
  (@:help '("按本层每个房间轮廓生成楼地面"))
  (at-bim:proj-init)
  (princ (strcat "\n楼层：" (at-bim:ai-level-list)))
  (setq level (getstring "\n楼层 ID <L1>:"))
  (if (= level "") (setq level (at-bim:default-level)))
  (setq th (getdist "\n楼地面厚度<80>:"))
  (if (null th) (setq th 80.0))
  (at-bim:guard 'at-bim:ai-floor-rooms (list level th nil))
  (princ))

(princ)

;;; ---------------------------------------------------------------- M4-5b 传感器（数字孪生锚点）

(@:add-menu "BIM" "放置传感器" "(at-bim:sensor-ui)")

(defun at-bim:sensor-unit (kind)
  "传感器类型的常用单位（写进 PSet 的 Unit）。"
  "字符串"
  "示例: (at-bim:sensor-unit \"TEMP\") => \"℃\""
  (cond ((equal kind "TEMP") "℃")
        ((equal kind "HUMIDITY") "%RH")
        ((equal kind "CO2") "ppm")
        ((equal kind "PM25") "μg/m3")
        ((equal kind "SMOKE") "—")
        ((equal kind "MOTION") "—")
        ((equal kind "WATER") "—")
        (T "—")))

(defun at-bim:ai-sensor (pt kind opts / z size pts en level)
  "AI 入口：在 pt 放一个传感器（小方块），返回 ename；失败 nil。
kind: TEMP/HUMIDITY/CO2/PM25/SMOKE/MOTION/WATER…
opts: (\"LEVEL\" . \"L1\") (\"Z\" . 标高) (\"SIZE\" . 200.0)
传感器写 PSet：SensorType/Unit/AssetID，导出为 IfcSensor，并作为数字孪生映射锚点。"
  "ename 或 nil"
  "示例: (at-bim:ai-sensor '(3000 2000 2800) \"TEMP\" '(("LEVEL" . "L1")))"
  (if (or (null pt) (null kind))
      (progn (princ "\nat-bim:ai-sensor: 需要 pt 和 kind。") nil)
      (progn
        (setq z (at-bim:opt opts "Z" (caddr pt)))
        (if (null z) (setq z 0.0))
        (setq size (at-bim:opt opts "SIZE" 200.0))
        (setq pts (at-bim:rect-pts (list (car pt) (cadr pt)) size size))
        (setq en (at-bim:make-solid pts (float z) 150.0 "BIM-SENSOR"))
        (if (null en)
            nil
            (progn
              (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
              (at-bim:register-element
               en "SENSOR" level
               (list (cons "PTS" pts) (cons "Z" (float z)) (cons "H" 150.0)
                     (cons "KIND" kind))
               pts nil
               (cons (cons "PSET" (append (list (cons "SensorType" kind)
                                                (cons "Unit" (at-bim:sensor-unit kind)))
                                          (at-bim:opt opts "PSET" nil)))
                     (vl-remove-if (function (lambda (p) (equal (car p) "PSET"))) opts)))
              (princ (strcat "\n传感器已放置：" kind "。"))
              en)))))

(defun at-bim:sensor-ui (/ p kind z)
  "交互：放置传感器。"
  "nil"
  "示例: (at-bim:sensor-ui)"
  (@:help '("放置传感器：选点，输入类型 TEMP/HUMIDITY/CO2/PM25/SMOKE/MOTION"))
  (setq p (getpoint "\n传感器位置:"))
  (if p
      (progn
        (setq p (trans p 1 0))
        (setq kind (getstring "\n类型<[TEMP/HUMIDITY/CO2/PM25/SMOKE/MOTION]TEMP>:"))
        (if (= kind "") (setq kind "TEMP"))
        (at-bim:ai-sensor p kind nil)))
  (princ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / space-views.lsp — MUCAD-P2-2 简单空间 -> 平面/立面/剖面
;; 输入一个 SPACE（真实房间多边形 + Z/H），用参数投影生成：
;;   · 平面：归一化后的闭合房间轮廓（BIM-PLAN）
;;   · 立面：S/N/E/W 四向，按多边形外法线取背向观察者的墙面投影（BIM-ELEV）
;;   · 剖面：按剖切线与房间多边形求交区间，拉伸 Z..Z+H（BIM-SECT）
;; 纯参数投影，不依赖 ACIS 消隐；用于三维协同导入后的快速平立剖核对。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "空间平立剖" "(at-bim:space-views-ui)")

(defun at-bim:space-geom (ent / d cls out params pts h z xmin ymin xmax ymax p)
  "读取 SPACE 构件并返回 (CCW 点表 Z H xmin ymin xmax ymax)；非法返回 nil。"
  "list 或 nil"
  "示例: (at-bim:space-geom (car (at-bim:elems 11)))"
  (setq d (vl-catch-all-apply 'at-bim:get-data (list ent)))
  (if (or (vl-catch-all-error-p d) (null d))
      nil
      (progn
        (setq cls (cdr (assoc "CLASS" d))
              out (cdr (assoc "OUTLINE" d))
              params (cdr (assoc "PARAMS" d))
              h (cdr (assoc "H" params))
              z (cdr (assoc "Z" params)))
        (if (and (equal cls "SPACE") (listp out) (>= (length out) 3)
                 (numberp h) (> h 0.0) (numberp z))
            (progn
              (setq pts nil)
              (foreach p out
                (if (and (listp p) (numberp (car p)) (numberp (cadr p)))
                    (setq pts (cons (at-bim:pt-2d p) pts))))
              (setq pts (reverse pts))
              (if (< (at-bim:poly-signed-area pts) 0.0)
                  (setq pts (reverse pts)))
              (setq xmin nil ymin nil xmax nil ymax nil)
              (foreach p pts
                (if (null xmin)
                    (setq xmin (car p) xmax (car p)
                          ymin (cadr p) ymax (cadr p))
                    (setq xmin (min xmin (car p)) xmax (max xmax (car p))
                          ymin (min ymin (cadr p)) ymax (max ymax (cadr p)))))
              (list pts (float z) (float h) xmin ymin xmax ymax))))))

(defun at-bim:space-plan (ent origin / g pts xmin ymin ox oy out p pl)
  "在 origin 处画空间的归一化平面轮廓（BIM-PLAN），返回图元数（0/1）。"
  "整数"
  "示例: (at-bim:space-plan (car (at-bim:elems 11)) '(0 0))"
  (setq g (at-bim:space-geom ent))
  (if (null g)
      0
      (progn
        (setq pts (car g)
              xmin (nth 4 g)
              ymin (nth 5 g)
              ox (if origin (car origin) 0.0)
              oy (if origin (cadr origin) 0.0)
              out nil)
        (foreach p pts
          (setq out (cons (list (+ ox (- (car p) xmin))
                                (+ oy (- (cadr p) ymin)))
                          out)))
        (at-bim:ensure-layer "BIM-PLAN" 7)
        (setq pl (at-bim:make-pline (reverse out) 0.0))
        (if pl
            (progn
              (entmod (append (entget pl) (list (cons 8 "BIM-PLAN") (cons 62 7))))
              1)
            0))))

(defun at-bim:space-elev (ent dir origin / g pts z h xmin ymax ax sign viewx viewy
                          umin n i p q dx dy len nx ny dot u0 u1 ua ub ox oy r cnt)
  "生成空间某方向示意立面：投影背向观察者的墙段为矩形（BIM-ELEV），返回矩形数。
dir: \"S\"/\"N\"/\"E\"/\"W\"；origin: 图面基点（二维点）。"
  "整数"
  "示例: (at-bim:space-elev (car (at-bim:elems 11)) \"S\" '(0 0))"
  (setq g (at-bim:space-geom ent))
  (if (null g)
      0
      (progn
        (setq pts (car g)
              z (nth 1 g)
              h (nth 2 g)
              xmin (nth 3 g)
              ymax (nth 6 g))
        (setq ax (car (at-bim:elev-axis dir))
              sign (cadr (at-bim:elev-axis dir)))
        (cond ((equal dir "S") (setq viewx 0.0 viewy 1.0))
              ((equal dir "N") (setq viewx 0.0 viewy -1.0))
              ((equal dir "W") (setq viewx 1.0 viewy 0.0))
              ((equal dir "E") (setq viewx -1.0 viewy 0.0))
              (T (setq viewx 0.0 viewy 1.0)))
        (setq ox (if origin (car origin) 0.0)
              oy (if origin (cadr origin) 0.0)
              umin nil)
        (foreach p pts
          (setq u0 (at-bim:u-of p ax sign))
          (if (or (null umin) (< u0 umin)) (setq umin u0)))
        (at-bim:ensure-layer "BIM-ELEV" 7)
        (setq n (length pts)
              i 0
              cnt 0)
        (while (< i n)
          (setq p (nth i pts)
                q (nth (rem (1+ i) n) pts)
                dx (- (car q) (car p))
                dy (- (cadr q) (cadr p))
                len (sqrt (+ (* dx dx) (* dy dy))))
          (if (> len 1e-6)
              (progn
                ;; CCW 多边形外法线 = (dy, -dx)/len
                (setq nx (/ dy len)
                      ny (/ (- dx) len)
                      dot (+ (* nx viewx) (* ny viewy)))
                (if (> dot 0.05)
                    (progn
                      (setq u0 (at-bim:u-of p ax sign)
                            u1 (at-bim:u-of q ax sign))
                      (setq ua (min u0 u1)
                            ub (max u0 u1))
                      (if (> (- ub ua) 1e-6)
                          (progn
                            (setq r (at-bim:draw-rect
                                     (+ ox (- ua umin))
                                     (+ ox (- ub umin))
                                     (+ oy z)
                                     (+ oy z h)
                                     "BIM-ELEV" 7))
                            (if r (setq cnt (1+ cnt)))))))))
          (setq i (1+ i)))
        cnt)))

(defun at-bim:space-section (ent axis pos origin / g pts z h xs u0 u1 ox oy r)
  "生成空间示意剖面：求多边形与 axis=pos 的交点区间（BIM-SECT），返回矩形数。"
  "整数"
  "示例: (at-bim:space-section (car (at-bim:elems 11)) \"Y\" 2000.0 '(0 0))"
  (setq g (at-bim:space-geom ent))
  (if (null g)
      0
      (progn
        (setq pts (car g)
              z (nth 1 g)
              h (nth 2 g)
              ox (if origin (car origin) 0.0)
              oy (if origin (cadr origin) 0.0))
        (setq xs (at-bim:poly-cross pts axis pos))
        (if (null xs)
            0
            (progn
              (setq u0 (apply 'min xs)
                    u1 (apply 'max xs))
              (if (<= (- u1 u0) 1e-6)
                  0
                  (progn
                    (at-bim:ensure-layer "BIM-SECT" 2)
                    (setq r (at-bim:draw-rect ox (+ ox (- u1 u0))
                                               (+ oy z) (+ oy z h)
                                               "BIM-SECT" 2))
                    (if r 1 0))))))))

(defun at-bim:ai-space-views (space origin opts
                              / g pts z h xmin ymin xmax ymax w d maxh gap ox oy
                                dirs vdirs axis pos basey secty curx cw dname
                                celev csect total v)
  "AI 入口：由简单空间（SPACE）生成平面+立面+剖面示意，返回生成图元总数；失败 nil。
space: SPACE 构件 ename（nil 时取图中第一个 SPACE）；
origin: 图面基点（二维点，nil → (0,0)）；
opts 可带 (\"DIRS\" . (\"S\" \"N\" \"E\" \"W\"))、(\"SECTION-AXIS\" . \"Y\")、
(\"SECTION-POS\" . 实数)（世界坐标，缺省取空间中心）、(\"GAP\" . 间距)。
布局：平面在 origin 上方，立面行在其下方，剖面行再下一行；各视图坐标归一到原点。"
  "整数或 nil"
  "(at-bim:ai-space-views (car (at-bim:elems 11)) '(0 0) nil)"
  (if (null space)
      (setq space (car (at-bim:elems 11))))
  (if (or (null space) (/= (type space) 'ENAME) (null (entget space)))
      (progn (princ "\nat-bim:ai-space-views: 未找到有效 SPACE 构件。") nil)
      (progn
        (setq g (at-bim:space-geom space))
        (if (null g)
            (progn (princ "\nat-bim:ai-space-views: 图元不是有效 SPACE（需 OUTLINE/H/Z）。") nil)
            (progn
              (setq pts (car g)
                    z (nth 1 g)
                    h (nth 2 g)
                    xmin (nth 3 g)
                    ymin (nth 4 g)
                    xmax (nth 5 g)
                    ymax (nth 6 g)
                    w (- xmax xmin)
                    d (- ymax ymin)
                    maxh (max w d h)
                    gap (at-bim:opt opts "GAP" (max 1000.0 (* 0.15 maxh)))
                    ox (if origin (car origin) 0.0)
                    oy (if origin (cadr origin) 0.0)
                    total 0
                    celev 0
                    csect 0)
              ;; 平面
              (setq v (at-bim:space-plan space (list ox oy)))
              (setq total (+ total v))
              ;; 立面行
              (setq dirs (at-bim:opt opts "DIRS" (list "S" "N" "E" "W"))
                    vdirs nil)
              (foreach dname dirs
                (if (stringp dname)
                    (progn
                      (setq dname (strcase dname))
                      (if (or (equal dname "S") (equal dname "N")
                              (equal dname "E") (equal dname "W"))
                          (setq vdirs (cons dname vdirs))))))
              (setq vdirs (reverse vdirs))
              (setq basey (- oy h gap)
                    curx ox)
              (foreach dname vdirs
                (setq cw (if (or (equal dname "S") (equal dname "N")) w d))
                (setq celev (at-bim:space-elev space dname (list curx basey)))
                (setq total (+ total celev))
                (setq curx (+ curx cw gap)))
              ;; 剖面行
              (setq axis (at-bim:opt opts "SECTION-AXIS" "Y"))
              (if (stringp axis) (setq axis (strcase axis)))
              (if (not (or (equal axis "X") (equal axis "Y")))
                  (setq axis "Y"))
              (setq pos (at-bim:opt opts "SECTION-POS" nil))
              (if (null pos)
                  (if (equal axis "Y")
                      (setq pos (/ (+ ymin ymax) 2.0))
                      (setq pos (/ (+ xmin xmax) 2.0))))
              (setq secty (- basey h gap))
              (setq csect (at-bim:space-section space axis pos (list ox secty)))
              (setq total (+ total csect))
              (princ (strcat "\n空间平立剖：平面 " (itoa v)
                             "，立面 " (itoa celev)
                             "，剖面 " (itoa csect)
                             "（共 " (itoa total) " 个图元）。"))
              total)))))

(defun at-bim:space-views-ui (/ space ax pos p o opts)
  "交互：选择 BIM 空间 → 输入剖面轴/位置/图面基点 → 生成平面、四向立面与剖面。"
  "nil"
  "示例: (at-bim:space-views-ui)"
  (@:help '("空间平立剖：选择 BIM 空间（SPACE），生成平面/四向立面/剖面"))
  (setq space (car (entsel "\n选择 BIM 空间轮廓:")))
  (if (null space)
      (princ "\n未选择空间。")
      (progn
        (setq ax (getstring "\n剖面轴 [X 或 Y]<Y>:"))
        (if (or (= ax "") (null ax)) (setq ax "Y"))
        (setq pos (getdist "\n剖面位置（回车=中心）:"))
        (setq p (getpoint "\n图面基点<0,0>:"))
        (setq o (if p (list (car p) (cadr p)) (list 0.0 0.0)))
        (setq opts (list (cons "SECTION-AXIS" ax)))
        (if pos (setq opts (cons (cons "SECTION-POS" pos) opts)))
        (at-bim:ai-space-views space o opts)))
  (princ))

(princ)

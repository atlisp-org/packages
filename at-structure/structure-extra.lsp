;; ============================================================
;; at-structure/structure-extra.lsp — 结构辅助绘图（参数化简化版）
;; 通信天线塔、梁端加腋、肘板、牙口、边板、布孔。
;; 说明：均为简化版，几何轮廓正确、参数齐全，未做 CAD 实测。
;; AI 入口：@structure:ai-<动作>；交互入口：@structure:<动作>。
;; ============================================================

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-text) (require 'entity:*))
(if (null entity:make-circle) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

;; ==================== 菜单注册 ====================

(@:add-menus
 '(("结构2"
    ("通信天线" "(@structure:antenna)")
    ("大板加腋" "(@structure:haunch)")
    ("肘板" "(@structure:gusset)")
    ("牙口" "(@structure:notch)")
    ("边板" "(@structure:edge-plate)")
    ("布孔" "(@structure:hole-array)"))))

;; ==================== 内部工具 ====================

(defun @structure:extra-layer (/ lay)
  "内部：辅助绘图图层 STRUCT-EXTRA（无则创建），返回图层名。"
  "图层名"
  "(@structure:extra-layer)"
  (if (null layer:make) (require 'layer:*))
  (setq lay "STRUCT-EXTRA")
  (if (null (tblsearch "layer" lay)) (layer:make lay 7 nil nil))
  lay)

(defun @structure:extra-line (p1 p2 / e)
  "内部：画直线并放到辅助图层，返回图元名。"
  "ename 或 nil"
  "(@structure:extra-line '(0 0) '(100 0))"
  (setq e (entity:make-line (list (car p1) (cadr p1) 0.0)
                            (list (car p2) (cadr p2) 0.0)))
  (if e (entity:putdxf e 8 (@structure:extra-layer)))
  e)

(defun @structure:extra-pline (pts closed / e)
  "内部：画多段线并放到辅助图层（颜色随层），返回图元名。"
  "ename 或 nil"
  "(@structure:extra-pline '((0 0) (10 0) (0 10)) 1)"
  (setq e (entity:make-lwpolyline pts nil 0 closed 0))
  (if e
      (progn
        (entity:putdxf e 8 (@structure:extra-layer))
        (entity:putdxf e 62 256)))
  e)

(defun @structure:extra-circle (pt r / e)
  "内部：画圆并放到辅助图层，返回图元名。"
  "ename 或 nil"
  "(@structure:extra-circle '(0 0) 10)"
  (setq e (entity:make-circle (list (car pt) (cadr pt) 0.0) r))
  (if e (entity:putdxf e 8 (@structure:extra-layer)))
  e)

;; ==================== 通信天线 ====================

(defun @structure:ai-antenna (pt h base-w / x y bw tw n i seg hw ents)
  "简化版：格构式天线塔立面（两条斜边 + 水平横杆），返回图元表，失败 nil。
  pt: 塔底中心点；h: 塔高（>0）；base-w: 塔底宽（>0）；
  分段数按 h/(1.5*base-w) 取整（3~20 段），塔顶宽取 0.35*base-w。
  示例: (@structure:ai-antenna '(0 0) 30000 3000)"
  "ename 列表或 nil"
  "(@structure:ai-antenna '(0 0) 30000 3000)"
  (cond
    ((null pt) (princ "at-structure: 通信天线 - 缺少塔底中心") nil)
    ((or (not (numberp h)) (<= h 0.0))
     (princ "at-structure: 通信天线 - 塔高需大于 0") nil)
    ((or (not (numberp base-w)) (<= base-w 0.0))
     (princ "at-structure: 通信天线 - 塔底宽需大于 0") nil)
    (t
     (setq x (car pt) y (cadr pt)
           bw (/ base-w 2.0)
           tw (* bw 0.35)
           n (max 3 (fix (/ h (* base-w 1.5))))
           n (if (> n 20) 20 n)
           ents nil i 0)
     ;; 两条斜边
     (setq ents (list (@structure:extra-line (list (- x bw) y)
                                             (list (- x tw) (+ y h)))
                      (@structure:extra-line (list (+ x bw) y)
                                             (list (+ x tw) (+ y h)))))
     ;; 水平横杆（含底边）
     (while (<= i n)
       (setq seg (/ (float i) (float n))
             hw (+ bw (* (- tw bw) seg)))
       (setq ents (cons (@structure:extra-line
                         (list (- x hw) (+ y (* h seg)))
                         (list (+ x hw) (+ y (* h seg)))) ents))
       (setq i (1+ i)))
     (vl-remove nil ents))))

;; ==================== 大板加腋 / 肘板 / 牙口 ====================

(defun @structure:ai-haunch (pt1 pt2 depth / dx dy d ux uy nx ny len tri)
  "简化版：梁端三角形加腋线（pt1 端沿梁方向起坡），返回图元表，失败 nil。
  pt1: 梁端（支座侧）；pt2: 梁另一端（仅取方向）；depth: 腋高（>0）。
  加腋水平长取 2*depth，三角形为 pt1、沿梁 2*depth、垂直 depth 三点。
  示例: (@structure:ai-haunch '(0 0) '(6000 0) 300)"
  "ename 列表或 nil"
  "(@structure:ai-haunch '(0 0) '(6000 0) 300)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-structure: 大板加腋 - 缺少点") nil)
    ((or (not (numberp depth)) (<= depth 0.0))
     (princ "at-structure: 大板加腋 - 腋高需大于 0") nil)
    (t
     (setq dx (- (car pt2) (car pt1)) dy (- (cadr pt2) (cadr pt1))
           d (sqrt (+ (* dx dx) (* dy dy))))
     (if (< d 1e-9)
         (progn (princ "at-structure: 大板加腋 - 两点重合") nil)
         (progn
           (setq ux (/ dx d) uy (/ dy d)
                 nx (- uy) ny ux
                 len (* 2.0 depth)
                 tri (@structure:extra-pline
                      (list pt1
                            (list (+ (car pt1) (* ux len))
                                  (+ (cadr pt1) (* uy len)))
                            (list (+ (car pt1) (* nx depth))
                                  (+ (cadr pt1) (* ny depth))))
                      1))
           (if tri (list tri) nil))))))

(defun @structure:ai-gusset (pt a b / tri)
  "简化版：直角三角形肘板（两直角边沿 X/Y），返回图元表，失败 nil。
  pt: 直角顶点；a: X 向边长（>0）；b: Y 向边长（>0）。
  示例: (@structure:ai-gusset '(0 0) 300 400)"
  "ename 列表或 nil"
  "(@structure:ai-gusset '(0 0) 300 400)"
  (cond
    ((null pt) (princ "at-structure: 肘板 - 缺少直角顶点") nil)
    ((or (not (numberp a)) (<= a 0.0) (not (numberp b)) (<= b 0.0))
     (princ "at-structure: 肘板 - 边长需大于 0") nil)
    (t
     (setq tri (@structure:extra-pline
                (list pt
                      (list (+ (car pt) a) (cadr pt))
                      (list (car pt) (+ (cadr pt) b)))
                1))
     (if tri (list tri) nil))))

(defun @structure:ai-notch (pt w h / pl)
  "简化版：牙口（矩形缺口 U 形线，向上开口），返回图元表，失败 nil。
  pt: 缺口左下角；w: 缺口宽（>0）；h: 缺口深（>0）。
  示例: (@structure:ai-notch '(0 0) 200 150)"
  "ename 列表或 nil"
  "(@structure:ai-notch '(0 0) 200 150)"
  (cond
    ((null pt) (princ "at-structure: 牙口 - 缺少插入点") nil)
    ((or (not (numberp w)) (<= w 0.0) (not (numberp h)) (<= h 0.0))
     (princ "at-structure: 牙口 - 宽深需大于 0") nil)
    (t
     (setq pl (@structure:extra-pline
               (list (list (car pt) (+ (cadr pt) h))
                     (list (car pt) (cadr pt))
                     (list (+ (car pt) w) (cadr pt))
                     (list (+ (car pt) w) (+ (cadr pt) h)))
               0))
     (if pl (list pl) nil))))

;; ==================== 边板 / 布孔 ====================

(defun @structure:ai-edge-plate (pt1 pt2 thk / dx dy d ux uy nx ny hw ents)
  "简化版：沿线的边板轮廓（双线 + 两端封口），返回图元表，失败 nil。
  pt1/pt2: 边板中线起终点；thk: 板厚（>0，双线各偏移 thk/2）。
  示例: (@structure:ai-edge-plate '(0 0) '(6000 0) 200)"
  "ename 列表或 nil"
  "(@structure:ai-edge-plate '(0 0) '(6000 0) 200)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-structure: 边板 - 缺少点") nil)
    ((or (not (numberp thk)) (<= thk 0.0))
     (princ "at-structure: 边板 - 板厚需大于 0") nil)
    (t
     (setq dx (- (car pt2) (car pt1)) dy (- (cadr pt2) (cadr pt1))
           d (sqrt (+ (* dx dx) (* dy dy))))
     (if (< d 1e-9)
         (progn (princ "at-structure: 边板 - 两点重合") nil)
         (progn
           (setq ux (/ dx d) uy (/ dy d)
                 nx (- uy) ny ux
                 hw (/ thk 2.0))
           (setq ents
                 (list (@structure:extra-line
                        (list (- (car pt1) (* nx hw)) (- (cadr pt1) (* ny hw)))
                        (list (- (car pt2) (* nx hw)) (- (cadr pt2) (* ny hw))))
                       (@structure:extra-line
                        (list (+ (car pt1) (* nx hw)) (+ (cadr pt1) (* ny hw)))
                        (list (+ (car pt2) (* nx hw)) (+ (cadr pt2) (* ny hw))))
                       (@structure:extra-line
                        (list (- (car pt1) (* nx hw)) (- (cadr pt1) (* ny hw)))
                        (list (+ (car pt1) (* nx hw)) (+ (cadr pt1) (* ny hw))))
                       (@structure:extra-line
                        (list (- (car pt2) (* nx hw)) (- (cadr pt2) (* ny hw)))
                        (list (+ (car pt2) (* nx hw)) (+ (cadr pt2) (* ny hw))))))
           (vl-remove nil ents))))))

(defun @structure:ai-hole-array (pt1 pt2 spacing diameter / dx dy d ux uy n i ents)
  "简化版：沿两点方向按间距布圆孔，返回图元表，失败 nil。
  pt1/pt2: 布孔方向起终点；spacing: 孔间距（>0）；diameter: 孔径（>0）。
  从 pt1 起按 spacing 布孔，末孔不超过 pt2。
  示例: (@structure:ai-hole-array '(0 0) '(1000 0) 100 20)"
  "ename 列表或 nil"
  "(@structure:ai-hole-array '(0 0) '(1000 0) 100 20)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-structure: 布孔 - 缺少点") nil)
    ((or (not (numberp spacing)) (<= spacing 0.0))
     (princ "at-structure: 布孔 - 间距需大于 0") nil)
    ((or (not (numberp diameter)) (<= diameter 0.0))
     (princ "at-structure: 布孔 - 孔径需大于 0") nil)
    (t
     (setq dx (- (car pt2) (car pt1)) dy (- (cadr pt2) (cadr pt1))
           d (sqrt (+ (* dx dx) (* dy dy))))
     (if (< d 1e-9)
         (progn (princ "at-structure: 布孔 - 两点重合") nil)
         (progn
           (setq ux (/ dx d) uy (/ dy d)
                 n (fix (/ d spacing))
                 i 0 ents nil)
           (while (<= i n)
             (setq ents (cons (@structure:extra-circle
                               (list (+ (car pt1) (* ux spacing i))
                                     (+ (cadr pt1) (* uy spacing i)))
                               (/ diameter 2.0)) ents))
             (setq i (1+ i)))
           (vl-remove nil (reverse ents)))))))

;; ==================== 交互入口 ====================

(defun @structure:antenna (/ p h w)
  "交互入口：通信天线。"
  "ename 列表或 nil"
  "(@structure:antenna)"
  (if (and (setq p (getpoint "\n塔底中心: "))
           (setq h (getreal "\n塔高 <30000>: "))
           (setq w (getreal "\n塔底宽 <3000>: ")))
      (@structure:ai-antenna p (if h h 30000.0) (if w w 3000.0))))

(defun @structure:haunch (/ p1 p2 d)
  "交互入口：大板加腋。"
  "ename 列表或 nil"
  "(@structure:haunch)"
  (if (and (setq p1 (getpoint "\n梁端(支座侧): "))
           (setq p2 (getpoint p1 "\n梁另一端: ")))
      (progn
        (setq d (getreal "\n腋高 <300>: "))
        (@structure:ai-haunch p1 p2 (if d d 300.0)))))

(defun @structure:gusset (/ p a b)
  "交互入口：肘板。"
  "ename 列表或 nil"
  "(@structure:gusset)"
  (if (and (setq p (getpoint "\n直角顶点: "))
           (setq a (getreal "\nX 向边长 <300>: "))
           (setq b (getreal "\nY 向边长 <400>: ")))
      (@structure:ai-gusset p (if a a 300.0) (if b b 400.0))))

(defun @structure:notch (/ p w h)
  "交互入口：牙口。"
  "ename 列表或 nil"
  "(@structure:notch)"
  (if (and (setq p (getpoint "\n缺口左下角: "))
           (setq w (getreal "\n缺口宽 <200>: "))
           (setq h (getreal "\n缺口深 <150>: ")))
      (@structure:ai-notch p (if w w 200.0) (if h h 150.0))))

(defun @structure:edge-plate (/ p1 p2 thk)
  "交互入口：边板。"
  "ename 列表或 nil"
  "(@structure:edge-plate)"
  (if (and (setq p1 (getpoint "\n边板中线起点: "))
           (setq p2 (getpoint p1 "\n边板中线终点: ")))
      (progn
        (setq thk (getreal "\n板厚 <200>: "))
        (@structure:ai-edge-plate p1 p2 (if thk thk 200.0)))))

(defun @structure:hole-array (/ p1 p2 sp dia)
  "交互入口：布孔。"
  "ename 列表或 nil"
  "(@structure:hole-array)"
  (if (and (setq p1 (getpoint "\n布孔起点: "))
           (setq p2 (getpoint p1 "\n布孔终点: "))
           (setq sp (getreal "\n孔间距 <100>: "))
           (setq dia (getreal "\n孔径 <20>: ")))
      (@structure:ai-hole-array p1 p2 (if sp sp 100.0) (if dia dia 20.0))))

(princ)

;; ============ 焊缝符号（补充） ============

(defun @structure:ai-weld (pt size text layer / s h w res l1 tri)
  "焊缝符号：基准线 + 三角形焊缝符号 + 文字。pt 左端，size 符号大小，
   text 标注文字（可 nil）。返回图元表。"
  "ename 列表或 nil"
  "(@structure:ai-weld '(0 0 0) 5.0 \"6\" nil)"
  (if (or (null pt) (null size) (<= size 0))
      (progn (princ "@structure:ai-weld: 参数无效") nil)
      (progn
        (setq s (float size)
              h (* s 1.0)
              w (* s 6.0)
              res nil)
        (setq l1 (entmakex (list '(0 . "LINE") (cons 10 pt)
                                 (cons 11 (list (+ (car pt) w) (cadr pt) (caddr pt))))))
        (if l1
            (progn (if layer (entity:putdxf l1 8 layer))
                   (setq res (cons l1 res))))
        ;; 三角形（朝下，位于基准线左上方）
        (foreach seg (list (list (list (+ (car pt) s) (+ (cadr pt) s))
                                 (list (+ (car pt) (* 2.0 s)) (+ (cadr pt) s)))
                           (list (list (+ (car pt) (* 2.0 s)) (+ (cadr pt) s))
                                 (list (+ (car pt) (* 1.5 s)) (cadr pt)))
                           (list (list (+ (car pt) (* 1.5 s)) (cadr pt))
                                 (list (+ (car pt) s) (+ (cadr pt) s))))
          (setq tri (entmakex (list '(0 . "LINE")
                                    (cons 10 (list (car (car seg)) (cadr (car seg)) 0.0))
                                    (cons 11 (list (car (cadr seg)) (cadr (cadr seg)) 0.0)))))
          (if tri
              (progn (if layer (entity:putdxf tri 8 layer))
                     (setq res (cons tri res)))))
        (if (and (eq 'str (type text)) (/= text ""))
            (setq tri (entity:make-text text
                                        (list (+ (car pt) (* 3.0 s))
                                              (+ (cadr pt) (* 0.4 s)) 0.0)
                                        s 0.0 0.8 0.0 "LB"))
            (setq tri nil))
        (if tri
            (progn (if layer (entity:putdxf tri 8 layer))
                   (setq res (cons tri res))))
        (if res (reverse res) nil))))

(@:add-menus
 '(("结构3"
    ("焊缝符号" "(@structure:weld)"))))

(defun @structure:weld (/ p s t)
  (setq p (getpoint "\n焊缝起点: "))
  (if p
      (progn
        (setq s (getdist "\n符号大小 <5>: "))
        (setq t (getstring t "\n焊缝文字: "))
        (@structure:ai-weld p (if s s 5.0) (if (= t "") nil t) nil)))
  (princ))

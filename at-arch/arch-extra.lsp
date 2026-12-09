;; ============================================================
;; at-arch/arch-extra.lsp — 建筑辅助绘图（参数化简化版）
;; 矩形中线/分区/分格、基坑放坡、木结构框、铝板三视、
;; 立面框架、桥位、内框、索引符号、地面标识、图章、基准符。
;; 说明：均为简化版，几何轮廓正确、参数齐全，未做 CAD 实测。
;; AI 入口：@arch:ai-<动作>；交互入口：@arch:<动作>。
;; ============================================================

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

;; ==================== 菜单注册 ====================

(@:add-menus
 '(("建筑2"
    ("矩形中线" "(@arch:rect-midline)")
    ("矩形分区" "(@arch:rect-split)")
    ("矩形分格" "(@arch:rect-grid)")
    ("基础分坑" "(@arch:foundation-pit)")
    ("木结构框" "(@arch:timber-frame)")
    ("铝板三视" "(@arch:panel-3view)")
    ("立面框架" "(@arch:elevation-frame)")
    ("桥位" "(@arch:bridge)")
    ("生成内框" "(@arch:inner-frame)")
    ("索引符号" "(@arch:index-symbol)")
    ("地面标识" "(@arch:ground-mark)")
    ("图章" "(@arch:stamp)")
    ("基准符" "(@arch:datum)"))))

;; ==================== 内部工具 ====================

(defun @arch:extra-layer (layer / lay)
  "内部：辅助绘图图层（layer 为空时用 SYMBOL），返回图层名。"
  "图层名"
  "(@arch:extra-layer nil)"
  (setq lay (if (and (stringp layer) (/= layer "")) layer "SYMBOL"))
  (at-arch:ensure-layer lay 7))

(defun @arch:extra-rect (p1 p2 layer / x1 y1 x2 y2)
  "内部：按两对角点画轴对齐矩形，返回图元名。"
  "ename 或 nil"
  "(@arch:extra-rect '(0 0) '(100 50) \"SYMBOL\")"
  (setq x1 (min (car p1) (car p2)) y1 (min (cadr p1) (cadr p2))
        x2 (max (car p1) (car p2)) y2 (max (cadr p1) (cadr p2)))
  (at-arch:pline (list (list x1 y1) (list x2 y1)
                       (list x2 y2) (list x1 y2))
                 1 layer))

;; ==================== 矩形中线 / 分区 / 分格 ====================

(defun @arch:ai-rect-midline (pt1 pt2 axis / lay e ym xm)
  "简化版：按两点矩形画一条中线，返回图元表，失败 nil。
  pt1/pt2: 矩形对角点；axis: \"x\" 画平行 X 轴的水平中线，\"y\" 画竖直线
  （其它值按 \"x\"）。两点的 X 或 Y 相同时视为无矩形，返回 nil。
  示例: (@arch:ai-rect-midline '(0 0) '(6000 3000) \"x\")"
  "ename 列表或 nil"
  "(@arch:ai-rect-midline '(0 0) '(6000 3000) \"y\")"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-arch: 矩形中线 - 缺少点") nil)
    ((or (equal (car pt1) (car pt2) 1e-9)
         (equal (cadr pt1) (cadr pt2) 1e-9))
     (princ "at-arch: 矩形中线 - 两点不能共线") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           xm (/ (+ (car pt1) (car pt2)) 2.0)
           ym (/ (+ (cadr pt1) (cadr pt2)) 2.0))
     (if (= "Y" (strcase (if (stringp axis) axis "X")))
         (setq e (at-arch:line (list xm (cadr pt1)) (list xm (cadr pt2))
                               lay nil))
         (setq e (at-arch:line (list (car pt1) ym) (list (car pt2) ym)
                               lay nil)))
     (if e (list e) nil))))

(defun @arch:ai-rect-split (pt1 pt2 n dir / lay x1 y1 x2 y2 ents i f horiz)
  "简化版：把矩形沿 dir 等分成 n 格并画分隔线，返回图元表，失败 nil。
  pt1/pt2: 对角点；n: 份数（>=2）；dir: \"x\" 沿 X 分格（竖分隔线），
  \"y\" 沿 Y 分格（横分隔线，缺省 x）。矩形外框一并画出。
  示例: (@arch:ai-rect-split '(0 0) '(6000 3000) 4 \"x\")"
  "ename 列表或 nil"
  "(@arch:ai-rect-split '(0 0) '(6000 3000) 3 \"y\")"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-arch: 矩形分区 - 缺少点") nil)
    ((or (not (numberp n)) (< n 2))
     (princ "at-arch: 矩形分区 - 份数需 >= 2") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x1 (min (car pt1) (car pt2)) y1 (min (cadr pt1) (cadr pt2))
           x2 (max (car pt1) (car pt2)) y2 (max (cadr pt1) (cadr pt2))
           ents (list (@arch:extra-rect pt1 pt2 lay))
           n (fix n) i 1
           horiz (= "Y" (strcase (if (stringp dir) dir "X"))))
     (while (< i n)
       (setq f (/ (float i) (float n)))
       (if horiz
           (setq ents (cons (at-arch:line
                             (list x1 (+ y1 (* f (- y2 y1))))
                             (list x2 (+ y1 (* f (- y2 y1)))) lay nil) ents))
           (setq ents (cons (at-arch:line
                             (list (+ x1 (* f (- x2 x1))) y1)
                             (list (+ x1 (* f (- x2 x1))) y2) lay nil) ents)))
       (setq i (1+ i)))
     (vl-remove nil (reverse ents)))))

(defun @arch:ai-rect-grid (pt1 pt2 nx ny / lay x1 y1 x2 y2 ents i f)
  "简化版：矩形按 nx 列 x ny 行分格画线，返回图元表，失败 nil。
  pt1/pt2: 对角点；nx: X 向格数（>=1）；ny: Y 向格数（>=1）。
  示例: (@arch:ai-rect-grid '(0 0) '(6000 3000) 4 3)"
  "ename 列表或 nil"
  "(@arch:ai-rect-grid '(0 0) '(6000 3000) 4 3)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-arch: 矩形分格 - 缺少点") nil)
    ((or (not (numberp nx)) (< nx 1) (not (numberp ny)) (< ny 1))
     (princ "at-arch: 矩形分格 - 格数需 >= 1") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x1 (min (car pt1) (car pt2)) y1 (min (cadr pt1) (cadr pt2))
           x2 (max (car pt1) (car pt2)) y2 (max (cadr pt1) (cadr pt2))
           ents (list (@arch:extra-rect pt1 pt2 lay))
           nx (fix nx) ny (fix ny) i 1)
     (while (< i nx)
       (setq f (/ (float i) (float nx))
             ents (cons (at-arch:line
                         (list (+ x1 (* f (- x2 x1))) y1)
                         (list (+ x1 (* f (- x2 x1))) y2) lay nil) ents))
       (setq i (1+ i)))
     (setq i 1)
     (while (< i ny)
       (setq f (/ (float i) (float ny))
             ents (cons (at-arch:line
                         (list x1 (+ y1 (* f (- y2 y1))))
                         (list x2 (+ y1 (* f (- y2 y1)))) lay nil) ents))
       (setq i (1+ i)))
     (vl-remove nil (reverse ents)))))

;; ==================== 基础分坑 ====================

(defun @arch:ai-foundation-pit (pt w h depth slope / lay x1 y1 x2 y2 e ents c txt)
  "简化版：矩形基坑 2D 线框（坑底矩形 + 放坡坑口矩形 + 四角坡线 + 深度文字），
  返回图元表，失败 nil。pt: 坑底左下角；w/h: 坑底宽/高；
  depth: 深度（缺省 1000）；slope: 放坡水平系数（缺省 0.5，0=直壁）。
  示例: (@arch:ai-foundation-pit '(0 0) 3000 2000 1500 0.5)"
  "ename 列表或 nil"
  "(@arch:ai-foundation-pit '(0 0) 3000 2000 1500 0.5)"
  (cond
    ((null pt) (princ "at-arch: 基础分坑 - 缺少插入点") nil)
    ((or (not (numberp w)) (<= w 0.0) (not (numberp h)) (<= h 0.0))
     (princ "at-arch: 基础分坑 - 宽高需大于 0") nil)
    ((or (not (numberp depth)) (<= depth 0.0))
     (princ "at-arch: 基础分坑 - 深度需大于 0") nil)
    ((or (not (numberp slope)) (< slope 0.0))
     (princ "at-arch: 基础分坑 - 放坡系数需 >= 0") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x1 (car pt) y1 (cadr pt)
           x2 (+ x1 w) y2 (+ y1 h)
           e (* depth slope)
           c (list (/ (+ x1 x2) 2.0) (/ (+ y1 y2) 2.0))
           ents (list (@arch:extra-rect (list x1 y1) (list x2 y2) lay)
                      (@arch:extra-rect (list (- x1 e) (- y1 e))
                                        (list (+ x2 e) (+ y2 e)) lay)))
     (foreach pr (list (list x1 y1 -1 -1) (list x2 y1 1 -1)
                       (list x2 y2 1 1) (list x1 y2 -1 1))
       (setq ents (cons (at-arch:line
                         (list (car pr) (cadr pr))
                         (list (+ (car pr) (* (caddr pr) e))
                               (+ (cadr pr) (* (cadddr pr) e)))
                         lay nil) ents)))
     (setq txt (strcat "基坑深=" (rtos depth 2 0)))
     (if (> slope 0.0)
         (setq txt (strcat txt " 放坡1:" (rtos (/ 1.0 slope) 2 2))))
     (setq ents (cons (at-arch:text txt c (at-arch:ts 200) 0 "M" lay) ents))
     (vl-remove nil (reverse ents)))))

;; ==================== 木结构框 / 铝板三视 / 立面框架 ====================

(defun @arch:ai-timber-frame (pt1 pt2 spacing / lay x1 y1 x2 y2 ents x y)
  "简化版：矩形外框 + 按 spacing 布置竖/横龙骨线，返回图元表，失败 nil。
  pt1/pt2: 对角点；spacing: 龙骨间距（>0）。
  示例: (@arch:ai-timber-frame '(0 0) '(4000 2400) 600)"
  "ename 列表或 nil"
  "(@arch:ai-timber-frame '(0 0) '(4000 2400) 600)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-arch: 木结构框 - 缺少点") nil)
    ((or (not (numberp spacing)) (<= spacing 0.0))
     (princ "at-arch: 木结构框 - 间距需大于 0") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x1 (min (car pt1) (car pt2)) y1 (min (cadr pt1) (cadr pt2))
           x2 (max (car pt1) (car pt2)) y2 (max (cadr pt1) (cadr pt2))
           ents (list (@arch:extra-rect pt1 pt2 lay))
           x (+ x1 spacing))
     (while (< x x2)
       (setq ents (cons (at-arch:line (list x y1) (list x y2) lay nil) ents)
             x (+ x spacing)))
     (setq y (+ y1 spacing))
     (while (< y y2)
       (setq ents (cons (at-arch:line (list x1 y) (list x2 y) lay nil) ents)
             y (+ y spacing)))
     (vl-remove nil (reverse ents)))))

(defun @arch:ai-panel-3view (pt w h thk / lay x y gap hh ents f tv sv)
  "简化版：铝板正/俯/侧三视图（三个矩形 + 视图名 + 尺寸文字），返回图元表，失败 nil。
  pt: 正视图左下角；w/h: 板宽/高；thk: 板厚。
  示例: (@arch:ai-panel-3view '(0 0) 1200 2400 20)"
  "ename 列表或 nil"
  "(@arch:ai-panel-3view '(0 0) 1200 2400 20)"
  (cond
    ((null pt) (princ "at-arch: 铝板三视 - 缺少插入点") nil)
    ((or (not (numberp w)) (<= w 0.0) (not (numberp h)) (<= h 0.0)
         (not (numberp thk)) (<= thk 0.0))
     (princ "at-arch: 铝板三视 - 宽/高/厚需大于 0") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x (car pt) y (cadr pt)
           gap (* 0.15 (max w h))
           hh (/ (max w h) 22.0)
           f (@arch:extra-rect (list x y) (list (+ x w) (+ y h)) lay)
           tv (@arch:extra-rect (list x (- y gap thk))
                                (list (+ x w) (- y gap)) lay)
           sv (@arch:extra-rect (list (+ x w gap) y)
                                (list (+ x w gap thk) (+ y h)) lay)
           ents (list f tv sv))
     (setq ents (cons (at-arch:text "正视图"
                                    (list (+ x (/ w 2.0)) (+ y (/ h 2.0)))
                                    hh 0 "M" lay) ents))
     (setq ents (cons (at-arch:text "俯视图"
                                    (list (+ x (/ w 2.0)) (- y gap (/ thk 2.0)))
                                    hh 0 "M" lay) ents))
     (setq ents (cons (at-arch:text "侧视图"
                                    (list (+ x w gap (/ thk 2.0)) (+ y (/ h 2.0)))
                                    hh 0 "M" lay) ents))
     (setq ents (cons (at-arch:text
                       (strcat (rtos w 2 0) "x" (rtos h 2 0) "x" (rtos thk 2 0))
                       (list (+ x (/ w 2.0)) (- y gap thk hh 1.5))
                       hh 0 "M" lay) ents))
     (vl-remove nil (reverse ents)))))

(defun @arch:ai-elevation-frame (pt w h rows cols / lay x y ents i f)
  "简化版：立面矩形 + rows 行 x cols 列分格，返回图元表，失败 nil。
  pt: 左下角；w/h: 宽/高；rows/cols: 行数/列数（>=1）。
  示例: (@arch:ai-elevation-frame '(0 0) 6000 3000 3 4)"
  "ename 列表或 nil"
  "(@arch:ai-elevation-frame '(0 0) 6000 3000 3 4)"
  (cond
    ((null pt) (princ "at-arch: 立面框架 - 缺少插入点") nil)
    ((or (not (numberp w)) (<= w 0.0) (not (numberp h)) (<= h 0.0))
     (princ "at-arch: 立面框架 - 宽高需大于 0") nil)
    ((or (not (numberp rows)) (< rows 1) (not (numberp cols)) (< cols 1))
     (princ "at-arch: 立面框架 - 行列数需 >= 1") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x (car pt) y (cadr pt)
           ents (list (@arch:extra-rect pt (list (+ x w) (+ y h)) lay))
           rows (fix rows) cols (fix cols) i 1)
     (while (< i cols)
       (setq f (/ (float i) (float cols))
             ents (cons (at-arch:line
                         (list (+ x (* f w)) y)
                         (list (+ x (* f w)) (+ y h)) lay nil) ents))
       (setq i (1+ i)))
     (setq i 1)
     (while (< i rows)
       (setq f (/ (float i) (float rows))
             ents (cons (at-arch:line
                         (list x (+ y (* f h)))
                         (list (+ x w) (+ y (* f h))) lay nil) ents))
       (setq i (1+ i)))
     (vl-remove nil (reverse ents)))))

;; ==================== 桥位 / 内框 ====================

(defun @arch:ai-bridge (pt span width pier / lay x y aw pw ents i n px)
  "简化版：桥位平面（桥面双线 + 两端桥台 + pier 个桥墩），返回图元表，失败 nil。
  pt: 桥面左端中点；span: 跨度；width: 桥面宽；pier: 桥墩个数（>=0）。
  示例: (@arch:ai-bridge '(0 0) 30000 8000 2)"
  "ename 列表或 nil"
  "(@arch:ai-bridge '(0 0) 30000 8000 2)"
  (cond
    ((null pt) (princ "at-arch: 桥位 - 缺少起点") nil)
    ((or (not (numberp span)) (<= span 0.0))
     (princ "at-arch: 桥位 - 跨度需大于 0") nil)
    ((or (not (numberp width)) (<= width 0.0))
     (princ "at-arch: 桥位 - 桥宽需大于 0") nil)
    ((or (not (numberp pier)) (< pier 0))
     (princ "at-arch: 桥位 - 桥墩数需 >= 0") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x (car pt) y (cadr pt)
           aw (max (* width 0.3) (* span 0.04))
           ents (list (at-arch:line (list x (+ y (/ width 2.0)))
                                    (list (+ x span) (+ y (/ width 2.0))) lay nil)
                      (at-arch:line (list x (- y (/ width 2.0)))
                                    (list (+ x span) (- y (/ width 2.0))) lay nil)
                      (@arch:extra-rect (list (- x aw) (- y (* width 0.75)))
                                        (list x (+ y (* width 0.75))) lay)
                      (@arch:extra-rect (list (+ x span) (- y (* width 0.75)))
                                        (list (+ x span aw) (+ y (* width 0.75)))
                                        lay))
           n (fix pier) i 1
           pw (max (* span 0.03) (* width 0.2)))
     (while (<= i n)
       (setq px (+ x (* span (/ (float i) (float (1+ n))))))
       (setq ents (cons (@arch:extra-rect
                         (list (- px (/ pw 2.0)) (- y (* width 0.6)))
                         (list (+ px (/ pw 2.0)) (+ y (* width 0.6))) lay) ents))
       (setq i (1+ i)))
     (vl-remove nil (reverse ents)))))

(defun @arch:ai-inner-frame (pt1 pt2 offset / lay x1 y1 x2 y2 ents)
  "简化版：画矩形外框及其向内偏移 offset 的内框，返回图元表，失败 nil。
  pt1/pt2: 外框对角点；offset: 内偏移量（>0，需小于半宽/半高）。
  示例: (@arch:ai-inner-frame '(0 0) '(4000 2400) 200)"
  "ename 列表或 nil"
  "(@arch:ai-inner-frame '(0 0) '(4000 2400) 200)"
  (cond
    ((or (null pt1) (null pt2))
     (princ "at-arch: 生成内框 - 缺少点") nil)
    ((or (not (numberp offset)) (<= offset 0.0))
     (princ "at-arch: 生成内框 - 偏移量需大于 0") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x1 (min (car pt1) (car pt2)) y1 (min (cadr pt1) (cadr pt2))
           x2 (max (car pt1) (car pt2)) y2 (max (cadr pt1) (cadr pt2)))
     (if (or (<= (- x2 x1) (* 2.0 offset)) (<= (- y2 y1) (* 2.0 offset)))
         (progn (princ "at-arch: 生成内框 - 偏移量过大") nil)
         (progn
           (setq ents (list (@arch:extra-rect pt1 pt2 lay)
                            (@arch:extra-rect (list (+ x1 offset) (+ y1 offset))
                                              (list (- x2 offset) (- y2 offset))
                                              lay)))
           (vl-remove nil ents))))))

;; ==================== 索引符号 / 地面标识 / 图章 / 基准符 ====================

(defun @arch:ai-index-symbol (pt r text / lay up dn e ents)
  "简化版：索引符号（圆 + 水平直径线 + 上/下文字），返回图元表，失败 nil。
  pt: 圆心；r: 半径（缺省 500）；text: 上方文字；为表时 (上方文字 下方文字)，
  字符串时下方文字默认 \"图号\"。
  示例: (@arch:ai-index-symbol '(0 0) 500 \"A\")"
  "ename 列表或 nil"
  "(@arch:ai-index-symbol '(0 0) 500 '(\"A\" \"03\"))"
  (cond
    ((null pt) (princ "at-arch: 索引符号 - 缺少圆心") nil)
    (t
     (setq r (if (and (numberp r) (> r 0.0)) r (at-arch:ts 500)))
     (if (listp text)
         (setq up (car text) dn (cadr text))
         (setq up text dn "图号"))
     (setq lay (@arch:extra-layer nil)
           e (at-arch:circle pt r lay)
           ents (list e
                      (at-arch:line (list (- (car pt) r) (cadr pt))
                                    (list (+ (car pt) r) (cadr pt)) lay nil)
                      (at-arch:text (if up up "") (list (car pt) (+ (cadr pt) (* r 0.45)))
                                    (* r 0.45) 0 "M" lay)
                      (at-arch:text (if dn dn "") (list (car pt) (- (cadr pt) (* r 0.45)))
                                    (* r 0.45) 0 "M" lay)))
     (vl-remove nil ents))))

(defun @arch:ai-ground-mark (pt w text / lay x y h n step len i ents)
  "简化版：地面标识（水平基线 + 45 度斜线组 + 文字），返回图元表，失败 nil。
  pt: 基线左端；w: 基线长（>0）；text: 标注文字。
  示例: (@arch:ai-ground-mark '(0 0) 3000 \"室外地坪\")"
  "ename 列表或 nil"
  "(@arch:ai-ground-mark '(0 0) 3000 \"室外地坪\")"
  (cond
    ((null pt) (princ "at-arch: 地面标识 - 缺少起点") nil)
    ((or (not (numberp w)) (<= w 0.0))
     (princ "at-arch: 地面标识 - 宽度需大于 0") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x (car pt) y (cadr pt)
           h (at-arch:ts 150)
           n (max 3 (fix (/ w (* h 6.0))))
           step (/ w n)
           len (* step 0.6)
           ents (list (at-arch:line (list x y) (list (+ x w) y) lay nil))
           i 1)
     (while (<= i n)
       (setq ents (cons (at-arch:line
                         (list (+ x (* i step)) y)
                         (list (- (+ x (* i step)) len) (+ y len)) lay nil) ents))
       (setq i (1+ i)))
     (setq ents (cons (at-arch:text (if text text "")
                                    (list (+ x (/ w 2.0)) (+ y len h))
                                    h 0 "M" lay) ents))
     (vl-remove nil (reverse ents)))))

(defun @arch:ai-stamp (pt w h lines / lay x y th ents i)
  "简化版：图章（矩形 + 多行文字），返回图元表，失败 nil。
  pt: 左下角；w/h: 章面宽/高；lines: 字符串表（每项一行，居中排列）。
  示例: (@arch:ai-stamp '(0 0) 4000 1500 '(\"设计\" \"校对\" \"审核\"))"
  "ename 列表或 nil"
  "(@arch:ai-stamp '(0 0) 4000 1500 '(\"图名\" \"比例 1:100\"))"
  (cond
    ((null pt) (princ "at-arch: 图章 - 缺少插入点") nil)
    ((or (not (numberp w)) (<= w 0.0) (not (numberp h)) (<= h 0.0))
     (princ "at-arch: 图章 - 宽高需大于 0") nil)
    ((or (null lines) (not (listp lines)))
     (princ "at-arch: 图章 - 文字表为空") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x (car pt) y (cadr pt)
           th (/ h (+ (length lines) 2.0))
           ents (list (@arch:extra-rect pt (list (+ x w) (+ y h)) lay))
           i 0)
     (foreach ln lines
       (setq ents (cons (at-arch:text (if ln ln "")
                                      (list (+ x (/ w 2.0))
                                            (- (+ y h) (* th (+ (float i) 1.5))))
                                      th 0 "M" lay) ents))
       (setq i (1+ i)))
     (vl-remove nil (reverse ents)))))

(defun @arch:ai-datum (pt size text / lay x y s ents tri)
  "简化版：基准符（倒三角 + 文字），返回图元表，失败 nil。
  pt: 三角形上边左端；size: 边长（缺省 400）；text: 基准编号文字。
  示例: (@arch:ai-datum '(0 0) 400 \"A\")"
  "ename 列表或 nil"
  "(@arch:ai-datum '(0 0) 400 \"A\")"
  (cond
    ((null pt) (princ "at-arch: 基准符 - 缺少插入点") nil)
    (t
     (setq lay (@arch:extra-layer nil)
           x (car pt) y (cadr pt)
           s (if (and (numberp size) (> size 0.0)) size (at-arch:ts 400)))
     (setq tri (at-arch:pline
                 (list (list x y) (list (+ x s) y)
                       (list (+ x (/ s 2.0)) (- y (* s 0.866))))
                 1 lay))
     (setq ents (list tri
                      (at-arch:text (if text text "")
                                    (list (+ x s (* s 0.3)) y) (* s 0.7)
                                    0 "LM" lay)))
     (vl-remove nil ents))))

;; ==================== 交互入口 ====================

(defun @arch:rect-midline (/ p1 p2 axis)
  "交互入口：矩形中线。"
  "ename 列表或 nil"
  "(@arch:rect-midline)"
  (if (and (setq p1 (getpoint "\n矩形第一角点: "))
           (setq p2 (getpoint p1 "\n矩形对角点: ")))
      (progn
        (setq axis (getstring "\n中线方向 [x=X向/y=Y向] <x>: "))
        (@arch:ai-rect-midline p1 p2 (if (= axis "") "x" axis)))))

(defun @arch:rect-split (/ p1 p2 n dir)
  "交互入口：矩形分区。"
  "ename 列表或 nil"
  "(@arch:rect-split)"
  (if (and (setq p1 (getpoint "\n矩形第一角点: "))
           (setq p2 (getpoint p1 "\n矩形对角点: "))
           (setq n (getint "\n分区份数 <3>: ")))
      (progn
        (setq dir (getstring "\n分格方向 [x/y] <x>: "))
        (@arch:ai-rect-split p1 p2 (if n n 3) (if (= dir "") "x" dir)))))

(defun @arch:rect-grid (/ p1 p2 nx ny)
  "交互入口：矩形分格。"
  "ename 列表或 nil"
  "(@arch:rect-grid)"
  (if (and (setq p1 (getpoint "\n矩形第一角点: "))
           (setq p2 (getpoint p1 "\n矩形对角点: "))
           (setq nx (getint "\nX 向格数 <4>: "))
           (setq ny (getint "\nY 向格数 <3>: ")))
      (@arch:ai-rect-grid p1 p2 (if nx nx 4) (if ny ny 3))))

(defun @arch:foundation-pit (/ p w h d s)
  "交互入口：基础分坑。"
  "ename 列表或 nil"
  "(@arch:foundation-pit)"
  (if (and (setq p (getpoint "\n坑底左下角: "))
           (setq w (getreal "\n坑底宽 <3000>: "))
           (setq h (getreal "\n坑底高 <2000>: ")))
      (progn
        (setq d (getreal "\n基坑深 <1500>: ")
              s (getreal "\n放坡系数 <0.5>: "))
        (@arch:ai-foundation-pit p (if w w 3000.0) (if h h 2000.0)
                                 (if d d 1500.0) (if s s 0.5)))))

(defun @arch:timber-frame (/ p1 p2 sp)
  "交互入口：木结构框。"
  "ename 列表或 nil"
  "(@arch:timber-frame)"
  (if (and (setq p1 (getpoint "\n外框第一角点: "))
           (setq p2 (getpoint p1 "\n外框对角点: ")))
      (progn
        (setq sp (getreal "\n龙骨间距 <600>: "))
        (@arch:ai-timber-frame p1 p2 (if sp sp 600.0)))))

(defun @arch:panel-3view (/ p w h thk)
  "交互入口：铝板三视。"
  "ename 列表或 nil"
  "(@arch:panel-3view)"
  (if (and (setq p (getpoint "\n正视图左下角: "))
           (setq w (getreal "\n板宽 <1200>: "))
           (setq h (getreal "\n板高 <2400>: ")))
      (progn
        (setq thk (getreal "\n板厚 <20>: "))
        (@arch:ai-panel-3view p (if w w 1200.0) (if h h 2400.0)
                              (if thk thk 20.0)))))

(defun @arch:elevation-frame (/ p w h rows cols)
  "交互入口：立面框架。"
  "ename 列表或 nil"
  "(@arch:elevation-frame)"
  (if (and (setq p (getpoint "\n立面左下角: "))
           (setq w (getreal "\n立面宽 <6000>: "))
           (setq h (getreal "\n立面高 <3000>: "))
           (setq rows (getint "\n行数 <3>: "))
           (setq cols (getint "\n列数 <4>: ")))
      (@arch:ai-elevation-frame p (if w w 6000.0) (if h h 3000.0)
                                (if rows rows 3) (if cols cols 4))))

(defun @arch:bridge (/ p span w pier)
  "交互入口：桥位。"
  "ename 列表或 nil"
  "(@arch:bridge)"
  (if (and (setq p (getpoint "\n桥面左端中点: "))
           (setq span (getreal "\n跨度 <30000>: "))
           (setq w (getreal "\n桥面宽 <8000>: "))
           (setq pier (getint "\n桥墩数 <2>: ")))
      (@arch:ai-bridge p (if span span 30000.0) (if w w 8000.0)
                       (if pier pier 2))))

(defun @arch:inner-frame (/ p1 p2 off)
  "交互入口：生成内框。"
  "ename 列表或 nil"
  "(@arch:inner-frame)"
  (if (and (setq p1 (getpoint "\n外框第一角点: "))
           (setq p2 (getpoint p1 "\n外框对角点: ")))
      (progn
        (setq off (getreal "\n向内偏移 <200>: "))
        (@arch:ai-inner-frame p1 p2 (if off off 200.0)))))

(defun @arch:index-symbol (/ p r up dn)
  "交互入口：索引符号。"
  "ename 列表或 nil"
  "(@arch:index-symbol)"
  (if (setq p (getpoint "\n索引符号圆心: "))
      (progn
        (setq r (getreal "\n半径 <500>: "))
        (setq up (getstring T "\n上方文字: "))
        (setq dn (getstring T "\n下方图号 <图号>: "))
        (@arch:ai-index-symbol p (if r r 500.0)
                               (list up (if (= dn "") "图号" dn))))))

(defun @arch:ground-mark (/ p w txt)
  "交互入口：地面标识。"
  "ename 列表或 nil"
  "(@arch:ground-mark)"
  (if (and (setq p (getpoint "\n地面线左端: "))
           (setq w (getreal "\n地面线长 <3000>: ")))
      (progn
        (setq txt (getstring T "\n标注文字: "))
        (@arch:ai-ground-mark p (if w w 3000.0) txt))))

(defun @arch:stamp (/ p w h lines str)
  "交互入口：图章。"
  "ename 列表或 nil"
  "(@arch:stamp)"
  (if (and (setq p (getpoint "\n图章左下角: "))
           (setq w (getreal "\n章面宽 <4000>: "))
           (setq h (getreal "\n章面高 <1500>: ")))
      (progn
        (setq lines nil
              str (getstring T "\n文字行(回车结束): "))
        (while (/= str "")
          (setq lines (append lines (list str))
                str (getstring T "\n文字行(回车结束): ")))
        (if lines
            (@arch:ai-stamp p (if w w 4000.0) (if h h 1500.0) lines)
            (progn (princ "at-arch: 图章 - 没有文字") nil)))))

(defun @arch:datum (/ p s txt)
  "交互入口：基准符。"
  "ename 列表或 nil"
  "(@arch:datum)"
  (if (setq p (getpoint "\n基准符插入点: "))
      (progn
        (setq s (getreal "\n边长 <400>: ")
              txt (getstring T "\n基准编号 <A>: "))
        (@arch:ai-datum p (if s s 400.0) (if (= (if txt txt "") "") "A" txt)))))

(princ)

;; ==================== 楼梯线 / 开洞线 ====================

(defun @arch:rot-pt (p base ang / dx dy)
  "内部：点 p 绕 base 旋转 ang。"
  "点表"
  "(@arch:rot-pt '(10 0) '(0 0) 1.5708)"
  (setq dx (- (car p) (car base)) dy (- (cadr p) (cadr base)))
  (list (+ (car base) (- (* dx (cos ang)) (* dy (sin ang))))
        (+ (cadr base) (+ (* dx (sin ang)) (* dy (cos ang))))
        0.0))

(defun @arch:ai-stairs (pt w run steps ang layer / lay x0 y0 ents i e xm ym
                        ax ay hx hy n)
  "楼梯平面：pt 起步角点，w 梯段宽，run 梯段长，steps 踏步数，ang 旋转角。
   画梯段边框、踏步线、上行方向箭头和「上」字。返回图元表，失败 nil。"
  "ename 列表或 nil"
  "(@arch:ai-stairs '(0 0) 1200 3000 10 0 nil)"
  (cond
    ((null pt) (princ "at-arch: 楼梯线 - 缺少起点") nil)
    ((or (not (numberp w)) (<= w 0) (not (numberp run)) (<= run 0)
         (not (numberp steps)) (< steps 1))
     (princ "at-arch: 楼梯线 - 宽/长/踏步数无效") nil)
    (t
     (setq lay (@arch:extra-layer layer)
           ang (if (numberp ang) ang 0.0)
           x0 (car pt) y0 (cadr pt)
           ents nil)
     ;; 梯段外框
     (setq ents (list (at-arch:pline
                       (list (@arch:rot-pt (list x0 y0) pt ang)
                             (@arch:rot-pt (list (+ x0 run) y0) pt ang)
                             (@arch:rot-pt (list (+ x0 run) (+ y0 w)) pt ang)
                             (@arch:rot-pt (list x0 (+ y0 w)) pt ang))
                       1 lay)))
     ;; 踏步线
     (setq i 1)
     (while (< i steps)
       (setq e (at-arch:line
                (@arch:rot-pt (list (+ x0 (* run (/ (float i) steps))) y0) pt ang)
                (@arch:rot-pt (list (+ x0 (* run (/ (float i) steps))) (+ y0 w)) pt ang)
                lay nil))
       (if e (setq ents (cons e ents)))
       (setq i (1+ i)))
     ;; 上行箭头（中心线 + 箭头）
     (setq xm (+ x0 (* run 0.15))
           ym (+ y0 (/ w 2.0))
           ax (+ x0 (* run 0.85))
           ay ym
           hx (* run 0.08)
           hy (* w 0.15))
     (setq e (at-arch:line (@arch:rot-pt (list xm ym) pt ang) (@arch:rot-pt (list ax ay) pt ang) lay nil))
     (if e (setq ents (cons e ents)))
     (setq e (at-arch:line (@arch:rot-pt (list ax ay) pt ang)
                         (@arch:rot-pt (list (- ax hx) (+ ay hy)) pt ang) lay nil))
     (if e (setq ents (cons e ents)))
     (setq e (at-arch:line (@arch:rot-pt (list ax ay) pt ang)
                         (@arch:rot-pt (list (- ax hx) (- ay hy)) pt ang) lay nil))
     (if e (setq ents (cons e ents)))
     ;; 上字
     (setq n (at-arch:ts 150))
     (setq e (at-arch:text "上" (@arch:rot-pt (list (+ x0 (* run 0.06)) ym) pt ang)
                         n ang "M" lay))
     (if e (setq ents (cons e ents)))
     (vl-remove nil (reverse ents)))))

(defun @arch:ai-opening (pt1 pt2 layer / lay x1 y1 x2 y2 ents e)
  "开洞线：矩形 + 对角线（X），表示洞口。pt1/pt2 为对角点。
   返回图元表，失败 nil。"
  "ename 列表或 nil"
  "(@arch:ai-opening '(0 0) '(1200 600) nil)"
  (if (or (null pt1) (null pt2))
      (progn (princ "at-arch: 开洞线 - 缺少角点") nil)
      (progn
        (setq lay (@arch:extra-layer layer)
              x1 (min (car pt1) (car pt2)) y1 (min (cadr pt1) (cadr pt2))
              x2 (max (car pt1) (car pt2)) y2 (max (cadr pt1) (cadr pt2)))
        (if (or (<= (- x2 x1) 0) (<= (- y2 y1) 0))
            (progn (princ "at-arch: 开洞线 - 矩形无效") nil)
            (progn
              (setq ents (list (@arch:extra-rect (list x1 y1) (list x2 y2) lay)))
              (setq e (at-arch:line (list x1 y1) (list x2 y2) lay nil))
              (if e (setq ents (cons e ents)))
              (setq e (at-arch:line (list x1 y2) (list x2 y1) lay nil))
              (if e (setq ents (cons e ents)))
              (vl-remove nil (reverse ents)))))))

(@:add-menus
 '(("建筑3"
    ("楼梯线" "(@arch:stairs)")
    ("开洞线" "(@arch:opening)"))))

(defun @arch:stairs (/ p w run n a)
  (setq p (getpoint "\n楼梯起步角点: "))
  (if p
      (progn
        (setq w (getdist p "\n梯段宽 <1200>: "))
        (setq run (getdist p "\n梯段长 <3000>: "))
        (setq n (getint "\n踏步数 <10>: "))
        (setq a (getangle p "\n旋转角 <0>: "))
        (@arch:ai-stairs p (if w w 1200.0) (if run run 3000.0)
                         (if n n 10) (if a a 0.0) nil)))
  (princ))

(defun @arch:opening (/ p1 p2)
  (setq p1 (getpoint "\n洞口第一角点: "))
  (if p1
      (progn
        (setq p2 (getcorner p1 "\n洞口对角点: "))
        (if p2 (@arch:ai-opening p1 p2 nil))))
  (princ))

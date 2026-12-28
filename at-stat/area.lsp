;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-stat 面积统计（area）
;; 面积标注 / 点选标面积 / 房间墙面面积统计 / 标准层面积分摊表 / 苗木统计表
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ---------- 周长/几何 ----------

(defun at-stat:hatch-perimeter (ent / ed inb cur start len s)
  "HATCH 周长：各边界路径直线段求和（凸度忽略，近似值）。"
  "周长；解析失败返回 nil"
  "示例: (at-stat:hatch-perimeter (car (entsel)))"
  (setq ed (entget ent) inb nil cur nil start nil len 0.0)
  (foreach s ed
    (cond
     ((= 72 (car s))
      (if (and inb cur start)
          (setq len (+ len (distance cur start))))
      (setq inb t cur nil start nil))
     ((and inb (member (car s) '(10 11 12)))
      (if (null cur)
          (progn
            (setq cur (cdr s))
            (setq start (cdr s)))
          (progn
            (setq len (+ len (distance cur (cdr s))))
            (setq cur (cdr s)))))))
  (if inb
      (progn
        (if (and cur start)
            (setq len (+ len (distance cur start))))
        len)
      nil))

(defun at-stat:ent-perimeter (ent / r)
  "封闭实体周长：多段线/样条/圆/弧/椭圆用 vlax-curve；
  SOLID/3DFACE 按边求和；HATCH 按边界路径解析（近似）；REGION 尝试采样。"
  "周长；非封闭或出错返回 nil"
  "示例: (at-stat:ent-perimeter (car (entsel)))"
  (if (not (at-stat:closed-p ent))
      nil
      (cond
       ((member (entity:getdxf ent 0)
                '("LWPOLYLINE" "POLYLINE" "SPLINE" "CIRCLE" "ARC" "ELLIPSE"))
        (if (setq r (vl-catch-all-apply 'curve:length (list ent)))
            (if (numberp r) r nil)
            nil))
       ((or (= "SOLID" (entity:getdxf ent 0))
            (= "3DFACE" (entity:getdxf ent 0)))
        (+ (distance (entity:getdxf ent 10) (entity:getdxf ent 11))
           (distance (entity:getdxf ent 11) (entity:getdxf ent 12))
           (distance (entity:getdxf ent 12) (entity:getdxf ent 13))
           (distance (entity:getdxf ent 13) (entity:getdxf ent 10))))
       ((= "HATCH" (entity:getdxf ent 0))
        (at-stat:hatch-perimeter ent))
       (t
        (if (setq r (vl-catch-all-apply 'curve:length (list ent)))
            (if (numberp r) r nil)
            nil)))))

;; ---------- 面积标注 ----------

(defun at-stat:mark-areas (ents factor layer / res ent a pt te)
  "面积标注：为 ents 中每个封闭实体在其中心绘制面积文字（面积 × factor）。
  ents: 图元列表；factor: 换算系数（nil = 0.0001）；
  layer: 文字图层（nil = 当前图层）。"
  "((实体 面积 文字图元) ...) 列表"
  "示例: (at-stat:mark-areas (at-stat:all-closed-ents) 0.0001 \"STAT\")"
  (if (null factor) (setq factor 0.0001))
  (if (null entity:make-text) (require 'entity:*))
  (setq res nil)
  (foreach ent ents
    (if (and (at-stat:closed-p ent) (setq a (at-stat:ent-area ent)))
        (progn
          (setq pt (at-stat:centroid ent))
          (setq te (entity:make-text (at-stat:fmt (* a factor) 4)
                                      pt (@:scale 2.5) 0 1.0 0 "M"))
          (if te
              (progn
                (if layer (at-stat:ent-layer te layer))
                (setq res (cons (list ent a te) res)))))))
  (reverse res))

(defun at-stat:area-text (/ ents factor layer)
  "面积标注：选择封闭实体后，在其中心绘制面积（×换算系数）文字。"
  ""
  ""
  (setq ents (at-stat:pick-ents "选择封闭实体: "
              '((0 . "LWPOLYLINE,POLYLINE,HATCH,SOLID,3DFACE,REGION,SPLINE,ELLIPSE"))))
  (if ents
      (progn
        (setq factor (getreal "\n面积换算系数(0.0001=mm2→m2)<0.0001>: "))
        (setq layer (getstring t "\n文字图层<当前>: "))
        (if (null std:startundo) (require 'std:*))
        (std:startundo *doc*)
        (at-stat:mark-areas ents (if factor factor 0.0001)
                              (if (> (strlen layer) 0) layer nil))
        (std:endundo *doc*)))
  (princ))

(defun at-stat:ai-area-text (ents factor layer / res)
  "AI 调用入口：面积标注（中心绘制面积文字），无交互、不弹窗。
  ents: 封闭实体列表（选择集或 ename 列表）；factor: 换算系数（nil = 0.0001）；
  layer: 文字图层（nil = 当前图层）。
  return: ((实体 面积 文字图元) ...) 列表；无封闭实体返回 nil。
  示例: (at-stat:ai-area-text (at-stat:all-closed-ents) 0.0001 \"STAT\")"
  (setq res (at-stat:mark-areas (at-stat:to-ents ents) factor layer))
  (if res res nil))

;; ---------- 点选标面积 ----------

(defun at-stat:mark-point-areas (pts factor layer / res pt ent a te)
  "点选标面积：为每个点找包含它的闭合边界，在点处绘制面积文字（× factor）。
  pts: 点列表；factor: 换算系数（nil = 0.0001）；layer: 文字图层（nil = 当前）。"
  "((点 面积 边界图元 文字图元) ...) 列表"
  "示例: (at-stat:mark-point-areas '((5000 4000)) 0.0001 nil)"
  (if (null factor) (setq factor 0.0001))
  (if (null entity:make-text) (require 'entity:*))
  (setq res nil)
  (foreach pt pts
    (if (and (setq ent (at-stat:find-boundary pt nil))
             (setq a (at-stat:ent-area ent)))
        (progn
          (setq te (entity:make-text (at-stat:fmt (* a factor) 4)
                                      pt (@:scale 2.5) 0 1.0 0 "M"))
          (if te
              (progn
                (if layer (at-stat:ent-layer te layer))
                (setq res (cons (list pt a ent te) res)))))))
  (reverse res))

(defun at-stat:point-area (/ pts factor layer p)
  "点选标面积：逐个点选区域内部，自动找包含边界并标注面积（Esc 结束）。"
  ""
  ""
  (setq pts nil)
  (while (setq p (getpoint "\n点选区域内一点(Esc结束): "))
    (setq pts (cons p pts)))
  (if pts
      (progn
        (setq factor (getreal "\n面积换算系数(0.0001=mm2→m2)<0.0001>: "))
        (setq layer (getstring t "\n文字图层<当前>: "))
        (if (null std:startundo) (require 'std:*))
        (std:startundo *doc*)
        (at-stat:mark-point-areas (reverse pts) (if factor factor 0.0001) layer)
        (std:endundo *doc*)))
  (princ))

(defun at-stat:ai-point-area (pts factor layer / res)
  "AI 调用入口：点选标面积（点所在闭合边界的面积），无交互、不弹窗。
  pts: 点列表（每点位于一个封闭区域内）；factor: 换算系数（nil = 0.0001）；
  layer: 文字图层（nil = 当前图层）。
  return: ((点 面积 边界图元 文字图元) ...) 列表；未找到边界返回 nil。
  示例: (at-stat:ai-point-area '((5000 4000) (9000 6000)) 0.0001 nil)"
  (setq res (at-stat:mark-point-areas pts factor layer))
  (if res res nil))

;; ---------- 房间墙面面积统计 ----------

(defun at-stat:wall-area-data (rooms height openings
                                 / res i ent a p o ow total-a total-w row b)
  "房间墙面面积统计数据：每个房间墙面面积 = 周长 × 层高。
  rooms: 封闭房间图元列表；height: 层高（nil = 3000）；
  openings: 洞口图元列表（LINE/曲线取长度，INSERT 取包围盒 X 宽），nil = 无洞口。
  返回: 二维矩阵 ((编号 面积 墙面面积) ... 洞口扣除行 合计行)。"
  "二维矩阵"
  "示例: (at-stat:wall-area-data (at-stat:all-closed-ents) 3000 nil)"
  (if (null height) (setq height 3000.0))
  (setq res nil i 1)
  (foreach ent rooms
    (if (and (at-stat:closed-p ent)
             (setq a (at-stat:ent-area ent))
             (setq p (at-stat:ent-perimeter ent)))
        (progn
          (setq res (cons (list (strcat "房间 " (itoa i)) a (* p height)) res))
          (setq i (1+ i)))))
  (setq res (reverse res))
  (if (= 0 (length res))
      nil
      (progn
        (setq total-a 0.0 total-w 0.0)
        (foreach row res
          (setq total-a (+ total-a (cadr row))
                total-w (+ total-w (caddr row))))
        (setq o 0.0)
        (if openings
            (foreach ent openings
              (cond
               ((null ent) nil)
               ((= "INSERT" (entity:getdxf ent 0))
                (if (setq b (entity:getbox ent 0))
                    (setq o (+ o (- (car (cadr b)) (car (car b)))))))
               (t
                (if (setq ow (at-stat:ent-length ent))
                    (setq o (+ o ow))))))
            nil)
        (if (> o 0.0)
            (progn
              (setq res (append res (list (list "洞口扣除" 0.0 (- (* o height))))))
              (setq total-w (- total-w (* o height)))))
        (append res (list (list "合计" total-a total-w))))))

(defun at-stat:wall-area (/ rooms height openings data pt)
  "房间墙面面积统计：选择房间与洞口，按周长×层高统计各房间墙面面积并绘制表格。"
  ""
  ""
  (setq rooms (at-stat:pick-ents "选择房间(封闭轮廓): "
               '((0 . "LWPOLYLINE,POLYLINE,HATCH,SOLID,3DFACE,REGION,SPLINE,ELLIPSE"))))
  (if rooms
      (progn
        (setq height (getreal "\n层高<3000>: "))
        (if (setq openings
                 (ssget "\n选择洞口(门窗/线段, Esc跳过): "
                       '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,SPLINE,ELLIPSE,INSERT"))))
            (setq openings (at-stat:ss-ents openings)))
        (setq data (at-stat:wall-area-data rooms (if height height 3000.0) openings))
        (if (and data (setq pt (getpoint "\n指定表格插入点: ")))
            (at-stat:make-table "房间墙面面积统计表"
                                  '("房间" "面积" "墙面面积")
                                  data pt))))
  (princ))

(defun at-stat:ai-wall-area (ents height / data)
  "AI 调用入口：房间墙面面积统计（墙面面积=周长×层高），无交互、不弹窗。
  ents: 封闭房间图元列表（选择集或 ename 列表）；height: 层高（nil = 3000）。
  return: 二维矩阵 ((房间编号 面积 墙面面积) ... 合计行)；无有效房间返回 nil。
  示例: (at-stat:ai-wall-area (at-stat:all-closed-ents) 3000)"
  (setq data (at-stat:wall-area-data (at-stat:to-ents ents) height nil))
  (if data data nil))

;; ---------- 标准层面积分摊表 ----------

(defun at-stat:area-mode-normalize (mode / s)
  "归一化面积分摊方式：area 按面积比 / households 按户数比 / custom 自定义系数。
  mode: 字符串或符号，支持中文别名（面积比/户数比/自定义系数），nil/未知按 area。"
  "字符串 \"area\"/\"households\"/\"custom\""
  "示例: (at-stat:area-mode-normalize \"户数比\") => \"households\""
  (setq s (cond ((null mode) "")
                ((eq 'str (type mode)) (strcase (at-stat:trim mode)))
                ((eq 'sym (type mode)) (strcase (vl-symbol-name mode)))
                (t "")))
  (cond
    ((member s '("HOUSEHOLDS" "HOUSEHOLD" "HOUSE" "HH"
                 "户数" "户数比" "按户数比"))
     "households")
    ((member s '("CUSTOM" "COEFF" "COEFFICIENT" "COEF"
                 "系数" "自定义系数" "按系数"))
     "custom")
    (t "area")))

(defun at-stat:area-weight (weights idx / w)
  "取分摊基数列表 weights 的第 idx 项（缺省/非数/负数按 1.0）。"
  "数值"
  "示例: (at-stat:area-weight '(2 3) 1) => 3"
  (setq w (nth idx weights))
  (if (and (numberp w) (>= w 0.0)) w 1.0))

(defun at-stat:area-alloc-rows (areas shared-area mode weights
                                 / mode2 res total wsum i row w rows)
  "纯计算：对 ((名称 面积) ...) 按分摊方式计算分摊结果矩阵。
  shared-area: 分摊面积合计；mode: area/households/custom（见 area-mode-normalize）；
  weights: 与 areas 对齐的户数/系数列表（缺省按 1，area 模式忽略）。
  分摊面积 = 原面积 + 分摊面积合计 × (本区域基数 / 基数合计)。
  返回: ((名称 面积 分摊面积) ... 合计行)；空输入、面积合计为 0 或基数合计为 0 返回 nil。"
  "二维矩阵或 nil"
  "示例: (at-stat:area-alloc-rows '(("A" 100.0) ("B" 300.0)) 40.0 \"households\" '(1 3))"
  (if (null shared-area) (setq shared-area 0.0))
  (if (null areas)
      nil
      (progn
        (setq mode2 (at-stat:area-mode-normalize mode)
              res nil i 0 total 0.0 wsum 0.0)
        (foreach r areas
          (setq w (if (= mode2 "area")
                      (cadr r)
                      (at-stat:area-weight weights i)))
          (setq res (cons (list (car r) (cadr r) w) res)
                total (+ total (cadr r))
                wsum (+ wsum w)
                i (1+ i)))
        (if (or (= 0.0 total) (= 0.0 wsum))
            nil
            (progn
              (setq rows
                    (mapcar (function (lambda (r)
                                        (list (car r) (cadr r)
                                              (+ (cadr r)
                                                 (* shared-area
                                                    (/ (caddr r) wsum))))))
                            (reverse res)))
              (append rows (list (list "合计" total (+ total shared-area)))))))))

(defun at-stat:area-allocate-data (pts shared-area mode weights
                                    / res wres i idx pt ent a rows w)
  "面积分摊多方案数据：每点识别一个封闭区域（最内层边界），
  支持按面积比/户数比/自定义系数分摊 shared-area。
  pts: 点列表（每个区域取一点）；shared-area: 分摊面积合计（nil = 0）；
  mode: \"area\"（默认）/\"households\"/\"custom\"（见 area-mode-normalize）；
  weights: 与 pts 对齐的户数或系数列表（custom/households 模式使用，缺省按 1）。
  返回: 二维矩阵 ((编号 面积 分摊面积) ... 合计行)；未找到区域或基数合计 0 返回 nil。"
  "二维矩阵"
  "示例: (at-stat:area-allocate-data '((5000 4000) (9000 6000)) 20.0 \"custom\" '(1 2))"
  (if (null shared-area) (setq shared-area 0.0))
  (setq res nil wres nil i 1 idx 0)
  (foreach pt pts
    (if (and (setq ent (at-stat:find-boundary pt nil))
             (setq a (at-stat:ent-area ent)))
        (progn
          (setq res (cons (list (strcat "区域 " (itoa i)) a) res)
                w (at-stat:area-weight weights idx)
                wres (cons w wres)
                i (1+ i))))
    (setq idx (1+ idx)))
  (if (= 0 (length res))
      nil
      (setq rows (at-stat:area-alloc-rows (reverse res) shared-area mode
                                           (reverse wres)))))

(defun at-stat:area-analyze-data (pts shared-area / )
  "标准层面积分摊数据：每点识别一个封闭区域（最内层边界），
  分摊面积(shared-area)按各区域面积占总面积比例分配（旧签名，保持兼容；
  多方案请用 at-stat:area-allocate-data）。
  pts: 点列表（每个区域取一点）；shared-area: 分摊面积合计（nil = 0）。
  返回: 二维矩阵 ((编号 面积 分摊面积) ... 合计行)；未找到区域返回 nil。"
  "二维矩阵"
  "示例: (at-stat:area-analyze-data '((5000 4000) (9000 6000)) 20.0)"
  (at-stat:area-allocate-data pts shared-area "area" nil))

(defun at-stat:area-analyze (/ pts shared mode weights i p w data pt title)
  "标准层面积分摊表：逐点选各区域，选择分摊方式（面积比/户数比/自定义系数），
  计算各区域面积与分摊面积，绘制表格。"
  ""
  ""
  (setq pts nil)
  (while (setq p (getpoint "\n在每个区域内点选一点(Esc结束): "))
    (setq pts (cons p pts)))
  (if pts
      (progn
        (setq shared (getreal "\n需分摊的面积合计(0=无)<0>: "))
        (initget "A H C")
        (setq mode (getkword "\n分摊方式 [按面积比(A)/按户数比(H)/自定义系数(C)]<A>: "))
        (if (null mode) (setq mode "A"))
        (setq weights nil i 1)
        (if (= "H" mode)
            (progn
              (foreach p (reverse pts)
                (setq w (getreal (strcat "\n第 " (itoa i) " 个区域户数<1>: ")))
                (setq weights (cons (if (and (numberp w) (>= w 0.0)) w 1.0) weights)
                      i (1+ i)))
              (setq weights (reverse weights)))
            (if (= "C" mode)
                (progn
                  (foreach p (reverse pts)
                    (setq w (getreal (strcat "\n第 " (itoa i) " 个区域分摊系数<1>: ")))
                    (setq weights (cons (if (and (numberp w) (>= w 0.0)) w 1.0) weights)
                          i (1+ i)))
                  (setq weights (reverse weights)))))
        (setq title (cond ((= "H" mode) "标准层面积分摊表(按户数比)")
                          ((= "C" mode) "标准层面积分摊表(自定义系数)")
                          (t "标准层面积分摊表")))
        (setq data (at-stat:area-allocate-data
                       (reverse pts) (if shared shared 0.0)
                       (cond ((= "H" mode) "households")
                             ((= "C" mode) "custom")
                             (t "area"))
                       weights))
        (if (and data (setq pt (getpoint "\n指定表格插入点: ")))
            (at-stat:make-table title
                                  '("区域" "面积" "分摊面积")
                                  data pt))))
  (princ))

(defun at-stat:ai-area-analyze (zones shared-area table / data mx my p)
  "AI 调用入口：标准层面积分摊表（分摊面积按比例分配），无交互、不弹窗。
  zones: 点列表（每点位于一个封闭区域内）；shared-area: 分摊面积合计（nil = 0）；
  table: t = 在图纸左下角附近额外绘制表格。
  return: 二维矩阵 ((编号 面积 分摊面积) ... 合计行)；未找到区域返回 nil。
  示例: (at-stat:ai-area-analyze '((5000 4000) (9000 6000)) 20.0 nil)"
  (setq data (at-stat:area-analyze-data zones shared-area))
  (if (and table data)
      (progn
        (setq mx 1e9 my 1e9)
        (foreach p zones
          (if (< (car p) mx) (setq mx (car p)))
          (if (< (cadr p) my) (setq my (cadr p))))
        (at-stat:make-table "标准层面积分摊表"
                              '("区域" "面积" "分摊面积")
                              data
                              (list mx (- my (* 2.0 (@:scale 3.5))))))
      nil)
  (if data data nil))

(defun at-stat:ai-area-allocate (zones shared-area opts
                                  / mode weights table data mx my p)
  "AI 调用入口：标准层面积分摊表（多方案），无交互、不弹窗。
  zones: 点列表（每点位于一个封闭区域内）；shared-area: 分摊面积合计（nil = 0）；
  opts: alist（可 nil），支持 mode（\"area\" 默认按面积比 / \"households\" 按户数比 /
        \"custom\" 按自定义系数，也接受中文别名）、weights（与 zones 对齐的
        户数或系数列表，缺省按 1）、table（t = 在图纸左下角附近额外绘制表格）。"
  "二维矩阵 ((编号 面积 分摊面积) ... 合计行)（table=t 时先绘制表格再返回）；
未找到有效区域、面积合计为 0 或基数合计为 0 返回 nil。"
  "(at-stat:ai-area-allocate '((5000 4000) (9000 6000)) 20.0 '((mode . \"households\") (weights . (2 3))))"
  (setq mode (at-stat:--ap-opt opts 'mode "area")
        weights (at-stat:--ap-opt opts 'weights nil)
        table (at-stat:--ap-opt opts 'table nil))
  (setq data (at-stat:area-allocate-data zones shared-area mode weights))
  (if (and table data)
      (progn
        (setq mx 1e9 my 1e9)
        (foreach p zones
          (if (< (car p) mx) (setq mx (car p)))
          (if (< (cadr p) my) (setq my (cadr p))))
        (at-stat:make-table "标准层面积分摊表"
                              '("区域" "面积" "分摊面积")
                              data
                              (list mx (- my (* 2.0 (@:scale 3.5))))))
      nil)
  (if data data nil))

;; ---------- 苗木统计表 ----------

(defun at-stat:mmtj-str-cmp (a b / i n ca cb res sa sb)
  "字典序比较两字符串：a<b 返回 -1，相等 0，a>b 返回 1。"
  "整数 -1/0/1"
  "示例: (at-stat:mmtj-str-cmp \"A\" \"B\") => -1"
  (setq sa (if (and a (= 'str (type a))) a "")
        sb (if (and b (= 'str (type b))) b "")
        n (min (strlen sa) (strlen sb))
        i 1
        res nil)
  (while (and (<= i n) (null res))
    (setq ca (ascii (substr sa i 1))
          cb (ascii (substr sb i 1)))
    (cond ((< ca cb) (setq res -1))
          ((> ca cb) (setq res 1))
          (t (setq i (1+ i)))))
  (cond (res res)
        ((< (strlen sa) (strlen sb)) -1)
        ((> (strlen sa) (strlen sb)) 1)
        (t 0)))

(defun at-stat:mmtj-tags-normalize (tags / res)
  "归一化苗木属性标签参数：nil→nil；字符串→单标签列表；
  符号 all/t→'all（自动收集块上出现的全部属性）；列表→字符串标签列表（去空）。"
  "标签列表 / 'all / nil"
  "示例: (at-stat:mmtj-tags-normalize \"规格\") => (\"规格\")"
  (cond
   ((null tags) nil)
   ((eq tags t) 'all)
   ((and (eq 'sym (type tags)) (= "ALL" (strcase (vl-symbol-name tags)))) 'all)
   ((eq 'str (type tags))
    (if (= "" (at-stat:trim tags)) nil (list (at-stat:trim tags))))
   ((listp tags)
    (progn
      (setq res nil)
      (foreach x tags
        (cond
         ((eq 'str (type x))
          (if (/= "" (at-stat:trim x)) (setq res (cons (at-stat:trim x) res))))
         ((eq 'sym (type x))
          (setq res (cons (vl-symbol-name x) res)))))
      (reverse res)))
   (t nil)))

(defun at-stat:mmtj-attr-val (attrs tag / tn cn found)
  "从属性 alist 按标签取属性值（标签大小写不敏感，值去两端空白）；无此属性返回 \"\"。"
  "字符串"
  "示例: (at-stat:mmtj-attr-val '((\"规格\" . \"Φ15\")) \"规格\") => \"Φ15\""
  (setq tn (strcase (if (and tag (= 'str (type tag))) tag "")))
  (foreach p attrs
    (if (and (consp p) (null found))
        (progn
          (setq cn (strcase (if (and (car p) (= 'str (type (car p)))) (car p) "")))
          (if (= tn cn)
              (setq found (if (and (cdr p) (= 'str (type (cdr p))))
                               (at-stat:trim (cdr p))
                               ""))))))
  (if found found ""))

(defun at-stat:mmtj-collect-tags (rows / res dup tag)
  "收集行数据中出现的全部属性标签（去重、保持首次出现顺序）。"
  "字符串列表"
  "示例: (at-stat:mmtj-collect-tags '((\"香樟\" ((\"规格\" . \"Φ15\")))))"
  (setq res nil)
  (foreach r rows
    (foreach p (cadr r)
      (if (and (consp p) (car p))
          (progn
            (setq tag (if (= 'str (type (car p)))
                          (car p)
                          (vl-princ-to-string (car p)))
                  dup nil)
            (foreach s res
              (if (= (strcase s) (strcase tag)) (setq dup t)))
            (if (null dup) (setq res (cons tag res)))))))
  (reverse res))

(defun at-stat:mmtj-group (rows tags / real-tags res rec key vals attrs name out)
  "纯函数：按块名 + 属性值分组计数。
  rows: ((块名 属性alist) ...)；tags: 属性标签列表，nil=仅按块名，'all/t=自动收集所有属性。
  返回：tags 为 nil 时 ((名称 数量) ...)（按数量降序）；
        否则 ((名称 值1 ... 值n 数量) ...)（按块名+属性值字典序）。"
  "二维矩阵或 nil"
  "示例: (at-stat:mmtj-group '((\"香樟\" ((\"规格\" . \"Φ15\")))) '(\"规格\"))"
  (setq real-tags (at-stat:mmtj-tags-normalize tags))
  (if (eq real-tags 'all)
      (setq real-tags (at-stat:mmtj-collect-tags rows)))
  (setq res nil)
  (foreach r rows
    (setq name (car r)
          attrs (cadr r)
          vals (if real-tags
                   (mapcar (function (lambda (tg) (at-stat:mmtj-attr-val attrs tg)))
                           real-tags)
                   nil)
          key (if (and name (= 'str (type name))) name (if name (vl-princ-to-string name) "")))
    (foreach v vals (setq key (strcat key "\t" v)))
    (if (setq rec (assoc key res))
        (setq res (subst (list key name vals (1+ (nth 3 rec))) rec res))
        (setq res (cons (list key name vals 1) res))))
  (if res
      (progn
        (if real-tags
            (setq res (sort res (function (lambda (a b) (< (at-stat:mmtj-str-cmp (car a) (car b)) 0)))))
            (setq res (sort res (function (lambda (a b) (> (nth 3 a) (nth 3 b)))))))
        (setq out nil)
        (foreach rec res
          (setq out (cons (if real-tags
                              (append (list (nth 1 rec)) (nth 2 rec) (list (nth 3 rec)))
                              (list (nth 1 rec) (nth 3 rec)))
                          out)))
        (reverse out))
      nil))

(defun at-stat:mmtj-attrs (ent / e d res tag val)
  "读取 INSERT 的属性 alist（((标签 . 值) ...)），无属性或非 INSERT 返回 nil。"
  "属性 alist 或 nil"
  "示例: (at-stat:mmtj-attrs (car (entsel)))"
  (if (= "INSERT" (entity:getdxf ent 0))
      (progn
        (setq e (entnext ent))
        (while (and e (= "ATTRIB" (entity:getdxf e 0)))
          (setq d (entget e)
                tag (cdr (assoc 2 d))
                val (cdr (assoc 1 d)))
          (if tag
              (setq res (cons (cons tag
                                    (at-stat:trim (if (= 'str (type val)) val "")))
                              res)))
          (setq e (entnext e)))))
  (if res (reverse res) nil))

(defun at-stat:mmtj-area-row (label a ncol / blank i)
  "构造苗木表的面积追加行：首列 label、末列 a，中间以空串补足到 ncol 列。"
  "行列表"
  "示例: (at-stat:mmtj-area-row \"指定面积\" 100.0 4) => (\"指定面积\" \"\" \"\" 100.0)"
  (if (or (null ncol) (< ncol 2)) (setq ncol 2))
  (setq blank nil i 2)
  (while (< i ncol)
    (setq blank (cons "" blank) i (1+ i)))
  (append (list label) blank (list a)))

(defun at-stat:mmtj-data (names tags / rows ent name)
  "苗木统计数据：全图 INSERT 按名称（可选按块属性分组）计数。
  names: 块名列表，nil = 全部块；
  tags: 属性标签列表（如 '(\"规格\" \"胸径\")，nil = 仅按块名，'all/t = 所有属性）。"
  "二维矩阵: 仅按名称时 ((名称 数量) ...)（数量降序）；
  按属性分组时 ((名称 规格... 数量) ...)（名称+属性字典序）"
  "示例: (at-stat:mmtj-data '(\"香樟\" \"银杏\")) / (at-stat:mmtj-data nil '(\"规格\" \"胸径\"))"
  (if (null block:get-effectivename) (require 'block:*))
  (setq rows nil)
  (foreach ent (at-stat:ss-ents (ssget "x" '((0 . "INSERT"))))
    (setq name (block:get-effectivename ent))
    (if (or (null names) (member name names))
        (setq rows (cons (list name (at-stat:mmtj-attrs ent)) rows))))
  (at-stat:mmtj-group rows tags))

(defun at-stat:mmtj (/ mode all names tags attrmode area-ent data header pt ent a ncol)
  "苗木统计表：全图按名称（或全部）统计苗木数量，可按块属性（规格/胸径）分组，可加指定面积行，绘制表格。"
  ""
  ""
  (setq mode (getkword "\n统计范围 [全部块(A)/按名称(N)]<A>: " "A N"))
  (setq names nil all t)
  (if (= "N" mode)
      (progn
        (setq all nil)
        (setq names (at-stat:split-str
                     (getstring t "\n输入苗木块名(逗号分隔): ") ","))
        (if (null names) (princ "\nat-stat: 未输入块名，取消。")))
      nil)
  (if (or all (not (null names)))
      (progn
        (setq attrmode (getkword "\n按块属性分组 [不分组(N)/规格+胸径(S)/自定义(C)]<N>: " "N S C")
              tags nil)
        (cond
         ((= "S" attrmode) (setq tags '("规格" "胸径")))
         ((= "C" attrmode)
          (setq tags (at-stat:mmtj-tags-normalize
                      (at-stat:split-str
                       (getstring t "\n输入属性标签(逗号分隔): ") ",")))))
        (if (setq ent
                 (cadr (entsel "\n指定面积的封闭实体(Esc跳过): "
                          '((0 . "LWPOLYLINE,POLYLINE,HATCH,SOLID,3DFACE,REGION,SPLINE,ELLIPSE")))))
            (setq area-ent ent))
        (setq header (append '("名称") (if (listp tags) tags nil) '("数量"))
              ncol (length header)
              data (at-stat:mmtj-data (if all nil names) tags))
        (if (and area-ent (at-stat:closed-p area-ent)
                 (setq a (at-stat:ent-area area-ent)))
            (setq data (append data (list (at-stat:mmtj-area-row "指定面积" a ncol)))))
        (if (and data (setq pt (getpoint "\n指定表格插入点: ")))
            (at-stat:make-table "苗木统计表" header data pt))))
  (princ))

(defun at-stat:ai-mmtj (blk-names area-ent opts / tags data a ncol)
  "AI 调用入口：苗木统计表（全图按名称计数，可按块属性分组），无交互、不弹窗。
  blk-names: 苗木块名列表（nil = 全部块）；
  area-ent: 指定面积的封闭实体（追加\"指定面积\"行，nil = 不追加）；
  opts: 选项 alist（可 nil），键 attrs = 属性标签列表（如 '(\"规格\" \"胸径\")）/
        单个标签字符串 / 'all 或 t（自动收集块上全部属性）；nil = 仅按块名（旧行为）。
  return: 二维矩阵；仅按名称时 ((名称 数量) ...)；按属性分组时
          ((名称 规格... 数量) ...)；追加指定面积行时首列\"指定面积\"、末列面积；
          无数据返回 nil。
  示例: (at-stat:ai-mmtj '(\"香樟\" \"银杏\") nil)
        (at-stat:ai-mmtj nil nil '((attrs . (\"规格\" \"胸径\"))))"
  (setq tags (at-stat:mmtj-tags-normalize (at-stat:--ap-opt opts 'attrs nil))
        data (at-stat:mmtj-data blk-names tags))
  (if (and area-ent (at-stat:closed-p area-ent)
           (setq a (at-stat:ent-area area-ent)))
      (progn
        (setq ncol (if (and data (car data))
                       (length (car data))
                       (if (listp tags) (+ 2 (length tags)) 2)))
        (setq data (append data (list (at-stat:mmtj-area-row "指定面积" a ncol))))))
  (if data data nil))

;; ---------- 闭合多段线批量面积+周长标注 ----------

(defun at-stat:--ap-opt-pair (opts key / kn p res cn)
  "读取 alist 选项（支持符号/字符串键，大小写不敏感），返回 (key . value) 或 nil。"
  "list 或 nil"
  "(at-stat:--ap-opt-pair '((area-factor . 0.0001)) 'area-factor)"
  (setq kn (strcase (cond ((eq 'sym (type key)) (vl-symbol-name key))
                          ((eq 'str (type key)) key)
                          (t ""))))
  (if (listp opts)
      (foreach p opts
        (if (and (consp p) (null res))
            (progn
              (setq cn (cond ((eq 'sym (type (car p))) (vl-symbol-name (car p)))
                             ((eq 'str (type (car p))) (car p))
                             (t "")))
              (if (= kn (strcase cn)) (setq res p))))))
  res)

(defun at-stat:--ap-opt (opts key default / p)
  "读取 alist 选项值；未提供时返回 default。"
  "任意值"
  "(at-stat:--ap-opt '((area-prec . 2)) 'area-prec 4)"
  (setq p (at-stat:--ap-opt-pair opts key))
  (if p (cdr p) default))

(defun at-stat:--ap-box (ent / b pts vs)
  "取图元包围盒 (x1 y1 x2 y2)；失败时从多段线顶点求包围盒。"
  "四元列表或 nil"
  "(at-stat:--ap-box (car (entsel)))"
  (setq b (vl-catch-all-apply 'entity:getbox (list ent 0)))
  (cond
    ((and (not (vl-catch-all-error-p b))
          (listp b) (= 2 (length b))
          (listp (car b)) (listp (cadr b)))
     (list (car (car b)) (cadr (car b)) (car (cadr b)) (cadr (cadr b))))
    (t
     (setq vs (at-stat:pline-verts ent))
     (if vs
         (progn
           (setq pts (mapcar 'car vs))
           (list (apply 'min (mapcar 'car pts))
                 (apply 'min (mapcar 'cadr pts))
                 (apply 'max (mapcar 'car pts))
                 (apply 'max (mapcar 'cadr pts))))
         nil))))

(defun at-stat:--ap-ensure-layer (name / r)
  "确保图层存在（不切换当前层）；成功返回 T，失败返回 nil。"
  "T 或 nil"
  "(at-stat:--ap-ensure-layer \"ROOM-AREA\")"
  (if (or (null name) (not (stringp name)) (= name ""))
      nil
      (progn
        (if (null (tblobjname "layer" name))
            (progn
              (if (null layer:make) (require 'layer:*))
              (setq r (vl-catch-all-apply 'layer:make
                                          (list name 7 "Continuous" 0)))
              (if (null (tblobjname "layer" name))
                  (vl-catch-all-apply
                   'entmakex
                   (list (list '(0 . "LAYER")
                               '(100 . "AcDbSymbolTableRecord")
                               '(100 . "AcDbLayerTableRecord")
                               (cons 2 name)
                               '(70 . 0)
                               '(62 . 7)
                               '(6 . "Continuous")))))))
        (if (tblobjname "layer" name) T nil))))

(defun at-stat:--ap-inside-pt (ent cen box h / cx cy x1 y1 x2 y2 vs n i p1 p2 len maxlen mid ang res cand)
  "在闭合轮廓内选择文字锚点：centroid → 包围盒中心 → 最长边内偏 → 象限采样。"
  "点坐标"
  "(at-stat:--ap-inside-pt (car (entsel)) '(0 0 0) '(0 0 10 10) 2.0)"
  (if (at-stat:pt-in-ent-p cen ent)
      cen
      (progn
        (setq x1 (car box) y1 (cadr box) x2 (caddr box) y2 (cadddr box)
              cx (/ (+ x1 x2) 2.0) cy (/ (+ y1 y2) 2.0)
              res nil)
        (if (at-stat:pt-in-ent-p (list cx cy 0.0) ent)
            (setq res (list cx cy 0.0)))
        ;; 最长边中点向两侧法向偏移
        (if (null res)
            (progn
              (setq vs (mapcar 'car (at-stat:pline-verts ent))
                    n (length vs) i 0 maxlen 0.0 mid nil ang 0.0)
              (while (< i n)
                (setq p1 (nth i vs)
                      p2 (nth (mod (1+ i) n) vs)
                      len (distance p1 p2))
                (if (> len maxlen)
                    (setq maxlen len
                          mid (list (/ (+ (car p1) (car p2)) 2.0)
                                    (/ (+ (cadr p1) (cadr p2)) 2.0) 0.0)
                          ang (angle p1 p2)))
                (setq i (1+ i)))
              (if mid
                  (foreach dist (list h (* 0.5 h) (* 0.25 h))
                    (if (and (null res) (numberp dist) (> dist 0.0))
                        (foreach sgn '(1.0 -1.0)
                          (if (null res)
                              (progn
                                (setq cand (polar mid
                                                  (+ ang (* sgn (/ pi 2.0)))
                                                  dist))
                                (if (at-stat:pt-in-ent-p cand ent)
                                    (setq res cand))))))))))
        ;; 象限采样点
        (if (null res)
            (foreach cand (list (list (+ cx (/ (- x2 x1) 4.0))
                                      (+ cy (/ (- y2 y1) 4.0)) 0.0)
                                (list (- cx (/ (- x2 x1) 4.0))
                                      (+ cy (/ (- y2 y1) 4.0)) 0.0)
                                (list (+ cx (/ (- x2 x1) 4.0))
                                      (- cy (/ (- y2 y1) 4.0)) 0.0)
                                (list (- cx (/ (- x2 x1) 4.0))
                                      (- cy (/ (- y2 y1) 4.0)) 0.0))
              (if (and (null res) (at-stat:pt-in-ent-p cand ent))
                  (setq res cand))))
        (if res
            res
            (progn
              (princ "\nat-stat: 无法确定轮廓内部定位点，退回形心。")
              cen)))))

(defun at-stat:ai-area-perimeter (ents opts / lst res en d typ box cen short minh maxh
                                  a p av pv area-factor len-factor suffix sufp
                                  text-height area-prec len-prec area-unit len-unit
                                  pos-mode src target th pt txt te skip total)
  "AI 调用入口：闭合多段线批量标注面积+周长（两行 MTEXT），无交互、不弹窗。
  ents: 选择集/单个 ename/ename 列表，仅处理闭合 LWPOLYLINE/POLYLINE；
  opts: alist（可 nil），支持 area-factor（默认 0.0001）、len-factor（默认 1.0）、
        layer-suffix（默认 \"-AREA\"，空串/nil 不追加）、text-height（nil=自动）、
        area-prec（4）、len-prec（3）、area-unit（\"m²\"）、len-unit（\"m\"）、
        position-mode（\"auto\" 默认或 \"centroid\"）。
  return: ((实体 面积值 周长值 文字图元) ...) 按输入顺序；无有效输入返回 nil。
  示例: (at-stat:ai-area-perimeter (ssget \"X\" '((0 . \"LWPOLYLINE\")))
                                   '((area-factor . 0.0001) (len-factor . 0.001)))"
  "((实体 面积值 周长值 文字图元) ...) 或 nil"
  "(at-stat:ai-area-perimeter (ssget \"X\" '((0 . \"LWPOLYLINE\"))) nil)"
  (if (null entity:make-mtext) (require 'entity:*))
  (if (null curve:length) (require 'curve:*))
  (if (null point:centroid) (require 'point:*))
  (cond
    ((null ents) (progn (princ "\nat-stat:ai-area-perimeter: 输入为空") nil))
    ((eq 'ename (type ents)) (setq lst (list ents)))
    (t (setq lst (at-stat:to-ents ents))))
  (if (null lst)
      (progn (princ "\nat-stat:ai-area-perimeter: 输入为空") nil)
      (progn
        (setq area-factor (at-stat:--ap-opt opts 'area-factor 0.0001)
              len-factor (at-stat:--ap-opt opts 'len-factor 1.0)
              sufp (at-stat:--ap-opt-pair opts 'layer-suffix)
              suffix (if sufp (cdr sufp) "-AREA")
              text-height (at-stat:--ap-opt opts 'text-height nil)
              area-prec (at-stat:--ap-opt opts 'area-prec 4)
              len-prec (at-stat:--ap-opt opts 'len-prec 3)
              area-unit (at-stat:--ap-opt opts 'area-unit "m²")
              len-unit (at-stat:--ap-opt opts 'len-unit "m")
              pos-mode (strcase (if (eq 'str (type (at-stat:--ap-opt opts 'position-mode "auto")))
                                    (at-stat:--ap-opt opts 'position-mode "auto")
                                    "auto"))
              res nil skip 0 total 0)
        (if (not (numberp area-factor)) (setq area-factor 0.0001))
        (if (not (numberp len-factor)) (setq len-factor 1.0))
        (if (not (numberp area-prec)) (setq area-prec 4))
        (if (not (numberp len-prec)) (setq len-prec 3))
        (if (null area-unit) (setq area-unit "m²"))
        (if (null len-unit) (setq len-unit "m"))
        (foreach en lst
          (setq total (1+ total))
          (if (not (eq 'ename (type en)))
              (setq skip (1+ skip))
              (progn
                (setq d (entget en))
                (setq typ (if d (cdr (assoc 0 d)) nil))
                (if (and (member typ '("LWPOLYLINE" "POLYLINE"))
                         (at-stat:closed-p en)
                         (setq a (at-stat:ent-area en))
                         (setq p (at-stat:ent-perimeter en)))
                    (progn
                      (setq av (* a area-factor)
                            pv (* p len-factor))
                      (setq box (at-stat:--ap-box en))
                      (if (and (listp box) (= 4 (length box)))
                          (setq short (min (- (caddr box) (car box))
                                           (- (cadddr box) (cadr box))))
                          (setq short nil))
                      (setq minh (at-stat:scaled 2.5)
                            maxh (at-stat:scaled 6.0))
                      (if (not (numberp minh)) (setq minh 2.5))
                      (if (not (numberp maxh)) (setq maxh 6.0))
                      (setq th
                            (cond
                              ((and (numberp text-height) (> text-height 0.0))
                               text-height)
                              ((and (numberp short) (> short 0.0))
                               (max minh (min maxh (/ short 12.0))))
                              (t minh)))
                      (setq cen (at-stat:centroid en))
                      (if (and (listp box) (= 4 (length box)))
                          (setq pt (if (= pos-mode "CENTROID")
                                       cen
                                       (at-stat:--ap-inside-pt en cen box th)))
                          (setq pt cen))
                      (setq src (entity:getdxf en 8))
                      (if (or (null src) (not (stringp src)) (= src ""))
                          (setq src (getvar "CLAYER")))
                      (setq target
                            (if (and (stringp suffix) (/= suffix ""))
                                (strcat src suffix)
                                src))
                      (if (or (null target) (= target ""))
                          (setq target (getvar "CLAYER")))
                      (if (null (at-stat:--ap-ensure-layer target))
                          (progn
                            (princ (strcat "\nat-stat: 无法创建图层 " target "，回退当前层。"))
                            (setq target (getvar "CLAYER"))))
                      (setq txt (strcat "面积=" (at-stat:fmt av area-prec) area-unit
                                        "\\P周长=" (at-stat:fmt pv len-prec) len-unit))
                      (setq te (vl-catch-all-apply
                                'entity:make-mtext
                                (list txt pt th (* th 10.0) (* th 2.5))))
                      (if (or (vl-catch-all-error-p te) (null te))
                          (setq skip (1+ skip))
                          (progn
                            (vl-catch-all-apply 'entity:putdxf (list te 8 target))
                            (vl-catch-all-apply 'entity:putdxf (list te 71 5))
                            (setq res (cons (list en av pv te) res)))))
                    (setq skip (1+ skip)))))
        (if res
            (reverse res)
            (progn
              (princ (strcat "\nat-stat:ai-area-perimeter: 无有效闭合多段线（跳过 "
                             (itoa skip) " 个）"))
              nil))))))

(defun at-stat:area-perimeter (/ ss af lf suffix opts res)
  "交互入口：选择闭合多段线，按系数与图层后缀批量标注面积+周长（两行 MTEXT）。"
  "结果列表或 nil"
  "(at-stat:area-perimeter)"
  (if (setq ss (ssget '((0 . "LWPOLYLINE,POLYLINE"))))
      (progn
        (setq af (getreal "\n面积换算系数(0.0001=mm2→m2)<0.0001>: "))
        (setq lf (getreal "\n长度换算系数<1.0>: "))
        (setq suffix (getstring t "\n文字图层后缀<-AREA>（输入 - 表示不追加）: "))
        (if (or (null suffix) (= suffix "")) (setq suffix "-AREA"))
        (if (= suffix "-") (setq suffix ""))
        (setq opts (list (cons 'area-factor (if (and (numberp af) (/= af 0.0)) af 0.0001))
                         (cons 'len-factor (if (and (numberp lf) (/= lf 0.0)) lf 1.0))
                         (cons 'layer-suffix suffix)))
        (command "_.UNDO" "Begin")
        (setq res (at-stat:ai-area-perimeter ss opts))
        (command "_.UNDO" "End")
        (princ (strcat "\n面积周长标注完成: " (itoa (if res (length res) 0))
                       " 个，跳过 " (itoa (- (sslength ss) (if res (length res) 0))) " 个。"))
        res)
      (progn
        (princ "\n未选择闭合多段线。")
        nil)))

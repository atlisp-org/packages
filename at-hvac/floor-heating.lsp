;;; ---------- 地暖盘管参数配置 ----------
;; 默认间距/管径可通过 @lisp 配置项读写，也可用
;; hvac:floor-heating-config-get / hvac:floor-heating-config-set 在代码中设置。
(@:define-config '@hvac:floor-heating-spacing 150.0 "地暖盘管默认间距(mm)")
(@:define-config '@hvac:floor-heating-pipe-diameter 20.0 "地暖盘管默认管径(mm)")

(defun hvac:floor-heating--num (v / n)
  "把配置值/参数转为正数，无效返回 nil。"
  (cond
    ((numberp v) (setq n v))
    ((stringp v) (if (/= "" v) (setq n (atof v))))
    (t nil))
  (if (and n (> n 0.0)) n nil))

(defun hvac:floor-heating-config-get ( / sp dn)
  "读取地暖盘管配置，返回 ((\"spacing\" . 间距) (\"diameter\" . 管径))。
默认间距 150.0，默认管径 20.0。
示例: (hvac:floor-heating-config-get)"
  (setq sp (hvac:floor-heating--num (@:get-config '@hvac:floor-heating-spacing)))
  (if (null sp) (setq sp 150.0))
  (setq dn (hvac:floor-heating--num (@:get-config '@hvac:floor-heating-pipe-diameter)))
  (if (null dn) (setq dn 20.0))
  (list (cons "spacing" sp)
        (cons "diameter" dn)))

(defun hvac:floor-heating-config-set (spacing diameter / cfg sp dn)
  "设置地暖盘管默认间距/管径，正数才写入，nil 保留当前值；返回最新配置。
示例: (hvac:floor-heating-config-set 200 20)"
  (setq cfg (hvac:floor-heating-config-get))
  (setq sp (hvac:floor-heating--num spacing))
  (setq dn (hvac:floor-heating--num diameter))
  (if sp
      (progn
        (@:set-config '@hvac:floor-heating-spacing sp)
        (setq cfg (subst (cons "spacing" sp) (assoc "spacing" cfg) cfg))))
  (if dn
      (progn
        (@:set-config '@hvac:floor-heating-pipe-diameter dn)
        (setq cfg (subst (cons "diameter" dn) (assoc "diameter" cfg) cfg))))
  cfg)

(defun hvac:floor-heating-resolve-spacing (spacing / cfg v)
  "解析管间距：spacing 为正数时直接使用，否则取配置默认值。"
  (setq v (hvac:floor-heating--num spacing))
  (if v v
      (progn
        (setq cfg (hvac:floor-heating-config-get))
        (cdr (assoc "spacing" cfg)))))

(defun hvac:floor-heating-resolve-diameter (diameter / cfg v)
  "解析管径：diameter 为正数时直接使用，否则取配置默认值。"
  (setq v (hvac:floor-heating--num diameter))
  (if v v
      (progn
        (setq cfg (hvac:floor-heating-config-get))
        (cdr (assoc "diameter" cfg)))))

(defun hvac:floor-heating--record (ent spacing diameter / app)
  "把间距/管径写入盘管多段线 XData（应用名 AT_HVAC_FH），失败返回 nil。"
  (setq app "AT_HVAC_FH")
  (if (and ent (entget ent))
      (progn
        (if (null (tblsearch "APPID" app)) (regapp app))
        (entmod
         (list
          (cons -1 ent)
          (cons -3
                (list
                 (cons app
                       (list (cons 1000 (strcat "spacing=" (rtos spacing 2 4)))
                             (cons 1000 (strcat "diameter=" (rtos diameter 2 4)))))))))
        t)
      nil))

(defun hvac:floor-heating-params (ent / app xd item pos key val res)
  "读取盘管多段线上记录的间距/管径，返回点对表；无记录返回 nil。
示例: (hvac:floor-heating-params (car (entsel)))"
  (setq app "AT_HVAC_FH")
  (if ent
      (progn
        (setq xd (cdr (assoc -3 (entget ent (list app)))))
        (setq xd (cdr (assoc app xd)))
        (foreach item xd
          (if (= 1000 (car item))
              (progn
                (setq pos (vl-string-search "=" (cdr item)))
                (if pos
                    (progn
                      (setq key (substr (cdr item) 1 pos)
                            val (atof (substr (cdr item) (+ pos 2))))
                      (setq res (cons (cons key val) res)))))))
        (if res (reverse res) nil))
      nil))

(defun hvac:floor-heating-auto-snake (spacing diameter / ss ent box width height rows cols row-height col-width start-x start-y x y i pts dxf-list ss-list ent-list total new-ent)
  "自动在图中所有闭合矩形内绘制蛇形地暖盘管
参数:
  spacing: 管间距（nil 时取配置 @hvac:floor-heating-spacing，默认150）
  diameter: 管径（nil 时取配置 @hvac:floor-heating-pipe-diameter，默认20）
返回值: 处理区域数量
示例:
  (hvac:floor-heating-auto-snake 150 20)"
  (setq spacing (hvac:floor-heating-resolve-spacing spacing))
  (setq diameter (hvac:floor-heating-resolve-diameter diameter))
  (princ (strcat "\n正在搜索闭合多段线..."))
  (setq ss-list nil)
  (foreach type '("LWPOLYLINE" "POLYLINE")
    (setq ss (ssget "_X" (list (cons 0 type) (cons 70 1))))
    (if ss
        (progn
          (princ (strcat "\n找到 " (itoa (sslength ss)) " 个闭合" type))
          (setq ss-list (cons ss ss-list)))))
  (if (not ss-list)
      (progn (princ "\n未找到闭合多段线!") nil))
  (princ "\n开始绘制盘管...")
  (setq i 0 total 0)
  (foreach ss ss-list
    (repeat (sslength ss)
      (setq ent (ssname ss i)
            box (entity:getbox ent 0)
            width (abs (- (car (cadr box)) (car (car box))))
            height (abs (- (cadr (cadr box)) (cadr (car box)))))
      (if (and (> width spacing) (> height spacing))
          (progn
            (princ (strcat "\n处理区域 " (itoa (1+ total)) "..."))
            (setq rows (fix (/ height spacing))
                  cols (fix (/ width spacing))
                  row-height (/ height (1+ rows))
                  col-width (/ width (1+ cols))
                  start-x (car (car box))
                  start-y (cadr (car box))
                  pts nil
                  y (+ start-y row-height)
                  j 0)
            (repeat (1+ rows)
              (if (evenp j)
                  (progn (setq x start-x)
                         (repeat cols
                           (setq pts (cons (list x y) pts))
                           (setq x (+ x col-width))))
                  (progn (setq x (+ start-x (* col-width cols)))
                         (repeat cols
                           (setq pts (cons (list x y) pts))
                           (setq x (- x col-width)))))
              (setq y (+ y row-height))
              (setq j (1+ j)))
            (setq pts (reverse pts))
            (if (> (length pts) 1)
                (progn
                  (setq dxf-list (list (cons 0 "LWPOLYLINE") 
                                      (cons 100 "AcDbEntity")
                                      (cons 8 "0")
                                      (cons 100 "AcDbPolyline")
                                      (cons 90 (length pts))
                                      (cons 70 0)))
                  (foreach p pts
                    (setq dxf-list (append dxf-list (list (cons 10 p) (cons 40 0) (cons 41 0) (cons 42 0)))))
                  (setq new-ent (entmakex dxf-list))
                  (hvac:floor-heating--record new-ent spacing diameter)
                  (princ " 完成")
                  (setq total (1+ total))))))
      (setq i (1+ i)))
    (setq i 0))
  (princ (strcat "\n共处理 " (itoa total) " 个区域")))

(defun hvac:floor-heating-auto (spacing diameter / ss ent box width height cx cy radius step-angle ang d pts dxf-list i new-ent)
  "自动在图中所有闭合矩形内绘制螺旋形地暖盘管
参数:
  spacing: 管间距（nil 时取配置 @hvac:floor-heating-spacing，默认150）
  diameter: 管径（nil 时取配置 @hvac:floor-heating-pipe-diameter，默认20）
返回值: nil
示例:
  (hvac:floor-heating-auto 150 20)"
  (setq spacing (hvac:floor-heating-resolve-spacing spacing))
  (setq diameter (hvac:floor-heating-resolve-diameter diameter))
  (princ (strcat "\n正在搜索闭合多段线..."))
  (setq ss (ssget "_X" (list (cons 0 "LWPOLYLINE") (cons 70 1))))
  (if (not ss)
      (progn (princ "\n未找到闭合多段线!") nil))
  (princ (strcat "\n找到 " (itoa (sslength ss)) " 个闭合区域"))
  (setq i 0)
  (repeat (sslength ss)
    (setq ent (ssname ss i)
          box (entity:getbox ent 0)
          width (abs (- (car (cadr box)) (car (car box))))
          height (abs (- (cadr (cadr box)) (cadr (car box)))))
    (if (and (> width spacing) (> height spacing))
        (progn
          (princ (strcat "\n处理第 " (itoa (1+ i)) " 个区域..."))
          (setq cx (+ (car (car box)) (/ width 2.0))
                cy (+ (cadr (car box)) (/ height 2.0))
                radius (/ (min width height) 2.0)
                step-angle (/ (* 360.0 spacing) (* 2.0 3.14159 radius))
                ang 0.0
                d spacing
                pts nil)
          (while (> radius d)
            (setq pts (cons (list (+ cx (* radius (cos ang))) (+ cy (* radius (sin ang)))) pts)
                  ang (+ ang step-angle)
                  radius (- radius (/ spacing 10.0))))
          (setq pts (reverse pts))
          (if (> (length pts) 1)
              (progn
                (setq dxf-list (list (cons 0 "LWPOLYLINE") 
                                    (cons 100 "AcDbEntity")
                                    (cons 8 "0")
                                    (cons 100 "AcDbPolyline")
                                    (cons 90 (length pts))
                                    (cons 70 0)))
                (foreach p pts
                  (setq dxf-list (append dxf-list (list (cons 10 p) (cons 40 0) (cons 41 0) (cons 42 0)))))
                (setq new-ent (entmakex dxf-list))
                (hvac:floor-heating--record new-ent spacing diameter)
                (princ " 完成")))))
    (setq i (1+ i)))
  (princ "\n全部完成!"))

(defun hvac:floor-heating--snake-draw (boundary spacing diameter / box pts width height rows cols row-height col-width start-x start-y x y i start-pos dxf-list new-ent)
  "在闭合多段线内绘制蛇形地暖盘管（无交互）。
参数:
  boundary: 闭合多段线图元名
  spacing: 管间距，nil 时取配置 @hvac:floor-heating-spacing（默认150）
  diameter: 管径，nil 时取配置 @hvac:floor-heating-pipe-diameter（默认20）
返回值: 生成的多段线图元名；边界无效返回 nil"
  (if (not boundary)
      (progn (princ "\n未选择边界!") nil)
      (if (not (equal (cdr (assoc 70 (entget boundary))) 1))
          (progn (princ "\n选择的对象不是闭合多段线!") nil)
          (progn
  (setq spacing (hvac:floor-heating-resolve-spacing spacing))
  (setq diameter (hvac:floor-heating-resolve-diameter diameter))
  (setq box (entity:getbox boundary 0)
        width (abs (- (car (cadr box)) (car (car box))))
        height (abs (- (cadr (cadr box)) (cadr (car box)))))
  (if (< width spacing)
      (progn (princ "\n区域宽度小于管间距!") nil))
  (if (< height spacing)
      (progn (princ "\n区域高度小于管间距!") nil))
  (setq rows (fix (/ height spacing))
        cols (fix (/ width spacing))
        row-height (/ height (1+ rows))
        col-width (/ width (1+ cols))
        start-x (car (car box))
        start-y (cadr (car box))
        start-pos 0)
  (cond
    ((= start-pos 0)
     (progn (setq start-x (car (car box)) 
                  start-y (cadr (car box)))))
    ((= start-pos 1)
     (progn (setq start-x (car (car box)) 
                  start-y (cadr (cadr box)))))
    ((= start-pos 2)
     (progn (setq start-x (car (cadr box)) 
                  start-y (cadr (car box)))))
    ((= start-pos 3)
     (progn (setq start-x (car (cadr box)) 
                  start-y (cadr (cadr box))))))
  (setq pts nil
        y (+ start-y row-height)
        i 0)
  (repeat (1+ rows)
    (if (evenp i)
        (progn (setq x start-x)
               (repeat cols
                 (setq pts (cons (list x y) pts))
                 (setq x (+ x col-width))))
        (progn (setq x (+ start-x (* col-width cols)))
               (repeat cols
                 (setq pts (cons (list x y) pts))
                 (setq x (- x col-width)))))
    (setq y (+ y row-height))
    (setq i (1+ i)))
  (setq dxf-list (list (cons 0 "LWPOLYLINE") 
                       (cons 100 "AcDbEntity")
                       (cons 8 "0")
                       (cons 100 "AcDbPolyline")
                       (cons 90 (length pts))
                       (cons 70 0)))
  (foreach p pts
    (setq dxf-list (append dxf-list (list (cons 10 p) (cons 40 0) (cons 41 0) (cons 42 0)))))
  (setq new-ent (entmakex dxf-list))
  (hvac:floor-heating--record new-ent spacing diameter)
  new-ent))))

(defun hvac:floor-heating (boundary spacing diameter / )
  "在闭合多段线内绘制蛇形地暖盘管
参数:
  boundary: 闭合多段线图元名；nil 时提示选择
  spacing: 管间距，nil 时取配置 @hvac:floor-heating-spacing（默认150）
  diameter: 管径，nil 时取配置 @hvac:floor-heating-pipe-diameter（默认20）
返回值: 生成的多段线图元名；边界无效返回 nil
示例:
  (hvac:floor-heating (car (entsel)) 200 20)"
  (if (not boundary)
      (progn (princ "\n选择地暖区域边界（闭合多段线）: ")
             (setq boundary (car (entsel)))))
  (hvac:floor-heating--snake-draw boundary spacing diameter))

(defun hvac:floor-heating-spiral (boundary spacing diameter / box pts width height cx cy radius step-angle ang d dxf-list ent-new)
  "在闭合多段线内绘制螺旋形地暖盘管
参数:
  boundary: 闭合多段线
  spacing: 管间距（nil 时取配置 @hvac:floor-heating-spacing，默认150）
  diameter: 管径（nil 时取配置 @hvac:floor-heating-pipe-diameter，默认20）
返回值: 生成的多段线图元名
示例:
  (hvac:floor-heating-spiral (car (entsel)) 150 20)"
  (if (not boundary)
      (progn (princ "\n选择地暖区域边界（闭合多段线）: ")
             (setq boundary (car (entsel)))))
  (if (not boundary)
      (progn (princ "\n未选择边界!") nil))
  (if (not (equal (cdr (assoc 70 (entget boundary))) 1))
      (progn (princ "\n选择的对象不是闭合多段线!") nil))
  (setq spacing (hvac:floor-heating-resolve-spacing spacing))
  (setq diameter (hvac:floor-heating-resolve-diameter diameter))
  (setq box (entity:getbox boundary 0)
        width (abs (- (car (cadr box)) (car (car box))))
        height (abs (- (cadr (cadr box)) (cadr (car box)))))
  (setq cx (+ (car (car box)) (/ width 2.0))
        cy (+ (cadr (car box)) (/ height 2.0))
        radius (/ (min width height) 2.0)
        step-angle (/ (* 360.0 spacing) (* 2.0 3.14159 radius))
        ang 0.0
        d spacing)
  (setq pts nil)
  (while (> radius d)
    (setq pts (cons (list (+ cx (* radius (cos ang))) (+ cy (* radius (sin ang)))) pts)
          ang (+ ang step-angle)
          radius (- radius (/ spacing 10.0))))
  (setq pts (reverse pts))
  (if (> (length pts) 1)
      (progn
        (setq dxf-list (list (cons 0 "LWPOLYLINE") 
                            (cons 100 "AcDbEntity")
                            (cons 8 "0")
                            (cons 100 "AcDbPolyline")
                            (cons 90 (length pts))
                            (cons 70 0)))
        (foreach p pts
          (setq dxf-list (append dxf-list (list (cons 10 p) (cons 40 0) (cons 41 0) (cons 42 0)))))
        (setq ent-new (entmakex dxf-list))
        (hvac:floor-heating--record ent-new spacing diameter)
        ent-new)
      (progn (princ "\n生成的点太少!")
             nil)))
;;; ---------- 交互入口（菜单用） ----------

(defun hvac:read-spacing ( / sp def)
  "读取管间距，空回车取配置默认值（默认150）"
  (setq def (hvac:floor-heating-resolve-spacing nil))
  (setq sp (getreal (strcat "\n管间距 <" (rtos def 2 0) ">: ")))
  (if sp sp def))

(defun hvac:read-diameter ( / dn def)
  "读取管径，空回车取配置默认值（默认20）"
  (setq def (hvac:floor-heating-resolve-diameter nil))
  (setq dn (getreal (strcat "\n管径 <" (rtos def 2 0) ">: ")))
  (if dn dn def))

(defun hvac:floor-heating-ui ( / sp dn bd)
  "交互：在选定闭合多段线内绘制蛇形地暖盘管"
  (setq bd (car (entsel "\n选择地暖区域边界（闭合多段线）: ")))
  (if bd
      (progn
        (setq sp (hvac:read-spacing))
        (setq dn (hvac:read-diameter))
        (hvac:floor-heating bd sp dn))
      (progn (princ "\n未选择边界!") nil)))

(defun hvac:floor-heating-spiral-ui ( / sp dn bd)
  "交互：在选定闭合多段线内绘制螺旋形地暖盘管"
  (setq bd (car (entsel "\n选择地暖区域边界（闭合多段线）: ")))
  (if bd
      (progn
        (setq sp (hvac:read-spacing))
        (setq dn (hvac:read-diameter))
        (hvac:floor-heating-spiral bd sp dn))
      (progn (princ "\n未选择边界!") nil)))

(defun hvac:floor-heating-auto-ui ( / sp dn)
  "交互：对图中全部闭合多段线批量绘制蛇形地暖盘管"
  (setq sp (hvac:read-spacing))
  (setq dn (hvac:read-diameter))
  (hvac:floor-heating-auto sp dn))

(defun hvac:floor-heating-auto-snake-ui ( / sp dn)
  "交互：对图中全部闭合多段线批量绘制螺旋形地暖盘管"
  (setq sp (hvac:read-spacing))
  (setq dn (hvac:read-diameter))
  (hvac:floor-heating-auto-snake sp dn))

;;; ---------- AI 调用入口（无交互） ----------

(defun @hvac:ai-floor-heating-config (spacing diameter / cfg)
  "AI 入口：读取或设置地暖盘管默认间距/管径配置。
spacing/diameter 均为 nil 时只读取；传入正数则写入配置。"
  "返回 ((\"spacing\" . 间距) (\"diameter\" . 管径))。"
  "(@hvac:ai-floor-heating-config 200 20)"
  (if (or spacing diameter)
      (setq cfg (hvac:floor-heating-config-set spacing diameter))
      (setq cfg (hvac:floor-heating-config-get)))
  cfg)

(defun @hvac:ai-floor-heating (boundary spacing diameter)
  "AI 入口：在闭合多段线内绘制蛇形地暖盘管（无交互）。
参数:
  boundary: 闭合多段线图元名
  spacing: 管间距(mm)，nil 时取配置默认值（150）
  diameter: 管径(mm)，nil 时取配置默认值（20）"
  "成功返回生成的多段线图元名；未提供边界、边界不是闭合多段线或绘制失败返回 nil。"
  "(@hvac:ai-floor-heating (ssname (ssget \"_X\" '((0 . \"LWPOLYLINE\") (70 . 1))) 0) 150 20)"
  (if boundary
      (hvac:floor-heating--snake-draw boundary spacing diameter)
      (progn (princ "\n未提供地暖区域边界!") nil)))

(defun @hvac:ai-floor-heating-spiral (boundary spacing diameter)
  "AI 入口：在闭合多段线内绘制螺旋形地暖盘管（无交互）。
参数:
  boundary: 闭合多段线图元名
  spacing: 管间距(mm)，nil 时取配置默认值（150）
  diameter: 管径(mm)，nil 时取配置默认值（20）"
  "成功返回生成的多段线图元名；未提供边界、边界不是闭合多段线或绘制失败返回 nil。"
  "(@hvac:ai-floor-heating-spiral (ssname (ssget \"_X\" '((0 . \"LWPOLYLINE\") (70 . 1))) 0) 150 20)"
  (hvac:floor-heating-spiral boundary spacing diameter))

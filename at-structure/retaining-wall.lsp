;;; 重力式挡土墙断面（参数化）
;;; 输入墙顶宽、墙高、墙面坡率、底板厚、趾/踵外伸宽，一键生成断面多段线。
;;; 命令: C:DTQ
(@:add-menu "结构工具" "重力式挡土墙" "(at-structure:retaining-wall)")

(defun at-structure:retaining-wall-pts
  (b h m bt wt wh / front)
  "内部：计算重力式挡土墙断面点表。
   b: 墙顶宽 h: 墙高 m: 墙面坡率(水平/垂直) bt: 底板厚
   wt: 墙趾外伸宽 wh: 墙踵外伸宽。
   墙背（土侧）竖直，墙面按 1:m 放坡，底板向趾/踵两侧外伸。"
  "点表"
  "(at-structure:retaining-wall-pts 1.0 4.0 0.25 0.6 0.5 0.5)"
  (setq front (+ b (* m h)))
  (list (list wh 0.0)
        (list 0.0 0.0)
        (list 0.0 h)
        (list (- b) h)
        (list (- front) 0.0)
        (list (- (+ front wt)) 0.0)
        (list (- (+ front wt)) (- bt))
        (list wh (- bt))))

(defun at-structure:ai-retaining-wall
  (pt b h m bt wt wh layer / pts ent old)
  "AI 入口：按参数生成重力式挡土墙断面，返回多段线图元，失败返回 nil。
   pt: 墙背底角点（点表），断面以该点为原点生成。
   b: 墙顶宽度；h: 墙面高度；m: 墙面坡率（水平/垂直，0 为直立）。
   bt: 底板厚度；wt: 墙趾外伸宽；wh: 墙踵外伸宽。
   layer: 图层名，nil/空串使用当前图层。
   示例: (at-structure:ai-retaining-wall '(0 0) 1.0 4.0 0.25 0.6 0.5 0.5)"
  "LWPOLYLINE 图元或 nil"
  "(at-structure:ai-retaining-wall '(0 0) 1.0 4.0 0.25 0.6 0.5 0.5)"
  (cond
    ((or (null pt) (not (listp pt)))
     (princ "at-structure: 挡土墙 - 缺少插入点")
     nil)
    ((or (not (numberp b)) (<= b 0.0)
         (not (numberp h)) (<= h 0.0))
     (princ "at-structure: 挡土墙 - 墙顶宽和墙高必须大于 0")
     nil)
    (t
     (if (null entity:make-lwpolyline) (require 'entity:*))
     (if (null layer:make) (require 'layer:*))
     (setq b (if (numberp b) b 1.0)
           m (if (numberp m) m 0.0)
           bt (if (numberp bt) bt 0.5)
           wt (if (numberp wt) wt 0.3)
           wh (if (numberp wh) wh 0.3))
     (setq pts (mapcar
                '(lambda (p)
                   (list (+ (car pt) (car p))
                         (+ (cadr pt) (cadr p))))
                (at-structure:retaining-wall-pts b h m bt wt wh)))
     (setq old (getvar "CLAYER"))
     (setq ent (entity:make-lwpolyline pts nil 0 1 0))
     (if (and ent (stringp layer) (/= layer ""))
         (progn
           (if (null (tblsearch "layer" layer))
               (layer:make layer 7 nil nil))
           (entity:putdxf ent 8 layer)))
     (setvar "CLAYER" old)
     ent)))

(defun at-structure:retaining-wall (/ pt b h m bt wt wh layer)
  "交互入口：输入 5 个参数生成重力式挡土墙断面。"
  "图元名或 nil"
  "(at-structure:retaining-wall)"
  (setq pt (getpoint "\n指定墙背底角点: "))
  (if pt
      (progn
        (setq b (getreal "\n墙顶宽度 B <1.0>: "))
        (setq h (getreal "\n墙面高度 H <4.0>: "))
        (setq m (getreal "\n墙面坡率 1:m 中的 m，直立输 0 <0.25>: "))
        (setq bt (getreal "\n底板厚度 <0.6>: "))
        (setq wt (getreal "\n墙趾外伸宽 <0.5>: "))
        (setq wh (getreal "\n墙踵外伸宽 <0.5>: "))
        (setq layer (getvar "CLAYER"))
        (at-structure:ai-retaining-wall
         pt (if b b 1.0) (if h h 4.0) (if m m 0.25)
         (if bt bt 0.6) (if wt wt 0.5) (if wh wh 0.5) layer))
      nil))

(defun c:dtq ()
  "命令入口：重力式挡土墙断面。"
  (at-structure:retaining-wall)
  (princ))

(princ)

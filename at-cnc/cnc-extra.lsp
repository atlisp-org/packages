;; ============================================================
;; at-cnc/cnc-extra.lsp — CNC 辅助（参数化简化版）
;; 链轮：分度圆 / 齿顶圆 / 齿根圆 + 梯形齿形。
;; 说明：简化版，几何轮廓正确、参数齐全，未做 CAD 实测。
;; AI 入口：@cnc:ai-<动作>；交互入口：@cnc:<动作>。
;; ============================================================

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-circle) (require 'entity:*))
(if (null entity:make-lwpolyline) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

;; ==================== 菜单注册 ====================

(@:add-menus
 '(("CNC2"
    ("链轮" "(@cnc:sprocket)"))))

;; ==================== 内部工具 ====================

(defun @cnc:extra-layer (/ lay)
  "内部：链轮图层 SPROCKET（无则创建），返回图层名。"
  "图层名"
  "(@cnc:extra-layer)"
  (if (null layer:make) (require 'layer:*))
  (setq lay "SPROCKET")
  (if (null (tblsearch "layer" lay)) (layer:make lay 7 nil nil))
  lay)

(defun @cnc:extra-pt (cen r ang)
  "内部：以 cen 为圆心、半径 r、角度 ang 取点（二维）。"
  "点"
  "(@cnc:extra-pt '(0 0) 10 0.0)"
  (list (+ (car cen) (* r (cos ang)))
        (+ (cadr cen) (* r (sin ang)))))

(defun @cnc:extra-circle (cen r lay / e)
  "内部：画圆并放到指定图层，返回图元名。"
  "ename 或 nil"
  "(@cnc:extra-circle '(0 0) 100 \"SPROCKET\")"
  (setq e (entity:make-circle (list (car cen) (cadr cen) 0.0) r))
  (if e (entity:putdxf e 8 lay))
  e)

(defun @cnc:extra-pline (pts closed lay / e)
  "内部：画多段线并放到指定图层（颜色随层），返回图元名。"
  "ename 或 nil"
  "(@cnc:extra-pline '((0 0) (10 0) (10 10)) 1 \"SPROCKET\")"
  (setq e (entity:make-lwpolyline pts nil 0 closed 0))
  (if e
      (progn
        (entity:putdxf e 8 lay)
        (entity:putdxf e 62 256)))
  e)

;; ==================== 链轮 ====================

(defun @cnc:ai-sprocket (center pitch-d teeth roller-d
                         / n p R Ra Rf lay ents i phi hp pitch root add tooth)
  "链轮（分度圆/齿顶圆/齿根圆 + 齿形 + 滚子座），返回图元表，失败 nil。
  center: 中心点；pitch-d: 链条节距 p（>0）；teeth: 齿数 n（>=3）；
  roller-d: 滚子直径（>0）。
  分度圆半径 R = p / (2*sin(pi/n))；齿顶圆 Ra = R + 0.5p；
  齿根圆 Rf = R - 0.6*roller-d（<=0 时取 0.7R）；齿形为「齿根-斜齿面-齿顶平台」
  六点轮廓，齿中心位于两滚子之间，并在每个分度圆节点画滚子座圆（直径=roller-d）。
  示例: (@cnc:ai-sprocket '(0 0) 12.7 19 7.92)"
  "ename 列表或 nil"
  "(@cnc:ai-sprocket '(0 0) 12.7 19 7.92)"
  (cond
    ((or (null center) (not (listp center)))
     (princ "at-cnc: 链轮 - 缺少中心点") nil)
    ((or (not (numberp pitch-d)) (<= pitch-d 0.0))
     (princ "at-cnc: 链轮 - 节距需大于 0") nil)
    ((or (not (numberp teeth)) (< teeth 3))
     (princ "at-cnc: 链轮 - 齿数需 >= 3") nil)
    ((or (not (numberp roller-d)) (<= roller-d 0.0))
     (princ "at-cnc: 链轮 - 滚子直径需大于 0") nil)
    (t
     (setq n (fix teeth)
           p pitch-d
           R (/ p (* 2.0 (sin (/ pi n))))
           Ra (+ R (* 0.5 p))
           Rf (- R (* 0.6 roller-d)))
     (if (<= Rf 0.0) (setq Rf (* 0.7 R)))
     (setq lay (@cnc:extra-layer)
           root (@cnc:extra-circle center Rf lay)
           add (@cnc:extra-circle center Ra lay)
           pitch (@cnc:extra-circle center R lay))
     ;; 分度圆用虚线（线型存在时）
     (if (and pitch (tblsearch "ltype" "DASHED"))
         (entity:putdxf pitch 6 "DASHED"))
     (setq ents (list root add pitch)
           i 0
           hp (/ pi n)
           rs (* 0.5 roller-d))
     (while (< i n)
       (setq phi (* 2.0 pi (/ (float i) (float n))))
       ;; 滚子座圆（分度圆上的滚子位置）
       (setq seat (@cnc:extra-circle
                   (@cnc:extra-pt center R phi) rs lay))
       (if seat (setq ents (cons seat ents)))
       ;; 齿中心在两滚子之间：齿根 -> 斜齿面 -> 齿顶平台 -> 斜齿面 -> 齿根
       (setq tooth (@cnc:extra-pline
                    (list (@cnc:extra-pt center Rf (+ phi (* hp 0.20)))
                          (@cnc:extra-pt center (+ R (* 0.15 p))
                                         (+ phi (* hp 0.45)))
                          (@cnc:extra-pt center Ra (+ phi (* hp 0.78)))
                          (@cnc:extra-pt center Ra (+ phi (* hp 1.22)))
                          (@cnc:extra-pt center (+ R (* 0.15 p))
                                         (+ phi (* hp 1.55)))
                          (@cnc:extra-pt center Rf (+ phi (* hp 1.80))))
                    0 lay))
       (if tooth (setq ents (cons tooth ents)))
       (setq i (1+ i)))
     (vl-remove nil (reverse ents)))))

;; ==================== 交互入口 ====================

(defun @cnc:sprocket (/ pt p n d)
  "交互入口：链轮。"
  "ename 列表或 nil"
  "(@cnc:sprocket)"
  (if (and (setq pt (getpoint "\n链轮中心: "))
           (setq p (getreal "\n链条节距 p <12.7>: "))
           (setq n (getint "\n齿数 n <19>: "))
           (setq d (getreal "\n滚子直径 <7.92>: ")))
      (@cnc:ai-sprocket pt (if p p 12.7) (if n n 19) (if d d 7.92))))

(princ)

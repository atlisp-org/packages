;; ============================================================
;; at-elec/elec-extra.lsp — 电气辅助绘图（参数化简化版）
;; 电池组连线、电力线（电杆 + 横担）。
;; 说明：简化版，几何轮廓正确、参数齐全，未做 CAD 实测。
;; AI 入口：@elec:ai-<动作>；交互入口：@elec:<动作>。
;; ============================================================

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-text) (require 'entity:*))
(if (null entity:make-lwpolyline) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

;; ==================== 菜单注册 ====================

(@:add-menus
 '(("电气2"
    ("电池连线" "(@elec:battery-line)")
    ("电力线" "(@elec:power-line)"))))

;; ==================== 内部工具 ====================

(defun @elec:extra-scale (/ s)
  "内部：当前出图比例，缺失时返回 1.0。"
  "Real"
  "(@elec:extra-scale)"
  (setq s (@:get-config '@::draw-scale))
  (if (and (numberp s) (> s 0.0)) s 1.0))

(defun @elec:extra-layer (name color / lay)
  "内部：确保图层存在（无则按 color 创建），返回图层名。"
  "图层名"
  "(@elec:extra-layer \"E-BATTERY\" 3)"
  (if (null layer:make) (require 'layer:*))
  (setq lay name)
  (if (null (tblsearch "layer" lay))
      (layer:make lay (if color color 7) nil nil))
  lay)

(defun @elec:extra-line (p1 p2 lay / e)
  "内部：画直线并放到指定图层，返回图元名。"
  "ename 或 nil"
  "(@elec:extra-line '(0 0) '(100 0) \"E-POWER\")"
  (setq e (entity:make-line (list (car p1) (cadr p1) 0.0)
                            (list (car p2) (cadr p2) 0.0)))
  (if e (entity:putdxf e 8 lay))
  e)

(defun @elec:extra-pline (pts lay / e)
  "内部：画折线并放到指定图层（颜色随层），返回图元名。"
  "ename 或 nil"
  "(@elec:extra-pline '((0 0) (100 0) (100 100)) \"E-POWER\")"
  (setq e (entity:make-lwpolyline pts nil 0 0 0))
  (if e
      (progn
        (entity:putdxf e 8 lay)
        (entity:putdxf e 62 256)))
  e)

(defun @elec:extra-text (str pt h lay / e)
  "内部：画居中单行文字并放到指定图层，返回图元名。"
  "ename 或 nil"
  "(@elec:extra-text \"B1\" '(0 0) 50 \"E-BATTERY\")"
  (setq e (entity:make-text str (list (car pt) (cadr pt) 0.0)
                            h 0 0.8 0 "M"))
  (if e (entity:putdxf e 8 lay))
  e)

(defun @elec:extra-unit (p1 p2 / dx dy d)
  "内部：p1->p2 单位向量，重合返回 nil。"
  "二维向量或 nil"
  "(@elec:extra-unit '(0 0) '(10 0))"
  (setq dx (- (car p2) (car p1)) dy (- (cadr p2) (cadr p1))
        d (sqrt (+ (* dx dx) (* dy dy))))
  (if (> d 1e-9) (list (/ dx d) (/ dy d)) nil))

;; ==================== 电池组连线 ====================

(defun @elec:ai-battery-line (pts symbol / lay h len d i n p q u nx ny cx cy
                               ents txt pt)
  "简化版：沿折线画电池组连线，每个节点画长短线电池符号，返回图元表，失败 nil。
  pts: 节点点表（>=2 点）；symbol: 每个节点旁的符号文字（字符串，nil/空串不写）。
  符号尺寸按出图比例缩放，长线长约 6 倍字高、短线约 3.4 倍字高。
  示例: (@elec:ai-battery-line '((0 0) (3000 0) (3000 2000)) \"B1\")"
  "ename 列表或 nil"
  "(@elec:ai-battery-line '((0 0) (3000 0)) \"B1\")"
  (cond
    ((or (null pts) (not (listp pts)) (< (length pts) 2))
     (princ "at-elec: 电池连线 - 点表至少 2 点") nil)
    (t
     (setq lay (@elec:extra-layer "E-BATTERY" 3)
           h (* 2.5 (@elec:extra-scale))
           len (* 6.0 h)
           d (* 2.0 h)
           n (length pts)
           ents (list (@elec:extra-pline pts lay))
           i 0)
     (while (< i n)
       (if (< i (1- n))
           (setq p (nth i pts) q (nth (1+ i) pts))
           (setq p (nth (1- i) pts) q (nth i pts)))
       (setq u (@elec:extra-unit p q))
       (if u
           (progn
             (setq nx (- (cadr u)) ny (car u)
                   cx (car (nth i pts)) cy (cadr (nth i pts)))
             ;; 长线（正极）
             (setq ents (cons (@elec:extra-line
                               (list (+ cx (* (car u) d) (* nx (/ len 2.0)))
                                     (+ cy (* (cadr u) d) (* ny (/ len 2.0))))
                               (list (- (+ cx (* (car u) d)) (* nx (/ len 2.0)))
                                     (- (+ cy (* (cadr u) d)) (* ny (/ len 2.0))))
                               lay) ents))
             ;; 短线（负极）
             (setq ents (cons (@elec:extra-line
                               (list (+ (- cx (* (car u) d)) (* nx (* len 0.17)))
                                     (+ (- cy (* (cadr u) d)) (* ny (* len 0.17))))
                               (list (- (- cx (* (car u) d)) (* nx (* len 0.17)))
                                     (- (- cy (* (cadr u) d)) (* ny (* len 0.17))))
                               lay) ents))
             ;; 符号文字
             (if (and (stringp symbol) (/= symbol ""))
                 (progn
                   (setq pt (list (+ cx (* nx (* len 1.1)))
                                  (+ cy (* ny (* len 1.1)))))
                   (setq txt (@elec:extra-text symbol pt h lay))
                   (if txt (setq ents (cons txt ents)))))))
       (setq i (1+ i)))
     (vl-remove nil (reverse ents)))))

;; ==================== 电力线 ====================

(defun @elec:ai-power-line (pts towers / lay h arm px py ents)
  "简化版：折线电杆线（每节点一杆：短竖线 + 横担），返回图元表，失败 nil。
  pts: 电杆点位表（>=2 点）；towers: 电杆高度（缺省 800，>0），横担长取 0.5 倍杆高。
  示例: (@elec:ai-power-line '((0 0) (5000 0) (10000 0)) 800)"
  "ename 列表或 nil"
  "(@elec:ai-power-line '((0 0) (5000 0)) 800)"
  (cond
    ((or (null pts) (not (listp pts)) (< (length pts) 2))
     (princ "at-elec: 电力线 - 点表至少 2 点") nil)
    ((or (not (numberp towers)) (<= towers 0.0))
     (princ "at-elec: 电力线 - 电杆高度需大于 0") nil)
    (t
     (setq lay (@elec:extra-layer "E-POWER" 7)
           h towers
           arm (* 0.5 h)
           ents (list (@elec:extra-pline pts lay)))
     (foreach pt pts
       (setq px (car pt) py (cadr pt))
       (setq ents (cons (@elec:extra-line (list px py) (list px (+ py h)) lay)
                        ents))
       (setq ents (cons (@elec:extra-line
                         (list (- px (/ arm 2.0)) (+ py h))
                         (list (+ px (/ arm 2.0)) (+ py h)) lay) ents)))
     (vl-remove nil (reverse ents)))))

;; ==================== 交互入口 ====================

(defun @elec:extra-get-pts (prompt / pts p)
  "内部：循环取点，回车结束，返回点表。"
  "点表"
  "(@elec:extra-get-pts \"\\n起点: \")"
  (setq pts nil p (getpoint prompt))
  (while p
    (setq pts (append pts (list p))
          p (getpoint p "\n下一点(回车结束): ")))
  pts)

(defun @elec:battery-line (/ pts sym)
  "交互入口：电池连线。"
  "ename 列表或 nil"
  "(@elec:battery-line)"
  (setq pts (@elec:extra-get-pts "\n电池连线起点: "))
  (if (>= (length pts) 2)
      (progn
        (setq sym (getstring T "\n符号文字(可空): "))
        (@elec:ai-battery-line pts sym))))

(defun @elec:power-line (/ pts h)
  "交互入口：电力线。"
  "ename 列表或 nil"
  "(@elec:power-line)"
  (setq pts (@elec:extra-get-pts "\n电力线起点: "))
  (if (>= (length pts) 2)
      (progn
        (setq h (getreal "\n电杆高度 <800>: "))
        (@elec:ai-power-line pts (if h h 800.0)))))

(princ)

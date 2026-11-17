;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-structure 焊接符号 weld.lsp
;; 复现三领设计 SLdesign「画焊缝符号」：现场/非现场 x 角焊、双面角焊、
;; 塞焊、穿孔塞焊、槽焊、点焊、对接焊、平接、单边V形焊。
;; AI 入口：at-structure:ai-weld
;; 命令: C:SLHHF / C:XTH / C:FXTH / C:YZHF
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

;; 依赖函数库（按需加载）
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

(@:define-config '@structure:weld-size 6.0 "焊缝符号默认焊脚尺寸(mm)")
(@:define-config '@structure:weld-layer "WELD" "焊缝符号图层")
(@:define-config '@structure:weld-color 7 "焊缝符号颜色(ACI)")

(@:add-menus
 '(("结构工具"
    ("绘焊缝" "(at-structure:weld)")
    ("--" "--")
    ("现场角焊缝" "(at-structure:weld-field \"fillet\")")
    ("非现场角焊缝" "(at-structure:weld-shop \"fillet\")")
    ("现场双面角焊" "(at-structure:weld-field \"fillet-b\")")
    ("非现场双面角焊" "(at-structure:weld-shop \"fillet-b\")")
    ("现场塞焊" "(at-structure:weld-field \"plug\")")
    ("非现场塞焊" "(at-structure:weld-shop \"plug\")")
    ("对接焊" "(at-structure:weld-field \"butt\")"))))

;;; ---------------------------------------------------------------
;;; 内部工具
;;; ---------------------------------------------------------------

(defun at-structure:weld-scale (/ s)
  "内部：绘图比例（1:100 -> 100.0）。"
  "Real"
  "(at-structure:weld-scale)"
  (setq s (@::get-config '@::draw-scale))
  (if (and (numberp s) (> s 0.0)) (* 1.0 s) 1.0))

(defun at-structure:weld-layer* (layer / lay)
  "内部：焊缝图层（layer 为空时用配置图层，自动创建）。"
  "图层名"
  "(at-structure:weld-layer* nil)"
  (setq lay (if (and layer (/= layer "")) layer
                (@::get-config '@structure:weld-layer)))
  (if (and lay (= 'str (type lay)) (/= lay ""))
      (progn
        (if (null layer:make) (require 'layer:*))
        (if (null (tblsearch "layer" lay))
            (layer:make lay (@::get-config '@structure:weld-color) nil nil))
        lay)
      (getvar "CLAYER")))

(defun at-structure:weld-line (p1 p2 layer / e)
  "内部：画焊缝线并放到图层。"
  "ename"
  "(at-structure:weld-line '(0 0) '(10 0) \"WELD\")"
  (setq e (entity:make-line (list (car p1) (cadr p1) 0.0)
                            (list (car p2) (cadr p2) 0.0)))
  (if (and e layer) (entity:putdxf e 8 layer))
  e)

(defun at-structure:weld-pline (pts closed layer / e)
  "内部：画焊缝多段线并放到图层（颜色随层）。"
  "ename"
  "(at-structure:weld-pline '((0 0) (10 0) (10 10)) 1 \"WELD\")"
  (setq e (entity:make-lwpolyline pts nil 0 closed 0))
  (if e
      (progn
        (if layer (entity:putdxf e 8 layer))
        (entity:putdxf e 62 256)))
  e)

(defun at-structure:weld-circle (pt r layer / e)
  "内部：画焊缝圆并放到图层。"
  "ename"
  "(at-structure:weld-circle '(0 0) 50 \"WELD\")"
  (setq e (entity:make-circle (list (car pt) (cadr pt) 0.0) r))
  (if (and e layer) (entity:putdxf e 8 layer))
  e)

(defun at-structure:weld-text (str pt h layer / e)
  "内部：画焊缝文字并放到图层。"
  "ename"
  "(at-structure:weld-text \"6\" '(0 0) 250 \"WELD\")"
  (setq e (entity:make-text str (list (car pt) (cadr pt) 0.0)
                            h 0 1.0 0 "LM"))
  (if (and e layer) (entity:putdxf e 8 layer))
  e)

;;; ---------------------------------------------------------------
;;; 焊缝符号
;;; ---------------------------------------------------------------

(defun at-structure:ai-weld (pt ang wtype size field note layer
                            / s h x0 y0 p0 res glyph)
  "AI 入口：绘制焊缝符号，返回图元列表。
  pt: 箭头所指位置（焊缝位置）；ang: 箭头方向角（弧度，指向引出线转折点）；
  wtype: 焊缝类型，可选：
        \"fillet\" 角焊 / \"fillet-b\" 双面角焊 / \"bevel\" 单边V形 /
        \"butt\" 对接V形 / \"square\" 平接 / \"plug\" 塞焊（矩形）/
        \"slot\" 槽焊（开口矩形）/ \"spot\" 点焊（圆）；
  size: 焊脚尺寸（mm，图面按比例放大；nil 取配置值）；
  field: 非 nil 为现场焊缝（加现场旗标）；
  note: 附加说明文字（如 \"6\" \"全熔透\"），可 nil；
  layer: 图层名（nil 用 WELD 层）。
  示例: (at-structure:ai-weld '(0 0) 0.0 \"fillet\" 6 nil nil nil)"
  "ename 列表或 nil"
  "(at-structure:ai-weld (getpoint) 0.0 \"fillet\" 6 t nil nil)"
  (cond
    ((null pt) (princ "at-structure: 焊缝 - 缺少点") nil)
    (t
     (setq s (at-structure:weld-scale)
           size (if (numberp size) size (@::get-config '@structure:weld-size))
           h (* 3.5 s)
           layer (at-structure:weld-layer* layer)
           p0 (polar pt ang (* 10.0 s))
           res nil)
     ;; 箭头（尖端在 pt）
     (setq res (cons (entity:make-arrow pt (polar pt ang (* 3.0 s)) (* 1.2 s))
                     res))
     (setq res (cons (at-structure:weld-line pt p0 layer) res))
     ;; 引出线（水平基准线）
     (setq x0 (+ (car p0) (* 2.0 s))
           y0 (cadr p0))
     (setq res (cons (at-structure:weld-line
                      p0 (list (+ x0 (* 22.0 s)) y0) layer)
                     res))
     ;; 现场旗标（转折点处的双折线）
     (if field
         (setq res (cons (at-structure:weld-pline
                          (list (list (- (car p0) (* 1.5 s)) (+ y0 h))
                                p0
                                (list (- (car p0) (* 1.5 s)) (- y0 h)))
                          0 layer)
                         res)))
     ;; 焊缝符号
     (cond
       ((= wtype "fillet")
        (setq glyph (at-structure:weld-pline
                     (list (list x0 y0) (list x0 (+ y0 h)) (list (+ x0 h) y0))
                     1 layer)))
       ((= wtype "fillet-b")
        (setq glyph (at-structure:weld-pline
                     (list (list x0 y0) (list x0 (+ y0 h)) (list (+ x0 h) y0))
                     1 layer))
        (setq res (cons glyph res))
        (setq glyph (at-structure:weld-pline
                     (list (list x0 y0) (list x0 (- y0 h)) (list (+ x0 h) y0))
                     1 layer)))
       ((= wtype "bevel")
        (setq glyph (at-structure:weld-pline
                     (list (list x0 y0) (list x0 (+ y0 h))
                           (list (+ x0 (* 0.6 h)) (+ y0 h)) (list (+ x0 h) y0))
                     0 layer)))
       ((= wtype "butt")
        (setq glyph (at-structure:weld-pline
                     (list (list x0 y0) (list (+ x0 (* 0.5 h)) (+ y0 h))
                           (list (+ x0 h) y0))
                     0 layer)))
       ((= wtype "square")
        (setq res (cons (at-structure:weld-line (list x0 y0)
                                                (list x0 (+ y0 h)) layer) res))
        (setq glyph (at-structure:weld-line (list (+ x0 h) y0)
                                            (list (+ x0 h) (+ y0 h)) layer)))
       ((= wtype "plug")
        (setq glyph (at-structure:weld-pline
                     (list (list x0 (- y0 (* 0.5 h)))
                           (list (+ x0 h) (- y0 (* 0.5 h)))
                           (list (+ x0 h) (+ y0 (* 0.5 h)))
                           (list x0 (+ y0 (* 0.5 h))))
                     1 layer)))
       ((= wtype "slot")
        (setq glyph (at-structure:weld-pline
                     (list (list x0 (- y0 (* 0.5 h)))
                           (list (+ x0 h) (- y0 (* 0.5 h)))
                           (list (+ x0 h) (+ y0 (* 0.5 h)))
                           (list x0 (+ y0 (* 0.5 h))))
                     0 layer)))
       ((= wtype "spot")
        (setq glyph (at-structure:weld-circle
                     (list (+ x0 (* 0.5 h)) y0) (* 0.5 h) layer)))
       (t
        (princ (strcat "at-structure: 未知焊缝类型 " wtype "，按角焊绘制"))
        (setq glyph (at-structure:weld-pline
                     (list (list x0 y0) (list x0 (+ y0 h)) (list (+ x0 h) y0))
                     1 layer))))
     (if glyph (setq res (cons glyph res)))
     ;; 尺寸与说明文字
     (setq res (cons (at-structure:weld-text
                      (strcat (if (numberp size)
                                  (at-structure:weld-fmt size) "6")
                              (if note (strcat " " note) ""))
                      (list x0 (+ y0 (* 0.6 h)))
                      (* 2.5 s) layer)
                     res))
     (setq res (vl-remove nil res))
     res)))

(defun at-structure:weld-fmt (v)
  "内部：数值格式化，去掉多余小数。"
  "字符串"
  "(at-structure:weld-fmt 6.0) => \"6\""
  (if (numberp v)
      (if (= v (fix v)) (itoa (fix v)) (rtos v 2 1))
      ""))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-structure:weld-pick-type (/ k)
  "内部：命令行选择焊缝类型。"
  "字符串"
  "(at-structure:weld-pick-type)"
  (setq k (getstring "\n类型 [角焊(J)/双面角焊(S)/单边V焊(V)/对接焊(D)/平接(P)/塞焊(C)/槽焊(T)/点焊(O)] <J>: "))
  (cond ((= (strcase k) "S") "fillet-b")
        ((= (strcase k) "V") "bevel")
        ((= (strcase k) "D") "butt")
        ((= (strcase k) "P") "square")
        ((= (strcase k) "C") "plug")
        ((= (strcase k) "T") "slot")
        ((= (strcase k) "O") "spot")
        (t "fillet")))

(defun at-structure:weld-field (wtype / pt p2 size note)
  "交互入口：现场焊缝符号（type 为焊缝类型）。"
  "ename 列表或 nil"
  "(at-structure:weld-field \"fillet\")"
  (if (and (setq pt (getpoint "\n焊缝位置(箭头尖): "))
           (setq p2 (getpoint pt "\n引出线转折点: "))
           (setq size (getdist pt "\n焊脚尺寸(mm) <6>: "))
           (setq note (getstring T "\n附加说明 <无>: ")))
      (at-structure:ai-weld pt (angle pt p2) wtype size t
                            (if (= note "") nil note) nil)))

(defun at-structure:weld-shop (wtype / pt p2 size note)
  "交互入口：非现场焊缝符号（type 为焊缝类型）。"
  "ename 列表或 nil"
  "(at-structure:weld-shop \"fillet\")"
  (if (and (setq pt (getpoint "\n焊缝位置(箭头尖): "))
           (setq p2 (getpoint pt "\n引出线转折点: "))
           (setq size (getdist pt "\n焊脚尺寸(mm) <6>: "))
           (setq note (getstring T "\n附加说明 <无>: ")))
      (at-structure:ai-weld pt (angle pt p2) wtype size nil
                            (if (= note "") nil note) nil)))

(defun at-structure:weld (/ pt p2 wtype size field note)
  "交互入口：绘焊缝符号，可现场/非现场。"
  "ename 列表或 nil"
  "(at-structure:weld)"
  (if (and (setq pt (getpoint "\n焊缝位置(箭头尖): "))
           (setq p2 (getpoint pt "\n引出线转折点: ")))
      (progn
        (setq wtype (at-structure:weld-pick-type))
        (setq size (getdist pt "\n焊脚尺寸(mm) <6>: "))
        (setq field (getstring "\n现场焊缝 [是(Y)/否(N)] <否>: "))
        (setq note (getstring T "\n附加说明 <无>: "))
        (at-structure:ai-weld pt (angle pt p2) wtype size
                              (if (= (strcase field) "Y") t nil)
                              (if (= note "") nil note) nil))))

(defun c:slhhf () "命令入口：绘焊缝符号。" (at-structure:weld) (princ))
(defun c:xth ()
  "命令入口：现场焊缝符号。"
  (at-structure:weld-field (at-structure:weld-pick-type)) (princ))
(defun c:fxth ()
  "命令入口：非现场焊缝符号。"
  (at-structure:weld-shop (at-structure:weld-pick-type)) (princ))
(defun c:yzhf ()
  "命令入口：一字（平接）焊缝符号。"
  (at-structure:weld-field "square") (princ))

(princ)

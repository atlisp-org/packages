;; fastener.lsp — 紧固件参数化图库（六角头螺栓 / 六角螺母 / 平垫圈）
;; 数据见 fastener-data.lsp；几何按 1:1 mm 绘制，主视图 + 侧视图。
(vl-load-com)
(if (null at-structure:*fastener-data*) (require 'at-structure:*))

(defun at-structure:fastener-set (e layer)
  "给紧固件图元设置图层/颜色 7/线宽随层，返回 ename。"
  "ename 或 nil"
  "(at-structure:fastener-set (entlast) nil)"
  (if e
      (progn
        (entity:putdxf e 8 (if layer layer (getvar "CLAYER")))
        (entity:putdxf e 62 7)
        (entity:putdxf e 370 -1)
        e)))

(defun at-structure:fastener-data (d / row)
  "按公称直径取参数行 (d s k e m d1 d2 h)；未知返回 nil。"
  "实数表或 nil"
  "(at-structure:fastener-data 12)"
  (setq row (assoc d at-structure:*fastener-data*))
  (if row row nil))

(defun at-structure:fastener-parse (kind spec / s parts d l)
  "解析规格 M12x50 / M12，返回值 (d L)；未知或螺栓缺长度返回 nil。"
  "list 或 nil"
  "(at-structure:fastener-parse \"BOLT\" \"M12x50\")"
  (setq s (strcase (vl-string-trim " \t" (if spec spec ""))))
  (setq s (vl-string-translate "×*" "XX" s))
  (if (= "M" (substr s 1 1)) (setq s (substr s 2)))
  (setq parts (string:to-list s "X"))
  (setq d (atoi (car parts))
        l (if (cadr parts) (atoi (cadr parts)) nil))
  (if (and (> d 0) (at-structure:fastener-data d))
      (if (= kind "BOLT")
          (if (and l (> l 0)) (list d l) nil)
          (list d nil))))

(defun at-structure:fastener-bolt-b (d l)
  "螺栓螺纹长度 b（GB/T 5782）。"
  "实数"
  "(at-structure:fastener-bolt-b 12 50)"
  (cond
    ((<= l 125) (+ (* 2.0 d) 6.0))
    ((<= l 200) (+ (* 2.0 d) 12.0))
    (t (+ (* 2.0 d) 25.0))))

(defun at-structure:fastener-hex (cen rx ry / pts i a)
  "生成外接半径 rx/ry 的六边形点表。"
  "点表"
  "(at-structure:fastener-hex '(0 0) 10.0 10.4)"
  (setq i 0 pts nil)
  (repeat 6
    (setq a (* i (/ pi 3.0)))
    (setq pts (append pts
                      (list (list (+ (car cen) (* rx (cos a)))
                                  (+ (cadr cen) (* ry (sin a)))
                                  0.0))))
    (setq i (1+ i)))
  pts)

(defun at-structure:fastener-rect (x1 y1 x2 y2)
  "由对角点画闭合矩形多段线。"
  "ename"
  "(at-structure:fastener-rect 0 0 10 5)"
  (entity:make-lwpolyline
    (list (list x1 y1 0.0) (list x2 y1 0.0)
          (list x2 y2 0.0) (list x1 y2 0.0))
    nil 0 1 nil))

(defun at-structure:fastener-top (kind d row pt layer / e res cx cy s e2 d1 d2 h)
  "画紧固件主视图（六角/圆），返回 ename 表。"
  "ename 表"
  "(at-structure:fastener-top \"BOLT\" 12 row '(0 0) nil)"
  (setq cx (car pt) cy (cadr pt)
        s (nth 1 row) e2 (nth 3 row)
        d1 (nth 5 row) d2 (nth 6 row)
        res nil)
  (cond
    ((= kind "BOLT")
     (setq res (cons (at-structure:fastener-set
                       (entity:make-lwpolyline
                         (at-structure:fastener-hex pt (/ e2 2.0)
                                                    (/ s (sqrt 3.0)))
                         nil 0 1 nil)
                       layer)
                     res))
     (setq res (cons (at-structure:fastener-set
                       (entity:make-circle (list cx cy 0.0) (/ d 2.0)) layer)
                     res))
     (setq res (cons (at-structure:fastener-set
                       (entity:make-circle (list cx cy 0.0) (* 0.425 d)) layer)
                     res)))
    ((= kind "NUT")
     (setq res (cons (at-structure:fastener-set
                       (entity:make-lwpolyline
                         (at-structure:fastener-hex pt (/ e2 2.0)
                                                    (/ s (sqrt 3.0)))
                         nil 0 1 nil)
                       layer)
                     res))
     (setq res (cons (at-structure:fastener-set
                       (entity:make-circle (list cx cy 0.0) (* 0.425 d)) layer)
                     res)))
    ((= kind "WASHER")
     (setq res (cons (at-structure:fastener-set
                       (entity:make-circle (list cx cy 0.0) (/ d2 2.0)) layer)
                     res))
     (setq res (cons (at-structure:fastener-set
                       (entity:make-circle (list cx cy 0.0) (/ d1 2.0)) layer)
                     res))))
  (reverse res))

(defun at-structure:fastener-side (kind d l row cx cy layer
                                  / s k m d1 d2 h total top bot x1 x2 res b)
  "画紧固件侧视图，返回 ename 表。cx 为侧视图中心 X。"
  "ename 表"
  "(at-structure:fastener-side \"BOLT\" 12 50 row 30.0 0.0 nil)"
  (setq s (nth 1 row) k (nth 2 row) m (nth 4 row)
        d1 (nth 5 row) d2 (nth 6 row) h (nth 7 row)
        res nil)
  (cond
    ((= kind "BOLT")
     (setq total (+ l k)
           top (+ cy (* 0.5 total))
           bot (- top total)
           b (at-structure:fastener-bolt-b d l))
     (setq res (cons (at-structure:fastener-set
                       (at-structure:fastener-rect
                         (- cx (/ s 2.0)) (- top k)
                         (+ cx (/ s 2.0)) top)
                       layer)
                     res))
     (setq res (cons (at-structure:fastener-set
                       (at-structure:fastener-rect
                         (- cx (/ d 2.0)) bot
                         (+ cx (/ d 2.0)) (- top k))
                       layer)
                     res))
     (setq res (cons (at-structure:fastener-set
                       (entity:make-line
                         (list (- cx (* 0.425 d)) bot 0.0)
                         (list (- cx (* 0.425 d)) (+ bot b) 0.0))
                       layer)
                     res))
     (setq res (cons (at-structure:fastener-set
                       (entity:make-line
                         (list (+ cx (* 0.425 d)) bot 0.0)
                         (list (+ cx (* 0.425 d)) (+ bot b) 0.0))
                       layer)
                     res)))
    ((= kind "NUT")
     (setq res (cons (at-structure:fastener-set
                       (at-structure:fastener-rect
                         (- cx (/ s 2.0)) (- cy (/ m 2.0))
                         (+ cx (/ s 2.0)) (+ cy (/ m 2.0)))
                       layer)
                     res)))
    ((= kind "WASHER")
     (setq res (cons (at-structure:fastener-set
                       (at-structure:fastener-rect
                         (- cx (/ d2 2.0)) (- cy (/ h 2.0))
                         (+ cx (/ d2 2.0)) (+ cy (/ h 2.0)))
                       layer)
                     res))))
  (reverse res))

(defun at-structure:ai-fastener (kind spec pt view layer
                                / pr d l row ky ts res e1 e2
                                  cx vert gap)
  "AI 入口：绘制紧固件主/侧/两视图，返回 ename 表，参数非法返回 nil。
kind: \"BOLT\"/\"NUT\"/\"WASHER\"；spec: \"M12x50\" 或 \"M12\"；
pt: 插入点；view: \"TOP\"/\"SIDE\"/\"BOTH\"；layer: 图层（nil 当前层）。
几何按 1:1 mm 绘制，颜色 7、线宽随层，一次 UNDO 可回退。
示例: (at-structure:ai-fastener \"BOLT\" \"M12x50\" '(0 0) \"BOTH\" nil)"
  "ename 表或 nil"
  "(at-structure:ai-fastener \"BOLT\" \"M12x50\" '(0 0) \"BOTH\" nil)"
  (setq kind (strcase (if kind kind ""))
        view (strcase (if view view "BOTH")))
  (setq pr (at-structure:fastener-parse kind spec))
  (if (null pr)
      (progn
        (princ (strcat "\n未知规格或参数不全: " (if spec spec "")))
        nil)
      (progn
        (setq d (car pr) l (cadr pr))
        (setq row (at-structure:fastener-data d))
        (if (and layer (/= layer "") (not (tblsearch "LAYER" layer)))
            (layer:make layer nil nil nil))
        (command "_.UNDO" "Begin")
        (setq res nil)
        (if (or (= view "TOP") (= view "BOTH"))
            (setq res (append res
                              (at-structure:fastener-top
                                kind d row pt layer))))
        (if (or (= view "SIDE") (= view "BOTH"))
            (progn
              (setq cx (car pt))
              (if (= view "BOTH")
                  (setq vert (nth 3 row)
                        gap (* 0.5 vert)
                        cx (+ (car pt) (/ vert 2.0) gap
                              (/ (nth 1 row) 2.0))))
              (setq res (append res
                                (at-structure:fastener-side
                                  kind d l row cx (cadr pt) layer)))))
        (command "_.UNDO" "End")
        (if res res nil))))

(defun at-structure:ai-fastener-text (kind spec pt h layer
                                      / pr row txt e)
  "AI 入口：写紧固件规格文字，返回文字 ename。
kind 同 ai-fastener；pt 插入点；h 字高（nil 2.5）；layer 图层（nil 当前层）。"
  "ename 或 nil"
  "(at-structure:ai-fastener-text \"BOLT\" \"M12x50\" '(0 0) 2.5 nil)"
  (setq kind (strcase (if kind kind "")))
  (setq pr (at-structure:fastener-parse kind spec))
  (if (null pr)
      nil
      (progn
        (setq txt
              (cond
                ((= kind "BOLT")
                 (strcat "M" (itoa (car pr)) "×" (itoa (cadr pr))
                         " GB/T 5782"))
                ((= kind "NUT")
                 (strcat "M" (itoa (car pr)) " GB/T 6170"))
                ((= kind "WASHER")
                 (strcat (itoa (car pr)) " GB/T 97.1"))))
        (if (and layer (/= layer "") (not (tblsearch "LAYER" layer)))
            (layer:make layer nil nil nil))
        (setq e (entity:make-text
                  txt
                  (list (car pt) (cadr pt) 0.0)
                  (if (numberp h) h 2.5)
                  0 1.0 0 "LB"))
        (at-structure:fastener-set e layer))))

(defun at-structure:fastener (/ kind spec pt view layer res)
  "交互入口：绘制六角头螺栓/螺母/平垫圈。"
  "ename 表或 nil"
  "(at-structure:fastener)"
  (@:prompt "紧固件：螺栓/螺母/垫圈，按 1:1 mm 绘制主/侧视图。")
  (initget "Bolt Nut Washer")
  (setq kind (getkword "\n类型 [螺栓(B)/螺母(N)/垫圈(W)] <螺栓>: "))
  (if (null kind) (setq kind "Bolt"))
  (setq kind (strcase kind))
  (setq spec (getstring t (strcat "\n规格（如 "
                                  (if (= kind "BOLT") "M12x50" "M12")
                                  "）: ")))
  (setq pt (getpoint "\n插入点: "))
  (if (and spec pt)
      (progn
        (initget "Top Side Both")
        (setq view (getkword "\n视图 [主视(T)/侧视(S)/两视图(B)] <两视图>: "))
        (if (null view) (setq view "Both"))
        (setq layer (getstring "\n图层 <当前层>: "))
        (if (= layer "") (setq layer nil))
        (setq res (at-structure:ai-fastener kind spec pt (strcase view) layer))
        (if res
            (princ (strcat "\n已生成 " (itoa (length res)) " 个图元。"))
            (princ "\n未生成紧固件。"))
        res)
      (progn (princ "\n规格或插入点缺失。") nil)))

(defun c:fastener ()
  "命令入口：画紧固件。"
  (at-structure:fastener)
  (princ))

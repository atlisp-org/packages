;; anchor.lsp — 锚栓参数化 + 型心标注（SLdesign P1）
(vl-load-com)

(defun at-structure:anchor-parse (spec / s parts d l)
  "解析锚栓规格 M12x100 / M12，返回 (d L)；未知返回 nil。"
  "list 或 nil"
  "(at-structure:anchor-parse \"M12x100\")"
  (setq s (strcase (vl-string-trim " \t" (if spec spec ""))))
  (setq s (vl-string-translate "×*" "XX" s))
  (if (= "M" (substr s 1 1)) (setq s (substr s 2)))
  (setq parts (string:to-list s "X"))
  (setq d (atoi (car parts))
        l (if (cadr parts) (atoi (cadr parts)) 80))
  (if (and (> d 0) (member d '(6 8 10 12 16 20 24)))
      (list d l)))

(defun at-structure:anchor-rect (x1 y1 x2 y2 layer / e)
  "画矩形并设置图层，返回 ename。"
  "ename"
  "(at-structure:anchor-rect 0 0 10 5 nil)"
  (setq e (entity:make-lwpolyline
            (list (list x1 y1) (list x2 y1)
                  (list x2 y2) (list x1 y2))
            nil 0 1 nil))
  (if (and e layer (/= layer "")) (entity:putdxf e 8 layer))
  e)

(defun at-structure:ai-anchor (spec pt layer / pr d l res cx)
  "AI 入口：画锚栓侧视图（杆+膨胀套+垫圈+螺母），返回图元表。
spec: M12x100（缺长度用 80）；pt: 底部中心点；layer 可 nil。"
  "ename 表或 nil"
  "(at-structure:ai-anchor \"M12x100\" '(0 0) nil)"
  (setq pr (at-structure:anchor-parse spec))
  (if (or (null pr) (null pt))
      (progn (princ "\n锚栓规格或插入点无效。") nil)
      (progn
        (setq d (car pr) l (cadr pr)
              cx (car pt))
        (setq res nil)
        (setq res (cons (at-structure:anchor-rect
                          (- cx (/ d 2.0)) (cadr pt)
                          (+ cx (/ d 2.0)) (+ (cadr pt) l) layer)
                        res))
        ;; 膨胀套（底部 35%）
        (setq res (cons (at-structure:anchor-rect
                          (- cx (* 0.7 d)) (cadr pt)
                          (+ cx (* 0.7 d)) (+ (cadr pt) (* 0.35 l)) layer)
                        res))
        ;; 垫圈
        (setq res (cons (at-structure:anchor-rect
                          (- cx (* 0.9 d)) (+ (cadr pt) (- l (* 0.15 d)))
                          (+ cx (* 0.9 d)) (+ (cadr pt) l) layer)
                        res))
        ;; 螺母
        (setq res (cons (at-structure:anchor-rect
                          (- cx (* 0.8 d)) (+ (cadr pt) (- l (* 0.75 d)))
                          (+ cx (* 0.8 d)) (+ (cadr pt) (- l (* 0.15 d))) layer)
                        res))
        (if res (reverse res) nil))))

(defun at-structure:poly-centroid (pts / n i a cx cy x1 y1 x2 y2 cr)
  "闭合多边形形心；点数不足/面积为 0 返回 nil。"
  "三维点或 nil"
  "(at-structure:poly-centroid '((0 0)(10 0)(10 10)(0 10)))"
  (setq n (length pts))
  (if (< n 3)
      nil
      (progn
        (setq i 0 a 0.0 cx 0.0 cy 0.0)
        (while (< i n)
          (setq x1 (car (nth i pts)) y1 (cadr (nth i pts))
                x2 (car (nth (rem (1+ i) n) pts))
                y2 (cadr (nth (rem (1+ i) n) pts))
                cr (- (* x1 y2) (* x2 y1))
                a (+ a cr)
                cx (+ cx (* (+ x1 x2) cr))
                cy (+ cy (* (+ y1 y2) cr)))
          (setq i (1+ i)))
        (if (< (abs a) 1e-9)
            nil
            (list (/ cx (* 3.0 a)) (/ cy (* 3.0 a)) 0.0)))))

(defun at-structure:ai-centroid (ents layer / lst e typ cen pts res
                                 box h)
  "AI 入口：给闭合多段线/圆/面域标注形心（十字 + C），返回图元表。"
  "ename 表或 nil"
  "(at-structure:ai-centroid (pickset:to-list (ssget)) nil)"
  (setq lst (cond
              ((= 'pickset (type ents)) (pickset:to-list ents))
              ((= 'ename (type ents)) (list ents))
              ((listp ents) ents)
              (t nil)))
  (foreach e lst
    (setq typ (entity:getdxf e 0) cen nil)
    (cond
      ((= typ "CIRCLE") (setq cen (entity:getdxf e 10)))
      ((member typ '("LWPOLYLINE" "POLYLINE"))
       (setq pts (curve:get-points e)
             cen (at-structure:poly-centroid pts)))
      ((= typ "REGION")
       (setq cen (vl-catch-all-apply
                   'vlax-get-property
                   (list (vlax-ename->vla-object e) 'Centroid)))
       (if (vl-catch-all-error-p cen) (setq cen nil))))
    (if cen
        (progn
          (setq h 5.0)
          (setq res (cons (entity:make-line
                            (list (- (car cen) h) (cadr cen) 0.0)
                            (list (+ (car cen) h) (cadr cen) 0.0))
                          res))
          (setq res (cons (entity:make-line
                            (list (car cen) (- (cadr cen) h) 0.0)
                            (list (car cen) (+ (cadr cen) h) 0.0))
                          res))
          (setq res (cons (entity:make-text
                            "C" (list (+ (car cen) (* 0.3 h))
                                      (+ (cadr cen) (* 0.3 h)) 0.0)
                            (* 0.5 h) 0 1.0 0 "LB")
                          res))))
  (if res
      (progn
        (foreach e res
          (if (and (= 'str (type layer)) (/= layer ""))
              (entity:putdxf e 8 layer)))
        (princ (strcat "\n形心标注完成，" (itoa (length res)) " 个图元。"))
        (reverse res))
      (progn (princ "\n未找到可标注形心的闭合图元。") nil))))

(defun at-structure:anchor (/ spec pt layer res)
  "交互入口：画锚栓侧视图。"
  "ename 表或 nil"
  "(at-structure:anchor)"
  (setq spec (getstring "\n锚栓规格（M12x100）: "))
  (setq pt (getpoint "\n底部中心点: "))
  (setq layer (getstring "\n图层 <当前>: "))
  (if (= layer "") (setq layer nil))
  (setq res (at-structure:ai-anchor spec pt layer))
  res)

(defun at-structure:centroid (/ ents layer res)
  "交互入口：标注闭合图元形心。"
  "ename 表或 nil"
  "(at-structure:centroid)"
  (if (setq ents (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,REGION"))))
      (progn
        (setq layer (getstring "\n图层 <当前>: "))
        (if (= layer "") (setq layer nil))
        (setq res (at-structure:ai-centroid (pickset:to-list ents) layer))
        res)
      (progn (princ "\n未选择闭合图元。") nil)))

(defun c:anchor () "命令入口：锚栓。" (at-structure:anchor) (princ))
(defun c:centroid () "命令入口：形心标注。" (at-structure:centroid) (princ))

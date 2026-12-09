;; room.lsp — 房间面积/名称批量标注（SLdesign P1）
(vl-load-com)

(@:define-config '@planning:room-layer "A-房间" "房间名称/面积文字图层。")
(@:define-config '@planning:area-scale 1e-6 "面积换算系数（mm²→m² 用 1e-6）。")
(@:define-config '@planning:room-height 3.5 "房间文字高度（图面单位）。")

(defun at-planning:room-centroid (pts / n i a cx cy x1 y1 x2 y2 cr)
  "闭合多边形形心。"
  "三维点或 nil"
  "(at-planning:room-centroid '((0 0)(10 0)(10 10)(0 10)))"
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

(defun at-planning:fmt2 (x / s p)
  "固定两位小数（部分 CAD 的 rtos 会去掉尾随零）。"
  "字符串"
  "(at-planning:fmt2 12.0)"
  (setq s (rtos x 2 2))
  (if (setq p (vl-string-search "." s))
      (if (= 1 (strlen (substr s (1+ p)))) (setq s (strcat s "0")))
      (setq s (strcat s ".00")))
  s)

(defun at-planning:ai-room-info (ents prefix layer / lst e typ area cen
                                 txt h lay n res)
  "AI 入口：给闭合多段线批量写「房间名 + 面积」文字，返回文字表。
prefix: 名称前缀（nil=只写面积）；layer: 图层（nil 用配置）。"
  "ename 表或 nil"
  "(at-planning:ai-room-info (pickset:to-list (ssget)) \"房间\" nil)"
  (setq lst (cond
              ((= 'pickset (type ents)) (pickset:to-list ents))
              ((= 'ename (type ents)) (list ents))
              ((listp ents) ents)
              (t nil))
        h (@:get-config '@planning:room-height)
        lay (if (and (= 'str (type layer)) (/= layer ""))
                layer
                (@:get-config '@planning:room-layer))
        n 0)
  (if (and lay (/= lay "") (not (tblsearch "LAYER" lay)))
      (layer:make lay nil nil nil))
  (foreach e lst
    (setq typ (entity:getdxf e 0))
    (if (member typ '("LWPOLYLINE" "POLYLINE" "CIRCLE" "REGION"))
        (progn
          (setq area (cond
                       ((= typ "CIRCLE")
                        (* pi (expt (entity:getdxf e 40) 2)))
                       ((= typ "REGION")
                        (vl-catch-all-apply
                          'vlax-get-property
                          (list (vlax-ename->vla-object e) 'Area)))
                       (t (vla-get-area (vlax-ename->vla-object e)))))
          (if (vl-catch-all-error-p area) (setq area nil))
          (setq cen (cond
                      ((= typ "CIRCLE") (entity:getdxf e 10))
                      ((member typ '("LWPOLYLINE" "POLYLINE"))
                       (at-planning:room-centroid (curve:get-points e)))
                      ((= typ "REGION")
                       (vl-catch-all-apply
                         'vlax-get-property
                         (list (vlax-ename->vla-object e) 'Centroid)))
                      (t nil)))
          (if (vl-catch-all-error-p cen) (setq cen nil))
          (if (and (numberp area) cen)
              (progn
                (setq n (1+ n))
                (setq txt (strcat
                            (if (and (= 'str (type prefix)) (/= prefix ""))
                                (strcat prefix (itoa n) "\\P")
                                "")
                            (at-planning:fmt2
                              (* (@:get-config '@planning:area-scale) area))
                            " m²"))
                (setq e (entity:make-mtext
                          txt (list (car cen) (cadr cen) 0.0)
                          h 0.0 0.0))
                (if e
                    (progn
                      (if (and lay (/= lay "")) (entity:putdxf e 8 lay))
                      (setq res (cons e res)))))))))
  (if res
      (progn (princ (strcat "\n房间信息标注完成，" (itoa (length res))
                            " 个房间。"))
             (reverse res))
      (progn (princ "\n未找到可标注的闭合房间。") nil)))

(defun at-planning:room-info (/ ents prefix layer res)
  "交互入口：框选闭合房间，批量写名称/面积。"
  "ename 表或 nil"
  "(at-planning:room-info)"
  (@:prompt "房间信息：框选闭合多段线/圆，批量写名称与面积。")
  (if (setq ents (ssget '((0 . "LWPOLYLINE,POLYLINE,CIRCLE,REGION"))))
      (progn
        (setq prefix (getstring "\n名称前缀（回车=只写面积）: "))
        (setq layer (getstring "\n图层 <A-房间>: "))
        (if (= layer "") (setq layer nil))
        (setq res (at-planning:ai-room-info
                    (pickset:to-list ents)
                    (if (= prefix "") nil prefix)
                    layer))
        res)
      (progn (princ "\n未选择闭合房间。") nil)))

(defun c:roominfo ()
  "命令入口：房间名称/面积批量标注。"
  (at-planning:room-info)
  (princ))

(defun at-dim:coord-value-str (v / dg old s)
  "按 @dim:units 格式化坐标数值（保留末尾 0），避免 int-n=0 的负数 repeat 问题。"
  "字符串"
  "(at-dim:coord-value-str 12.5)"
  (setq dg (@:get-config '@dim:units))
  (if (not (and (integerp dg) (>= dg 0) (<= dg 6))) (setq dg 3))
  (setq old (getvar "DIMZIN"))
  (if (numberp old) (setvar "DIMZIN" 0))
  (setq s (rtos v 2 dg))
  (if (numberp old) (setvar "DIMZIN" old))
  s)

(defun at-dim:menu-zbbz (/ pt-b pt-c txtx txty txth line th unit1
                          txt-ang txt-ang1 txtdq prefix-x prefix-y
                          strx stry strh ents text-maxwidth q
                          layer-name du tu ml sc)
  (@:help "标注选定点的坐标及标高")
  (setq layer-name (@:get-config '@dim:layer))
  (if (and layer-name (/= "" layer-name)
           (null (tblsearch "layer" layer-name)))
      (layer:make layer-name 2 nil nil))
  (setq pt-b (getpoint "选定坐标点:"))
  (if (null pt-b)
      (princ "\n未取到点，命令取消。")
      (progn
        (setq th (* (@:get-config '@dim:textheight) (@:get-config '@dim:scale)))
        (setq du (@:get-config '@dim:draw-units)
              tu (@:get-config '@dim:text-units))
        (cond
          ((= du tu)
           (setq unit1 1.0))
          ((and (= du "mm") (= tu "m"))
           (setq unit1 0.001))
          ((and (= du "m") (= tu "mm"))
           (setq unit1 1000.0))
          (t (setq unit1 1.0)))
        ;; 自动方位：不再用 (ssget pt-b) 二次拾取对象，
        ;; 按坐标点相对原点的象限确定，也可用 @dim:coordinate-quadrant 指定。
        (if (= 0 (@:get-config '@dim:coordinate-position))
            (progn
              (setq q (@:get-config '@dim:coordinate-quadrant))
              (if (or (not (numberp q)) (< q 0) (> q 4)) (setq q 0))
              (if (= q 0)
                  (setq q (cond
                            ((and (>= (car pt-b) 0.0) (>= (cadr pt-b) 0.0)) 1)
                            ((and (< (car pt-b) 0.0) (>= (cadr pt-b) 0.0)) 2)
                            ((and (< (car pt-b) 0.0) (< (cadr pt-b) 0.0)) 3)
                            (t 4))))
              (cond
                ((= q 1)
                 (setq txt-ang 0)
                 (setq pt-c (polar pt-b (* 0.25 pi) (* th 4))))
                ((= q 2)
                 (setq txt-ang pi)
                 (setq pt-c (polar pt-b (* 0.75 pi) (* th 4))))
                ((= q 3)
                 (setq txt-ang pi)
                 (setq pt-c (polar pt-b (* 1.25 pi) (* th 4))))
                (t
                 (setq txt-ang 0)
                 (setq pt-c (polar pt-b (* 1.75 pi) (* th 4))))))
            (progn
              (setq pt-c (getpoint pt-b "文字位置:"))
              (if pt-c
                  (setq txt-ang (getangle pt-c "文字方向:")))))
        (if pt-c
            (progn
              (if (null txt-ang) (setq txt-ang 0.0))
              (cond
                ((and (<= (* 0.75 pi) txt-ang) (<= txt-ang (* 1.01 pi)))
                 (setq txt-ang1 (+ txt-ang pi)))
                ((and (< (* 1.01 pi) txt-ang) (< txt-ang (* 1.5 pi)))
                 (setq txt-ang1 (- txt-ang pi)))
                (t (setq txt-ang1 txt-ang)))
              (if (equal txt-ang txt-ang1 1e-9)
                  (setq txtdq "LB")
                  (setq txtdq "RB"))
              (if (> (strlen (@:get-config '@dim:prefix)) 1)
                  (progn
                    (setq prefix-x (substr (@:get-config '@dim:prefix) 1 1))
                    (setq prefix-y (substr (@:get-config '@dim:prefix) 2 1)))
                  (progn
                    (setq prefix-x "X")
                    (setq prefix-y "Y")))
              (if (= 0 (@:get-config '@dim:switch-xy))
                  (setq strx (strcat prefix-x "=" (at-dim:coord-value-str (* unit1 (car pt-b))))
                        stry (strcat prefix-y "=" (at-dim:coord-value-str (* unit1 (cadr pt-b))))
                        strh (if (= 1 (@:get-config '@dim:elevation))
                                 (strcat "H=" (at-dim:coord-value-str (* unit1 (caddr pt-b))))))
                  (setq strx (strcat prefix-x "=" (at-dim:coord-value-str (* unit1 (cadr pt-b))))
                        stry (strcat prefix-y "=" (at-dim:coord-value-str (* unit1 (car pt-b))))
                        strh (if (= 1 (@:get-config '@dim:elevation))
                                 (strcat "H=" (at-dim:coord-value-str (* unit1 (caddr pt-b)))))))
              (if (= 1 (@:get-config '@dim:coordinate-type))
                  (progn
                    (setq txtx
                          (entity:make-text strx
                                            pt-c
                                            th
                                            txt-ang1 0.8 0 txtdq))
                    (setq txty
                          (entity:make-text stry
                                            (polar pt-c (+ txt-ang1 (* 1.5 pi)) (* 1.2 th))
                                            th
                                            txt-ang1 0.8 0 txtdq))
                    (setq ents (list txtx txty))
                    (if (= 1 (@:get-config '@dim:elevation))
                        (progn
                          (setq txth
                                (entity:make-text strh (polar pt-c (+ txt-ang1 (* 1.5 pi)) (* 2.4 th)) th txt-ang1 0.8 0 txtdq))
                          (setq ents (cons txth ents))))
                    (setq text-maxwidth
                          (apply 'max
                                 (mapcar '(lambda (x / box)
                                            (setq box (text:box x))
                                            (distance (car box) (cadr box)))
                                         ents)))
                    ;; 调整为左对齐
                    (if (= 2 (entity:getdxf txtx 72))
                        (mapcar '(lambda (x)
                                   (entity:putdxf
                                    (entity:putdxf x 11
                                                   (polar
                                                    (entity:getdxf x 11)
                                                    (angle (entity:getdxf x 11)
                                                           (entity:getdxf x 10))
                                                    text-maxwidth))
                                    72 0))
                                ents))
                    (setq line
                          (entity:make-lwpolyline
                           (list pt-b
                                 pt-c
                                 (polar pt-c txt-ang text-maxwidth))
                           nil 0 0 0))
                    (entity:putdxf line 38 (caddr pt-b))
                    (setq ents (cons line ents))
                    (if (and layer-name (/= "" layer-name))
                        (mapcar '(lambda (x)
                                   (entity:putdxf x 8 layer-name))
                                ents))
                    ;; 编组
                    (group:make ents (strcat "XY" (@:timestamp))))
                  (progn ;; 引线
                    (setq ml (e2o (entity:make-multileader
                                   (list pt-b pt-c)
                                   (string:from-list
                                    (vl-remove nil (list strx stry strh))
                                    "\\P"))))
                    (if ml
                        (progn
                          (setq sc (@:get-config '@dim:scale))
                          (if (not (and (numberp sc) (> sc 0))) (setq sc 1.0))
                          (vla-put-ScaleFactor ml sc)))))))
        (princ)))
  (princ))

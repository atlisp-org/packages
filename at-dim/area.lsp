(defun at-dim:area (/ lwpls du tu factor res)
  "标注闭合多段线的面积，单位跟随 @dim:draw-units / @dim:text-units。"
  "面积文字实体列表"
  "(at-dim:area)"
  (@::help "标注区域的面积值")
  (setq du (if (null (@:get-config '@dim:draw-units))
               "mm"
               (@:get-config '@dim:draw-units))
        tu (if (null (@:get-config '@dim:text-units))
               "m"
               (@:get-config '@dim:text-units))
        factor (cond
                 ((and (= du "mm") (= tu "m")) 1e-6)
                 ((and (= du "m") (= tu "mm")) 1e6)
                 (t 1.0)))
  (setq lwpls (pickset:to-list (ssget '((0 . "lwpolyline")(70 . 1)))))
  (if lwpls
      (setq res
            (mapcar
             (function
              (lambda (x)
                (entity:make-text
                 (strcat
                  (rtos (* factor (vla-get-area (e2o x))) 2 3)
                  "m\U+00B2")
                 (point:centroid (curve:get-points x))
                 (* (@::get-config '@::draw-scale) 2.5)
                 0 0.8 0 "MM")))
             lwpls)))
  (princ)
  res)

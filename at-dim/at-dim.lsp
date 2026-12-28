;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This file was created by @lisp DEV-tools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; define a first config item  'at-dim:first for package at-dim 's configitem first 
(@:define-config '@dim:layer "dim-coor" "标注图层，为空时为当前图层")
(@:define-config '@dim:arrow "" "箭头样式")
(@:define-config '@dim:units 3 "标注精度，小数位")
(@:define-config '@dim:text-units "m" "标注单位，m米，mm毫米")
(@:define-config '@dim:draw-units "mm" "绘图单位，m米，mm毫米")
(@:define-config '@dim:scale 100.0 "标注比例")
(@:define-config '@dim:textheight 2.5 "标注文字高度")
(@:define-config '@dim:roughness-layer "" "表面粗糙度符号图层，为空时为当前图层")
(@:define-config '@dim:roughness-default "Ra 6.3" "表面粗糙度默认 Ra 值")
(@:define-config '@dim:coordinate-position 0 "坐标标注位置，0 自动，1 手动")
(@:define-config '@dim:coordinate-quadrant 0 "坐标标注自动方位：0 按象限，1 右上，2 左上，3 左下，4 右下")
(@:define-config '@dim:coordinate-type  0 "坐标标注图元类型，0 多重引线，1 文本和多段线")
(@:define-config '@dim:prefix "XY" "标注方式，可选 XY,AB,NE")
(@:define-config '@dim:elevation 1 "标注标高，0不标注标高，1标注标高")
(@:define-config '@dim:switch-xy 1 "XY坐标互换。0 不交换，1 交换")
(@:define-config '@dim:revcloud-layer "REVCLOUD" "修订云线图层，打印图层。")
(@:define-config '@dim:revcloud-color 1 "修订云线颜色(ACI 颜色号)，1 为红色。")
(@:define-config '@dim:slope-layer "坡度标注" "选线标斜率环境图层名")
(@:define-config '@dim:slope-style "坡度标注" "选线标斜率文字样式名")
(@:define-config '@dim:slope-font "complex" "选线标斜率文字样式字体")
(@:define-config '@dim:slope-dimstyle "坡度标注" "选线标斜率标注样式名")
(@:define-config '@dim:slope-dimstyle-template "((70 . 0) (3 . \"\") (41 . 5.0) (42 . 0.625) (43 . 3.75) (44 . 1.25) (73 . 0) (74 . 0) (77 . 1) (78 . 8) (140 . 5.0) (141 . 2.5) (143 . 0.0393701) (147 . 0.625) (171 . 3) (172 . 1) (271 . 0) (272 . 0) (274 . 3) (278 . 44) (283 . 0) (284 . 8))" "选线标斜率标注样式模板(DXF 组码 alist 字符串，供 F7 样式库复用)")
;; (@:get-config 'at-dim:first) 
;; (@:set-config 'at-dim:first  "New Value")
;; Add menu in @lisp panel
(@:add-menu "标注" "标注设置" "(@dim:setup)" )
(@:add-menu "标注" "选线标斜率" "(at-dim:menu-dim-slope)" )
(@:add-menu "标注" "坐标标注" "(at-dim:menu-zbbz)" )
(@:add-menu "标注" "设置比例" "(at-dim:set-scale)" )
(@:add-menu "标注" "标等分弧长" "(at-dim:menu-dimarc-div)" )
(@:add-menu "标注" "剖切符号" "(at-dim:cutting-symbol)")
(@:add-menu "标注" "修订云线" "(at-dim:revcloud)")
(@:add-menu "标注" "表面粗糙度" "(at-dim:roughness)")
(@:add-menu "标注" "批量标注" "(progn (at-dim:batch-dim) (princ))" )
(@:add-menu "标注" "对齐转线性" "(at-dim:dim-aligned->rotated)")
(@:add-menu "标注" "逐点标注" "(at-dim:dim-points)")
(@:add-menu "标注" "平行线间距" "(at-dim:dim-parallel)")
(@:add-menu "标注" "角度标注" "(at-dim:dim-angle)")
(@:add-menu "标注" "标注求和" "(@dim:sum-dim)")
(@:add-menu "标注" "标注面积" "(at-dim:area)")
(@:add-menu "标注" "尺寸偏差" "(at-dim:make-deviation)")
(@:add-menu "标注" "尺寸原值" "(at-dim:true-value)")
(@:add-menu "标注" "修复Z坐标" "(@dim:fixdims)")
(@:add-menu "标注" "切换延伸线" "(@dim:dimext)")

(defun @dim:setup (/ res)
  (setq @::tmp-search-str "@dim")
  (@::edit-config-dialog))
(defun at-dim:env-config (key default / v)
  "读取环境配置 key，空值或未配置时返回 default。"
  (setq v (@:get-config key))
  (if (or (null v) (and (eq 'str (type v)) (= v ""))) default v))

(defun at-dim:default-dimstyle-template ()
  "返回默认的坡度标注样式模板（DXF 组码 alist）。"
  "alist"
  "(at-dim:default-dimstyle-template)"
  '((70 . 0) (3 . "") (41 . 5.0) (42 . 0.625) (43 . 3.75) (44 . 1.25)
    (73 . 0) (74 . 0) (77 . 1) (78 . 8) (140 . 5.0) (141 . 2.5)
    (143 . 0.0393701) (147 . 0.625) (171 . 3) (172 . 1) (271 . 0)
    (272 . 0) (274 . 3) (278 . 44) (283 . 0) (284 . 8)))

(defun at-dim:dimstyle-template (/ raw res out p)
  "读取 @dim:slope-dimstyle-template 配置，返回合法 DXF 组码 alist；配置无效时返回默认模板。"
  "alist"
  "(at-dim:dimstyle-template)"
  (setq raw (@:get-config '@dim:slope-dimstyle-template))
  (setq res (if (and (eq 'str (type raw))
                     (/= "" (vl-string-trim " \t\r\n" raw)))
                (vl-catch-all-apply 'read (list raw))
                nil))
  (if (and res (not (vl-catch-all-error-p res)) (listp res))
      (progn
        (foreach p res
          (if (and (consp p)
                   (integerp (car p))
                   (not (member (car p) '(0 2 100)))
                   (not (null (cdr p)))
                   (member (type (cdr p)) '(INT REAL STR)))
              (setq out (cons p out))))
        (if out (reverse out) (at-dim:default-dimstyle-template)))
      (at-dim:default-dimstyle-template)))

(defun at-dim:ensure-dimstyle (name template / dxf)
  "不存在标注样式 name 时按模板 alist 创建；已存在或创建成功返回 T，失败返回 nil。"
  "T 或 nil"
  "(at-dim:ensure-dimstyle \"坡度标注\" (at-dim:default-dimstyle-template))"
  (if (tblsearch "dimstyle" name)
      T
      (progn
        (setq dxf (list '(0 . "DIMSTYLE")
                        '(100 . "AcDbSymbolTableRecord")
                        '(100 . "AcDbDimStyleTableRecord")
                        (cons 2 name)))
        (if (null (assoc 70 template))
            (setq dxf (append dxf '((70 . 0)))))
        (if (entmakex (append dxf template)) T nil))))

(defun at-dim:set-env (/ obj-st lay sty font dst tmpl)
  "设置坡度标注环境：按配置创建图层/文字样式/标注样式，默认名称与旧实现一致。"
  "T 或 nil"
  "(at-dim:set-env)"
  (setq lay  (at-dim:env-config '@dim:slope-layer "坡度标注")
        sty  (at-dim:env-config '@dim:slope-style "坡度标注")
        font (at-dim:env-config '@dim:slope-font "complex")
        dst  (at-dim:env-config '@dim:slope-dimstyle "坡度标注")
        tmpl (at-dim:dimstyle-template))
  (if (null (tblsearch "layer" lay))
      (layer:make lay 1 nil nil))
  (setvar "clayer" lay)
  (if (null (tblsearch "style" sty))
      (progn
        (setq obj-st (vla-add *STS* sty))
        (vla-put-fontfile obj-st font)))
  (at-dim:ensure-dimstyle dst tmpl))

(defun at-dim:menu-dim-slope (/ ss1)
  (at-dim:set-env)
  (prompt "请选择要标注斜率的直线或多段线:")
  (setq ss1 (pickset:to-list (ssget '((0 . "*line")))))
  (foreach ent% ss1
           (at-dim:dim-slope ent%))
  (princ))

(defun at-dim:dim-slope (ent1 / pts pt-mid len1 ent-text angle-arrow
                                angle-text scale1 dx dy slope-text i%)
  ;; (setq ent1 (car (entsel "请选择一个多段线：")))
  (setq scale1 (@:get-config '@dim:scale))
  (setq pts (curve:pline-2dpoints ent1))
  (setq i% 0)
  (while (< i% (1- (length pts) ))
    (setq angle-text (angle (nth i% pts) (nth (1+ i%) pts)))
    (cond
      ((and (> angle-text  (* 0.5 pi)) (< angle-text pi))
       (setq angle-text (+ angle-text pi)))
      ((and (>= angle-text  pi) (< angle-text (* 1.5 pi)))
       (setq angle-text (- angle-text pi))))

    ;; 竖直线段分母为 0：分别输出“水平/垂直”，避免除零崩溃
    (setq dx (- (car (nth i% pts)) (car (nth (1+ i%) pts)))
          dy (- (cadr (nth i% pts)) (cadr (nth (1+ i%) pts)))
          slope-text
          (cond
            ((equal dy 0.0 1e-9) "水平")
            ((equal dx 0.0 1e-9) "垂直")
            (t (strcat "1:" (rtos (abs (/ dx dy)) 2 2)))))
    (setq ent-text
            (entity:make-text slope-text
                            (setq pt-mid (polar  (nth i% pts) (angle (nth i% pts) (nth (1+ i%) pts))
                                                 (* 0.5 (distance (nth i% pts) (nth (1+ i%) pts)))))
                            (* scale1 2.5)
                            angle-text
                            0.8 0 23))
    (setq angle-arrow (angle (nth i% pts) (nth (1+ i%) pts)))
    (if (< angle-arrow pi) (setq angle-arrow (+ pi angle-arrow)))
    (entity:putdxf (entity:make-leader (polar pt-mid  angle-arrow
                                              (* 0.2 (distance (nth i% pts) (nth (1+ i%) pts))))
                                       (polar pt-mid  (- angle-arrow pi)
                                              (* 0.2  (distance (nth i% pts) (nth (1+ i%) pts))))
                                       )
                   62 1)
    (setq i% (1+ i%))
    )
  )
(defun at-dim:set-scale (/ scale1 cur)
  "交互设置标注比例（浮点数），返回新比例或 nil。"
  "数值或 nil"
  "(at-dim:set-scale)"
  (setq cur (@:get-config '@dim:scale))
  (if (not (numberp cur)) (setq cur 100.0))
  (setq scale1 (getreal (strcat "请输入标注比例 <" (rtos cur 2 2) ">: ")))
  (if (and scale1 (numberp scale1) (> scale1 0))
      (@:set-config '@dim:scale scale1))
  scale1)

(defun at-dim:setup (/ res)
  "打开标注配置对话框（@dim:setup 的 at-dim: 前缀别名）。"
  (@dim:setup))

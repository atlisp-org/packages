;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(@:add-menus
 '("曲线工具"
   ("曲线配置" (@curve:setup))
   ("双线互连" (at-curve:join))
   ("优化多段线" (at-curve:optimize-lwpl))
   ("平滑路口" (at-curve:fillet-road))
   ("曲线面积" (at-curve:area))
   ("曲线长度" (at-curve:length))
   ("每段长度" (at-curve:per-length))
   ("长度表格" (at-curve:length-table))
   ("垂线缺口" (at-curve:notch))
   ("45° 斜接" (at-curve:miter))
   ("连线端点" (at-curve:link-end))
   ("统计线长" (at-curve:stat))
   ("单线变双" (at-curve:dualline))
   ("两线中线" (at-curve:midline))
   ("交点编号" (@curve:inters-number))
   ("排线相连" (@curve:link-obj))
   ("样条转多段" (@curve:spline2lwpl))
   ("lw转3D" (@curve:menu-lw2pl))
   ))
(@:add-menus
 '("曲线工具2"
   ("检查闭合" (at-curve:noclosed-endpt))
   ("清闭合标志" (at-curve:rm-flagpts))
   ("按序号连点" (at-curve:join-by-number))
   ))
(@:define-config
    '@curve:types
    "*POLYLINE,circle,arc,ellipse,spline,region"
  "可操作的曲线的图元类型")
(@:define-config '@curve:dualline-width 120.0 "单线变双线的默认宽度")
(@:define-config '@curve:dualline-closed 0 "单线变双线后封口形式，0:不封口，1:直线，2:半圆")
(@:define-config '@curve:dualline-keep-original 0 "单线变双后是否保留原线属性，0:原线改为 DASHDOT 红色，1:保留原线属性")
(@:define-config '@curve:text-style "" "面积/长度标注文字样式，空=跟随当前样式")
(@:define-config '@curve:per-length-table 0 "每段长度标注后是否输出长度表：0 仅标注，1 落表不分组，2 按图层分组，3 按块分组")

(defun @curve:setup (/ res)
  (setq @::tmp-search-str "@curve")
  (@::edit-config-dialog))
(defun at-curve::apply-text-style (ent / style)
  "给文本图元套用 @curve:text-style 配置的样式；空或样式不存在时保持当前样式。返回 ent。"
  (setq style (@:get-config '@curve:text-style))
  (if (and ent
           (stringp style)
           (/= "" style)
           (member style (tbl:list "textstyle")))
      (entity:putdxf ent 7 style))
  ent)

(defun at-curve:join (/ l1 l2 pts1 pts2)
  (@::prompt "选择两条线，从最近端点连接成一条.")
  (setq curves (pickset:to-list (ssget '((0 . "*line")))))
  (setq pts1 (curve:pline-3dpoints (car curves)))
  (setq pts2 (curve:pline-3dpoints (cadr curves)))
  (if
      (<
       (distance (car pts1) (car pts2))
       (distance (last pts1) (car pts2)))
      (setq pts1 (reverse pts1)))
  (if
      (>
       (distance (last pts1) (car pts2))
       (distance (last pts1) (last pts2)))
      (setq pts2 (reverse pts2)))
  (entdel (car curves))
  (entdel (cadr curves))
  (entity:make-lwpline-bold
   (append pts1 pts2)
   nil
   nil
   0
   0))


(defun at-curve:area (/ lst-curve pts)
  (@::prompt '("标注曲线的的闭合面积"))
  (@:prompt "请选择闭合曲线:")
  (setq lst-curve (pickset:to-list
                   (ssget (list (cons 0 (@:get-config '@curve:types))))))
  (foreach curve lst-curve
           (at-curve::apply-text-style
            (entity:putdxf
             (entity:make-text
              (rtos (vla-get-area (e2o curve)) 2 (if (@::get-config '@::num-precision)
			    (@::get-config '@::num-precision)
			    3
			    ))
              (point:2d->3d (point:centroid (curve:get-points curve)))
              (* (@::get-config '@::text-baseheight) (@:get-config '@::draw-scale))
              0
              0.72
              0
              "mm")
             62
             1)))
  (princ))
(defun at-curve:length (/ lst-curve pts)
  (@::prompt '("在曲线的中点,标注曲线的长度"))
  (@:prompt "请选择曲线:")
  (setq lst-curve (pickset:to-list
                   (ssget (list (cons 0 (@:get-config '@curve:types))))))
  (foreach curve lst-curve
           (at-curve::apply-text-style
            (entity:putdxf
             (entity:make-text
              (rtos (curve:length (e2o curve)) 2 (if (@::get-config '@::num-precision)
			    (@::get-config '@::num-precision)
			    3
			    ))
              (point:2d->3d (curve:midpoint curve))
	      (* (@::get-config '@::text-baseheight) (@:get-config '@::draw-scale))
              0
              0.72
              0
              "mb")
             62
             1)))
  (princ))
(defun at-curve::precision ()
  "返回数值精度配置，未配置时默认 3。"
  (if (@::get-config '@::num-precision)
      (@::get-config '@::num-precision)
      3))

(defun at-curve::round-num (v prec)
  "把数值按 prec 位小数取整为数值。"
  (atof (rtos v 2 prec)))

(defun at-curve::ename-list (sel / res)
  "把选择集 / 单个 ename / ename 列表规整为 ename 列表。"
  (cond
    ((null sel) nil)
    ((= 'PICKSET (type sel)) (pickset:to-list sel))
    ((= 'ENAME (type sel)) (list sel))
    ((= 'LIST (type sel))
     (foreach x sel
       (if (= 'ENAME (type x)) (setq res (append res (list x)))))
     res)
    (t nil)))

(defun at-curve::segment-lengths (ent / n i res)
  "返回曲线各子段长度列表；LWPOLYLINE 逐段，其它曲线取整体长度。"
  (if (= "LWPOLYLINE" (entity:getdxf ent 0))
      (progn
        (setq n (curve:subsegments ent)
              i 0
              res nil)
        (repeat n
          (setq res (append res
                            (list (curve:subsegment-length
                                   ent
                                   (car (curve:subsegment-points ent i))
                                   (cadr (curve:subsegment-points ent i))))))
          (setq i (1+ i)))
        res)
      (list (curve:length ent))))

(defun at-curve::group-name (ent mode / owner rec nm)
  "返回曲线的分组名；mode 为 \"layer\" 按图层，\"block\" 按所在块/空间。"
  (cond
    ((= mode "layer") (entity:get-layer ent))
    ((= mode "block")
     (setq owner (cdr (assoc 330 (entget ent))))
     (if owner
         (progn
           (setq rec (vl-catch-all-apply 'entget (list owner)))
           (if (or (vl-catch-all-error-p rec) (null rec))
               "模型空间"
               (progn
                 (setq nm (cdr (assoc 2 rec)))
                 (cond
                   ((member nm '("*Model_Space" "*MODEL_SPACE")) "模型空间")
                   ((member nm '("*Paper_Space" "*PAPER_SPACE")) "图纸空间")
                   ((and nm (/= "" nm)) nm)
                   (t "未知")))))
         "模型空间"))
    (t "")))

(defun at-curve::length-table-data (curves group-by prec / headers groups g rows
                                    idx cum segs seglen gname subtotal)
  "构造长度表数据，返回 (headers rows)。
rows 列：不分组为 (段号 长度 累计长)；分组为 (分组 段号 长度 累计长) 且每组后带小计行。"
  (setq groups nil)
  (if group-by
      (progn
        (foreach c curves
          (setq g (at-curve::group-name c group-by))
          (if (not (member g groups))
              (setq groups (append groups (list g))))))
      (setq groups (list nil)))
  (setq headers (if group-by
                    (list "分组" "段号" "长度" "累计长")
                    (list "段号" "长度" "累计长"))
        rows nil
        idx 0
        cum 0.0)
  (foreach gname groups
    (setq subtotal 0.0)
    (foreach c curves
      (if (or (null gname)
              (equal gname (at-curve::group-name c group-by)))
          (progn
            (setq segs (at-curve::segment-lengths c))
            (foreach seglen segs
              (setq idx (1+ idx)
                    cum (+ cum seglen)
                    subtotal (+ subtotal seglen))
              (if group-by
                  (setq rows (append rows
                                     (list (list gname
                                                 idx
                                                 (at-curve::round-num seglen prec)
                                                 (at-curve::round-num cum prec)))))
                  (setq rows (append rows
                                     (list (list idx
                                                 (at-curve::round-num seglen prec)
                                                 (at-curve::round-num cum prec))))))))))
    (if group-by
        (setq rows (append rows
                           (list (list gname
                                       "小计"
                                       (at-curve::round-num subtotal prec)
                                       (at-curve::round-num cum prec)))))))
  (list headers rows))

(defun at-curve:ai-length-table (curves pt group-by / lst data headers rows ent)
  "AI 调用入口：根据所选曲线生成段号/长度/累计长表格，支持按图层或块分组。
curves: 选择集、单个 ename 或 ename 列表；pt: 表格插入点；
group-by: nil 不分组，\"layer\" 按图层，\"block\" 按块。
返回表格 ename，失败返回 nil。
示例: (at-curve:ai-length-table (ssget '((0 . \"LWPOLYLINE\"))) '(0 0 0) \"layer\")"
  (setq lst (at-curve::ename-list curves))
  (if (null lst)
      (progn (princ "\nat-curve: 未选择有效曲线，未生成长度表。") nil)
      (progn
        (setq group-by (cond
                         ((null group-by) nil)
                         ((= (strcase (if (stringp group-by) group-by "")) "LAYER") "layer")
                         ((= (strcase (if (stringp group-by) group-by "")) "BLOCK") "block")
                         (t nil)))
        (setq data (at-curve::length-table-data lst group-by (at-curve::precision))
              headers (car data)
              rows (cadr data))
        (if (null table:make)
            (vl-catch-all-apply 'require (list 'table:*)))
        (if (null table:make)
            (progn (princ "\nat-curve: 表格模块 table 未加载，未生成长度表。") nil)
            (progn
              (setq ent (vl-catch-all-apply 'table:make
                                            (list pt "曲线长度表" headers rows)))
              (if (vl-catch-all-error-p ent)
                  (progn
                    (princ (strcat "\nat-curve: 生成长度表失败: "
                                   (vl-catch-all-error-message ent)))
                    nil)
                  ent))))))

(defun at-curve:length-table (/ curves mode pt)
  (@::prompt '("生成曲线长度表格"))
  (@:prompt "请选择曲线:")
  (setq curves (pickset:to-list
                (ssget (list (cons 0 (@:get-config '@curve:types))))))
  (if curves
      (progn
        (setq mode (ui:select "分组方式" '("不分组" "按图层" "按块")))
        (if mode
            (progn
              (setq pt (getpoint (@:speak "请点击表格插入点:")))
              (if pt
                  (at-curve:ai-length-table
                   curves pt
                   (cond ((= mode "按图层") "layer")
                         ((= mode "按块") "block")
                         (t nil))))))))
  (princ))

(defun at-curve:per-length (/ lst-curve pts i bulges lt-pt)
  (@::prompt '("标注曲线的每段长度"))
  (@:prompt "请选择曲线:")
  (setq lst-curve (pickset:to-list
                   (ssget (list (cons 0 (@:get-config '@curve:types))))))
  (foreach curve lst-curve
	   (cond
	    ((= "LWPOLYLINE" (entity:getdxf curve 0))
	     ;; 少闭合曲线最后段
	     (setq i 0)
	     (setq bulges (curve:pline-convexity curve))
	     (repeat (curve:subsegments curve)
		     (at-curve::apply-text-style
		      (entity:putdxf
		       (entity:make-text
		       (rtos (curve:subsegment-length
			      curve
			      (car (curve:subsegment-points curve i))
			      (cadr (curve:subsegment-points curve i)))
			     2 (if (@::get-config '@::num-precision)
				   (@::get-config '@::num-precision)
				   3
				   ))
		       (point:2d->3d
			(if (= 0 (nth i bulges))
			    (point:mid
			     (car (curve:subsegment-points curve i))
			     (cadr (curve:subsegment-points curve i)))
			  (polar
			   (point:mid
			    (car (curve:subsegment-points curve i))
			    (cadr (curve:subsegment-points curve i)))
			   (-(angle  (car (curve:subsegment-points curve i))
				     (cadr (curve:subsegment-points curve i)))
			     (* 0.5 pi)
			     )
			   (* (nth i bulges) 0.5
			      (distance 
			       (car (curve:subsegment-points curve i))
			       (cadr (curve:subsegment-points curve i)))))
			  ))
		       
		       (* (@::get-config '@::text-baseheight) (@:get-config '@::draw-scale))
		       (angle  (car (curve:subsegment-points curve i))
			       (cadr (curve:subsegment-points curve i)))
		       0.72
		       0
		       "mb")
		       62
		       1))
		     (setq i (1+ i))
		     ))
	    (t
             (at-curve::apply-text-style
              (entity:putdxf
               (entity:make-text
                (rtos (curve:length (e2o curve)) 2 (if (@::get-config '@::num-precision)
			    (@::get-config '@::num-precision)
			    3
			    ))
                (point:2d->3d (curve:midpoint curve))
                (* (@::get-config '@::text-baseheight) (@:get-config '@::draw-scale))
                0
                0.72
                0
                "mb")
               62
                1))

	     )))
  (if (and lst-curve (> (@:get-config '@curve:per-length-table) 0))
      (progn
        (setq lt-pt (getpoint (@:speak "请点击长度表插入点:")))
        (if lt-pt
            (at-curve:ai-length-table
             lst-curve lt-pt
             (cond ((= 2 (@:get-config '@curve:per-length-table)) "layer")
                   ((= 3 (@:get-config '@curve:per-length-table)) "block")
                   (t nil))))))
  (princ))
(defun at-curve::offset-one (obj dist / res val)
  "对 VLA 对象做单次偏移，返回偏移得到的新图元；失败返回 nil。"
  (setq res (vl-catch-all-apply 'vla-offset (list obj dist)))
  (if (or (vl-catch-all-error-p res) (null res))
      nil
      (progn
        (setq val (vlax-variant-value res))
        (if (p:safearrayp val)
            (car (vlax-safearray->list val))
            val))))

(defun at-curve::curve-tangent (ent at-start / par p)
  "返回曲线在起点或终点处的二维切向向量，失败返回 nil。"
  (setq par (vl-catch-all-apply
             (if at-start 'vlax-curve-getStartParam 'vlax-curve-getEndParam)
             (list ent))
        p (if (or (vl-catch-all-error-p par) (null par))
              nil
              (vl-catch-all-apply 'vlax-curve-getFirstDeriv (list ent par))))
  (if (or (vl-catch-all-error-p p) (null p))
      nil
      (list (car p) (cadr p))))

(defun at-curve::cap-bulge (p1 p2 outward / vx vy s)
  "计算从 p1 到 p2 且朝 outward 方向鼓出的半圆凸度（±1）。
正凸度（逆时针）弧的中点位于弦 p1->p2 的右侧法向 (vy, -vx)。"
  (setq vx (- (car p2) (car p1))
        vy (- (cadr p2) (cadr p1))
        s (+ (* vy (car outward))
             (* (- vx) (cadr outward))))
  (if (< s 0.0) -1.0 1.0))

(defun at-curve:dualline (/ dualline-width lst-curve curve curve1 curve2
                          pts-curve1 pts-curve2 ost oen
                          p1s p1e p2s p2e tstart tend
                          out-start out-end bstart bend)
  (@::prompt '("将单线双向偏移成双线。"))
  (if (= 0 (@:get-config '@curve:dualline-keep-original))
      (if (null (member "DASHDOT" (tbl:list "linetype")))
          (vla-load *LTS* "DASHDOT" (findfile "acadiso.lin"))))
  (setq dualline-width (getdist (strcat "\n" (@:speak "输入双线宽度") "<" (rtos (@:get-config '@curve:dualline-width) 2 3) ">：")))
  (if dualline-width (@::set-config '@curve:dualline-width dualline-width))
  (setq lst-curve (pickset:to-list
                   (ssget (list (cons 0 (@:get-config '@curve:types))))))
  (foreach curve lst-curve
    (setq curve1 (at-curve::offset-one (e2o curve)
                                       (* 0.5 (@:get-config '@curve:dualline-width)))
          curve2 (at-curve::offset-one (e2o curve)
                                       (* -0.5 (@:get-config '@curve:dualline-width))))
    (if (and curve1 curve2)
        (progn
          ;; 默认保持原行为：原线改为 DASHDOT 红色中心线；配置为 1 时保留原线属性
          (if (= 0 (@:get-config '@curve:dualline-keep-original))
              (progn
                (entity:putdxf curve 6 "DASHDOT")
                (entity:putdxf curve 62 1)))
          ;; 封口
          (if (> (@::get-config '@curve:dualline-closed) 0)
              (progn
                (setq pts-curve1 (curve:get-points curve1)
                      pts-curve2 (curve:get-points curve2))
                (if (and pts-curve1 pts-curve2)
                    (progn
                      ;; 以原线起/终点为基准配对两侧偏移线的端点，不依赖偏移线方向
                      (setq ost (vl-catch-all-apply 'vlax-curve-getStartPoint (list (e2o curve)))
                            oen (vl-catch-all-apply 'vlax-curve-getEndPoint (list (e2o curve))))
                      (if (or (vl-catch-all-error-p ost) (null ost)
                              (vl-catch-all-error-p oen) (null oen))
                          (setq ost nil)
                          (progn
                            (if (<= (distance (car pts-curve1) ost)
                                    (distance (car (reverse pts-curve1)) ost))
                                (setq p1s (car pts-curve1)
                                      p1e (car (reverse pts-curve1)))
                                (setq p1s (car (reverse pts-curve1))
                                      p1e (car pts-curve1)))
                            (if (<= (distance (car pts-curve2) ost)
                                    (distance (car (reverse pts-curve2)) ost))
                                (setq p2s (car pts-curve2)
                                      p2e (car (reverse pts-curve2)))
                                (setq p2s (car (reverse pts-curve2))
                                      p2e (car pts-curve2)))
                            (cond
                              ((= 1 (@::get-config '@curve:dualline-closed))
                               (entity:make-line p1s p2s)
                               (entity:make-line p1e p2e))
                              ((= 2 (@::get-config '@curve:dualline-closed))
                               ;; 半圆封口：按原曲线端部切向向外鼓出确定凸度正负
                               (setq tstart (at-curve::curve-tangent curve T)
                                     tend (at-curve::curve-tangent curve nil)
                                     out-start (if tstart
                                                   (list (- (car tstart)) (- (cadr tstart)))
                                                   (list (- (car ost) (car oen))
                                                         (- (cadr ost) (cadr oen))))
                                     out-end (if tend
                                                 tend
                                                 (list (- (car oen) (car ost))
                                                       (- (cadr oen) (cadr ost))))
                                     bstart (at-curve::cap-bulge p1s p2s out-start)
                                     bend (at-curve::cap-bulge p1e p2e out-end))
                               (entity:make-lwpolyline
                                (list p1s p2s)
                                (list bstart bstart)
                                0 0 0)
                               (entity:make-lwpolyline
                                (list p1e p2e)
                                (list bend bend)
                                0 0 0))))))))))))
  (princ))

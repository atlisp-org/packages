(@:define-config 'route-of-hole2shape:offset 3.0 "刀路相对原多段线的偏移量，正为外偏，负数为内偏。")
(@:define-config 'ROUTE-OF-HOLE2SHAPE:layer  "BBB" "刀路线所在图层")
(@:define-config 'ROUTE-OF-HOLE2SHAPE:color  200 "新建的刀路线颜色")
(@:define-config 'route-of-hole2shape:c2pl-vertex  4 "圆转多段线的顶点数。该值不得小于2")
(setq route-of-hole2shape:*show-clockwise* nil)
(@:add-menus
 '(("孔到边刀路"
    ("设置" "(route-of-hole2shape:config)")
    ("手动刀路" "(route-of-hole2shape:menu-route)")
    ("自动刀路" "(route-of-hole2shape:auto)")
    ("圆变PL线" "(route-of-hole2shape:c2pl)")
    ;;("显隐方向" "(route-of-hole2shape:show-clockwise)")
    ("删除刀路" "(route-of-hole2shape:remove-route)")
    ("PL圆分色" "(route-of-hole2shape:bianbie)")
    )))

(defun route-of-hole2shape:input-cancel (fn / v)
  "执行交互输入函数 fn；用户取消或按 ESC 等错误时返回 nil，正常返回输入值。
示例: (route-of-hole2shape:input-cancel (function (lambda () (entsel))))"
  (setq v (vl-catch-all-apply fn nil))
  (if (vl-catch-all-error-p v) nil v))

;; 判断多段线是否闭合（按位判断组码 70，兼容带其它标志位的闭合多段线）
(defun route-of-hole2shape:closed-p (ent / flag)
  "判断图元 ent 是否为闭合多段线（按位判断组码 70），返回 T 或 nil。
示例: (route-of-hole2shape:closed-p (car (entsel)))"
  (setq flag (if ent (entity:getdxf ent 70) nil))
  (if (numberp flag) (/= 0 (logand 1 flag)) nil))

;; 将旧式 POLYLINE 转换为临时 LWPOLYLINE
(defun route-of-hole2shape:polyline->lwpolyline (ent / data v vd pts layer closed v10 v42)
  "将旧式 POLYLINE 图元转换为临时 LWPOLYLINE 并返回其 ename；不是 POLYLINE 或失败返回 nil。
示例: (route-of-hole2shape:polyline->lwpolyline (car (entsel)))"
  (setq data (if ent (entget ent) nil))
  (if (and data (= "POLYLINE" (strcase (cdr (assoc 0 data)))))
      (progn
	(setq layer (cdr (assoc 8 data))
	      closed (if (/= 0 (logand 1 (cdr (assoc 70 data)))) 1 0)
	      v (entnext ent)
	      pts nil)
	(while (and v (setq vd (entget v))
		    (/= "SEQEND" (strcase (cdr (assoc 0 vd)))))
	  (if (= "VERTEX" (strcase (cdr (assoc 0 vd))))
	      (progn
		(setq v10 (cdr (assoc 10 vd))
		      v42 (cdr (assoc 42 vd)))
		(if v10
		    (setq pts (cons (list (car v10) (cadr v10) (if v42 v42 0.0)) pts)))))
	  (setq v (entnext v)))
	(setq pts (reverse pts))
	(if pts
	    (entmakex
	     (append
	      (list '(0 . "LWPOLYLINE")
		    '(100 . "AcDbEntity")
		    (if layer (cons 8 layer) '(8 . "0"))
		    '(100 . "AcDbPolyline")
		    (cons 90 (length pts))
		    (cons 70 closed))
	      (apply 'append
		     (mapcar '(lambda (p)
				(append (list (cons 10 (list (car p) (cadr p))))
					(if (/= 0.0 (caddr p))
					    (list (cons 42 (caddr p)))
					  nil)))
			     pts))))
	  nil))
    nil))

;; 判断配置键符号名是否以指定前缀开头（不区分大小写，避免 wcmatch 跨 CAD 差异）
(defun route-of-hole2shape:config-key-prefix-p (sym prefix / name pfx)
  "判断配置键符号 sym 的名称是否以字符串 prefix 开头（不区分大小写），返回 T 或 nil。
示例: (route-of-hole2shape:config-key-prefix-p 'route-of-hole2shape:offset \"ROUTE-OF-HOLE2SHAPE:\")"
  (setq name (strcase (vl-symbol-name sym))
	pfx (strcase prefix))
  (= pfx (substr name 1 (strlen pfx))))

(defun route-of-hole2shape:config (/ res res%)
  "打开包配置对话框；确认后保存配置返回 T，取消返回 nil。"
  (setq res
	(route-of-hole2shape:input-cancel
	 '(lambda ()
	    (ui:input "配置信息"
		      (mapcar '(lambda (x) (list (strcase (vl-symbol-name (car x)) T)(cadr x)(cddr x)))
			      (vl-remove-if '(lambda (x) (not (route-of-hole2shape:config-key-prefix-p (car x) "ROUTE-OF-HOLE2SHAPE:")))
					    (if @:*config.db*
						@:*config.db* (@:load-config))))))))
  (if (null res)
      (progn (princ "\n已取消。") nil)
    (progn
      (foreach res% res
	(@:set-config (read (car res%)) (cdr res%)))
      T)))

(defun route-of-hole2shape:input-offset (/ res res%)
  "打开偏移量设置对话框；确认后保存配置返回 T，取消返回 nil。"
  (setq res
	(route-of-hole2shape:input-cancel
	 '(lambda ()
	    (ui:input "配置信息"
		      (mapcar '(lambda (x) (list (strcase (vl-symbol-name (car x)) T)(cadr x)(cddr x)))
			      (vl-remove-if '(lambda (x) (not (= "ROUTE-OF-HOLE2SHAPE:OFFSET" (strcase (vl-symbol-name (car x))))))
					    (if @:*config.db*
						@:*config.db* (@:load-config))))))))
  (if (null res)
      (progn (princ "\n已取消。") nil)
    (progn
      (foreach res% res
	(@:set-config (read (car res%)) (cdr res%)))
      T)))

(defun route-of-hole2shape:menu-route (/ pt-c pt-pl clockwise offset ent-shape sel ss r)
  (setq sel (route-of-hole2shape:input-cancel
	      '(lambda () (entsel "\n选择圆："))))
  (if (null sel)
      (progn (princ "\n未选择圆，已取消。") nil)
    (progn
      (setq pt-c (entity:getdxf (car sel) 10))
      (if (null pt-c)
	  (progn (princ "\n所选对象无效，已取消。") nil)
	(progn
	  (setq pt-pl
		(@:with-state '("OSMODE")
		  (function
		   (lambda ()
		     (setvar "osmode" 16383)
		     (route-of-hole2shape:input-cancel
		      '(lambda () (getpoint pt-c "\n选择多段线:")))))))
	  (if (vl-catch-all-error-p pt-pl) (setq pt-pl nil))
	  (if (null pt-pl)
	      (progn (princ "\n未选择多段线，已取消。") nil)
	    (progn
	      (setq ss (route-of-hole2shape:input-cancel
			'(lambda () (ssget pt-pl '((0 . "lwpolyline"))))))
	      (setq ent-shape (if ss (car (pickset:to-list ss)) nil))
	      (if (null ent-shape)
		  (progn (princ "\n未找到多段线，已取消。") nil)
		(progn
		  (setq r (vl-catch-all-apply
			   '(lambda ()
			      (ui:confirm "顺时针方向点确定，逆时针点取消."))))
		  (if (vl-catch-all-error-p r)
		      (progn (princ "\n已取消。") nil)
		    (progn
		      (setq clockwise r)
		      (if (null (route-of-hole2shape:input-offset))
			  (progn (princ "\n已取消。") nil)
			(progn
			  (setq offset (@:get-config 'route-of-hole2shape:offset))
			  (route-of-hole2shape:route pt-c ent-shape clockwise offset nil))))))))))))))

(defun route-of-hole2shape:route (pt-c ent-pl clockwise offset closeto?
				       / ent-src ent-shape ent-shape1 ent-pts pt-closeto
				       convexity closed? ent-route result new-pts new-convexity O i)
  ;; closeto? T 为曲线上的任意点， nil 为曲线上的顶点
  ;;选择多段线
  ;; 方向不同 正负不同
  (if (null layer:make) (require 'layer:*))
  (layer:make (@:get-config  'ROUTE-OF-HOLE2SHAPE:layer)
	    (@:get-config  'ROUTE-OF-HOLE2SHAPE:color)
	    nil nil)
  (if (null offset) (setq offset (@:get-config 'route-of-hole2shape:offset)))
  ;; 旧式 POLYLINE 先转换为临时 LWPOLYLINE 参与计算，结束后清理
  (setq ent-src ent-pl)
  (if (and ent-pl
	   (= "POLYLINE" (strcase (cdr (assoc 0 (entget ent-pl))))))
      (setq ent-pl (route-of-hole2shape:polyline->lwpolyline ent-pl)))
  ;; 计算过程包裹在状态保护中：异常时恢复 OSMODE，随后清理临时偏移多段线
  (setq result
	(@:with-state '("OSMODE")
	  (function
	   (lambda ()
	     (setq ent-shape (route-of-hole2shape:offset-shape ent-pl offset))
  (setq closed? (entity:getdxf ent-shape 70))
  ;; 逆时针点序不对
  (if (and (/= (curve:clockwisep ent-shape)
	       clockwise)
	   (route-of-hole2shape:closed-p ent-shape))
      (progn
	(setq ent-shape1 (curve:lwpl-turn-clockwise ent-shape))
	(entdel ent-shape)
	(setq ent-shape ent-shape1
	      ent-shape1 nil)
 	))

  (setq ent-pts (curve:pline-3dpoints ent-shape))
  (setq convexity (curve:pline-convexity ent-shape))
  (if (> (length ent-pts) (entity:getdxf ent-shape 90))
      (if closeto?
	  (setq ent-pts (reverse(cdr(reverse ent-pts))))
	(setq ent-pts (cdr ent-pts))))
  (if (> (length convexity) (entity:getdxf ent-shape 90))
      (setq convexity (reverse(cdr(reverse convexity)))))
  (if (route-of-hole2shape:closed-p ent-shape)
      (if closeto?
	  (setq pt-closeto (route-of-hole2shape:pt-closeto-curve pt-c ent-shape))
	(setq pt-closeto (route-of-hole2shape:pt-closeto-vertex pt-c ent-shape)))
    (if (< (distance pt-c (car ent-pts))
	   (distance pt-c (last ent-pts)))
	(setq pt-closeto (car ent-pts))
      (progn
	(setq pt-closeto (last ent-pts))
	(setq ent-pts (reverse ent-pts)))))
			  
   ;; 最近点是否与顶点重合
  (setq i -3)
  (while (and
	  (> (distance (car ent-pts) pt-closeto) 0.00001)
	  (not (curve:pt-in-arc-p
		    pt-closeto
		    (car ent-pts)
		    (cadr ent-pts)
		    (car convexity)))
	  (<= i (length ent-pts)))
    (setq ent-pts (append (cdr ent-pts) (list (car ent-pts))))
    (setq convexity (append (cdr convexity) (list (car convexity))))
    (setq i (1+ i))
    )
  (setq ent-pts (append (cdr ent-pts) (list (car ent-pts))))
  (setq convexity (append (cdr convexity) (list (car convexity))))
  ;; 修正最后两点相同
  ;; (if (= (car (reverse ent-pts))
  ;; 	 (cadr (reverse ent-pts)))
  ;;     (setq ent-pts (reverse (cdr (reverse ent-pts)))))
  
  ;; 修正 凸度
  (if (equal (apply 'min (mapcar '(lambda(x)(distance x pt-closeto)) ent-pts))
	     0.0 0.0000001)
      (progn
	(princ "最近点为顶点\n")
	(if (route-of-hole2shape:closed-p ent-shape)
	    (progn
	      (if (equal 0.0 (distance pt-closeto (car ent-pts)) 0.0000001)
		  (progn 
		    (setq ent-pts (append (cdr ent-pts)(list (car ent-pts))))
		    (setq convexity (append (cdr convexity)(list (car convexity)))))
		    )
	      (setq new-convexity (append (list 0) convexity (list 0)))
	      (setq new-pts (append (list pt-c pt-closeto) ent-pts )))
	  (progn 
	    (setq new-convexity (append (list 0) convexity))
	    (setq new-pts (append (list pt-c pt-closeto) (reverse (cdr (reverse ent-pts))))))))
      (progn
	(setq new-convexity
	      (if (= 0 (last convexity))
		  (setq convexity (append (list 0 0) convexity (list 0)))
		(progn 
		  (setq O (curve:bulge2O (last ent-pts)(car ent-pts)(last convexity)))
		  (setq convexity
			(append (list 0)
				(list (* (if (> (last convexity)0) 1 -1)(curve:O2bulge pt-closeto
									   (car ent-pts)
									   O)))
				(reverse(cdr (reverse convexity)))
				(list  (* (if (> (last convexity)0) 1 -1) ;;(if clockwise 1 -1)
					  (curve:O2bulge pt-closeto
							 (last ent-pts)
							 O)))
				(list 0)))
		  )))
	(setq new-pts (append (list pt-c pt-closeto) ent-pts (list pt-closeto)))
	;;(format t "vertexs ~a | ~a" (length new-pts)(length ent-pts))

	))
  ;; (princ "\n")
  ;; (princ convexity)(princ "\n")
  ;; (princ ent-pts)(princ "\n")
  ;; (princ "\n")
  ;; (princ new-convexity)(princ "\n")
  ;; (princ new-pts)(princ "\n")
  ;;(curve:ptoncurve pt ;; 顺时针为 红，逆时针为
	     (setvar "osmode" 0)
	     (setq ent-route
		   (entity:make-lwpline-bold
		    new-pts new-convexity nil closed? 0))
	     (setq ent-route (entity:putdxf ent-route 62 222))
	     (setq ent-route
		   (entity:putdxf ent-route 8 (@:get-config 'route-of-hole2shape:layer)))
	     (entdel ent-shape)
	     (setq ent-shape nil)
	     ent-route))))
  (if ent-shape
      (progn
	(vl-catch-all-apply 'entdel (list ent-shape))
	(setq ent-shape nil)))
  (if (and ent-pl (/= ent-pl ent-src))
      (progn
	(vl-catch-all-apply 'entdel (list ent-pl))
	(setq ent-pl nil)))
  (if (vl-catch-all-error-p result)
      (progn
	(if ent-route
	    (vl-catch-all-apply 'entdel (list ent-route)))
	(princ (strcat "\n生成刀路失败：" (vl-catch-all-error-message result)))
	nil)
    result))

;; 曲线偏移
(defun route-of-hole2shape:offset-shape (ent offset / off)
  (if (null offset) (setq offset (@:get-config 'route-of-hole2shape:offset)))
  (if (route-of-hole2shape:closed-p ent)
      (progn
	(if (curve:clockwisep ent)
	    (setq off (- offset))
	  (setq off offset))
	(o2e(car (vlax-safearray->list(vlax-variant-value (vla-Offset (e2o ent) off))))))
    (o2e(vla-copy (e2o ent)))))
  

;; 点到曲线的最小距离点
(defun route-of-hole2shape:pt-closeto-curve (pt ent)
  (vlax-curve-getclosestpointto (e2o ent) pt))
;; 点到曲线的最小距离点
(defun route-of-hole2shape:pt-closeto-vertex (pt ent / pts )
  (setq pts (curve:pline-3dpoints ent))
  (car (vl-sort pts '(lambda (x y)
		       (< (distance pt x)(distance pt y))))))
;; 过程
;; 1. 根据 :offset 生成shape; 2. shape 内有 hole 的，连接 hole (最近点)
(defun route-of-hole2shape:auto (/ clockwise shapes hole-ent offset vertexs ss r
					     shape% shape-work cpt hole-ss hole-centers dup cp)
  (@:help (strcat "自动刀路:\n"
		  " 1. 选择刀路方向，顺时针 or 逆时针\n"
		  " 2. 设置偏移量\n"
		  " 3. 选择 shape "))
  (setq r (vl-catch-all-apply
	    '(lambda () (ui:confirm "顺时针方向点确定，逆时针点取消."))))
  (if (vl-catch-all-error-p r)
      (progn (princ "\n已取消。") nil)
    (progn
      (setq clockwise r)
      (if (null (route-of-hole2shape:input-offset))
	  (progn (princ "\n已取消。") nil)
	(progn
	  (setq offset (@:get-config 'route-of-hole2shape:offset))
	  (setq ss (route-of-hole2shape:input-cancel
		     '(lambda () (ssget '((0 . "LWPOLYLINE,POLYLINE"))))))
	  (setq shapes (if ss (pickset:to-list ss) nil))
	  (if (null shapes)
	      (progn (princ "\n未选择多段线，已取消。") nil)
	    (progn
	      (setq r
		    (vl-catch-all-apply
		     '(lambda ()
			(foreach shape% shapes
			  (if (route-of-hole2shape:closed-p shape%)
			      (progn
				(setq shape-work
				      (if (= "POLYLINE"
					     (strcase (cdr (assoc 0 (entget shape%)))))
					  (route-of-hole2shape:polyline->lwpolyline shape%)
					shape%))
				(if (and shape-work (curve:pline-3dpoints shape-work))
				    (progn
				      (setq hole-ss
					    (ssget "WP"
						   (curve:pline-3dpoints shape-work)
						   '((0 . "CIRCLE")))
					    hole-centers nil)
				      (foreach hole-ent (if hole-ss (pickset:to-list hole-ss) nil)
					(setq cpt (entity:getdxf hole-ent 10)
					      dup nil)
					(if cpt
					    (progn
					      (foreach cp hole-centers
						(if (< (distance cp cpt) 0.0001)
						    (setq dup T)))
					      (if (not dup)
						  (setq hole-centers (cons cpt hole-centers))))))
				      (setq hole-centers (reverse hole-centers))
				      (if hole-centers
					  (progn
					    (princ "发现内部孔,准备生成刀路")
					    (foreach cpt hole-centers
					      (route-of-hole2shape:route
					       cpt shape-work clockwise offset T)))
					(if (curve:lwpl-is-circle-p shape-work)
					    (progn
					      (setq vertexs (curve:pline-3dpoints shape-work))
					      (route-of-hole2shape:route
					       (curve:bulge2O (car vertexs)
							      (cadr vertexs)
							      (car (curve:pline-convexity shape-work)))
					       shape-work clockwise offset T))
					  (princ "没有发现内部孔，跳过。"))))
				  (princ "没有发现内部孔，跳过。"))
				(if (and shape-work (/= shape-work shape%))
				    (vl-catch-all-apply 'entdel (list shape-work)))))))))
	      (if (vl-catch-all-error-p r)
		  (princ (strcat "\n自动刀路处理出错：" (vl-catch-all-error-message r)))
		(princ)))))))))


(defun route-of-hole2shape:remove-route (/ ss)
  (@:help (strcat "框选要删除的刀路线。"))
  (setq ss (route-of-hole2shape:input-cancel
	     '(lambda ()
		(ssget (list '(0 . "lwpolyline")
			     (cons 8 (@:get-config 'ROUTE-OF-HOLE2SHAPE:layer)))))))
  (if (null ss)
      (progn (princ "\n未选择刀路，已取消。") nil)
    (progn
      (mapcar 'entdel (pickset:to-list ss))
      (princ))))

(defun route-of-hole2shape:c2pl (/ circles ss)
  (@:help (strcat "把圆转换为多段线。\n"))
  (prompt "请选择要进行转换的圆:")
  (setq ss (route-of-hole2shape:input-cancel
	     '(lambda () (ssget '((0 . "circle"))))))
  (setq circles (if ss (pickset:to-list ss) nil))
  (if (null circles)
      (progn (princ "\n未选择圆，已取消。") nil)
    (progn
      (if (< (@:get-config 'route-of-hole2shape:c2pl-vertex) 2)
	  (@:set-config 'route-of-hole2shape:c2pl-vertex 4))
      (mapcar '(lambda (x) (curve:circle2lwpl x (fix (@:get-config 'route-of-hole2shape:c2pl-vertex))))  circles)
      (mapcar 'entdel circles)
      (princ))))
(defun route-of-hole2shape:show-clockwise (/ x)
  (foreach x  (pickset:to-list
	       (ssget "x" (list '(0 . "lwpolyline")
				(cons 8 (@:get-config 'ROUTE-OF-HOLE2SHAPE:layer)))))
	   
	     ;;(if route-of-hole2shape:*show-clockwise*
	   (progn
	     
	     (if (curve:clockwisep x)
		 (entity:putdxf x 62 1)
	       (entity:putdxf x 62 2)))
	   ;;(setq route-of-hole2shape:*show-clockwise* nil)
		   
	       ;; (progn
	       ;; 	 (entity:putdxf x 62 256)
	       ;; 	 (setq route-of-hole2shape:*show-clockwise* T)
	       ;; 	 )
	       )
  (princ))
(defun ROUTE-OF-HOLE2SHAPE:bianbie (/ ss ent%)
  (setq ss (route-of-hole2shape:input-cancel
	     '(lambda () (ssget '((0 . "lwpolyline,circle"))))))
  (if (null ss)
      (progn (princ "\n未选择对象，已取消。") nil)
    (progn
      (foreach ent% (pickset:to-list ss)
	(cond
	 ((= "CIRCLE" (entity:getdxf ent% 0))
	  (entity:putdxf ent% 62 1))
	 ((= "LWPOLYLINE" (entity:getdxf ent% 0))
	  (entity:putdxf ent% 62 2))))
      (princ))))

;; 判断点是否在多段线顶点围成的多边形内（射线法，供 ai-auto 匹配孔与形状）
(defun route-of-hole2shape:pt-in-poly-p (pt pts / inside i j n xi yi xj yj py)
  "判断点 pt 是否位于由 pts 围成的多边形内部，返回 T 或 nil。
示例: (route-of-hole2shape:pt-in-poly-p '(5 5 0) '((0 0 0) (10 0 0) (10 10 0) (0 10 0) (0 0 0)))"
  (setq py (cadr pt)
	i 0
	j (1- (length pts))
	inside nil)
  (while (< i (length pts))
    (setq xi (car (nth i pts))
	  yi (cadr (nth i pts))
	  xj (car (nth j pts))
	  yj (cadr (nth j pts)))
    (if (and (/= yi yj)
	     (< (min yi yj) py)
	     (<= py (max yi yj)))
	(if (< (car pt) (+ xi (/ (* (- xj xi) (- py yi)) (- yj yi))))
	    (setq inside (not inside))))
    (setq j i
	  i (1+ i)))
  inside)

;; AI 调用入口：无交互生成单条刀路，返回刀路 ename，失败返回 nil。
(defun route-of-hole2shape:ai-route (pt-c ent-pl clockwise offset closeto? / ent-route)
  "AI 调用入口：由孔心点 pt-c、多段线 ename ent-pl 生成刀路；不弹框、不等待交互输入。
clockwise 为 T 表示顺时针、nil 表示逆时针；offset 为偏移量，nil 时读取配置；
closeto? 为 T 时连接曲线上最近点，nil 时连接最近顶点。"
  "刀路 ename；失败返回 nil。"
  "(route-of-hole2shape:ai-route '(50 50 0) (car (entsel)) T 3.0 T)"
  (if (and pt-c
	   (listp pt-c)
	   (numberp (car pt-c))
	   ent-pl
	   (entity:getdxf ent-pl 0))
      (progn
	(if (null offset)
	    (setq offset (@:get-config 'route-of-hole2shape:offset)))
	(setq ent-route
	      (vl-catch-all-apply
	       '(lambda ()
		  (route-of-hole2shape:route pt-c ent-pl clockwise offset closeto?))))
	(if (vl-catch-all-error-p ent-route) nil ent-route))
    nil))

;; AI 调用入口：批量生成刀路，返回生成的刀路 ename 列表（按处理顺序）。
(defun route-of-hole2shape:ai-auto (shapes holes clockwise offset closeto? / results
				     shape% shape-work pts hole% pt-c hpts shape-p ent-route)
  "AI 调用入口：由形状 LWPOLYLINE ename 列表 shapes 与孔列表 holes 批量生成刀路。
holes 可为 CIRCLE ename 列表、点列表或单个 ename/点；位于某形状内部的孔逐个生成刀路，
无内部孔的圆拟合多段线从其圆心生成刀路。clockwise/offset/closeto? 同 ai-route；不弹框、不等待交互输入。"
  "成功生成的刀路 ename 列表，跳过无效或不满足条件的形状。"
  "(route-of-hole2shape:ai-auto (list (car (entsel))) nil T 3.0 T)"
  (if (and shapes (not (listp shapes))) (setq shapes (list shapes)))
  (if (and holes
	   (or (not (listp holes)) (numberp (car holes))))
      (setq holes (list holes)))
  (if (null offset) (setq offset (@:get-config 'route-of-hole2shape:offset)))
  (setq hpts nil)
  (foreach hole% holes
    (cond
      ((and (listp hole%) (numberp (car hole%)))
       (setq hpts (cons hole% hpts)))
      ((entity:getdxf hole% 10)
       (setq hpts (cons (entity:getdxf hole% 10) hpts)))))
  (setq hpts (reverse hpts))
  (foreach shape% shapes
    (setq shape-work
	  (if (and shape%
		   (= "POLYLINE" (strcase (cdr (assoc 0 (entget shape%))))))
	      (route-of-hole2shape:polyline->lwpolyline shape%)
	    shape%))
    (setq pts (if shape-work (curve:pline-3dpoints shape-work) nil)
	  shape-p nil)
    (if pts
	(progn
	  (foreach pt-c hpts
	    (if (route-of-hole2shape:pt-in-poly-p pt-c pts)
		(setq shape-p (cons pt-c shape-p))))
	  (setq shape-p (reverse shape-p))
	  (if shape-p
	      (foreach pt-c shape-p
		(if (setq ent-route
			  (route-of-hole2shape:ai-route pt-c shape-work clockwise offset closeto?))
		    (setq results (cons ent-route results))))
	    (if (curve:lwpl-is-circle-p shape-work)
		(progn
		  (setq pt-c (curve:bulge2O
			      (car pts) (cadr pts)
			      (car (curve:pline-convexity shape-work))))
		  (if (setq ent-route
			    (route-of-hole2shape:ai-route pt-c shape-work clockwise offset closeto?))
		      (setq results (cons ent-route results))))))))
    (if (and shape-work (/= shape-work shape%))
	(vl-catch-all-apply 'entdel (list shape-work))))
  (reverse results))

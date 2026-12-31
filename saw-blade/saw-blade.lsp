;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(@:define-config 'saw-blade:outer-diameter 700.0 "圆盘外径")
(@:define-config 'saw-blade:inner-diameter 100.25 "圆盘内径")
(@:define-config 'saw-blade:hole-diameter 250.0 "圆盘孔的分布圆直径")

(@:define-config 'saw-blade:radius 1.5 "自动圆角的半径")
(@:define-config 'saw-blade:maxlength-corner 3.0 "自动圆角的原始倒角最大线长")
(@:define-config 'saw-blade:max-angle "80.0" "自动圆角的转角最大角度")
(@:define-config 'saw-blade:min-angle "20.0" "自动圆角的转角最小角度")
(@:define-config 'saw-blade:hole-number 6 "圆盘上的孔洞数")
(@:define-config 'saw-blade:hole-d 19.0  "圆盘上的孔径")
(@:define-config 'saw-blade:tooth-number 280 "圆盘上的锯齿数")
(@:define-config 'saw-blade:tooth-height 10 "圆盘上的锯齿深度")
(@:define-config 'saw-blade:tooth-step 10 "直锯的齿距")

(@:add-menus
 '(("锯片"
    ("锯片设置" "(saw-blade:setup)")
    ("绘圆锯片" "(saw-blade:draw-circle)")
    ("绘直锯齿" "(saw-blade:draw-sawtooth)")
    )))

(defun saw-blade:setup (/ res)
  (setq @::tmp-search-str "saw-blade")
  (@::edit-config-dialog))
(defun saw-blade:point-p (pt)
  "判断 pt 是否为有效二维/三维点（前两维为数值）。
示例: (saw-blade:point-p '(0.0 0.0 0.0)) => T"
  (and (listp pt)
       (numberp (car pt))
       (numberp (cadr pt))))
(defun saw-blade:points-valid-p (pts / ok)
  "判断 pts 是否为非空点列表且每个元素都是有效点。"
  (setq ok (and (listp pts) (> (length pts) 0)))
  (foreach p pts
    (if (not (saw-blade:point-p p))
        (setq ok nil)))
  ok)
(defun saw-blade:positive-number-p (v)
  "判断 v 是否为大于 0 的数值。
示例: (saw-blade:positive-number-p 6) => T；0/nil -> nil"
  (and (numberp v) (> v 0)))
(defun saw-blade:with-undo (fn / errorsave undo-open res msg)
  "在独立 UNDO 组中执行 fn；异常时结束组并回滚，打印错误后返回 nil。
正常时返回 fn 的结果，并恢复之前的 *error* 处理器。"
  (setq errorsave *error*
        undo-open nil)
  (defun *error* (msg)
    (if undo-open
        (progn
          (setq undo-open nil)
          (vl-catch-all-apply '(lambda () (command "_.UNDO" "End")) nil)
          (vl-catch-all-apply '(lambda () (command "_.U")) nil)))
    (princ (strcat "\nsaw-blade: " (if msg msg "未知错误")))
    (setq *error* errorsave)
    nil)
  (setq res (vl-catch-all-apply '(lambda () (command "_.UNDO" "Begin")) nil))
  (if (vl-catch-all-error-p res)
      (progn
        (setq *error* errorsave)
        (princ (strcat "\nsaw-blade: 无法开启 UNDO 组: "
                       (vl-catch-all-error-message res)))
        nil)
      (progn
        (setq undo-open T
              res (vl-catch-all-apply fn nil)
              undo-open nil)
        (vl-catch-all-apply '(lambda () (command "_.UNDO" "End")) nil)
        (setq *error* errorsave)
        (if (vl-catch-all-error-p res)
            (progn
              (setq msg (vl-catch-all-error-message res))
              (vl-catch-all-apply '(lambda () (command "_.U")) nil)
              (princ (strcat "\nsaw-blade: " (if msg msg "执行失败")))
              nil)
            res))))
(defun saw-blade:calc-fillet-pts (n1 n2 n3 n4 / O pt1 pt2 pt3 pt4 pt-n2 pt-n3 r)
    ;; 优先使用调用方动态绑定的 rad，未绑定时取 saw-blade:radius 配置
    (setq r (if (numberp rad) rad (@::get-config 'saw-blade:radius)))
    (if(and (numberp r)
	    (> r 0)
	    (setq O (inters
		     (setq pt1 (polar (car n1)
				      (+ (angle (car n1)(car n2))
					 (* -1
					    (m:sign (geometry:turn-right-p
						     (car n1)(car n2)(car n3)))
				      (* 0.5 pi)))
				   r
				   ))
		  (setq pt2 (polar pt1
				   (angle (car n1)(car n2))
				   (distance (car n1)(car n3))))
		  (setq pt3 (polar (car n4)
				   (+ (angle (car n3)(car n4))
				      (* -1
					 (m:sign (geometry:turn-right-p
						  (car n2)(car n3)(car n4)))
					 (* 0.5 pi)))
				   r))
	       (setq pt4 (polar pt3 (angle (car n4)(car n3))
				(distance (car n4)(car n2))))))
	   (setq pt-n2 
    		 (polar O (+ (angle (car n1)(car n2))
			     (* (m:sign (geometry:turn-right-p
					 (car n1)(car n2)(car n3)))
				(* 0.5 pi))
			     )
			r))
	   (setq pt-n3  (polar O (+ (angle (car n3)(car n4))
				    (* (m:sign (geometry:turn-right-p
						(car n2)(car n3)(car n4)))
				       (* 0.5 pi))
				    )
			       r)))
	(list pt-n2 pt-n3 O)
      ))
(defun saw-blade:calc-fillet-3pts (n1 n2 n3 / O pt1 pt2 pt3 pt4 pt-n2 pt-n3 r)
    ;; 优先使用调用方动态绑定的 rad，未绑定时取 saw-blade:radius 配置
    (setq r (if (numberp rad) rad (@::get-config 'saw-blade:radius)))
    (if(and (numberp r)
	    (> r 0)
	    (setq O
		  (inters
		   (setq pt1 (polar (car n1)
				    (+ (angle (car n1)(car n2))
				       (* -1
					  (m:sign (geometry:turn-right-p
						   (car n1)(car n2)(car n3)))
					  (* 0.5 pi)))
				    r
				    ))
		   (setq pt2 (polar pt1
				    (angle (car n1)(car n2))
				    (distance (car n1)(car n2))))
		   (setq pt3 (polar (car n3)
				    (+ (angle (car n2)(car n3))
				       (* -1
					  (m:sign (geometry:turn-right-p
						   (car n1)(car n2)(car n3)))
					  (* 0.5 pi)))
				    r))
		   (setq pt4 (polar pt3 (angle (car n3)(car n2))
				    (distance (car n3)(car n2))))))
	    (setq pt-n2 
    		  (polar O (+ (angle (car n1)(car n2))
			      (* (m:sign (geometry:turn-right-p
					  (car n1)(car n2)(car n3)))
				 (* 0.5 pi))
			      )
			 r))
	    (setq pt-n3  (polar O (+ (angle (car n2)(car n3))
				    (* (m:sign (geometry:turn-right-p
						(car n1)(car n2)(car n3)))
				       (* 0.5 pi))
				    )
				r)))
       (list pt-n2 pt-n3 O)
       ))
(defun saw-blade:angle-value (v default-deg / res)
  "把角度配置值解析为弧度：数值直接按弧度使用，字符串用 angtof 解析；
非数值/无法解析/非正值时回退默认角度 default-deg（度）。
示例: (saw-blade:angle-value 1.5 80.0) => 1.5；
      (saw-blade:angle-value \"80.0\" 80.0) => 约 1.3963；非法值 => 80° 对应弧度"
  (setq res (cond
              ((numberp v) v)
              ((= (type v) 'STR)
               (vl-catch-all-apply 'angtof (list v)))
              (t nil)))
  (if (and (numberp res) (> res 0))
      res
      (* pi (/ default-deg 180.0))))
(defun saw-blade:sawtooth (pts / segs res n1 n2 n3 n4 fuzz rad max-angle min-angle maxlength-corner ang pts-fillet)
  "路口圆角"
  (setq rad (@::get-config 'saw-blade:radius)
      maxlength-corner  (@::get-config 'saw-blade:maxlength-corner)
      max-angle (saw-blade:angle-value (@::get-config 'saw-blade:max-angle) 80.0)
      min-angle (saw-blade:angle-value (@::get-config 'saw-blade:min-angle) 20.0)
      )
  (if (or (not (listp pts))
          (< (length pts) 3)
          (not (saw-blade:points-valid-p pts)))
      (progn
        (princ "\nsaw-blade:sawtooth: 至少需要 3 个有效点。")
        nil)
    (progn
  (setq segs (mapcar (quote (lambda (x)
			      (cons x 0)))
		     pts))
  (setq n1 (car segs))
  (setq res (cons n1 nil))
  (setq segs (cdr segs))
  
  (setq n2 (car segs))
  (setq res (cons n2 res))
  (setq segs (cdr segs))
  
  (setq n3 (car segs))
  (setq res (cons n3 res))
  (setq segs (cdr segs))
  (cond
   ((and (= 0 (cdr n1))
	 (= 0 (cdr n2))
	 (> (distance (car n1)
		      (car n2))
	    (* 2 maxlength-corner))
	 (> (distance (car n2)
		      (car n3))
	    (* 2 maxlength-corner))
	 (< min-angle
	    (progn
	      (setq ang
		    (m:fix-angle
		     (- (angle (car n2)
			       (car n1))
			(angle (car n2)
			       (car n3)))))
	      (if (> ang pi)
		  (setq ang (- (* 2 pi) ang)))
	      ang)
	    max-angle)
	 )
    (and (setq pts-fillet (saw-blade:calc-fillet-3pts n1 n2 n3))
	 (setq res (cons
		    (cons (car pts-fillet)
			  (apply 'curve:o2bulge pts-fillet))
		    (cddr res)))
	 (setq res (cons
		    (cons (cadr pts-fillet)
			  (cdr n3))
		    res))
	 (setq res (cons n3 res))
	 )))
  (while (setq n4 (car segs))
    (cond
     ((and (= 0 (cdr n2))
	   (= 0 (cdr n3))
	   (> (distance (car n2)
		      (car n3))
	      (* 2 maxlength-corner))
	   (> (distance (car n3)
			(car n4))
	      (* 2 maxlength-corner))
	   (< min-angle
	      (progn
		(setq ang
		      (m:fix-angle
		       (- (angle (car n2)
				 (car n1))
			  (angle (car n3)
				 (car n4)))))
		(if (> ang pi)
		    (setq ang (- (* 2 pi) ang)))
		ang)
	      max-angle)
	   )
      (and (setq pts-fillet (saw-blade:calc-fillet-3pts n2 n3 n4))
	   (setq res (cons
		      (cons (car pts-fillet)
			    (apply 'curve:o2bulge pts-fillet))
		      (cdr res)))
	   (setq res (cons
		      (cons (cadr pts-fillet)
			    (cdr n3))
		      res))
	   ))
     ((and (= 0 (cdr n1))
	   (= 0 (cdr n3))
	   ;; n2 短
	   (< (distance (car n2)
			(car n3))
	      maxlength-corner) ;; ;; 角度
	   (< min-angle
	      (progn
		(setq ang
		      (m:fix-angle
		       (- (angle (car n2)
				 (car n1))
			  (angle (car n3)
				(car n4)))))
	       (if (> ang pi)
		   (setq ang (- (* 2 pi) ang)))
	       ang)
	     max-angle)
	   )
      (and (setq pts-fillet (saw-blade:calc-fillet-pts n1 n2 n3 n4))
	   (setq res (cons
		      (cons (car pts-fillet)
			    (apply 'curve:o2bulge pts-fillet))
		      (cddr res)))
	   (setq res (cons
		      (cons (cadr pts-fillet)
			    (cdr n3))
		      res))
	   )))
    (setq res (cons n4 res))
    (setq n1 (caddr res))
    (setq n2 (cadr res))
    (setq n3 (car res))
    (setq segs (cdr segs)))
  
  (setq res (reverse res))
  (entity:make-lwpline-bold (mapcar (quote car)
				    res)
			    (mapcar (quote cdr)
				    res)
			    0
			    0
			    0)
  )))
(defun saw-blade:hole-dist-radius nil
  "定位孔分布圆半径（取 saw-blade:hole-diameter 的一半）。
示例: (saw-blade:hole-dist-radius) => 125.0（默认配置）"
  (* 0.5 (@::get-config 'saw-blade:hole-diameter)))
(defun saw-blade:hole-center-pts (pt-O m / r 2pi)
  "返回定位孔圆心列表：在以 pt-O 为圆心、hole-diameter/2 为半径的分布圆上均布 m 个点。
参数: pt-O 分布圆圆心，m 定位孔数；示例: (saw-blade:hole-center-pts '(0 0 0) 6)"
  (if (not (saw-blade:positive-number-p m))
      nil
      (progn
        (setq r (saw-blade:hole-dist-radius)
              2pi (* pi 2))
        (mapcar '(lambda(x)(polar pt-O x r)) (list:range 0 2pi (/ 2pi m))))))
(defun saw-blade:ename-list (res)
  "把图元创建结果规范化为图元名列表（nil 返回 nil，单个图元名包成列表）。
示例: (saw-blade:ename-list ent) => (ent)"
  (cond
    ((null res) nil)
    ((listp res) res)
    (t (list res))))
(defun saw-blade:draw-circle-ents (pt-O m n / 2pi ents)
  "内部：按参数绘制圆锯片（三个同心圆、m 个定位孔、n 个锯齿），成功返回图元名列表，参数非法打印提示并返回 nil。
参数: pt-O 圆心点，m 定位孔数，n 锯齿数。"
  (cond
    ((not (saw-blade:point-p pt-O))
     (princ "\nsaw-blade:draw-circle-by-params: 圆心坐标无效。")
     nil)
    ((not (saw-blade:positive-number-p m))
     (princ "\nsaw-blade:draw-circle-by-params: 定位孔数必须大于 0。")
     nil)
    ((not (saw-blade:positive-number-p n))
     (princ "\nsaw-blade:draw-circle-by-params: 锯齿数必须大于 0。")
     nil)
    (t
     ;; 三个同心圆
     (setq 2pi (* pi 2)
           ents nil)
     (setq ents
           (append ents
                   (saw-blade:ename-list
                    (entity:make-circle
                     pt-O
                     (mapcar '(lambda(x)(* 0.5 x))
                             (list
                              (@::get-config 'saw-blade:inner-diameter)
                              (@::get-config 'saw-blade:hole-diameter)
                              (@::get-config 'saw-blade:outer-diameter)))))))
     ;; m个定位孔（半径跟随分布圆，即 hole-diameter/2）
     (setq ents
           (append ents
                   (saw-blade:ename-list
                    (entity:make-circle
                     (saw-blade:hole-center-pts pt-O m)
                     (* 0.5 (@::get-config 'saw-blade:hole-d))))))
     ;; 剧齿n
     (setq ents
           (append ents
                   (apply 'append
                          (mapcar '(lambda(x / pt0 e)
                                    (setq pt0 (polar pt-O x (* 0.5 (@::get-config 'saw-blade:outer-diameter))))
                                    (setq e (saw-blade:sawtooth
                                             (reverse
                                              (list pt0
                                                    (polar pt0 (- x pi) (@::get-config 'saw-blade:tooth-height))
                                                    (polar pt-O (+ x (/ 2pi n)) (* 0.5 (@::get-config 'saw-blade:outer-diameter)))))))
                                    (if e (list e) nil))
                                  (list:range 0 2pi (/ 2pi n))))))
     ents)))
(defun saw-blade:draw-circle-by-params (pt-O m n / ents)
  "按参数绘制圆锯片（三个同心圆、m 个定位孔、n 个锯齿），成功返回 T，参数非法打印提示并返回 nil。
参数: pt-O 圆心点，m 定位孔数，n 锯齿数；示例: (saw-blade:draw-circle-by-params '(0 0 0) 6 280)"
  (if (setq ents (saw-blade:draw-circle-ents pt-O m n))
      T
      nil))
(defun saw-blade:draw-circle (/ pt-O m n)
  "交互命令：绘制圆锯片。先校验定位孔数与锯齿数，在独立 UNDO 组中绘制，失败回滚。"
  (if (null pt-O)(setq pt-O (getpoint  "绘制圆心位置:")))
  (if pt-O
      (progn
        (setq m (@::get-config 'saw-blade:hole-number)
              n (@::get-config 'saw-blade:tooth-number))
        (cond
          ((not (saw-blade:point-p pt-O))
           (princ "\nsaw-blade:draw-circle: 圆心坐标无效。")
           nil)
          ((not (saw-blade:positive-number-p m))
           (princ "\nsaw-blade:draw-circle: 定位孔数必须大于 0。")
           nil)
          ((not (saw-blade:positive-number-p n))
           (princ "\nsaw-blade:draw-circle: 锯齿数必须大于 0。")
           nil)
          (t
           (saw-blade:with-undo
            '(lambda () (saw-blade:draw-circle-by-params pt-O m n))))))
      nil))
(defun saw-blade:draw-sawtooth-ents (pt-start pt-end tooth-step / pt0 ang dist i e ents tooth-height)
  "内部：按起点、终点、齿距绘制直排锯齿，成功返回图元名列表，参数非法打印提示并返回 nil。"
  (cond
    ((not (saw-blade:point-p pt-start))
     (princ "\nsaw-blade:draw-sawtooth: 起点坐标无效。")
     nil)
    ((not (saw-blade:point-p pt-end))
     (princ "\nsaw-blade:draw-sawtooth: 终点坐标无效。")
     nil)
    ((not (saw-blade:positive-number-p tooth-step))
     (princ "\nsaw-blade:draw-sawtooth: 齿距必须大于 0。")
     nil)
    (t
     (setq ang (angle pt-start pt-end)
           dist (distance pt-start pt-end)
           tooth-height (@::get-config 'saw-blade:tooth-height)
           ents nil)
     (foreach i (list:range 0 (fix (/ dist tooth-step)) 1)
       (setq pt0 (polar pt-start ang (* i tooth-step))
             e (saw-blade:sawtooth
                (list pt0
                      (polar pt0 (+ (* 1.5 pi) ang) tooth-height)
                      (polar pt0 ang tooth-step))))
       (if e (setq ents (cons e ents))))
     (reverse ents))))
(defun saw-blade:draw-sawtooth (/ pt-start pt-end tooth-step)
  "交互命令：绘制直排锯齿。先校验齿距，在独立 UNDO 组中绘制，失败回滚。"
  (if (and (setq pt-start (getpoint "起点:"))
           (setq pt-end  (getpoint pt-start "终点:")))
      (progn
        (setq tooth-step (@::get-config 'saw-blade:tooth-step))
        (if (not (saw-blade:positive-number-p tooth-step))
            (progn
              (princ "\nsaw-blade:draw-sawtooth: 齿距必须大于 0。")
              nil)
            (saw-blade:with-undo
             '(lambda ()
                (saw-blade:draw-sawtooth-ents pt-start pt-end tooth-step)
                T))))
      nil))
(defun saw-blade:ai-draw-circle (pt-O m n / mm nn)
  "AI 调用入口：无交互（不取点、不弹模态框）绘制圆锯片。
参数: pt-O 圆心点；m 定位孔数（nil 取配置 saw-blade:hole-number）；n 锯齿数（nil 取配置 saw-blade:tooth-number）。"
  "图元名列表；失败返回 nil。"
  "(saw-blade:ai-draw-circle '(0 0 0) 6 12)"
  (setq mm (if (null m) (@::get-config 'saw-blade:hole-number) m)
        nn (if (null n) (@::get-config 'saw-blade:tooth-number) n))
  (cond
    ((not (saw-blade:point-p pt-O))
     (princ "\nsaw-blade:ai-draw-circle: 圆心坐标无效。")
     nil)
    ((not (saw-blade:positive-number-p mm))
     (princ "\nsaw-blade:ai-draw-circle: 定位孔数必须大于 0。")
     nil)
    ((not (saw-blade:positive-number-p nn))
     (princ "\nsaw-blade:ai-draw-circle: 锯齿数必须大于 0。")
     nil)
    (t
     (saw-blade:with-undo
      '(lambda () (saw-blade:draw-circle-ents pt-O mm nn))))))
(defun saw-blade:ai-draw-sawtooth (pt-start pt-end tooth-step / step)
  "AI 调用入口：无交互（不取点、不弹模态框）绘制直排锯齿。
参数: pt-start 起点；pt-end 终点；tooth-step 齿距（nil 取配置 saw-blade:tooth-step）。"
  "图元名列表；失败返回 nil。"
  "(saw-blade:ai-draw-sawtooth '(0 0 0) '(50 0 0) 10)"
  (setq step (if (null tooth-step) (@::get-config 'saw-blade:tooth-step) tooth-step))
  (cond
    ((not (saw-blade:point-p pt-start))
     (princ "\nsaw-blade:ai-draw-sawtooth: 起点坐标无效。")
     nil)
    ((not (saw-blade:point-p pt-end))
     (princ "\nsaw-blade:ai-draw-sawtooth: 终点坐标无效。")
     nil)
    ((not (saw-blade:positive-number-p step))
     (princ "\nsaw-blade:ai-draw-sawtooth: 齿距必须大于 0。")
     nil)
    (t
     (saw-blade:with-undo
      '(lambda () (saw-blade:draw-sawtooth-ents pt-start pt-end step))))))

;; 包风格：遵循 @lisp 的 pkg:fn 命名约定（同 at-color），不使用 CL defpackage/in-package。
;; 内核的 defpackage/in-package 仅为兼容桩（返回列表 / 设置未被使用的 *package*），
;; 在 AutoLISP 下不会解析 pkg:fn 符号，原导出列表已过时且与 pkg.lsp 的 @::def-pkg 重复。
(@::define-config 'al-plate:al-layer "A-铝板" "铝构件框线图层")
(@::define-config 'al-plate:thikness-layer "A-板厚线" "铝构件厚线图层")
(@::define-config 'al-plate:thikness 0.5 "铝板厚度值")
(@::define-config 'al-plate:length 200 "铝构件绘制长度")
(@::define-config 'al-plate:turned 1 "铝构件是否转角构件，0: 非转角，1:一端转角，2:两端转角")
(@::define-config 'al-plate:symmetry 1 "铝构件是否对称")


(@::add-menus
 '("铝板"
   ("铝板配置" (al-plate:setup))
   ("铝构展开" (al-plate:draw1))
   ("圆台展开" (al-plate:cone-unfold))
   ))

(defun al-plate:setup ()
  (setq @::tmp-search-str "al-plate")
  (@::edit-config-dialog))

(defun al-plate:draw-expand (lst)
  (setq s 0)
  (setq lst-diso
	(mapcar '(lambda(x)
		  (+ s x)
		  (setq s (+ s x)))
		lst))
  (setq pts (cons '(0 0 0) (mapcar '(lambda(x)
				     (list x 0 0))
				   lst-diso)))
  (setq pts-top (mapcar '(lambda(x)
			   (polar x (* 0.5 pi) (@::get-config 'al-plate:length)))
			pts))
  (setq ents
	(append
	 (list 
	 ;;底线
	 (entity:putdxf
	  (entity:make-lwpolyline
	   pts nil 0 0 0)
	  8 "A-展开线")
	 ;;顶线
	 (entity:putdxf
	  (entity:make-lwpolyline
	   pts-top nil 0 0 0)
	  8 "A-展开线")
	 ;;端
	 )
	 (mapcar '(lambda(x)
		    (entity:putdxf
		     (entity:make-line
		      x
		      (polar x (* 0.5 pi) (@::get-config 'al-plate:length)))
		     8  "A-展开线")
		    )
		 (list (car pts)(last pts)))
	 (mapcar '(lambda(x)
		    (entity:putdxf
		     (entity:make-line
		      x
		      (polar x (* 0.5 pi) (@::get-config 'al-plate:length)))
		     8  "A-折弯线")
		    )
		 (cdr (reverse(cdr pts) )))))
  (ui:dyndraw ents '(0 0 0))
  )
(defun al-plate:draw1 ()
  (@:prompt "选择多段线")
  (if (setq lwpl (car (pickset:to-list (ssget ":S:E" (list '(0 . "lwpolyline")
							   (cons 8 (@::get-config 'al-plate:al-layer)))
					      ))))
      (progn
	(entity:putdxf (ssget "x" (list '(0 . "lwpolyline")(cons 8 (@::get-config 'al-plate:thikness-layer))))
		       6 "Continuous")
	(setq pts (curve:get-points lwpl))
	(setq pt1 (car pts))
	(setq pts (cdr pts))
	(setq pt2 (car pts))
	(setq pts (cdr pts))
	(setq flag-start 0)
	(setq segs nil)
	(while (setq pt3 (car pts))
	  ;; 判断内折或外折,将虚线改为实线
	  (setq flag-end
		(if (ssget "f"
			   (list
			    (setq pt-mid (point:mid pt1 pt2))
			    (polar pt-mid (angle pt2 pt3) 2.0))
			   (list '(0 . "line,lwpolyline")
			     (cons 8 (@::get-config 'al-plate:thikness-layer))))
		    (@::get-config 'al-plate:thikness) 0.0))
	  (setq segs
		(cons
		 (- (distance  pt1 pt2)
		    flag-start
		    flag-end)
		 segs))
	  (setq flag-start flag-end)
	  (setq pt1 pt2)
	  (setq pt2 pt3)
	  (setq pts (cdr  pts))
	  )
	(entity:putdxf (ssget "x" (list '(0 . "lwpolyline")(cons 8 (@::get-config 'al-plate:thikness-layer))))
		       6 "BYLAYER")
	(setq segs
	      (cons
	       (- (distance  pt1 pt2)
		  flag-start)
	       segs))
	(princ segs)
	;;绘制
	(al-plate:draw-expand segs)
	)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 定义配置项 'at-3d:first 用于 应用包 at-3d 的 第一个配置项 first 
;; (@:define-config 'at-3d:first "我是配置项 at-3d:first 的值" "这个配置项的用途说明。")
;; (@:get-config 'at-3d:first) ;; 获取配置顶的值
;; (@:set-config 'at-3d:first  "新设的值") ;; 设置配置顶的值
;; 向系统中添加菜单 
(@:add-menu "3D相关" "选点剖切" "(at-3d:slice-by-pts)")
(@:add-menu "3D相关" "路径剖切" "(at-3d:slice-by-route)")
(defpackage :at-3d
  (:use :cl)
  (:export :slice-by-pts
           :z-by-length
           :z-by-length-ui
           :slice-by-route) 
  )
;; ---- @lisp base 兼容层：老 base（无 perf/state）时安静降级 ----
(if (not (member (type @:perf-record) '(SUBR USUBR)))
  (defun @:perf-record (name ms) ms))
(if (not (member (type @:perf-now) '(SUBR USUBR)))
  (defun @:perf-now (/ ms)
    (setq ms (getvar "MILLISECS"))
    (if (numberp ms) ms (* 86400000.0 (getvar "date")))))
(if (not (member (type @:state-save) '(SUBR USUBR)))
  (defun @:state-save (names) nil))
(if (not (member (type @:state-restore) '(SUBR USUBR)))
  (defun @:state-restore (saved) t))
(if (not (member (type @:view-save) '(SUBR USUBR)))
  (defun @:view-save () nil))
(if (not (member (type @:view-restore) '(SUBR USUBR)))
  (defun @:view-restore (saved) t))
;; ---------------------------------------------------------------------------

(defun at-3d:slice-by-pts ()
  (@:help '("将一个曲面用过多个点的平面剖切"))
  (@:prompt "请选择需要剖切的曲面:")
  (setq surfaces (ssget '((0 . "surface"))))
  
  (@:prompt "请选择用于剖切的控制的点:")
  (setq pts (pickset:to-list(ssget '((0 . "point")))))
  (setq slicesurfaces (mapcar 'read (ui:select-multi "请选择切面方式"
				      '("1 平行于xy面 " "2 平行于yz面" "3 平行于zx面" "4 垂直于导向线"))))
  ;;取点所在的曲线，求点到曲线起点的距离，求点处的切线，求点处的垂面。(vlax-curve-getDistAtPoint curve-obj point)
  ;; (if (and (setq route (ssget pt1))
  ;; 	   (setq firstdiv (vlax-curve-getfirstderiv (e2o route) (vlax-curve-getDistAtPoint (e2o route) pt1))))
  ;;     (setq surface-vr (list pt1

  ;; 			     ))
  ;;   (setq surface-vr nil)
  ;;   )
  (push-var nil)
  (setq at-3d:*saved-view* (@:view-save))
  (foreach
   pt% pts
   (setq pt1 (entity:getdxf pt% 10))
   (setq surface-xy (list pt1
			  (mapcar '+ pt1 '(100 0 0))
			  (mapcar '+ pt1 '(0 100 0))))
   (setq surface-yz (list pt1
			  (mapcar '+ pt1 '(0 100 0 ))
			  (mapcar '+ pt1 '(0 0 100 ))))
   (setq surface-zx (list pt1
			  (mapcar '+ pt1 '(0 0 100))
			  (mapcar '+ pt1 '(100 0 0))))
   ;;取点所在的曲线，求点到曲线起点的距离，求点处的切线，求点处的垂面。(vlax-curve-getDistAtPoint curve-obj point)
   (if (and (setq route (car (pickset:to-list (ssget "c"(polar pt1 0 10) (polar pt1 pi 10) '((0 . "*line"))))))
    	    (setq firstdiv (vlax-curve-getfirstderiv (e2o route) (vlax-curve-getDistAtPoint (e2o route) pt1))))
       (setq surface-vr (list pt1
			      (polar pt1 (+ (* 0.5 pi)(atan (cadr firstdiv)(car firstdiv)))  100)
			      (mapcar '+ pt1 '(0 0 100 ))
    			     ))
      (setq surface-vr nil)
      )
   (setq ent-last (entity:make-point '(0 0 0)))
   (setvar "osmode" 0)
   (if (member 1 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-xy)
		  (cadr surface-xy)
		  (caddr surface-xy)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (eq "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))))
   (if (member 2 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-yz)
		  (cadr surface-yz)
		  (caddr surface-yz)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (eq "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))))
   
   (if (member 3 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-zx)
		  (cadr surface-zx)
		  (caddr surface-zx)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (eq "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))))
   (if (member 4 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-vr)
		  (cadr surface-vr)
		  (caddr surface-vr)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (eq "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))))
   
   )
  (entdel ent-last)
  (@:view-restore at-3d:*saved-view*)
  (pop-var)
  (princ)
  )

(defun at-3d:slice-by-route ()
  (@:help '("将一个曲面用曲线路径剖切"))
  (@:prompt "请选择需要剖切的曲面:")
  (setq surfaces (ssget '((0 . "surface"))))
  
  (@:prompt "请选择用于剖切的路径曲线:")
  (setq route  (car (pickset:to-list (ssget ":S" '((0 . "*line"))))))
  (setq n (getint (@:prompt "请输入分段数:")))
  (setq len-pre (/ (curve:length route) n))
  (setq slicesurfaces (mapcar 'read (ui:select-multi "请选择切面方式"
   				      '("1 平行于xy面 " "2 平行于yz面" "3 平行于zx面" "4 垂直于导向线"))))
  (push-var nil)
  (setq at-3d:*saved-view* (@:view-save))
  (setq i 0)
  (repeat
   (1- n)
   (setq pt1 (vlax-curve-getpointatdist (e2o route) (* (setq i (1+ i)) len-pre)))
   (setq surface-xy (list pt1
			  (mapcar '+ pt1 '(100 0 0))
			  (mapcar '+ pt1 '(0 100 0))))
   (setq surface-yz (list pt1
			  (mapcar '+ pt1 '(0 100 0 ))
			  (mapcar '+ pt1 '(0 0 100 ))))
   (setq surface-zx (list pt1
			  (mapcar '+ pt1 '(0 0 100))
			  (mapcar '+ pt1 '(100 0 0))))
   ;;取点所在的曲线，求点到曲线起点的距离，求点处的切线，求点处的垂面。(vlax-curve-getDistAtPoint curve-obj point)
   (if (and (setq firstdiv (vlax-curve-getfirstderiv (e2o route) (vlax-curve-getDistAtPoint (e2o route) pt1))))
       (setq surface-vr (list pt1
			      (polar pt1 (+ (* 0.5 pi)(atan (cadr firstdiv)(car firstdiv)))  100)
			      (mapcar '+ pt1 '(0 0 100 ))
    			      ))
      (setq surface-vr nil)
      )
   (setq ent-last (entity:make-point '(0 0 0)))
   (setvar "osmode" 0)
   (if (member 1 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-xy)
		  (cadr surface-xy)
		  (caddr surface-xy)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (= "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))))
   (if (member 2 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-yz)
		  (cadr surface-yz)
		  (caddr surface-yz)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (= "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))))
   
   (if (member 3 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-zx)
		  (cadr surface-zx)
		  (caddr surface-zx)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (= "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))))
   (if (member 4 slicesurfaces)
       (progn
	 (command "slice" surfaces "" "3"
		  (car surface-vr)
		  (cadr surface-vr)
		  (caddr surface-vr)
		  )
	 (while (> (getvar "cmdactive") 0)
	   (command "")
	   )
	 (if (= "SURFACE" (entity:getdxf (entlast) 0))
	     (setq surfaces (ssadd (entlast) surfaces)))))
   
   )
  (entdel ent-last)
  (@:view-restore at-3d:*saved-view*)
  (pop-var)
  (princ)
  )


;;; ---------------------------------------------------------------- 按水平长度分配高差

(@:add-menu "3D相关" "按长度分配高差" "(at-3d:z-by-length-ui)")

(defun at-3d:z-values (cum total z0 z1 / zs c)
  "按累计水平长度比例把 z0..z1 分配到各顶点。"
  "实数列表"
  "示例: (at-3d:z-values '(0.0 30.0 100.0) 100.0 10.0 20.0) => (10.0 13.0 20.0)"
  (setq zs nil)
  (foreach c cum
    (setq zs (append zs (list (if (zerop total)
                               z0
                               (+ z0 (* (- z1 z0) (/ c total))))))))
  zs)

(defun at-3d:z-line (ent z-start z-end
                     / p1 p2 z0 z1 dx dy total zs d)
  "直线端点按高差赋值。"
  "图元名或 nil"
  "示例: (at-3d:z-line (car (entsel)) 10.0 20.0)"
  (setq p1 (entity:getdxf ent 10)
        p2 (entity:getdxf ent 11)
        z0 (if z-start z-start (caddr p1))
        z1 (if z-end z-end (caddr p2))
        dx (- (car p2) (car p1))
        dy (- (cadr p2) (cadr p1))
        total (sqrt (+ (* dx dx) (* dy dy))))
  (setq zs (if (zerop total) (list z0 z0) (list z0 z1)))
  (setq d (entget ent))
  (setq d (subst (cons 10 (list (car p1) (cadr p1) (car zs)))
                 (assoc 10 d) d))
  (setq d (subst (cons 11 (list (car p2) (cadr p2) (cadr zs)))
                 (assoc 11 d) d))
  (if (entmod d) (progn (entupd ent) ent) nil))

(defun at-3d:z-poly (ent z-start z-end
                     / e verts pts cum total i p zs z0 z1 dx dy seglen)
  "3D 多段线顶点按累计水平长度比例赋值。"
  "图元名或 nil"
  "示例: (at-3d:z-poly (car (entsel)) 10.0 20.0)"
  (setq e (entnext ent) verts nil pts nil)
  (while (and e (= "VERTEX" (entity:getdxf e 0)))
    (setq verts (append verts (list e)))
    (setq pts (append pts (list (entity:getdxf e 10))))
    (setq e (entnext e)))
  (if (< (length pts) 2)
      (progn (princ "\nat-3d:z-poly: 顶点不足。") nil)
      (progn
        (setq z0 (if z-start z-start (caddr (car pts)))
              z1 (if z-end z-end (caddr (car (reverse pts))))
              cum (list 0.0)
              total 0.0
              i 0)
        (while (< (1+ i) (length pts))
          (setq dx (- (car (nth (1+ i) pts)) (car (nth i pts)))
                dy (- (cadr (nth (1+ i) pts)) (cadr (nth i pts)))
                seglen (sqrt (+ (* dx dx) (* dy dy))))
          (setq total (+ total seglen))
          (setq cum (append cum (list total)))
          (setq i (1+ i)))
        (setq zs (at-3d:z-values cum total z0 z1)
              i 0)
        (foreach e verts
          (setq p (nth i pts))
          (entmod (subst (cons 10 (list (car p) (cadr p) (nth i zs)))
                         (assoc 10 (entget e))
                         (entget e)))
          (setq i (1+ i)))
        (entupd ent)
        (princ (strcat "\nat-3d:z-by-length: 总水平长 "
                       (rtos total 2 3) "，高差 " (rtos (- z1 z0) 2 3) "。"))
        ent)))

(defun at-3d:z-by-length (ent z-start z-end / typ flag)
  "按水平投影长度比例，把起末高差线性分配到 3D 多段线 / 直线的各顶点。
z-start/z-end 为 nil 时取当前首末 Z；闭合 3D 多段线、LWPOLYLINE 返回 nil 并提示。
返回 ent；失败 nil。"
  "图元名或 nil"
  "示例: (at-3d:z-by-length (car (entsel)) 10.0 20.0)"
  (if (null ent)
      (progn (princ "\nat-3d:z-by-length: 图元为空。") nil)
      (progn
        (setq typ (entity:getdxf ent 0))
        (cond
          ((= typ "LINE") (at-3d:z-line ent z-start z-end))
          ((= typ "LWPOLYLINE")
           (princ "\nat-3d:z-by-length: 这是二维多段线，请先转为 3D 多段线。")
           nil)
          ((= typ "POLYLINE")
           (setq flag (entity:getdxf ent 70))
           (if (and flag (= 1 (logand 1 flag)))
               (progn (princ "\nat-3d:z-by-length: 闭合 3D 多段线请先断开。") nil)
               (at-3d:z-poly ent z-start z-end)))
          (t
           (princ "\nat-3d:z-by-length: 只支持 LINE / 3D POLYLINE。")
           nil)))))

(defun at-3d:z-by-length-ui (/ ent z0 z1)
  "交互：按水平长度比例分配 3D 多段线/直线的高差。"
  "图元名或 nil"
  "示例: (at-3d:z-by-length-ui)"
  (setq ent (car (entsel "\n选择 3D 多段线或直线: ")))
  (if (null ent)
      (progn (princ "\n未选择对象。") nil)
      (progn
        (setq z0 (getreal "\n起点 Z <取当前>: ")
              z1 (getreal "\n终点 Z <取当前>: "))
        (at-3d:z-by-length ent z0 z1))))

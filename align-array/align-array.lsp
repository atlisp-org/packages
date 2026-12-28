;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 定义配置项 'align-array:first 用于 应用包 align-array 的 第一个配置项 first 
;;(@:define-config 'align-array:first "我是配置项 align-array:first 的值" "这个配置项的用途说明。")
;; (@:get-config 'align-array:first) ;; 获取配置顶的值
;; (@:set-config 'align-array:first  "新设的值") ;; 设置配置顶的值
;; 向系统中添加菜单 
(@:add-menu "创意绘图" "对齐排列" "(align-array:align-array)" )
(@:define-config '@align-array:frame "A2图框MR.dwg"
  "默认图框文件名（相对当前图纸目录，A2 594x420）。")
(@:define-config '@align-array:auto-max 5000
  "自动识别图框时的最大候选对象数，超过则中止并提示，0 表示不限制。")
;;==========================================================================代码说明
;;单体对齐、等距排列插件/补充图框类别选择/ST-2020.03。
;;双向对齐不做排列，水平：以左下角x值由左到右排列，垂直：以左下角y值由下到上排列。
;;编码思路：1，利用院长外包围9点函数找到合适移动基点。2，根据对齐形式计算移动终点。3，移动命令完成最后步骤。
;;图框、方框和手工操作则利用对角点作为ssget 框选点，全选图纸内容后再做移动，排列，注意边框不要重叠，否则会错位！
;;排图纸说明：图框为块的选2操作，默认都是同名块，点选图框右键可全选，不同名块勾选异名块，单独点选；图框不为块是方框的选3，默认同层同色矩形框可以快速全选，不共性的打钩单独点选；如果连方框都没有直接用4 手动框选图纸内容，没选一次画一个矩形框，选完右键继续，勾选边框比会自动采用标准图纸比例框。
;; /ST-2020.03.06更新。
;;1，增加插图框程序，根据矩形框插入指定图框块，自动缩放居中，因每种图框款式不一，需后期手动微调位置，选取操作与上面矩形框排列一样。默认图框文件是 D：\A2图框MR.dwg 左下角为插入点，要按照标准A2图幅（594x420mm）尺寸来做，不然缩放比例不对的；
;;2，完善了dcl对话框程序，可记忆上次数值；
;;3，补充处理因坐标系非世界系出错代码；
;;4，有群组的时候框选类型会错位，未解决。
;;==========================================================================
;; /ST-2020.03.09更新。
;;1,处理了群组单体排列的问题；2,增加本图图框插入；
;;3,增加阵列,只做了从左到右从上到下排列；
;;4,增加单体速选.
;;==========================================================================
;; /ST-2020.03.11更新。
;;1,增加 自动/手选 顺序排列开关；2,增加复制阵列(自带那种)；
;;==========================================================================
;; /ST-2020.03.13更新。选取方式增加自动识别图框。
;;用于异名图框块，或者非块的矩形外框图框的速选，要全对象计算对比，大型图纸尽量不要使用，使用布局图纸空间的应该问题不大。
;;==========================================================================
;; /ST-2020.03.18更新。自动识别增加速选：直接框选生成边框，大型图慎用。

;;==========================================================================对话框程式代码（不熟不多说）
(defun align-array:align-array (/ DCL dd ucs)
  (if (= (getvar "WORLDUCS" ) 0) (if (tblsearch "ucs" "ucs_old") (command "ucs" "na" "s" "ucs_old" "y" "ucs" "w") 
				     (command "ucs" "na" "s" "ucs_old" "ucs" "w")) (setq ucs 1))
  (setq DCL (load_dialog (make-dcl-pl))) 
  (new_dialog "rect01" DCL) 

  (if (not align-array:cp_xx) (setq align-array:cp_xx 0))
  (if (not align-array:cp_dx) (setq align-array:cp_dx 100))
  (if (not align-array:ymk_tmp) (setq align-array:ymk_tmp 0))
  (if (not align-array:bgx_tmp) (setq align-array:bgx_tmp 0))
  (if (not align-array:ckb_tmp) (setq align-array:ckb_tmp 0))
  (if (not align-array:sx_tmp) (setq align-array:sx_tmp 0))
  (if (not align-array:zdsx_tmp) (setq align-array:zdsx_tmp 0))
  (if (not align-array:lb_tmp) (setq align-array:lb_tmp 1))
  
  (if (not align-array:tukuang_tmp) (setq align-array:tukuang_tmp 1) )
  (if (not align-array:t_lujing) (setq align-array:t_lujing (strcat (getvar "dwgprefix") (@:get-config '@align-array:frame))))
  
  (if align-array:cp_dx1 (setq align-array:cp_xx 1 align-array:cp_dx align-array:cp_dx1 align-array:cp_dx1 nil) );判断手动点距离是否有
  (if align-array:tk_blfile  (setq align-array:t_lujing align-array:tk_blfile))
  
  (if (not align-array:rb_zhenliefs) (progn (SETQ align-array:rb_zhenliefs 1)));阵列方式默认
  
					;变灰判断
  (if (or (= align-array:cp_xx 1) (/= align-array:lb_tmp 1)) (mode_tile "row_sxdq" 1))
  (if  (= align-array:cp_xx 0)  (mode_tile "cp_d" 1))
  (if  (or (= align-array:tukuang_tmp 1) (= align-array:tukuang_tmp 2))  (progn (mode_tile "k_lujing" 1) (mode_tile "k_liulan" 1)) )
  
  (if (= align-array:rb_zhenliefs 1) (progn (mode_tile "k_shushu" 1)  (mode_tile "k_tog_zhongdian" 0)) (progn (fuzhizhenlie) (mode_tile "k_shushu" 0)  (mode_tile "k_tog_zhongdian" 1)))
  
  
  
  (if (not align-array:t_hengju) (setq align-array:t_hengju 100))
  (if (not align-array:t_hengshu) (setq align-array:t_hengshu 3))
  (if (not align-array:t_shuju) (setq align-array:t_shuju 100))
  (if (not align-array:t_shushu) (setq align-array:t_shushu 3))
  (if (not align-array:rb_zhenliejianju) (setq align-array:rb_zhenliejianju 1))
  
  (if align-array:t_hengju_dx (setq align-array:t_hengju align-array:t_hengju_dx align-array:t_hengju_dx nil));手动选间距赋值函数变量，自清空
  (if align-array:t_shuju_dx (setq align-array:t_shuju align-array:t_shuju_dx align-array:t_shuju_dx nil))
  
  (if (not align-array:rb_paixufs) (setq align-array:rb_paixufs 1));排序方式
  
  (if (not align-array:t_tog_zhongdian) (setq align-array:t_tog_zhongdian 0));阵列基点默认0-左下角
  
  
  (setdate)
  ;;水平
  (action_tile "dtpl1" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 1)")
  (action_tile "dtpl2" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 2)")
  (action_tile "dtpl3" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 3)")
  ;;垂直
  (action_tile "dtpl4" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 4)")
  (action_tile "dtpl5" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 5)")
  (action_tile "dtpl6" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 6)")
  ;;双向
  (action_tile "dtpl7" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 7)")
  (action_tile "dtpl8" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 8)")
  (action_tile "dtpl9" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 9)")
  (action_tile "dtpl10" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 10)")
  (action_tile "dtpl11" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 11)")
  (action_tile "dtpl12" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 12)")
  (action_tile "dtpl13" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 13)")
  (action_tile "dtpl14" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 14)")
  (action_tile "dtpl15" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 15)")
  ;;重排	
  (action_tile "dxjj" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 16)"); 排列点选距离
  (action_tile "k_liulan" "(S_RECT) (S_PGON) (S_toggle) (setq align-array:t_moren 0) (done_dialog 17)");浏览
  (action_tile "k_ctk" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 18)");插图框确认键
  
  (action_tile "k_zlqueding" "(S_RECT) (S_PGON) (S_toggle) (if  (or (= align-array:t_hengshu 0) (= align-array:t_shushu 0)) (alert \"输入数据有误！\")  (done_dialog 19))");阵列确定按键
  
  (action_tile "k_bt_dianxuan" "(S_RECT) (S_PGON) (S_toggle) (done_dialog 20)");阵列点选距离
  
					;--------------------------------------------------------------------------------非done项目
  (ACTION_TILE "xlb2" "(MODE_TILE \"row_sxdq\" 1)");变灰	
  (ACTION_TILE "xlb3" "(MODE_TILE \"row_sxdq\" 1)");变灰
  (ACTION_TILE "xlb4" "(MODE_TILE \"row_sxdq\" 1)");变灰
  (ACTION_TILE "xlb5" "(MODE_TILE \"row_sxdq\" 1)");变灰
  (ACTION_TILE "xlb1" "(S_RECT) (if (= align-array:cp_xx 0) (MODE_TILE \"row_sxdq\" 0))");恢复
  (action_tile "cp_x" "(S_RECT) (if (= align-array:cp_xx 1) (progn (mode_tile \"cp_d\" 0) (mode_tile \"row_sxdq\" 1)) (progn (mode_tile \"cp_d\" 1) (if (= align-array:xlb1 1) (mode_tile \"row_sxdq\" 0))))")
  (action_tile "k_moren" "(S_RECT) (mode_tile \"k_lujing\" 1) (mode_tile \"k_liulan\" 1)")
  (action_tile "k_tuzhong" "(S_RECT) (mode_tile \"k_lujing\" 1) (mode_tile \"k_liulan\" 1)")
  (action_tile "k_chawenjian" "(S_RECT) (mode_tile \"k_lujing\" 0) (mode_tile \"k_liulan\" 0)")
					;(action_tile "k_zlqueding" "(S_RECT) (S_PGON) (S_toggle) (if  (= t_hengshu 0) (alert \"输入数据有误！\") )")
  (action_tile "k_rb_chongpaizhenlie" "(S_RECT) (chongpaizhenlie) (mode_tile \"k_shushu\" 1) (mode_tile \"k_rb_zuoxia\" 0) (mode_tile \"k_tog_zhongdian\" 0) (mode_tile \"k_paixuFS\" 0)")
  (action_tile "k_rb_fuzhizhenlie" "(S_RECT) (fuzhizhenlie) (mode_tile \"k_shushu\" 0) (mode_tile \"k_rb_zuoxia\" 1) (mode_tile \"k_tog_zhongdian\" 1) (mode_tile \"k_paixuFS\" 1)")
					;--------------------------------------------------------------------------------

  (setq dd (start_dialog ))
  (cond
    
    ((= dd 1) (cond ((= align-array:lb_tmp 1) (if (= align-array:cp_xx 1) (S_PLcx 0 7 9 0) (S_DQcx 0 9)));单体
		    ((= align-array:lb_tmp 2) (if (= align-array:cp_xx 1) (tukuang_BK 0 x 7 9 0) (tukuang_BK 0 9 x x x)));图框块
		    ((= align-array:lb_tmp 3) (if (= align-array:cp_xx 1) (juxing_WL 0 x 7 9 0) (juxing_WL 0 9 x x x)));矩形框
		    ((= align-array:lb_tmp 4) (if (= align-array:cp_xx 1) (select_SG 0 x 7 9 0) (select_SG 0 9 x x x)));手工选
		    ((= align-array:lb_tmp 5) (if (= align-array:cp_xx 1) (zidongshibie_WL 0 x 7 9 0) (zidongshibie_WL 0 9 x x x)));自动识别
		    )) 		
    ((= dd 2) (cond ((= align-array:lb_tmp 1) (if (= align-array:cp_xx 1) (S_PLcx 0 4 6 0) (S_DQcx 0 5)));单体
		    ((= align-array:lb_tmp 2) (if (= align-array:cp_xx 1) (tukuang_BK 0 x 4 6 0) (tukuang_BK 0 5 x x x)));图框块
		    ((= align-array:lb_tmp 3) (if (= align-array:cp_xx 1) (juxing_WL 0 x 4 6 0) (juxing_WL 0 5 x x x)));矩形框
		    ((= align-array:lb_tmp 4) (if (= align-array:cp_xx 1) (select_SG 0 x 4 6 0) (select_SG 0 5 x x x)));手工选
		    ((= align-array:lb_tmp 5) (if (= align-array:cp_xx 1) (zidongshibie_WL 0 x 4 6 0) (zidongshibie_WL 0 5 x x x)));自动识别
		    ))
    
    ((= dd 3) (cond ((= align-array:lb_tmp 1) (if (= align-array:cp_xx 1) (S_PLcx 0 1 3 0) (S_DQcx 0 1)));单体
		    ((= align-array:lb_tmp 2) (if (= align-array:cp_xx 1) (tukuang_BK 0 x 1 3 0) (tukuang_BK 0 1 x x x)));图框块
		    ((= align-array:lb_tmp 3) (if (= align-array:cp_xx 1) (juxing_WL 0 x 1 3 0) (juxing_WL 0 1 x x x)));矩形框
		    ((= align-array:lb_tmp 4) (if (= align-array:cp_xx 1) (select_SG 0 x 1 3 0) (select_SG 0 1 x x x)));手工选
		    ((= align-array:lb_tmp 5) (if (= align-array:cp_xx 1) (zidongshibie_WL 0 x 1 3 0) (zidongshibie_WL 0 1 x x x)));自动识别
		    ))
    
    
    
    ((= dd 4) (cond ((= align-array:lb_tmp 1) (if (= align-array:cp_xx 1) (S_PLcx 1 1 7 (* 0.5 pi)) (S_DQcx 1 1)));单体
		    ((= align-array:lb_tmp 2) (if (= align-array:cp_xx 1) (tukuang_BK 1 x 1 7 (* 0.5 pi)) (tukuang_BK 1 1 x x x)));图框块
		    ((= align-array:lb_tmp 3) (if (= align-array:cp_xx 1) (juxing_WL 1 x 1 7 (* 0.5 pi)) (juxing_WL 1 1 x x x)));矩形框
		    ((= align-array:lb_tmp 4) (if (= align-array:cp_xx 1) (select_SG 1 x 1 7 (* 0.5 pi)) (select_SG 1 1 x x x)));手工选
		    ((= align-array:lb_tmp 5) (if (= align-array:cp_xx 1) (zidongshibie_WL 1 x 1 7 (* 0.5 pi)) (zidongshibie_WL 1 1 x x x)));自动识别
		    ))
    
    ((= dd 5) (cond ((= align-array:lb_tmp 1) (if (= align-array:cp_xx 1) (S_PLcx 1 2 8 (* 0.5 pi)) (S_DQcx 1 5)));单体
		    ((= align-array:lb_tmp 2) (if (= align-array:cp_xx 1) (tukuang_BK 1 x 2 8 (* 0.5 pi)) (tukuang_BK 1 5 x x x)));图框块
		    ((= align-array:lb_tmp 3) (if (= align-array:cp_xx 1) (juxing_WL 1 x 2 8 (* 0.5 pi)) (juxing_WL 1 5 x x x)));矩形框
		    ((= align-array:lb_tmp 4) (if (= align-array:cp_xx 1) (select_SG 1 x 2 8 (* 0.5 pi)) (select_SG 1 5 x x x)));手工选
		    ((= align-array:lb_tmp 5) (if (= align-array:cp_xx 1) (zidongshibie_WL 1 x 2 8 (* 0.5 pi)) (zidongshibie_WL 1 5 x x x)));自动识别
		    ))
    
    ((= dd 6) (cond ((= align-array:lb_tmp 1) (if (= align-array:cp_xx 1) (S_PLcx 1 3 9 (* 0.5 pi)) (S_DQcx 1 9)));单体
		    ((= align-array:lb_tmp 2) (if (= align-array:cp_xx 1) (tukuang_BK 1 x 3 9 (* 0.5 pi)) (tukuang_BK 1 9 x x x)));图框块
		    ((= align-array:lb_tmp 3) (if (= align-array:cp_xx 1) (juxing_WL 1 x 3 9 (* 0.5 pi)) (juxing_WL 1 9 x x x)));矩形框
		    ((= align-array:lb_tmp 4) (if (= align-array:cp_xx 1) (select_SG 1 x 3 9 (* 0.5 pi)) (select_SG 1 9 x x x)));手工选
		    ((= align-array:lb_tmp 5) (if (= align-array:cp_xx 1) (zidongshibie_WL 1 x 3 9 (* 0.5 pi)) (zidongshibie_WL 1 9 x x x)));自动识别
		    ))	
    
    ((= dd 7) (S_DQcx 2 7))
    ((= dd 8) (S_DQcx 2 4))
    ((= dd 9) (S_DQcx 2 1))
    ((= dd 10) (S_DQcx 2 8))
    ((= dd 11) (S_DQcx 2 5))
    ((= dd 12) (S_DQcx 2 2))
    ((= dd 13) (S_DQcx 2 9))
    ((= dd 14) (S_DQcx 2 6))
    ((= dd 15) (S_DQcx 2 3))
    
    ((= dd 16) (S_RECT2)) ;;排列点选间距
    ((= dd 17) (setq align-array:tk_blfile (getfiled "选择图框文件" (getvar "dwgprefix") "dwg" 16))
                (if align-array:tk_blfile (setq align-array:t_lujing align-array:tk_blfile) (princ "\n未选择图框文件。")))
    ((= dd 18) (cond  ((= align-array:tukuang_tmp 1)
		       (if (findfile align-array:t_lujing)
			   (chatukuang align-array:t_lujing)
			   (princ (strcat "\n默认图框不存在: " align-array:t_lujing "，请用浏览选择。"))))
		      ((= align-array:tukuang_tmp 2) (chatukuang_tuzhong))
		      ((= align-array:tukuang_tmp 3) (chatukuang align-array:t_lujing))))
    
    ((= dd 19)  (if (= align-array:rb_zhenliefs 1) (if (= align-array:lb_tmp 1) (cond  ((= align-array:rb_zhenliejianju 1) ( zhenlie_DT align-array:t_hengju align-array:t_shuju align-array:t_hengshu 1))
							       ((= align-array:rb_zhenliejianju 2) ( zhenlie_DT align-array:t_hengju align-array:t_shuju align-array:t_hengshu 2)))
					   (cond  ((= align-array:rb_zhenliejianju 1) ( zhenlie_SS align-array:t_hengju align-array:t_shuju align-array:t_hengshu 1))
						  ((= align-array:rb_zhenliejianju 2) ( zhenlie_SS align-array:t_hengju align-array:t_shuju align-array:t_hengshu 3)))
					   );if1
		    (zhenlie_FUZHI align-array:t_shushu  align-array:t_hengshu  align-array:t_shuju  align-array:t_hengju)
		    );if2
     
     
     )
    ((= dd 20)	(S_RECT3))	;;阵列点选间距					
    
    
    );cond
  (if (not ucs) (command "ucs" "na" "r" "ucs_old"))
  (princ)
  )

;;==========================================================================公共工具
(defun ss9pt (ss n / ss i s1 ll rr box ptn a p1 p2 p3 p4 p5 p6 p7 p8 p9)

  (progn ss
	 (setq i -1)
	 (repeat (sslength ss)
		 (setq s1 (ssname ss (setq i (1+ i))))
		 (vla-GetBoundingBox (vlax-ename->vla-object s1) 'll 'rr)
		 (setq box (list (vlax-safearray->list ll) (vlax-safearray->list rr))
		       ptn (append box ptn)
		       )
		 )
	 (setq a  (mapcar '(lambda (x) (apply 'mapcar (cons x ptn))) (list 'min 'max))
	       p1 (car a)
	       p9 (cadr a)
	       p5 (mapcar '(lambda (x y) (* (+ x y) 0.5)) p1 p9)
	       p2 (list (car p5) (cadr p1))
	       p3 (list (car p9) (cadr p1))
	       p4 (list (car p1) (cadr p5))
	       p6 (list (car p9) (cadr p5))
	       p7 (list (car p1) (cadr p9))
	       p8 (list (car p5) (cadr p9))
	       )
	 (nth (- n 1) (list p1 p2 p3 p4 p5 p6 p7 p8 p9))
	 )
  )
;;选择集=>>名表
(defun SStoLST (ss / i entname lst)
  (setq i -1)
  (if ss
      (while (setq entname (ssname ss(setq i(1+ i))))
	(setq lst (cons entname lst))))
  (reverse lst)
  )


;;==========================================================================分类调度
(defun enbox (ename / ll ur);单体外框对角点函数 
  (vla-getboundingbox (vlax-ename->vla-object ename) 'll 'ur)
  (mapcar 'vlax-safearray->list (list ll ur)))

(defun mid_pt (p1 p2);;中心函数
  (mapcar'*(mapcar'+ p1 p2)'(0.5 0.5 0.5))
  )

(defun ckb_rec (p1 p2 / p1x p1y p2x p2y p3 rec ss-9);;手工选择勾选长宽比处理矩形函数
  (setq p1x (car p1) p1y (cadr p1)
	p2x (car p2) p2y (cadr p2)
	)
  (if (<= (abs (/ (- p2x p1x) 420)) (abs (/ (- p1y p2y) 297)))
      (setq p3 (polar (polar p1 0 (abs (* (/ (- p1y p2y) 297) 420))) (* 1.5 pi) (abs(- p1y p2y))))
      (setq p3  (polar (polar p1 0 (abs(- p2x p1x))) (* 1.5 pi) (abs (/ (* (- p2x p1x) 297) 420))))	
      );if	
  (command "RECTANG" "non" p1 "non" p3 "CHANGE" (setq rec (entlast)) "" "p" "c" 224 "")	
  (setq ss-9 (ssadd) ss-9 (ssadd rec ss-9))	
  (command "MOVE" rec "" "non" (ss9pt ss-9 5) "non" (mid_pt p1 p2))
  rec	
  )

(defun layer_suo_str (/ laylst_suo lays_jh str);;上锁图层名字字符串组合
  (setq lays_jh (vla-get-layers (vla-get-activedocument (vlax-get-Acad-Object))));文档图层集合
  (vlax-for x lays_jh
	    (if (= (vla-get-lock x) :vlax-true)		
		(SETQ laylst_suo (APPEND laylst_suo (LIST (vla-get-Name x)))));上锁的图层名表
	    )
  (setq str "")
  (foreach x laylst_suo
	   (setq str (strcat "," x str))
	   )
  (substr str 2)
  )

;;==========================================================================分类调度主程序
					;==========================================================================主处理函数

;;块图框处理主程序
(defun tukuang_BK (H-S 9NB NB NB0 ang / all_lst all_lst_px entname i ss_tk suo_str tk+tz tk+tz+jdpt_lst tkname) 
  (command "undo" "be")
  (if (= align-array:ymk_tmp 0)
      (progn (setq tkname (cdr (assoc 2 (entget (setq entname (car (entsel "\n点选图框块:")))))))
	     (prompt "\n选择要处理对象 / 全选<空格>：")
	     (if (not (setq ss_tk (ssget (list (cons 0 "INSERT") (cons 2 tkname))))) (setq ss_tk (ssget"x"  (list (cons 0 "INSERT") (cons 2 tkname)))));;图框块选集(同名块)
	     )
      (setq ss_tk (ssget (list (cons 0 "INSERT"))));图框块选集(异名块)
      );if 
  (sssetfirst nil ss_tk)
  (setq i -1 tk+tz+jdpt_lst '() ALL_lst '()) 
  (while (setq entname (ssname ss_tk (setq i (1+ i))))
    
    (setq 	tk+tz (ssget "c" (car (enbox entname)) (cadr (enbox entname))));单张图纸选集
    (setq tk+tz+jdpt_lst	(list tk+tz (car (enbox entname)) entname));;单张图纸选集+左下角点+本图框名 的表
    (setq ALL_lst (cons tk+tz+jdpt_lst ALL_lst));;各自小表合并做大表
    
    );while
  ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■	
  (if (= align-array:rb_paixufs 1) (cond ((= H-S 0) (setq ALL_lst_px (vl-sort ALL_lst '(lambda (a b) (< (car (cadr a)) (car (cadr b)))))));;横排时按对象1点的x值小到大排序，得到新表
		             ((= H-S 1) (setq ALL_lst_px (vl-sort ALL_lst '(lambda (a b) (< (cadr (cadr a)) (cadr (cadr b)))))));;竖排时按对象1点的y值小到大排序，得到新表
	                     );cond
      (setq ALL_lst_px (reverse ALL_lst));选择顺序排列
      );if
  ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■	
  (if (= align-array:cp_xx 0) (DQ_BK ALL_lst_px H-S 9NB) (PL_BK ALL_lst_px H-S NB NB0 ang))
  (command "undo" "e")
  (princ)	
  )

					;--------------------------------------------------------------------------------
;;矩形框处理主程序
(defun juxing_WL (H-S 9NB NB NB0 ang / all_lst all_lst_px entname gx_list i pick_date ss_tk suo_str tk+tz tk+tz+jdpt_lst) 
  (command "undo" "be")
  (if (= align-array:bgx_tmp 0)
      (progn (setq  pick_date (entget (car (entsel "\n点选矩形框:"))) GX_list '() GX_list (list (assoc 0 pick_date) (assoc 8 pick_date) (assoc 70 pick_date))) (if (assoc 62 pick_date) (setq GX_list (cons  (assoc 62 pick_date) GX_list)))
	     (prompt "\n选择要处理对象 / 全选<空格>：")
	     (if (not (setq ss_tk (ssget GX_list))) (setq ss_tk (ssget "x"  GX_list)));;矩形框选集(同层、同色)
	     )
      (setq ss_tk (ssget (list (cons 0 "LWPOLYLINE") (cons 70 1))));矩形框选集(不共性)
      );if 
  (sssetfirst nil ss_tk)

  (setq i -1 tk+tz+jdpt_lst '() ALL_lst '()) 
  (while (setq entname (ssname ss_tk (setq i (1+ i))))
    
    (setq 	tk+tz (ssget "c" (car (enbox entname)) (cadr (enbox entname))));单张图纸选集
    (setq tk+tz+jdpt_lst	(list tk+tz (car (enbox entname)) entname));;单张图纸选集+左下角点+本图框名 的表
    (setq ALL_lst (cons tk+tz+jdpt_lst ALL_lst));;各自小表合并做大表
    
    );while
  ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■
  (if (= align-array:rb_paixufs 1) (cond ((= H-S 0) (setq ALL_lst_px (vl-sort ALL_lst '(lambda (a b) (< (car (cadr a)) (car (cadr b)))))));;横排时按对象1点的x值小到大排序，得到新表
		             ((= H-S 1) (setq ALL_lst_px (vl-sort ALL_lst '(lambda (a b) (< (cadr (cadr a)) (cadr (cadr b)))))));;竖排时按对象1点的y值小到大排序，得到新表
	                     );cond
      (setq ALL_lst_px (reverse ALL_lst));选择顺序排列
      );if
  ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■
  (if (= align-array:cp_xx 0) (DQ_BK ALL_lst_px H-S 9NB) (PL_BK ALL_lst_px H-S NB NB0 ang))
  (command "undo" "e")
  (princ)	
  )

					;--------------------------------------------------------------------------------
;;手工选择处理主程序
(defun select_SG (H-S 9NB NB NB0 ang / all_lst all_lst_px entname i p1 p2 rec ss_tk suo_str tk+tz tk+tz+jdpt_lst)
  (command "undo" "be")
  (setq ss_tk (ssadd))
  (prompt "\n每框选一次为一张图，右键结束选择：")	
  (if (= align-array:ckb_tmp 0)
      (while (setq p1 (getpoint "\n点1："))
	(setq p2 (getcorner p1 "\n点2："))
	(command "RECTANG" "non" p1 "non" p2 "CHANGE" (setq rec (entlast)) "" "p" "c" 224 "")
	(setq ss_tk (ssadd rec ss_tk))
	);while
      (while (setq p1 (getpoint "\n点1："))
	(setq p2 (getcorner p1 "\n点2："))
	(setq ss_tk (ssadd (ckb_rec p1 p2) ss_tk))
	)		
      );if
  
  (sssetfirst nil ss_tk)	
  (setq i -1 tk+tz+jdpt_lst '() ALL_lst '()) 
  (while (setq entname (ssname ss_tk (setq i (1+ i))))
    
    (setq 	tk+tz (ssget "c" (car (enbox entname)) (cadr (enbox entname))));单张图纸选集
    (setq tk+tz+jdpt_lst	(list tk+tz (car (enbox entname)) entname));;单张图纸选集+左下角点+本图框名 的表
    (setq ALL_lst (cons tk+tz+jdpt_lst ALL_lst));;各自小表合并做大表
    
    );while
  ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■
  (if (= align-array:rb_paixufs 1) (cond ((= H-S 0) (setq ALL_lst_px (vl-sort ALL_lst '(lambda (a b) (< (car (cadr a)) (car (cadr b)))))));;横排时按对象1点的x值小到大排序，得到新表
		             ((= H-S 1) (setq ALL_lst_px (vl-sort ALL_lst '(lambda (a b) (< (cadr (cadr a)) (cadr (cadr b)))))));;竖排时按对象1点的y值小到大排序，得到新表
	                     );cond
      (setq ALL_lst_px (reverse ALL_lst));选择顺序排列
      );if
  ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■	
  (if (= align-array:cp_xx 0) (DQ_BK ALL_lst_px H-S 9NB) (PL_BK ALL_lst_px H-S NB NB0 ang))
  (command "undo" "e")
  (princ)	
  )

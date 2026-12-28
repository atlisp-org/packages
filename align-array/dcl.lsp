;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; align-array 包 - dcl.lsp
;; DCL 对话框生成与控件读写（make-dcl-pl/setdate/S_RECT/S_PGON/S_toggle 等）
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;==========================================================================辅助函数
;;提取勾选键、排距数值
(DEFUN S_RECT()
  (SETQ align-array:cp_dx (ABS (ATOF (GET_TILE "cp_d"))) ;间距值
	align-array:cp_xx (atoi (GET_TILE "cp_x")) ;重排开关值
	align-array:xlb1  (atoi (GET_TILE "xlb1")));类别开关值
					;t_moren  (atoi (GET_TILE "k_moren"));默认图框开关值
  (COND ((= (GET_TILE "k_moren") "1") (SETQ align-array:tukuang_tmp 1))
        ((= (GET_TILE "k_tuzhong") "1") (SETQ align-array:tukuang_tmp 2))
	((= (GET_TILE "k_chawenjian") "1") (SETQ align-array:tukuang_tmp 3))
	);图框类别     
  (setq align-array:t_hengju (ATOF (GET_TILE "k_hengju"))
	align-array:t_hengshu (atoi (GET_TILE "k_hengshu"))
        align-array:t_shuju (ATOF (GET_TILE "k_shuju"))
	align-array:t_shushu (atoi (GET_TILE "k_shushu"))
	)
  (COND ((= (GET_TILE "k_rb_zhongzhong") "1") (SETQ align-array:rb_zhenliejianju 1))
        ((= (GET_TILE "k_rb_bianbian") "1") (SETQ align-array:rb_zhenliejianju 2))
	
	);阵列间距方式 
  (COND ((= (GET_TILE "k_rb_zidong") "1") (SETQ align-array:rb_paixufs 1))
        ((= (GET_TILE "k_rb_xuanxu") "1") (SETQ align-array:rb_paixufs 2))
	
	);排序方式
  (COND ((= (GET_TILE "k_rb_chongpaizhenlie") "1") (SETQ align-array:rb_zhenliefs 1))
        ((= (GET_TILE "k_rb_fuzhizhenlie") "1") (SETQ align-array:rb_zhenliefs 2))
	
	);阵列方式 t_tog_zhongdian
  
  (setq align-array:t_tog_zhongdian (atoi (GET_TILE "k_tog_zhongdian")));阵列对齐基点
  
  )
(defun S_RECT2 (/ pdx1);;选点定距函数(排列)
  (setq align-array:cp_dx1 (distance (setq pdx1(getpoint)) (getpoint pdx1)))
  (c:ent_DQPL)
  )
(defun S_RECT3 (/ pdx1 p1 p2);;选点定距函数(阵列);
  (setq p1(getpoint "\n选取1点：") p2 (getcorner p1"\n选取2点(X差=横距，Y差=竖距)："))
  (setq align-array:t_hengju_dx (abs (- (car p1) (car p2))) align-array:t_shuju_dx (abs (- (cadr p1) (cadr p2))))
  (c:ent_DQPL)
  )
;; 院长函数 / 外包盒9点坐标；在此程序中发挥关键作用

(defun setdate ();;设置dcl各个值 
  (set_tile "cp_x" (rtos align-array:cp_xx 2 2))
  (set_tile "cp_d" (rtos align-array:cp_dx 2 2))
  (set_tile "toggle_ymk" (rtos align-array:ymk_tmp 2 2))
  (set_tile "toggle_bgx" (rtos align-array:bgx_tmp 2 2))
  (set_tile "toggle_ckb" (rtos align-array:ckb_tmp 2 2))
  (set_tile "toggle_sx" (rtos align-array:sx_tmp 2 2))
  (set_tile "toggle_sx2" (rtos align-array:zdsx_tmp 2 2))
  
  (cond  ((= align-array:lb_tmp 1) (set_tile "xlb1" "1"))
	 ((= align-array:lb_tmp 2) (set_tile "xlb2" "1"))
	 ((= align-array:lb_tmp 3) (set_tile "xlb3" "1"))
	 ((= align-array:lb_tmp 4) (set_tile "xlb4" "1"))
	 ((= align-array:lb_tmp 5) (set_tile "xlb5" "1"))
	 )
  (cond  ((= align-array:tukuang_tmp 1) (set_tile "k_moren" "1"))
	 ((= align-array:tukuang_tmp 2) (set_tile "k_tuzhong" "1"))
	 ((= align-array:tukuang_tmp 3) (set_tile "k_chawenjian" "1"))
	 )
  (set_tile "k_lujing" align-array:t_lujing)

  (set_tile "k_hengju" (rtos align-array:t_hengju 2 2))
  (set_tile "k_hengshu" (rtos align-array:t_hengshu 2 0))
  (set_tile "k_shuju" (rtos align-array:t_shuju 2 2))
  (set_tile "k_shushu" (rtos align-array:t_shushu 2 0))
  (cond  ((= align-array:rb_zhenliejianju 1) (set_tile "k_rb_zhongzhong" "1"))
	 ((= align-array:rb_zhenliejianju 2) (set_tile "k_rb_bianbian" "1"))
	 );阵列间距方式
  (cond  ((= align-array:rb_paixufs 1) (set_tile "k_rb_zidong" "1"))
	 ((= align-array:rb_paixufs 2) (set_tile "k_rb_xuanxu" "1"))
	 );排序方式
  (cond  ((= align-array:rb_zhenliefs 1) (set_tile "k_rb_chongpaizhenlie" "1"))
	 ((= align-array:rb_zhenliefs 2) (set_tile "k_rb_fuzhizhenlie" "1"))
	 );阵列方式
  (set_tile "k_tog_zhongdian" (rtos align-array:t_tog_zhongdian 2 2));阵列对齐基点-默认左下角
  
  )

(defun fuzhizhenlie ();点复制阵列选项变灰处理 
  (mode_tile "k_no1" 1)	
  (mode_tile "k_no2" 1)
  (mode_tile "k_shuipingduiqi" 1)
  (mode_tile "k_chuizhiduiqi" 1)
  (mode_tile "k_dengju,dianxuan" 1)
					;(mode_tile "k_zlqueding" 1)
  (mode_tile "row_sxdq" 1)
  )
(defun chongpaizhenlie ();点重排阵列选项变亮处理 
  (S_PGON) (S_RECT)	
  (mode_tile "k_no1" 0)	
  (mode_tile "k_no2" 0)
  (mode_tile "k_shuipingduiqi" 0)
  (mode_tile "k_chuizhiduiqi" 0)
  (mode_tile "k_dengju,dianxuan" 0)	
					;(mode_tile "k_zlqueding" 0)
  (if (and (= align-array:lb_tmp 1) (= align-array:cp_xx 0)) (mode_tile "row_sxdq" 0))
  )

;;==========================================================================辅助函数


;; 更新补充代码0303 ◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆◆

(DEFUN S_PGON () ;;类别选择函数
  (COND ((= (GET_TILE "xlb1") "1") (SETQ align-array:lb_tmp 1))
	((= (GET_TILE "xlb2") "1") (SETQ align-array:lb_tmp 2))
	((= (GET_TILE "xlb3") "1") (SETQ align-array:lb_tmp 3))
	((= (GET_TILE "xlb4") "1") (SETQ align-array:lb_tmp 4))
	((= (GET_TILE "xlb5") "1") (SETQ align-array:lb_tmp 5))
	)	
  )

(DEFUN S_toggle () ;;速选、异名块、不共性、长宽比 勾选开关函数 
  (COND ((= (GET_TILE "toggle_ymk") "1") (SETQ align-array:ymk_tmp 1))
	((= (GET_TILE "toggle_ymk") "0") (SETQ align-array:ymk_tmp 0))
	
	) 
  (COND ((= (GET_TILE "toggle_bgx") "1") (SETQ align-array:bgx_tmp 1))
	((= (GET_TILE "toggle_bgx") "0") (SETQ align-array:bgx_tmp 0))
	)
  (COND ((= (GET_TILE "toggle_ckb") "1") (SETQ align-array:ckb_tmp 1))
	((= (GET_TILE "toggle_ckb") "0") (SETQ align-array:ckb_tmp 0))
	)
  (COND ((= (GET_TILE "toggle_sx") "1") (SETQ align-array:sx_tmp 1))
	((= (GET_TILE "toggle_sx") "0") (SETQ align-array:sx_tmp 0))
	)
  (COND ((= (GET_TILE "toggle_sx2") "1") (SETQ align-array:zdsx_tmp 1))
	((= (GET_TILE "toggle_sx2") "0") (SETQ align-array:zdsx_tmp 0))
	)
  )

;;;=================================================================*
;;;生成日期：20200318.175218
;;;本文件由程序自动生成。                                           *
;;;程序生成完成后需将主代码“*.lsp”文件中的语句中的     *
;;; (load_dialog 双引号*.Dcl双引号)改为(load_dialog (make-dcl)) 方可用            *
;;;修改后的代码可编辑到主LISP程序后方运行                                                                 *
;;;=================================================================*
;;;为能让多个有本程序生成的DCL.lsp可以同时使用，生成程序后应将对话框名 (make-dcl)改名   *
;;;供需修改两处地方，一处为加载的地方(load_dialog (？？？-make-dcl)) ，另一处为       *
;;;对话框主程序名(defun ？？？-make-dcl    ，一定要一致                      *
;;;示例：(make-dcl)                                                 *
(defun make-dcl-pl  (/ lst_str str file f)
  (setq lst_str '(
		  "/*★★★★★ListDCL @ fsxm.mjtd.com★★★★★*/"
		  ""
		  "rect01:dialog {"
		  "    label = \"【对齐/排列/图框排版】ST0318\" ;"
		  "    :spacer {}"
		  "    :row {"
		  "        :boxed_column {"
		  "            key = \"k_paixuFS\" ;"
		  "            label = \"排序方式\" ;"
		  "            :radio_button {"
		  "                key = \"k_rb_zidong\" ;"
		  "                label = \"自动\" ;"
		  "            }"
		  "            :radio_button {"
		  "                key = \"k_rb_xuanxu\" ;"
		  "                label = \"选序\" ;"
		  "            }"
		  "        }"
		  "        :boxed_column {"
		  "            label = \"选取方式\" ;"
		  "            :row {"
		  "                key = \"k_no1\" ;"
		  "                :spacer {"
		  "                    width = 1.5 ;"
		  "                }"
		  "                :radio_button {"
		  "                    key = \"xlb1\" ;"
		  "                    label = \"单体\" ;"
		  "                }"
		  "                :spacer {}"
		  "                :radio_button {"
		  "                    key = \"xlb2\" ;"
		  "                    label = \"块图框\" ;"
		  "                }"
		  "                :spacer {}"
		  "                :radio_button {"
		  "                    key = \"xlb3\" ;"
		  "                    label = \"矩形框\" ;"
		  "                }"
		  "                :spacer {}"
		  "                :radio_button {"
		  "                    key = \"xlb4\" ;"
		  "                    label = \"手工选\" ;"
		  "                }"
		  "                :spacer {}"
		  "                :radio_button {"
		  "                    key = \"xlb5\" ;"
		  "                    label = \"自动\" ;"
		  "                }"
		  "            }"
		  "            :row {"
		  "                key = \"k_no2\" ;"
		  "                :spacer {"
		  "                    width = 1.5 ;"
		  "                }"
		  "                :toggle {"
		  "                    key = \"toggle_sx\" ;"
		  "                    label = \"速选\" ;"
		  "                }"
		  "                :spacer {}"
		  "                :toggle {"
		  "                    key = \"toggle_ymk\" ;"
		  "                    label = \"异名块\" ;"
		  "                }"
		  "                :spacer {}"
		  "                :toggle {"
		  "                    key = \"toggle_bgx\" ;"
		  "                    label = \"非共性\" ;"
		  "                }"
		  "                :spacer {}"
		  "                :toggle {"
		  "                    key = \"toggle_ckb\" ;"
		  "                    label = \"边框比\" ;"
		  "                }"
		  "                :spacer {}"
		  "                :toggle {"
		  "                    key = \"toggle_sx2\" ;"
		  "                    label = \"速选\" ;"
		  "                }"
		  "            }"
		  "        }"
		  "    }"
		  "    :image {"
		  "        color = 1 ;"
		  "        height = 0.12 ;"
		  "    }"
		  "    :spacer {}"
		  "    :row {"
		  "        :column {"
		  "            :row {"
		  "                :row {"
		  "                    key = \"row_sxdq\" ;"
		  "                    label = \"双向对齐\" ;"
		  "                    :column {"
		  "                        :button {"
		  "                            key = \"dtpl7\" ;"
		  "                            label = \"╔\" ;"
		  "                        }"
		  "                        :button {"
		  "                            key = \"dtpl8\" ;"
		  "                            label = \"╠\" ;"
		  "                        }"
		  "                        :button {"
		  "                            key = \"dtpl9\" ;"
		  "                            label = \"╚\" ;"
		  "                        }"
		  "                    }"
		  "                    :column {"
		  "                        :button {"
		  "                            key = \"dtpl10\" ;"
		  "                            label = \"╦\" ;"
		  "                        }"
		  "                        :button {"
		  "                            key = \"dtpl11\" ;"
		  "                            label = \"╬\" ;"
		  "                        }"
		  "                        :button {"
		  "                            key = \"dtpl12\" ;"
		  "                            label = \"╩\" ;"
		  "                        }"
		  "                    }"
		  "                    :column {"
		  "                        :button {"
		  "                            key = \"dtpl13\" ;"
		  "                            label = \"╗\" ;"
		  "                        }"
		  "                        :button {"
		  "                            key = \"dtpl14\" ;"
		  "                            label = \"╣\" ;"
		  "                        }"
		  "                        :button {"
		  "                            key = \"dtpl15\" ;"
		  "                            label = \"╝\" ;"
		  "                        }"
		  "                    }"
		  "                }"
		  "                :column {"
		  "                    key = \"k_shuipingduiqi\" ;"
		  "                    label = \"水平对齐\" ;"
		  "                    :button {"
		  "                        key = \"dtpl1\" ;"
		  "                        label = \"┳\" ;"
		  "                    }"
		  "                    :button {"
		  "                        key = \"dtpl2\" ;"
		  "                        label = \"━\" ;"
		  "                    }"
		  "                    :button {"
		  "                        key = \"dtpl3\" ;"
		  "                        label = \"┻\" ;"
		  "                    }"
		  "                }"
		  "                :column {"
		  "                    key = \"k_chuizhiduiqi\" ;"
		  "                    label = \"垂直对齐\" ;"
		  "                    :button {"
		  "                        key = \"dtpl4\" ;"
		  "                        label = \"┣\" ;"
		  "                    }"
		  "                    :button {"
		  "                        key = \"dtpl5\" ;"
		  "                        label = \"┃\" ;"
		  "                    }"
		  "                    :button {"
		  "                        key = \"dtpl6\" ;"
		  "                        label = \"┫\" ;"
		  "                    }"
		  "                }"
		  "            }"
		  "            :spacer {"
		  "                height = 0.5 ;"
		  "            }"
		  "            :row {"
		  "                height = 1 ;"
		  "                key = \"k_dengju,dianxuan\" ;"
		  "                :column {"
		  "                    :toggle {"
		  "                        alignment = centered ;"
		  "                        key = \"cp_x\" ;"
		  "                        label = \"等距重排\" ;"
		  "                    }"
		  "                }"
		  "                :column {"
		  "                    :edit_box {"
		  "                        alignment = top ;"
		  "                        key = \"cp_d\" ;"
		  "                        label = \"间距:\" ;"
		  "                    }"
		  "                }"
		  "                :column {"
		  "                    :button {"
		  "                        alignment = top ;"
		  "                        key = \"dxjj\" ;"
		  "                        label = \"点选定距\" ;"
		  "                    }"
		  "                }"
		  "                :spacer {}"
		  "            }"
		  "        }"
		  "        :column {"
		  "            :row {"
		  "                label = \"阵列\" ;"
		  "                :column {"
		  "                    :row {"
		  "                        :text {"
		  "                            label = \"方式:\" ;"
		  "                        }"
		  "                        :radio_button {"
		  "                            key = \"k_rb_chongpaizhenlie\" ;"
		  "                            label = \"重排阵列\" ;"
		  "                        }"
		  "                        :radio_button {"
		  "                            key = \"k_rb_fuzhizhenlie\" ;"
		  "                            label = \"复制阵列\" ;"
		  "                        }"
		  "                    }"
		  "                    :row {"
		  "                        :edit_box {"
		  "                            key = \"k_hengju\" ;"
		  "                            label = \"横距:\" ;"
		  "                        }"
		  "                        :edit_box {"
		  "                            key = \"k_hengshu\" ;"
		  "                            label = \"个数:\" ;"
		  "                        }"
		  "                    }"
		  "                    :row {"
		  "                        :edit_box {"
		  "                            key = \"k_shuju\" ;"
		  "                            label = \"竖距:\" ;"
		  "                        }"
		  "                        :edit_box {"
		  "                            key = \"k_shushu\" ;"
		  "                            label = \"个数:\" ;"
		  "                        }"
		  "                    }"
		  "                    :spacer {}"
		  "                    :row {"
		  "                        :text {"
		  "                            label = \"算法:\" ;"
		  "                        }"
		  "                        :radio_button {"
		  "                            key = \"k_rb_zhongzhong\" ;"
		  "                            label = \"点<->点\" ;"
		  "                        }"
		  "                        :spacer {}"
		  "                        :radio_button {"
		  "                            key = \"k_rb_bianbian\" ;"
		  "                            label = \"边<->边\" ;"
		  "                        }"
		  "                        :spacer {}"
		  "                    }"
		  "                    :row {"
		  "                        :text {"
		  "                            label = \"基点:\" ;"
		  "                        }"
		  "                        :toggle {"
		  "                            key = \"k_tog_zhongdian\" ;"
		  "                            label = \"中点\" ;"
		  "                        }"
		  "                        :button {"
		  "                            key = \"k_bt_dianxuan\" ;"
		  "                            label = \"选距\" ;"
		  "                        }"
		  "                        :button {"
		  "                            key = \"k_zlqueding\" ;"
		  "                            label = \"确定\" ;"
		  "                        }"
		  "                    }"
		  "                }"
		  "            }"
		  "        }"
		  "    }"
		  "    :spacer {}"
		  "    :column {"
		  "        label = \"插图框\" ;"
		  "        :row {"
		  "            :spacer {}"
		  "            :radio_button {"
		  "                key = \"k_moren\" ;"
		  "                label = \"默认图块\" ;"
		  "            }"
		  "            :radio_button {"
		  "                key = \"k_tuzhong\" ;"
		  "                label = \"图中选块\" ;"
		  "            }"
		  "            :radio_button {"
		  "                key = \"k_chawenjian\" ;"
		  "                label = \"插块文件 >>>\" ;"
		  "            }"
		  "            :button {"
		  "                key = \"k_liulan\" ;"
		  "                label = \"浏览\" ;"
		  "            }"
		  "            :button {"
		  "                alignment = right ;"
		  "                key = \"k_ctk\" ;"
		  "                label = \"插图框\" ;"
		  "            }"
		  "        }"
		  "        :text {"
		  "            alignment = left ;"
		  "            key = \"k_lujing\" ;"
		  "        }"
		  "        :spacer {}"
		  "    }"
		  "    :row {"
		  "        :text {"
		  "            value = \"注:1,图框不能交叉.  2, 插入的图框文件尺寸:594x420mm.\" ;"
		  "        }"
		  "        cancel_button;"
		  "    }"
		  "}"
		  )
	)
  (setq file (vl-filename-mktemp "DclTemp.dcl"))
  (setq f (open file "w"))
  (foreach str lst_str
	   (princ "\n" f)
	   (princ str f)
	   )
  (close f)
  ;;返回
  file
  )

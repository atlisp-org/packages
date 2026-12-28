;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; align-array 包 - detect.lsp
;; 自动识别图框及包围盒/去重辅助（zidongshibie_WL/maketukuangxian 等）
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
					;--------------------------------------------------------------------------------
;;自动识别图框画矩形框-处理主程序
(defun zidongshibie_WL (H-S 9NB NB NB0 ang / all_lst all_lst_px box entname gx_list i n pick_date ss_tk suo_str tk+tz tk+tz+jdpt_lst)
  (command "undo" "be")

  (setq ss_tk (maketukuangxian));;自动识别图框画框（含数量限制与进度提示）
  (if ss_tk
      (progn
	(setq ss_tk (quchongfu ss_tk))
	(sssetfirst nil ss_tk)
	(setq i -1 n (sslength ss_tk) tk+tz+jdpt_lst '() ALL_lst '())
	(princ (strcat "\n自动识别图框：正在整理 " (itoa n) " 个图框..."))
	(while (setq entname (ssname ss_tk (setq i (1+ i))))
	  (setq box (enbox entname));;每个图框只取一次外框
	  (setq 	tk+tz (ssget "c" (car box) (cadr box)));单张图纸选集
	  (setq tk+tz+jdpt_lst	(list tk+tz (car box) entname));;单张图纸选集+左下角点+本图框名 的表
	  (setq ALL_lst (cons tk+tz+jdpt_lst ALL_lst));;各自小表合并做大表
	  (if (and (= (rem (1+ i) 50) 0) (< (1+ i) n))
	      (princ (strcat "\n自动识别图框：" (itoa (1+ i)) "/" (itoa n))))
	  );while
	(princ (strcat "\n自动识别图框：整理完成 " (itoa n) " 个图框。"))
	■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■
	(if (= align-array:rb_paixufs 1) (cond ((= H-S 0) (setq ALL_lst_px (vl-sort ALL_lst '(lambda (a b) (< (car (cadr a)) (car (cadr b)))))));;横排时按对象1点的x值小到大排序，得到新表
		                       ((= H-S 1) (setq ALL_lst_px (vl-sort ALL_lst '(lambda (a b) (< (cadr (cadr a)) (cadr (cadr b)))))));;竖排时按对象1点的y值小到大排序，得到新表
	                       );cond
	    (setq ALL_lst_px (reverse ALL_lst));选择顺序排列
	    );if
	■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■
	(if (= align-array:cp_xx 0) (DQ_BK ALL_lst_px H-S 9NB) (PL_BK ALL_lst_px H-S NB NB0 ang))
	);progn
      (princ "\n自动识别图框：已取消或没有可处理的对象。")
      )
  (command "undo" "e")
  (if (and ss_tk (= align-array:lb_tmp 5)) (command "ERASE" ss_tk ""))
  (princ)
  )


(defun maketukuangxian (/ bound cnt e entx gx_list i lastent lst maxn n pick_date rects ss ss_last step);;自动识别图框画矩形框子函数

  (if (= align-array:zdsx_tmp 0) (progn (setq  pick_date (entget (car (entsel "\n点选图框最外边框:"))) GX_list '() GX_list (list (assoc 0 pick_date) (assoc 8 pick_date) ))
			    (setq ss (ssget GX_list)));progn
      (setq ss (ssget '((0 . "LWPOLYLINE,INSERT"))))
      );if
  (if (not ss) (setq ss (ssadd)))
  (setq n (sslength ss))
  (setq maxn (@:get-config '@align-array:auto-max))
  (if (not (numberp maxn)) (setq maxn 5000))
  (if (and (> maxn 0) (> n maxn))
      (progn
	(princ (strcat "\n自动识别图框：候选对象 " (itoa n) " 个，超过上限 " (itoa maxn)
		       "（@align-array:auto-max），已中止；请改用图框块/矩形框/手工选择，或调大该配置。"))
	(setq ss nil))
      (progn
	(princ (strcat "\n自动识别图框：共 " (itoa n) " 个候选对象，正在计算边界..."))
	(setq step (max 1 (/ n 10)) i n cnt 0)
	(while (> i 0)
	  (setq i (1- i) e (ssname ss i))
	  (setq lst (cons (ebox e) lst)) ;_提取边界对角点，不生产矩形
	  (setq cnt (1+ cnt))
	  (if (and (= (rem cnt step) 0) (< cnt n))
	      (princ (strcat "\n自动识别图框：" (itoa cnt) "/" (itoa n))))
	  )
	(setq lst (vl-sort lst '(lambda (x1 x2) (> (area x1) (area x2))))) ;_按面积大小排序
	(princ (strcat "\n自动识别图框：筛选嵌套图框..."))
	(setq cnt 0 step (max 1 (/ (max 1 (length lst)) 10)))
	(while lst
	  (setq rects (cons (car lst) rects)) ;_矩形对角点集
	  (setq bound (pt4 (car lst))) ;_矩形边界
	  (setq lst (vl-remove-if '(lambda (x) (and (PtInPoly (car x) bound) (PtInPoly (cadr x) bound))) (cdr lst))) ;_移除大矩形边界内的小矩形
	  (setq cnt (1+ cnt))
	  (if (and (= (rem cnt step) 0) lst)
	      (princ (strcat "\n自动识别图框：剩余 " (itoa (length lst)) " 个")))
	  )
	(setq lastent (entlast) ss_last (ssadd))
	(princ (strcat "\n自动识别图框：生成 " (itoa (length rects)) " 个图框矩形..."))
	(mapcar '(lambda (x) (command "rectang" (car x) (cadr x))) rects) ;_批量生成矩形
	(while (setq entx (entnext lastent))
	  (setq ss_last (ssadd entx ss_last) lastent entx)
	  )

	(command "CHANGE" ss_last "" "p" "c" 224 "")
	ss_last
	)
      )
  )

(defun ebox (e / pa pb)
  (and (= 'ename (type e)) (setq e (vlax-ename->vla-object e)))
  (vlax-invoke-method e 'GetBoundingBox 'pa 'pb)
  (setq pa (trans (vlax-safearray->list pa) 0 1)
        pb (trans (vlax-safearray->list pb) 0 1)
	)
  (list pa pb)
  )
(defun area (pts) (apply '* (cdr (reverse (apply 'mapcar (cons '- pts)))))) ;_求面积
(defun pt4 (pt2)
  (list (car pt2) (list (caadr pt2) (cadar pt2)) (cadr pt2) (list (caar pt2) (cadadr pt2)))
  ) ;_对角点生成四角点
(defun PtInPoly (pt pts)
  (equal pi
         (abs
          (apply '+ (mapcar '(lambda (x y) (rem (- (angle pt x) (angle pt y)) pi)) (cons (last pts) pts) pts))
          )
         1e-6
	 )
  ) ;_点是否在凸多边形内（角度法）

(defun quchongfu (ss / DJ_lst ent i items rest ss1)
  ;;预先计算每个对象的包围盒，避免 O(n^2) 重复调用 ebox
  (setq i -1 items nil)
  (if ss
      (while (setq ent (ssname ss (setq i (1+ i))))
	(setq items (cons (cons ent (ebox ent)) items)))
      )
  (setq items (reverse items) ss1 (ssadd))
  (while items
    (setq DJ_lst (cdr (car items)) rest (cdr items))
    (foreach it rest
      (if (equal DJ_lst (cdr it) 0.01) (setq ss1 (ssadd (car it) ss1)))
      )
    (setq items rest)
    )
  (if (> (sslength ss1) 0) (command "ERASE" ss1 ""))
  ss
  )

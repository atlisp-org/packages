;; 打印样式表
(@:define-config 'base:ctb "monochrome.ctb" (_"Print style file."))
;;打印驱动配置
(@:define-config 'base:plotter "VitalPDF.pc3" "Please change it to your ploter,and setup page sizes.")
(cond
 (is-zwcad
  (@:define-config 'base:plotter-pdf "VitalPDFzw.pc5" "PDF Printer"))
 (is-gcad
  (@:define-config 'base:plotter-pdf "VitalPDFg.pc3" "PDF Printer"))
 (t
  (@:define-config 'base:plotter-pdf "VitalPDF.pc3" "PDF Printer")))
;; (@:define-config 'base:projects-output "D:\\Output" "本地输出目录")
(defun @:update-ctb-dialog ()
  (@:set-config 'base:ctb
		(nth (atoi (get_tile "ctbName")) list-ctb))
  (done_dialog))
(setq list-ctb '())
(defun @:set-ctb (/ path-ctb fn dcl_fp update-ctb-dialog) 
  "选择打印样式表。"
  (defun update-ctb-dialog ()
    (@:set-config 'base:ctb
		  (nth (atoi (get_tile "ctbName")) list-ctb))
    (done_dialog))
  (cond
   (is-zwcad
    (setq path-ctb (strcat (getvar "roamablerootprefix") "Printstyle\\")))
   (is-gcad
    (setq path-ctb (strcat (system:dir (getvar "roamablerootprefix")) "PrintStyles\\")))
   ((and (< (@:acadver) 18) (not is-zwcad)) ;;旧版acad
    (setq path-ctb (strcat (getvar "roamablerootprefix") "Plot Styles\\")))
   (t
    (setq path-ctb (strcat (getvar "roamablerootprefix") "Plotters\\Plot Styles\\"))))

  (setq dcl_fp (open (strcat (@:package-path "base") "ctb.dcl") "w"))
  (write-line (strcat "ctb : dialog { "
		      "label =\"Please select CTB file\";") dcl_fp)
  (write-line (strcat ":row {"
		      ": popup_list {"
		      "key = \"ctbName\";"
		      "} }"
		      "ok_cancel;"
		      "}" )
	      dcl_fp)
  (close dcl_fp)

  (setq list-ctb (directory path-ctb "*.ctb" 1))
  (setq dcl_id (load_dialog (strcat (@:package-path "base") "ctb.dcl")))
  (if (not (new_dialog "ctb" dcl_id))
      (exit))
  (start_list "ctbName")
  (mapcar 'add_list list-ctb)
  (end_list)
  ;; 设置默认值
  (set_tile "ctbName" (@:to-string
		       (- (length list-ctb)
			  (length (member (@:get-config 'base:ctb)
					  list-ctb)))))
  
  (action_tile "accept" "(update-ctb-dialog)")
  (start_dialog)
  (unload_dialog dcl_id)
  )


(defun plot:to-pdf ( tufu zongheng pt1 pt2 file-name
		     / minpoint maxpoint oldosmode )
  "打印到PDF文件。参数： 图幅 纵横 第一点 第二点 输出文件名。"
  (cond
   (is-zwcad
    (if (null (and
	       (findfile (strcat (getvar "roamablerootprefix") "Plotters\\VitalPDFzw.pc5"))
	       (findfile (strcat (getvar "roamablerootprefix") "Plotters\\PMP Files\\VitalPDFzw.pmp"))))
	(if (and (findfile (strcat (@:package-path "base")"VitalPDFzw.pc5"))
		 (findfile (strcat (@:package-path "base")"VitalPDFzw.pmp")))
	    (progn
	      (vl-file-copy (strcat (@:package-path "base") "VitalPDFzw.pmp")
			    (strcat (getvar "roamablerootprefix") "Plotters\\PMP Files\\VitalPDFzw.pmp"))
	      (vl-file-copy (strcat (@:package-path "base") "VitalPDFzw.pc5")
			    (strcat (getvar "roamablerootprefix") "Plotters\\VitalPDFzw.pc5"))
	      )
	  (progn
	    (@::load-module 'pkgman)
	    (@::down-pkg-file (@:uri) "base/VitalPDFzw.pc5" @:*edition*)
	    (@::down-pkg-file (@:uri) "base/VitalPDFzw.pmp" @:*edition*)
	    (@::alert "下载PDF打印配置文件，请稍候...")
	    (vl-file-copy (strcat (@:package-path "base") "VitalPDFzw.pmp")
			  (strcat (getvar "roamablerootprefix") "Plotters\\PMP Files\\VitalPDFzw.pmp"))
	    (vl-file-copy (strcat (@:package-path "base") "VitalPDFzw.pc5")
			  (strcat (getvar "roamablerootprefix") "Plotters\\VitalPDFzw.pc5"))
	    
	    (sleep 3)))))
   (is-gcad
    (if (null (and
	       (findfile (strcat(system:dir  (getvar "roamablerootprefix")) "Plot\\VitalPDFg.pc3"))
	       (findfile (strcat (system:dir (getvar "roamablerootprefix")) "Plot\\PMP\\VitalPDFg.pmp"))))
	(if (and (findfile (strcat (@:package-path "base")"VitalPDFg.pc3"))
		 (findfile (strcat (@:package-path "base")"VitalPDFg.pmp")))
	    (progn
	      (vl-file-copy (strcat (@:package-path "base") "VitalPDFg.pmp")
			    (strcat (system:dir (getvar "roamablerootprefix")) "Plot\\PMP\\VitalPDFg.pmp"))
	      (vl-file-copy (strcat (@:package-path "base") "VitalPDFg.pc3")
			    (strcat (system:dir (getvar "roamablerootprefix")) "Plot\\VitalPDFg.pc3"))
	      )
	  (progn
	    (@::load-module 'pkgman)	      
	    (@::down-pkg-file (@:uri) "base/VitalPDFg.pc3" @:*edition*)
	    (@::down-pkg-file (@:uri) "base/VitalPDFg.pmp" @:*edition*)
	    (@::alert "下载PDF打印配置文件，请稍候...")
	    (vl-file-copy (strcat (@:package-path "base") "VitalPDFg.pmp")
			  (strcat(system:dir  (getvar "roamablerootprefix")) "Plot\\PMP\\VitalPDFg.pmp"))
	    (vl-file-copy (strcat (@:package-path "base") "VitalPDFg.pc3")
			  (system:dir (strcat (getvar "roamablerootprefix")) "Plot\\VitalPDFg.pc3"))
	    
	    (sleep 3)))))
   ((null (and
	       (findfile (strcat (getvar "roamablerootprefix") "Plotters\\VitalPDF.pc3"))
	       (findfile (strcat (getvar "roamablerootprefix") "Plotters\\PMP Files\\VitalPDF.pmp"))))
	(if (and (findfile (strcat (@:package-path "base")"VitalPDF.pc3"))
		 (findfile (strcat (@:package-path "base")"VitalPDF.pmp")))
	    (progn
	      (vl-file-copy (strcat (@:package-path "base") "VitalPDF.pmp")
			    (strcat (getvar "roamablerootprefix") "Plotters\\PMP Files\\VitalPDF.pmp"))
	      (vl-file-copy (strcat (@:package-path "base") "VitalPDF.pc3")
			    (strcat (getvar "roamablerootprefix") "Plotters\\VitalPDF.pc3"))
	      )
	  (progn
	    (@::load-module 'pkgman)
	    (@::down-pkg-file (@:uri) "base/VitalPDF.pc3" @:*edition*)
	    (@::down-pkg-file (@:uri) "base/VitalPDF.pmp" @:*edition*)
	    (@::alert "下载PDF打印配置文件，请稍候...")
	    (vl-file-copy (strcat (@:package-path "base") "VitalPDF.pmp")
			  (strcat (getvar "roamablerootprefix") "Plotters\\PMP Files\\VitalPDF.pmp"))
	    (vl-file-copy (strcat (@:package-path "base") "VitalPDF.pc3")
			  (strcat (getvar "roamablerootprefix") "Plotters\\VitalPDF.pc3"))
	    
	    (sleep 3)))))
  
  (cond
   (is-zwcad (setq path-ctb (strcat (getvar "roamablerootprefix") "Printstyle\\")))
   (is-gcad (setq path-ctb (strcat (getvar "roamablerootprefix") "PrintStyles\\")))
   (t (setq path-ctb (strcat (getvar "roamablerootprefix") "Plotters\\Plot Styles\\"))))
  
  (if (null (findfile (strcat path-ctb (@:get-config 'base:ctb))))
      (progn
	(princ (strcat "没有发现打印样式表文件: " (@:get-config 'base:ctb) "\n 将使用 monochrome.ctb."))
	(@:set-config 'base:ctb "monochrome.ctb")
	))
  
  
  (push-var nil)
  (setvar "filedia" 0)
  ;;(command "ucs" "w")
  (setvar "osmode" 0)

  (setq minpoint (list (min (nth 0 pt1) (nth 0 pt2))
		       (- (min (nth 1 pt1) (nth 1 pt2)) 0.01)
		       0))
  (setq maxpoint (list (+ (max (nth 0 pt1) (nth 0 pt2)) 0.01)
		       (max (nth 1 pt1) (nth 1 pt2))
		       0))
  ;;(setq minpoint p1)(setq maxpoint p2)
  ;;布局空间采用不同的方法
  (if (= (getvar "ctab") "Model")
      (command "-plot" "y" "" (@:get-config 'base:plotter-pdf) tufu "M"
	       zongheng "n" "w" minpoint maxpoint "f" "c" "y" (@:get-config 'base:ctb) "y" "a"
	       file-name "n" "y" )
      (command "-plot" "y" "" (@:get-config 'base:plotter-pdf) tufu "M"
	       zongheng "n" "w" minpoint maxpoint "f" "c" "y" (@:get-config 'base:ctb) "y" "n" "n" "n"
	       file-name "n" "y" )

      )
  (pop-var))

(defun plot:to-dev ( tufu zongheng p1 p2 
		    / minpoint maxpoint oldosmode )
  "打印到设备。参数： 图幅 纵横 第一点 第二点 输出文件名。"
  (push-var nil)
  (setvar "filedia" 0)
  ;;(command "ucs" "w")
  (setvar "osmode" 0)
  (setq minpoint (list (min (nth 0 p1) (nth 0 p2))
		       (1- (min (nth 1 p1) (nth 1 p2)))
		       0))
  
  (setq maxpoint (list (1+ (max (nth 0 p1) (nth 0 p2)))
		       (max (nth 1 p1) (nth 1 p2))
		       0))
  ;;(setq minpoint p1)(setq maxpoint p2)
  (command "-plot" "y" "" (@:get-config 'base:plotter) tufu "M"
	   zongheng "n" "w" minpoint maxpoint "f" "c" "y" (@:get-config 'base:ctb) "y" "a"
	   "n" "n" "y" )
  (pop-var)
  )
(defun plot:Plot->File (ConfigName MediaName Window FileName  /
				   AcadObj ActiveDocObj  ActiveLayoutObj PlotObj ret plot-res)

  ;; ConfigName -- 配置文件名
  ;; MediaName -- 图纸尺寸
  ;; Window -- 表（窗口左下点 右上点)
  ;; FileName -- 输出文件名
  (setq
   AcadObj         (vlax-get-acad-object)
   ActiveDocObj    (vla-get-ActiveDocument AcadObj)
   ActiveLayoutObj (vla-get-ActiveLayout ActiveDocObj))
  (vla-RefreshPlotDeviceInfo ActiveLayoutObj)
  (vla-Put-ConfigName ActiveLayoutObj ConfigName)
  (setq PlotObj (vla-get-Plot ActiveDocObj))
  (vla-Put-CanonicalMediaName ActiveLayoutObj MediaName)
  (vla-Put-StandardScale ActiveLayoutObj acScaleToFit)
  (vla-Put-PlotRotation ActiveLayoutObj ac0degrees)
  (vla-put-PlotOrigin ActiveLayoutObj
		      (vlax-make-variant
		       (vlax-make-safearray vlax-vbDouble '(0 . 1))))
  (vla-Put-CenterPlot ActiveLayoutObj :vlax-false)
  (vla-SetWindowToPlot
   ActiveLayoutObj
   (vlax-make-variant
    (vlax-safearray-fill
     (vlax-make-safearray vlax-vbDouble '(0 . 1))
     (car Window)))
   (vlax-make-variant (vlax-safearray-fill (vlax-make-safearray vlax-vbDouble '(0 . 1)) (cadr Window))))
  (setq ret nil)
  (vla-Put-PlotType ActiveLayoutObj acWindow)
  (setq plot-res (vl-catch-all-apply
                  'vla-PlotToFile (list PlotObj FileName)))
  (if (and (not (vl-catch-all-error-p plot-res))
           (or plot-res (findfile FileName)))
      (setq ret FileName))
  (foreach o (list PlotObj ActiveLayoutObj ActiveDocObj AcadObj)
	   (vlax-release-object o)  )
  ret)

;; ---------- 参数化 PDF 打印入口 ----------

(defun plot:ai-pdf-safe-get (fn obj / r)
  "安全读取 VLA 属性；属性函数不存在或读取失败返回 nil。"
  "值或 nil"
  "示例: (plot:ai-pdf-safe-get 'vla-get-ConfigName layout)"
  (if fn
      (progn
        (setq r (vl-catch-all-apply fn (list obj)))
        (if (vl-catch-all-error-p r) nil r))
      nil))

(defun plot:ai-pdf-safe-put (fn obj val)
  "安全写入 VLA 属性；属性函数不存在或写入失败返回 nil。"
  "值或 nil"
  "示例: (plot:ai-pdf-safe-put 'vla-put-ConfigName layout \"DWG To PDF.pc3\")"
  (if fn
      (vl-catch-all-apply fn (list obj val))
      nil))

(defun plot:ai-pdf-layout-state (layout)
  "保存当前布局的打印相关属性。"
  "alist 或 nil"
  "示例: (plot:ai-pdf-layout-state layout)"
  (if layout
      (list (cons 'config (plot:ai-pdf-safe-get 'vla-get-ConfigName layout))
            (cons 'media (plot:ai-pdf-safe-get 'vla-get-CanonicalMediaName layout))
            (cons 'rot (plot:ai-pdf-safe-get 'vla-get-PlotRotation layout))
            (cons 'scale (plot:ai-pdf-safe-get 'vla-get-StandardScale layout))
            (cons 'style (plot:ai-pdf-safe-get 'vla-get-PlotStyleSheet layout)))
      nil))

(defun plot:ai-pdf-layout-restore (layout state / v)
  "恢复布局打印属性（只恢复成功读取到的项）。"
  "nil"
  "示例: (plot:ai-pdf-layout-restore layout state)"
  (if (and layout state)
      (progn
        (setq v (cdr (assoc 'config state)))
        (if v (plot:ai-pdf-safe-put 'vla-put-ConfigName layout v))
        (setq v (cdr (assoc 'media state)))
        (if v (plot:ai-pdf-safe-put 'vla-put-CanonicalMediaName layout v))
        (setq v (cdr (assoc 'rot state)))
        (if v (plot:ai-pdf-safe-put 'vla-put-PlotRotation layout v))
        (setq v (cdr (assoc 'scale state)))
        (if v (plot:ai-pdf-safe-put 'vla-put-StandardScale layout v))
        (setq v (cdr (assoc 'style state)))
        (if v (plot:ai-pdf-safe-put 'vla-put-PlotStyleSheet layout v))))
  nil)

(defun plot:ai-pdf-scale-str (scale / n)
  "把数值比例转为 -plot 的 1:n 字符串；nil=布满。"
  "string"
  "示例: (plot:ai-pdf-scale-str 2) => \"1:2\""
  (cond
   ((null scale) "f")
   ((not (numberp scale)) (strcat scale))
   ((<= scale 0) "f")
   ((= scale 1) "1:1")
   (t
    (setq n (if (= scale (fix scale))
                (itoa (fix scale))
                (rtos scale 2 4)))
    (strcat "1:" n))))

(defun plot:ai-pdf-ctb-exists-p (ctb / path)
  "检查打印样式表文件是否存在（按平台常用目录）。"
  "T 或 nil"
  "示例: (plot:ai-pdf-ctb-exists-p \"monochrome.ctb\")"
  (if (or (null ctb) (= "" ctb))
      nil
      (progn
        (setq path
              (cond
               (is-zwcad (strcat (getvar "roamablerootprefix") "Printstyle\\"))
               (is-gcad (strcat (getvar "roamablerootprefix") "PrintStyles\\"))
               (t (strcat (getvar "roamablerootprefix")
                          "Plotters\\Plot Styles\\"))))
        (if (findfile (strcat path ctb))
            t
            (if (findfile ctb) t nil)))))

(defun plot:ai-pdf-orient (orient rotation / o)
  "归一化图幅方向；rotation 90/270 时交换纵横。"
  "string"
  "示例: (plot:ai-pdf-orient \"L\" 90) => \"P\""
  (setq o (if (and orient (= "P" (strcase orient))) "P" "L"))
  (if (or (equal rotation 90) (equal rotation 270))
      (if (= o "L") "P" "L")
      o))

(defun plot:ai-pdf-command (pt1 pt2 file paper orient scale ctb device center
                            / minpoint maxpoint scale-str offset-str)
  "用 -plot 命令执行参数化 PDF 打印；成功返回 file，失败 nil。"
  "string 或 nil"
  "示例: (plot:ai-pdf-command '(0 0) '(420 297) \"d:/a.pdf\" \"A3\" \"L\" nil nil nil nil)"
  (if (or (null paper) (= "" paper))
      (progn (princ "\nplot:ai-pdf: 缺少图幅（paper）") nil)
      (if (not (plot:ai-pdf-ctb-exists-p ctb))
          (progn
            (princ (strcat "\nplot:ai-pdf: 打印样式表不存在: "
                           (if ctb ctb "")))
            nil)
          (progn
            (if (findfile file) (vl-file-delete file))
            (setq minpoint (list (min (nth 0 pt1) (nth 0 pt2))
                                 (- (min (nth 1 pt1) (nth 1 pt2)) 0.01)
                                 0))
            (setq maxpoint (list (+ (max (nth 0 pt1) (nth 0 pt2)) 0.01)
                                 (max (nth 1 pt1) (nth 1 pt2))
                                 0))
            (setq scale-str (plot:ai-pdf-scale-str scale))
            (setq offset-str (if center "c" "0,0"))
            (if (= (getvar "ctab") "Model")
                (command "-plot" "y" "" device paper "M" orient "n" "w"
                         minpoint maxpoint scale-str offset-str
                         "y" ctb "y" "a" file "n" "y")
                (command "-plot" "y" "" device paper "M" orient "n" "w"
                         minpoint maxpoint scale-str offset-str
                         "y" ctb "y" "n" "n" "n" file "n" "y"))
            (if (and (findfile file) (> (vl-file-size file) 0))
                file
                nil)))))

(defun plot:ai-pdf (pt1 pt2 file opts
                    / paper orient scale ctb rotation device center media
                    old-clayer old-osmode old-cmdecho old-filedia
                    acad doc layout state res dir)
  "AI 入口：参数化打印当前布局窗口到 PDF，无交互、不弹 @::alert。
  pt1/pt2: 窗口两个角点；file: 输出 PDF 路径（必填）；
  opts: alist，支持 paper（图幅，如 \"A3\"）、media（canonical 名）、
  orient（\"L\"/\"P\"）、scale（nil=布满，数字=1:n 的 n）、
  ctb（打印样式表）、rotation（0/90/180/270）、device（打印设备）、
  center（非 nil=居中）。
  返回文件存在且 >0 字节时的全路径；失败 nil 并删除 0 字节残留。"
  "string 或 nil"
  "示例: (plot:ai-pdf '(0 0) '(420 297) \"d:/a.pdf\"
          '((paper . \"A3\") (orient . \"L\") (scale . 1)))"
  (if (or (null pt1) (null pt2) (null file) (= "" file))
      (progn (princ "\nplot:ai-pdf: 缺少窗口点或输出文件") nil)
      (progn
        (setq paper (cdr (assoc 'paper opts))
              media (cdr (assoc 'media opts))
              orient (cdr (assoc 'orient opts))
              scale (cdr (assoc 'scale opts))
              ctb (cdr (assoc 'ctb opts))
              rotation (cdr (assoc 'rotation opts))
              device (cdr (assoc 'device opts))
              center (cdr (assoc 'center opts)))
        (if (null paper) (setq paper media))
        (if (null orient) (setq orient "L"))
        (if (null ctb) (setq ctb (@:get-config 'base:ctb)))
        (if (null device) (setq device (@:get-config 'base:plotter-pdf)))
        (if (null rotation) (setq rotation 0))
        (setq orient (plot:ai-pdf-orient orient rotation))
        (setq dir (vl-filename-directory file))
        (if (and dir (/= "" dir) (not (vl-file-directory-p dir)))
            (progn
              (princ (strcat "\nplot:ai-pdf: 输出目录不存在: " dir))
              nil)
            (progn
              (setq old-clayer (getvar "clayer")
                    old-osmode (getvar "osmode")
                    old-cmdecho (getvar "cmdecho")
                    old-filedia (getvar "filedia"))
              (setq acad (vl-catch-all-apply 'vlax-get-acad-object nil))
              (if (or (null acad) (vl-catch-all-error-p acad))
                  (setq layout nil)
                  (progn
                    (setq doc (vl-catch-all-apply
                               'vla-get-activedocument (list acad)))
                    (if (or (null doc) (vl-catch-all-error-p doc))
                        (setq layout nil)
                        (setq layout (vl-catch-all-apply
                                      'vla-get-activelayout (list doc))))))
              (setq state (plot:ai-pdf-layout-state layout))
              (setvar "filedia" 0)
              (setvar "cmdecho" 0)
              (setvar "osmode" 0)
              (setq res (vl-catch-all-apply
                         '(lambda ()
                            (plot:ai-pdf-command pt1 pt2 file paper orient
                                                 scale ctb device center))
                         nil))
              (plot:ai-pdf-layout-restore layout state)
              (setvar "clayer" old-clayer)
              (setvar "osmode" old-osmode)
              (setvar "cmdecho" old-cmdecho)
              (setvar "filedia" old-filedia)
              (if (and (not (vl-catch-all-error-p res))
                       res
                       (findfile file)
                       (> (vl-file-size file) 0))
                  file
                  (progn
                    (if (vl-catch-all-error-p res)
                        (princ (strcat "\nplot:ai-pdf: "
                                       (vl-catch-all-error-message res))))
                    (if (findfile file) (vl-file-delete file))
                    (princ "\nplot:ai-pdf: 未生成有效 PDF")
                    nil)))))))

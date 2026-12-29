;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This file was created by @lisp DEV-tools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; define a first config item  'quadrilateral:first for package quadrilateral 's configitem first 
;; (@:define-config 'quadrilateral:first "I'm th default value for quadrilateral:first" "This Item 's Explain.")
;; (@:get-config 'quadrilateral:first) 
;; (@:set-config 'quadrilateral:first  "New Value")
;; Add menu in @lisp panel
(@:define-config 'quadrilateral:scale 1  "绘图比例")
(@:define-config 'quadrilateral:dim-offset 750.0 "标注偏移系数（标注线距边距离 = 绘图比例 × 该系数）")
(@:define-config 'quadrilateral:dimstyle "" "标注样式名，留空沿用当前 DIMSTYLE")
(@:define-config 'quadrilateral:evalcode "" "执行码")
(@:add-menu "四边形标注" "$四边形标注" "(quadrilateral:dim)" )
(@:add-menu "四边形标注" "$四边形标注预览" "(quadrilateral:preview)" )

(defun quadrilateral:dim (/ eval-code)
  (@:help (strcat "标注由4条直线段组成的四边形的边长和对角长。\n"
		  "如需完整版请与作者联系。演示版最多只能标注6个四边形。\n"
		  "演示版执行码为 DEMO 。"
  	  	  ))
  (if (or (= "" (@:get-config 'quadrilateral:evalcode))
	  (= "DEMO" (@:get-config 'quadrilateral:evalcode)))
      (if (= (setq eval-code (getstring "请输入执行码, 演示请输入<DEMO>:"))
	     (@:get-eval-code  "quadrilateral"))
	  (@:set-config 'quadrilateral:evalcode eval-code)
	  (if (= "DEMO" eval-code)
	      (@:set-config 'quadrilateral:evalcode "DEMO")
	      (progn
		(princ "执行码错误! ")
		(@:set-config 'quadrilateral:evalcode ""))
	      ))
      )
  (if (/= "" (@:get-config 'quadrilateral:evalcode))
      (progn
        ;; backend.lsp 已随包安装，本地可用时直接执行，避免不必要的联网。
        (if (null quadrilateral:dim-backend)
            (progn
              (if @:run-from-web
                  (@:run-from-web "quadrilateral" quadrilateral:dim-backend))))
        (if quadrilateral:dim-backend
            (quadrilateral:dim-backend)
            (princ "\nquadrilateral: 后端 backend.lsp 未加载（请重新安装本包或检查网络），无法执行标注。"))))
  (princ)
  )

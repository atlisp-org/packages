;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This file was created by @lisp DEV-tools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; define a first config item  'alt-run:first for package alt-run 's configitem first 
;; (@:get-config 'alt-run:first) 
;; (@:set-config 'alt-run:first  "New Value")
;; Add menu in @lisp panel

(@:add-menu "外部程序" "ALTRun" "(alt-run:open)" )
(defpackage :alt-run 
  (:use :cl)
  (:export :open)
  )
(defun alt-run:running-p ( / processes running )
  "判断 ALTRun 进程是否正在运行，返回 T 或 nil。"
  (setq processes (vl-catch-all-apply 'sys:list-process-name nil))
  (if (and processes (not (vl-catch-all-error-p processes)))
      (foreach name processes
	(if (and (= (type name) 'STR)
		 (= (strcase name) "ALTRUN.EXE"))
	    (setq running t))))
  running
  )
(defun alt-run:open ( / app )
  "启动 ALTRun；若进程已在运行则提示并避免重复启动。"
  ;; 可执行文件路径
  (setq app "bin\\ALTRun\\ALTRun.exe")
  (if (alt-run:running-p)
      ;; 已运行则不重复启动
      (@:prompt "ALTRun 已在运行中。")
      (progn
	(if (null (findfile app))
	    ;; 下载压缩包
	    (@:down-and-unzip "archives/ALTRun.zip" "bin"))
	;;运行外部可执行程序
	(if (findfile app)
	    (progn
	      (setvar "cmdecho" 0)
	      (command "start-bg" (strcat  @:*prefix* app ))
	      (setvar "cmdecho" 1)))))
  (princ)
  )

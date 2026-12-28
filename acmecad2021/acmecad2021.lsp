;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This file was created by @lisp DEV-tools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; define a first config item  'kml2dxf:first for package kml2dxf 's configitem first 
(@:add-menu "外部程序" "acmecad2021" "(acmecad2021:open)" )

(defun acmecad2021:open (/ vm processes running)
  "启动 AcmeCAD2021；若进程已在运行则提示并避免重复启动。"
  (setq vm "bin\\AcmeCAD2021.exe")
  (setq processes (vl-catch-all-apply 'sys:list-process-name nil))
  (if (not (vl-catch-all-error-p processes))
      (foreach name processes
        (if (= (strcase name) "ACMECAD2021.EXE")
            (setq running t))))
  (if running
      (@:prompt "AcmeCAD2021 已在运行中。")
      (progn
        (if (null (findfile vm))
            (@:down-and-unzip "archives/AcmeCAD2021.zip" "bin"))
        (if (findfile vm)
            (command "start-bg" (strcat  @:*prefix* vm )))))
  (princ)
  )

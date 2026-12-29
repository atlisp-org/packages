;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 这是使用开发工具 dev-tools 自动创建的程序源文件
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "结构" "型钢截面特性" "(xgjmtxcx:open)" )

(defun xgjmtxcx:exe-path ()
  "返回型钢截面特性外部程序的完整路径（不判断文件是否存在）。
示例: (xgjmtxcx:exe-path)"
  (if @:*prefix*
      (strcat @:*prefix* "bin\\xgjmtxcxgj_v1.0.exe")
      "bin\\xgjmtxcxgj_v1.0.exe"))

(defun xgjmtxcx:open ( / app old-echo res )
  "启动型钢截面特性查询外部程序；缺失时先下载。
成功启动返回 T，找不到程序或启动失败返回 nil。
示例: (xgjmtxcx:open)"
  ;; 可执行文件路径：下载与查找统一使用 @:*prefix* 下的同一路径
  (setq app (xgjmtxcx:exe-path)
        old-echo (getvar "cmdecho"))
  (if (null (findfile app))
      ;; 下载可执行文件
      (@:down-file "bin/xgjmtxcxgj_v1.0.exe"))
  ;; 运行外部可执行程序
  (if (setq app (findfile app))
      (progn
        (setvar "cmdecho" 0)
        (setq res (vl-catch-all-apply 'command (list "start-bg" app)))
        (setvar "cmdecho" old-echo)
        (if (vl-catch-all-error-p res)
            (progn
              (princ (strcat "\n启动型钢截面特性程序失败: "
                             (vl-catch-all-error-message res)))
              nil)
            T))
      (progn
        (princ "\n未找到型钢截面特性程序，且下载失败，请检查网络后重试。")
        nil)))

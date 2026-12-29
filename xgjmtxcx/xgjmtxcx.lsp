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

(defun xgjmtxcx:running-p ( / processes running name )
  "判断型钢截面特性外部程序进程是否正在运行，返回 T 或 nil。
宿主不支持 sys:list-process-name 时降级返回 nil。
示例: (xgjmtxcx:running-p)"
  (setq processes (vl-catch-all-apply 'sys:list-process-name nil))
  (if (and processes (not (vl-catch-all-error-p processes)))
      (foreach name processes
        (if (and (= (type name) 'STR)
                 (= (strcase name) "XGJMTXCXGJ_V1.0.EXE"))
            (setq running t))))
  running)

(defun xgjmtxcx:ai-status ( / app found)
  "AI 调用入口：查询型钢截面特性外部程序状态，返回字符串键 alist。
键：\"exists\"（文件是否存在）、\"path\"（程序路径）、\"running\"（是否运行）。
示例: (xgjmtxcx:ai-status)"
  (setq app (xgjmtxcx:exe-path)
        found (findfile app))
  (list (cons "exists" (if found T nil))
        (cons "path" (if found found app))
        (cons "running" (xgjmtxcx:running-p))))

(defun xgjmtxcx:ai-launch ( / res)
  "AI 调用入口：无交互启动型钢截面特性外部程序，不弹模态框。
已运行或启动成功返回 T；失败时用 princ 输出原因并返回 nil。
示例: (xgjmtxcx:ai-launch)"
  (cond
    ((xgjmtxcx:running-p)
     (princ "\n型钢截面特性程序已在运行。")
     T)
    (t
     (setq res (xgjmtxcx:open))
     (if res
         T
         (progn
           (princ "\n型钢截面特性程序启动失败。")
           nil)))))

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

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

(defun xgjmtxcx:running-p ()
  "判断型钢截面特性外部程序进程是否正在运行，返回 T 或 nil。
宿主不支持 sys:list-process-name 时降级返回 nil。
示例: (xgjmtxcx:running-p)"
  (ext:process-running-p (xgjmtxcx:exe-path)))

(defun xgjmtxcx:ai-status ( / app found)
  "AI 调用入口：查询型钢截面特性外部程序状态。"
  "字符串键 alist，键：\"exists\"（文件是否存在）、\"path\"（程序路径）、\"running\"（是否运行）。"
  "(xgjmtxcx:ai-status)"
  (setq app (xgjmtxcx:exe-path)
        found (findfile app))
  (list (cons "exists" (if found T nil))
        (cons "path" (if found found app))
        (cons "running" (xgjmtxcx:running-p))))

(defun xgjmtxcx:ai-launch ()
  "AI 调用入口：无交互启动型钢截面特性外部程序，不弹模态框。"
  "已运行或启动成功返回 T；失败时用 princ 输出原因并返回 nil。"
  "(xgjmtxcx:ai-launch)"
  (if (ext:launch (xgjmtxcx:exe-path)
                  "bin/xgjmtxcxgj_v1.0.exe"
                  "型钢截面特性程序")
      T
      (progn
        (princ "\n型钢截面特性程序启动失败。")
        nil)))

(defun xgjmtxcx:open ()
  "启动型钢截面特性查询外部程序；缺失时先下载。
已运行或启动成功返回 T，找不到程序或启动失败返回 nil。
示例: (xgjmtxcx:open)"
  ;; 可执行文件路径：下载与查找统一使用 @:*prefix* 下的同一路径
  (ext:launch (xgjmtxcx:exe-path)
              "bin/xgjmtxcxgj_v1.0.exe"
              "型钢截面特性程序"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 公共外部程序启动器：检查 -> 下载 -> 进程检测 -> 启动 -> 状态恢复
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun ext:basename (path / base extension)
  "返回路径中的文件名（含扩展名）；路径为空或非法时返回 nil。
示例: (ext:basename \"C:/a/b/tool.exe\") => \"tool.exe\""
  (if (and (= (type path) 'STR) (/= path ""))
      (progn
        (setq base (vl-filename-base path)
              extension (vl-filename-extension path))
        (if extension
            (strcat base extension)
            base))))

(defun ext:process-running-p (exe-name / target processes running name)
  "判断 exe-name 对应进程是否正在运行，返回 T 或 nil。
exe-name 可传完整路径或文件名；匹配忽略大小写。
宿主不支持 sys:list-process-name 时降级返回 nil。
示例: (ext:process-running-p \"C:/a/tool.exe\")"
  (setq target (ext:basename exe-name))
  (if (and target (/= target ""))
      (progn
        (setq processes (vl-catch-all-apply 'sys:list-process-name nil))
        (if (and processes (not (vl-catch-all-error-p processes)))
            (foreach name processes
              (if (and (= (type name) 'STR)
                       (= (strcase (ext:basename name)) (strcase target)))
                  (setq running t))))))
  running)

(defun ext:launch (exe-path download-path label / app old-echo res)
  "公共外部启动器：检查文件、按需下载、检测已有进程并启动 exe-path。
exe-path 为可执行文件完整路径或 CAD findfile 可解析的路径；
download-path 为缺失时传给 @:down-file 的远端相对路径，nil 表示不下载；
label 为提示文案中的程序名称（nil 时使用“外部程序”）。
已在运行或启动成功返回 T；文件缺失或启动失败时用 princ 输出原因并返回 nil。
启动前后自动恢复 cmdecho，不弹模态框。
示例: (ext:launch \"C:/atlisp/bin/tool.exe\" \"bin/tool.exe\" \"工具程序\")"
  (setq label (if (and (= (type label) 'STR) (/= label ""))
                  label
                  "外部程序"))
  (cond
    ((or (/= (type exe-path) 'STR) (= exe-path ""))
     (princ (strcat "\n未找到" label "，程序路径无效。"))
     nil)
    ((ext:process-running-p exe-path)
     (princ (strcat "\n" label "已在运行。"))
     T)
    (t
     (if (and download-path (null (findfile exe-path)))
         (vl-catch-all-apply '@:down-file (list download-path)))
     (if (setq app (findfile exe-path))
         (progn
           (setq old-echo (getvar "cmdecho"))
           (setvar "cmdecho" 0)
           (setq res (vl-catch-all-apply 'command (list "start-bg" app)))
           (setvar "cmdecho" old-echo)
           (if (vl-catch-all-error-p res)
               (progn
                 (princ (strcat "\n启动" label "失败: "
                                (vl-catch-all-error-message res)))
                 nil)
               T))
         (progn
           (if download-path
               (princ (strcat "\n未找到" label "，且下载失败，请检查网络后重试。"))
               (princ (strcat "\n未找到" label "，请确认程序路径后重试。")))
           nil)))))

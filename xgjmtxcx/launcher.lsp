;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 公共外部程序启动器：检查 -> 下载 -> 进程检测 -> 启动（start-bg/startapp 兜底） -> 状态恢复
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

(defun ext:process-entry-match-p (name target / base)
  "判断进程名 name 是否与目标可执行文件名 target 匹配（忽略大小写与路径）。
参数不是非空字符串时返回 nil。
示例: (ext:process-entry-match-p \"C:/a/TOOL.EXE\" \"tool.exe\") => T"
  (if (and (= (type name) 'STR) (= (type target) 'STR)
           (/= name "") (/= target ""))
      (progn
        (setq base (ext:basename name))
        (if (and base (= (strcase base) (strcase target)))
            T))))

(defun ext:process-running-p (exe-name / target processes running name)
  "判断 exe-name 对应进程是否正在运行，返回 T 或 nil。
exe-name 可传完整路径或文件名；按可执行文件名忽略大小写匹配。
宿主不支持 sys:list-process-name 或接口异常时降级返回 nil。
示例: (ext:process-running-p \"C:/a/tool.exe\")"
  (setq target (ext:basename exe-name))
  (if (and target (/= target ""))
      (progn
        (setq processes (vl-catch-all-apply 'sys:list-process-name nil))
        (if (and processes (listp processes)
                 (not (vl-catch-all-error-p processes)))
            (foreach name processes
              (if (and (not running)
                       (ext:process-entry-match-p name target))
                  (setq running t))))))
  running)

(defun ext:log (level message)
  "向 @:log 写入日志；@:log 不可用或调用异常时静默忽略，始终返回 nil。
level 为日志级别字符串（如 \"INFO\" / \"WARN\"），message 为日志内容。
示例: (ext:log \"WARN\" \"下载失败\")"
  (if (and (= (type level) 'STR) (= (type message) 'STR))
      (vl-catch-all-apply '@:log (list level message)))
  nil)

(defun ext:file-valid-p (path / size)
  "判断 path 指向的文件是否存在且大小大于 0 字节，返回 T 或 nil。
路径非法或读取文件大小时发生异常均返回 nil。
示例: (ext:file-valid-p \"C:/atlisp/bin/tool.exe\")"
  (if (and (= (type path) 'STR) (/= path ""))
      (progn
        (setq size (vl-catch-all-apply 'vl-file-size (list path)))
        (if (and (numberp size) (> size 0))
            T))))

(defun ext:start-exe (exe-path / cmd res)
  "尝试启动 exe-path：优先 start-bg 命令，不可用或报错时回退 startapp。
成功返回 T，全部启动方式均失败返回 nil。
示例: (ext:start-exe \"C:/atlisp/bin/tool.exe\")"
  (setq cmd (vl-catch-all-apply 'getcname (list "start-bg")))
  (if (and (not (vl-catch-all-error-p cmd)) cmd)
      (progn
        (setq res (vl-catch-all-apply 'command (list "start-bg" exe-path)))
        (if (vl-catch-all-error-p res)
            (setq res nil)
            (setq res T))))
  (if (null res)
      (progn
        (setq res (vl-catch-all-apply 'startapp (list exe-path)))
        (setq res (if (vl-catch-all-error-p res) nil T))))
  res)

(defun ext:launch (exe-path download-path label / app old-echo res dl-res downloaded)
  "公共外部启动器：检查文件、按需下载、校验文件、检测已有进程并启动 exe-path。
exe-path 为可执行文件完整路径或 CAD findfile 可解析的路径；
download-path 为缺失时传给 @:down-file 的远端相对路径，nil 表示不下载；
label 为提示文案中的程序名称（nil 时使用“外部程序”）。
下载后校验文件存在且大小大于 0 字节，下载结果与失败原因通过 ext:log 记入 @:log。
已在运行或启动成功返回 T；文件缺失、文件为空或启动失败时用 princ 输出原因并返回 nil。
启动优先 start-bg，不可用或报错时回退 startapp，均失败则提示手工运行路径。
启动前后自动恢复 cmdecho，不弹模态框。
示例: (ext:launch \"C:/atlisp/bin/tool.exe\" \"bin/tool.exe\" \"工具程序\")"
  (setq label (if (and (= (type label) 'STR) (/= label ""))
                  label
                  "外部程序"))
  (cond
    ((or (/= (type exe-path) 'STR) (= exe-path ""))
     (ext:log "WARN" (strcat label "启动失败: 程序路径无效。"))
     (princ (strcat "\n未找到" label "，程序路径无效。"))
     nil)
    ((ext:process-running-p exe-path)
     (ext:log "INFO" (strcat label "已在运行，跳过启动。"))
     (princ (strcat "\n" label "已在运行。"))
     T)
    (t
     (setq downloaded nil)
     (if (and download-path (null (findfile exe-path)))
         (progn
           (ext:log "INFO" (strcat "未找到" label "，开始下载: " download-path))
           (setq downloaded T
                 dl-res (vl-catch-all-apply '@:down-file (list download-path)))
           (if (vl-catch-all-error-p dl-res)
               (ext:log "WARN" (strcat label "下载异常: "
                                       (vl-catch-all-error-message dl-res))))))
     (setq app (findfile exe-path))
     (cond
       ((null app)
        (ext:log "WARN" (strcat label "下载失败或文件缺失: " exe-path))
        (if download-path
            (princ (strcat "\n未找到" label "，且下载失败，请检查网络后重试。"))
            (princ (strcat "\n未找到" label "，请确认程序路径后重试。")))
        nil)
       ((null (ext:file-valid-p app))
        (if downloaded
            (progn
              (vl-catch-all-apply 'vl-file-delete (list app))
              (ext:log "WARN" (strcat label "下载文件无效（大小为 0 字节），已删除: " app))
              (princ (strcat "\n未找到" label "，且下载失败，请检查网络后重试。")))
            (progn
              (ext:log "WARN" (strcat label "文件无效（大小为 0 字节）: " app))
              (princ (strcat "\n" label "文件无效（大小为 0 字节），请重新下载: " app))))
        nil)
       (t
        (setq old-echo (getvar "cmdecho"))
        (setvar "cmdecho" 0)
        (setq res (ext:start-exe app))
        (setvar "cmdecho" old-echo)
        (if res
            (progn
              (ext:log "INFO" (strcat "启动" label "成功: " app))
              T)
            (progn
              (ext:log "WARN" (strcat "启动" label "失败: " app))
              (princ (strcat "\n启动" label "失败，请手工运行: " app))
              nil)))))))

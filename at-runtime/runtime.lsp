;;; ============================================================
;;; at-runtime/runtime.lsp — 通用 .NET 视口叠加层/定时器
;;; 借鉴 AutoCAD-CS 的 DrawableOverrule + TransientManager + Timer。
;;; 首版仅 AutoCAD 2021-2024 / net48；其它平台由调用方回退。
;;; ============================================================
(vl-load-com)

(setq @runtime:*overlay-tried* nil)
(setq @runtime:*tick-callback* nil)
(setq @runtime:*bg-callbacks* nil)

(defun c:atruntimetick ()
  "at-runtime 定时器内部命令：转调 LISP 回调。"
  (if @runtime:*tick-callback*
      (apply @runtime:*tick-callback* nil))
  (princ))

(defun c:atruntimebgdone (/ id pair cb)
  "at-runtime 后台任务完成命令：按 job id 转调对应回调。"
  (setq id (at-runtime-bg-last-id))
  (setq id (if (listp id) (car id) id))
  (setq pair (assoc id @runtime:*bg-callbacks*))
  (if pair
      (progn
        (setq cb (cdr pair)
              @runtime:*bg-callbacks*
              (vl-remove pair @runtime:*bg-callbacks*))
        (apply cb (list (@runtime:bg-result)))))
  (princ))

(defun @runtime:acad-family (/ major)
  "按 ACADVER 返回 net 目录：2021-2024 / 2025-2026 / 2027。"
  "字符串或 nil"
  "(@runtime:acad-family)"
  (setq major (atoi (getvar "ACADVER")))
  (cond ((= major 24) "2021-2024")
        ((= major 25) "2025-2026")
        ((= major 26) "2027")
        (t nil)))

(defun @runtime:overlay-dll (/ base fam)
  "返回 at-runtime .NET DLL 路径；未安装返回 nil。"
  "路径或 nil"
  "(@runtime:overlay-dll)"
  (if (null @::package-path)
      nil
    (progn
      (setq base (vl-catch-all-apply
                  (function (lambda ()
                              (@::package-path "at-runtime"))) nil))
      (if (vl-catch-all-error-p base)
          nil
        (progn
          (setq fam (@runtime:acad-family))
          (if fam
              (setq base (findfile
                          (strcat base "net/" fam
                                  "/at-runtime-AutoCAD.dll"))))
          (if (and (null base) fam)
              (setq base
                    (findfile
                     (strcat
                      "W:/atlisp/packages/at-runtime/net/" fam
                      "/at-runtime-AutoCAD.dll"))))
          (if (null base)
              (setq base
                    (findfile
                     "W:/atlisp/packages/at-runtime/net/2021-2024/at-runtime-AutoCAD.dll")))
          base)))))

(defun @runtime:overlay-available-p (/ dll r)
  "检测并加载 .NET 叠加层；失败返回 nil。"
  "T 或 nil"
  "(@runtime:overlay-available-p)"
  (if (member (type at-runtime-overlay-start) '(SUBR USUBR EXRXSUBR))
      T
    (if @runtime:*overlay-tried*
        nil
      (progn
        (setq @runtime:*overlay-tried* T
              dll (@runtime:overlay-dll))
        (if (null dll)
            nil
          (progn
            (setq r (vl-catch-all-apply
                     (function (lambda () (command-s "_.NETLOAD" dll))) nil))
            (and (not (vl-catch-all-error-p r))
                 (member (type at-runtime-overlay-start)
                         '(SUBR USUBR EXRXSUBR)))))))))

(defun @runtime:overlay-begin ()
  "开始（或复用）叠加层。"
  "T 或 nil"
  "(@runtime:overlay-begin)"
  (if (@runtime:overlay-available-p)
      (not (vl-catch-all-error-p
            (vl-catch-all-apply 'at-runtime-overlay-begin nil)))
    nil))

(defun @runtime:overlay-end ()
  "停止定时器并清除叠加层。"
  "nil"
  "(@runtime:overlay-end)"
  (if (member (type at-runtime-overlay-end) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-runtime-overlay-end nil))
  nil)

(defun @runtime:overlay-pause ()
  "暂停定时器。"
  "nil"
  "(@runtime:overlay-pause)"
  (if (member (type at-runtime-overlay-pause) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-runtime-overlay-pause nil))
  nil)

(defun @runtime:overlay-resume ()
  "继续定时器。"
  "nil"
  "(@runtime:overlay-resume)"
  (if (member (type at-runtime-overlay-resume) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-runtime-overlay-resume nil))
  nil)

(defun @runtime:overlay-stop ()
  "停止定时器，保留当前叠加层。"
  "nil"
  "(@runtime:overlay-stop)"
  (if (member (type at-runtime-overlay-stop) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-runtime-overlay-stop nil))
  nil)

(defun @runtime:overlay-status (/ r)
  "返回 running/paused/done/active/inactive。"
  "字符串"
  "(@runtime:overlay-status)"
  (if (member (type at-runtime-overlay-status) '(SUBR USUBR EXRXSUBR))
      (progn
        (setq r (vl-catch-all-apply 'at-runtime-overlay-status nil))
        (if (listp r) (car r) r))
    "inactive"))

(defun @runtime:overlay-ok-p (r)
  "判断 C# 返回是否 ok。"
  "T 或 nil"
  "(@runtime:overlay-ok-p r)"
  (and (not (vl-catch-all-error-p r))
       (or (and (listp r) (stringp (car r)) (= (car r) "ok"))
           (and (stringp r) (= r "ok")))))

(defun @runtime:overlay-frame (circles / flat r)
  "更新一帧圆点；circles 为 ((x y r color) ...)。"
  "T 或 nil"
  "(@runtime:overlay-frame '((0 0 300 1)))"
  (setq flat (if circles (apply 'append circles) nil))
  (setq r (if flat
              (vl-catch-all-apply 'at-runtime-overlay-frame (list flat))
            (vl-catch-all-apply 'at-runtime-overlay-frame nil)))
  (@runtime:overlay-ok-p r))

(defun @runtime:overlay-start (interval spec / r)
  "启动定时器；interval 毫秒，spec 为分号分隔的帧字符串。"
  "T 或 nil"
  "(@runtime:overlay-start 500 \"0 0 300 1;\")"
  (if (not (@runtime:overlay-available-p))
      nil
    (progn
      (setq r (vl-catch-all-apply
               'at-runtime-overlay-start (list interval spec)))
      (@runtime:overlay-ok-p r))))

(defun @runtime:overlay-start-circles (interval frames / spec row)
  "把（帧 -> 圆点表）编译成字符串后启动定时器。"
  "T 或 nil"
  "(@runtime:overlay-start-circles 500 frames)"
  (setq spec (strcat (vl-princ-to-string interval) ";"))
  (foreach circles frames
    (setq row "")
    (foreach c circles
      (foreach v c (setq row (strcat row (vl-princ-to-string v) " "))))
    (setq spec (strcat spec row ";")))
  (@runtime:overlay-start interval spec))

(defun @runtime:overlay-lines (lines / flat r)
  "设置叠加层线段；lines 为 ((x1 y1 x2 y2 color) ...)。"
  "T 或 nil"
  "(@runtime:overlay-lines '((0 0 100 0 1)))"
  (setq flat (if lines (apply 'append lines) nil))
  (setq r (if flat
              (vl-catch-all-apply 'at-runtime-overlay-lines (list flat))
            (vl-catch-all-apply 'at-runtime-overlay-lines nil)))
  (@runtime:overlay-ok-p r))

(defun @runtime:overlay-text (x y height color text / r)
  "设置叠加层单行文字（替换已有文字）。"
  "T 或 nil"
  "(@runtime:overlay-text 0 0 300 1 \"进度 50%\")"
  (setq r (vl-catch-all-apply
           'at-runtime-overlay-text (list x y height color text)))
  (@runtime:overlay-ok-p r))

(defun @runtime:stats (/ r)
  "返回叠加层/定时器/后台任务诊断字符串。"
  "字符串"
  "(@runtime:stats)"
  (if (member (type at-runtime-overlay-stats) '(SUBR USUBR EXRXSUBR))
      (progn
        (setq r (vl-catch-all-apply 'at-runtime-overlay-stats nil))
        (if (listp r) (car r) r))
    "inactive"))

(defun @runtime:overlay-progress (x y w h pct color / x2 y2 mid fill lines)
  "绘制进度条轮廓 + 进度线；pct 0..1。"
  "T 或 nil"
  "(@runtime:overlay-progress 0 0 1000 200 0.5 1)"
  (setq pct (if (numberp pct) (max 0.0 (min 1.0 pct)) 0.0)
        x2 (+ x w)
        y2 (+ y h)
        mid (+ y (/ h 2.0))
        fill (+ x (* w pct)))
  (setq lines
        (list (list x y x2 y color)
              (list x2 y x2 y2 color)
              (list x2 y2 x y2 color)
              (list x y2 x y color)
              (list x mid fill mid color)))
  (@runtime:overlay-lines lines))

(defun @runtime:tick-start (ms callback / r)
  "启动通用 UI 定时器，周期调用 LISP callback（无参）。"
  "T 或 nil"
  "(@runtime:tick-start 500 'my-tick)"
  (if (not (@runtime:overlay-available-p))
      nil
    (progn
      (setq @runtime:*tick-callback* callback)
      (setq r (vl-catch-all-apply
               'at-runtime-tick-start (list ms "C:ATRUNTIMETICK")))
      (@runtime:overlay-ok-p r))))

(defun @runtime:tick-stop ()
  "停止通用 UI 定时器。"
  "nil"
  "(@runtime:tick-stop)"
  (if (member (type at-runtime-tick-stop) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-runtime-tick-stop nil))
  (setq @runtime:*tick-callback* nil)
  nil)

(defun @runtime:tick-status (/ r)
  "返回 running/stopped。"
  "字符串"
  "(@runtime:tick-status)"
  (setq r
        (if (member (type at-runtime-tick-status) '(SUBR USUBR EXRXSUBR))
            (progn
              (setq r (vl-catch-all-apply 'at-runtime-tick-status nil))
              (if (listp r) (car r) r))
          "stopped"))
  (if (and (eq 'str (type r)) (null (vl-string-search "running" r)))
      (setq @runtime:*tick-callback* nil))
  r)

(defun @runtime:bg-result (/ r)
  "读取最近后台任务结果（错误时返回错误文本）。"
  "字符串"
  "(@runtime:bg-result)"
  (if (member (type at-runtime-bg-result) '(SUBR USUBR EXRXSUBR))
      (progn
        (setq r (vl-catch-all-apply 'at-runtime-bg-result nil))
        (if (listp r) (car r) r))
    ""))

(defun @runtime:bg-track (r callback / id)
  "登记 job id → callback；返回 id 或 nil。"
  "字符串或 nil"
  "(@runtime:bg-track r callback)"
  (setq id (if (listp r) (car r) r))
  (if (and id (stringp id) (null (vl-string-search "error" id)))
      (progn
        (setq @runtime:*bg-callbacks*
              (cons (cons id callback) @runtime:*bg-callbacks*))
        id)
    nil))

(defun @runtime:bg-get (url callback / r)
  "后台 HTTP GET；返回 job id，完成后 callback(result)。"
  "job id 或 nil"
  "(@runtime:bg-get \"http://127.0.0.1:8110/health\" 'my-callback)"
  (if (not (@runtime:overlay-available-p))
      nil
    (progn
      (setq r (vl-catch-all-apply 'at-runtime-bg-get (list url)))
      (if (vl-catch-all-error-p r)
          nil
        (@runtime:bg-track r callback)))))

(defun @runtime:bg-download (url path callback / r)
  "后台下载 url 到 path；返回 job id。"
  "job id 或 nil"
  "(@runtime:bg-download url path 'my-callback)"
  (if (not (@runtime:overlay-available-p))
      nil
    (progn
      (setq r (vl-catch-all-apply
               'at-runtime-bg-download (list url path)))
      (if (vl-catch-all-error-p r)
          nil
        (@runtime:bg-track r callback)))))

(defun @runtime:bg-read (path callback / r)
  "后台读取 UTF-8 文件；返回 job id。"
  "job id 或 nil"
  "(@runtime:bg-read path 'my-callback)"
  (if (not (@runtime:overlay-available-p))
      nil
    (progn
      (setq r (vl-catch-all-apply 'at-runtime-bg-read (list path)))
      (if (vl-catch-all-error-p r)
          nil
        (@runtime:bg-track r callback)))))

(defun @runtime:bg-post (url body callback / r)
  "后台 HTTP POST（application/json）；返回 job id。"
  "job id 或 nil"
  "(@runtime:bg-post url \"{}\" 'my-callback)"
  (if (not (@runtime:overlay-available-p))
      nil
    (progn
      (setq r (vl-catch-all-apply
               'at-runtime-bg-post (list url body)))
      (if (vl-catch-all-error-p r)
          nil
        (@runtime:bg-track r callback)))))

(defun @runtime:bg-status (/ r)
  "返回 running/idle/done/error/cancelled。"
  "字符串"
  "(@runtime:bg-status)"
  (setq r
        (if (member (type at-runtime-bg-status) '(SUBR USUBR EXRXSUBR))
            (progn
              (setq r (vl-catch-all-apply 'at-runtime-bg-status nil))
              (if (listp r) (car r) r))
          "idle"))
  (if (and (eq 'str (type r))
           (or (= r "cancelled") (= r "idle")))
      (setq @runtime:*bg-callbacks* nil))
  r)

(defun @runtime:bg-cancel ()
  "取消全部后台请求（不再触发回调）。"
  "nil"
  "(@runtime:bg-cancel)"
  (if (member (type at-runtime-bg-cancel) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-runtime-bg-cancel nil))
  (setq @runtime:*bg-callbacks* nil)
  nil)

(defun @runtime:cleanup (reason / rs r)
  "清理运行时全部资源：叠加层、动画/通用定时器、后台任务与 LISP 回调登记。
   reason 为清理原因字符串（nil/空用 \"manual\"）；无交互，返回 T。
   文档关闭/切换和模态窗口由 C# 侧自动触发清理；本入口用于手动/兜底。
   示例: (@runtime:cleanup \"manual\")"
  "T"
  "(@runtime:cleanup \"manual\")"
  (setq rs (if (and (eq 'str (type reason)) (/= reason ""))
               reason
             "manual"))
  (if (member (type at-runtime-cleanup) '(SUBR USUBR EXRXSUBR))
      (setq r (vl-catch-all-apply 'at-runtime-cleanup (list rs)))
    (progn
      (@runtime:overlay-end)
      (@runtime:tick-stop)
      (@runtime:bg-cancel)))
  (setq @runtime:*tick-callback* nil
        @runtime:*bg-callbacks* nil)
  T)

;; kernel scheduler 契约（见 kernel/src/sub-system/scheduler.lsp）
(defun @::runtime-timer-start (ms callback)
  "kernel @TICK 契约：启动运行时定时器。"
  "T 或 nil"
  "(@::runtime-timer-start 500 '@::scheduler-tick)"
  (@runtime:tick-start ms callback))

(defun @::runtime-timer-stop ()
  "kernel @TICK 契约：停止运行时定时器。"
  "nil"
  "(@::runtime-timer-stop)"
  (@runtime:tick-stop))

(defun @runtime:help ()
  "打印 @runtime 叠加层用法。"
  "nil"
  "(@runtime:help)"
  (princ "\nat-runtime: 通用 .NET 叠加层/定时器（AutoCAD 2021-2024）。")
  (princ "\n  (@runtime:overlay-begin) / (@runtime:overlay-frame circles)")
  (princ "\n  (@runtime:overlay-start interval spec) / (@runtime:overlay-start-circles ...)")
  (princ "\n  (@runtime:overlay-lines lines) / (@runtime:overlay-text x y h color text)")
  (princ "\n  (@runtime:overlay-progress x y w h pct color)")
  (princ "\n  (@runtime:stats)")
  (princ "\n  (@runtime:overlay-pause/resume/stop/end/status)")
  (princ "\n  (@runtime:tick-start ms 'callback) / (@runtime:tick-stop/status)")
  (princ "\n  (@runtime:bg-get url 'callback) / (@runtime:bg-download url path 'callback)")
  (princ "\n  (@runtime:bg-status/cancel) / (@runtime:cleanup [reason])")
  (princ))

(@:add-menu "@运行时" "清除叠加层" "(@runtime:overlay-end)")

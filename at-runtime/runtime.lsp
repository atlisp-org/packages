;;; ============================================================
;;; at-runtime/runtime.lsp — 通用 .NET 视口叠加层/定时器
;;; 借鉴 AutoCAD-CS 的 DrawableOverrule + TransientManager + Timer。
;;; 首版仅 AutoCAD 2021-2024 / net48；其它平台由调用方回退。
;;; ============================================================
(vl-load-com)

(setq @runtime:*overlay-tried* nil)

(defun @runtime:overlay-dll (/ base)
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
          (setq base (findfile
                      (strcat base
                              "net/2021-2024/at-runtime-AutoCAD.dll")))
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

(defun @runtime:help ()
  "打印 @runtime 叠加层用法。"
  "nil"
  "(@runtime:help)"
  (princ "\nat-runtime: 通用 .NET 叠加层/定时器（AutoCAD 2021-2024）。")
  (princ "\n  (@runtime:overlay-begin) / (@runtime:overlay-frame circles)")
  (princ "\n  (@runtime:overlay-start interval spec) / (@runtime:overlay-start-circles ...)")
  (princ "\n  (@runtime:overlay-pause/resume/stop/end/status)")
  (princ))

(@:add-menu "@运行时" "清除叠加层" "(@runtime:overlay-end)")

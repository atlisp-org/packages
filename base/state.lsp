;; base/state.lsp — 系统变量 / 视图状态保存与恢复
;;
;; 借鉴 AutoCAD-CS 的 Walk.Dispose：交互命令（拖动、预览、临时视图）退出时
;; 不论正常结束还是 *error*，都要恢复 GRIDMODE/UCS/OSNAP/视图等宿主状态。
;;
;; 用法：
;;   (setq s (@:state-save @:*state-vars*))
;;   ... 改系统变量 ...
;;   (@:state-restore s)
;;
;;   (@:with-state @:*state-vars* (function (lambda () ...)))
;;     —— 自动保存/恢复；fn 的错误对象原样返回（调用方判断 vl-catch-all-error-p）。
(setq @:*state-vars*
      '("VIEWCTR" "VIEWSIZE" "VIEWDIR" "TARGET"
        "UCSNAME" "UCSORG" "UCSXDIR" "UCSYDIR"
        "GRIDMODE" "UCSICON" "ORTHOMODE" "OSMODE" "SNAPMODE"
        "CMDECHO" "PICKBOX" "CURSORSIZE" "LWDISPLAY" "GRIPS"))

(defun @:state-save (names / res n v)
  "保存 names 中每个系统变量的当前值，返回 ((name . value) ...)。
读取失败的变量跳过，不报错。"
  (setq res nil)
  (foreach n names
    (setq v (vl-catch-all-apply 'getvar (list n)))
    (if (not (vl-catch-all-error-p v))
      (setq res (cons (cons n v) res))))
  (reverse res))

(defun @:state-restore (saved / pair)
  "恢复 ((name . value) ...)；只读/不存在的变量跳过。返回 T。"
  (foreach pair saved
    (vl-catch-all-apply 'setvar (list (car pair) (cdr pair))))
  t)

(defun @:with-state (names fn / saved result)
  "保存 names → 执行 fn → 恢复 names。返回 fn 的结果（错误对象也返回）。"
  (setq saved (@:state-save names))
  (setq result (vl-catch-all-apply fn nil))
  (@:state-restore saved)
  result)

(defun @:view-save ()
  "只保存视图相关状态（不动机器级捕捉/图层设置）。"
  (@:state-save '("VIEWCTR" "VIEWSIZE" "VIEWDIR" "TARGET"
                  "UCSNAME" "UCSORG" "UCSXDIR" "UCSYDIR" "GRIDMODE" "UCSICON")))

(defun @:view-restore (saved)
  "恢复 @:view-save 的返回值。"
  (@:state-restore saved))

(princ)

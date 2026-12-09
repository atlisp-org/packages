;; count.lsp — 选择对象数量统计与状态栏显示
(vl-load-com)

(setq *at-select:count-reactor* nil)

(defun at-select:ai-selection-count (sel / ss)
  "AI 入口：返回选择集/图元表/当前隐含选择的数量。
sel 为 nil 时取当前 pickfirst 选择（无则 0）。"
  "整数"
  "(at-select:ai-selection-count (ssget))"
  (cond
    ((null sel)
     (if (setq ss (ssget "_I")) (sslength ss) 0))
    ((= 'pickset (type sel)) (sslength sel))
    ((= 'ename (type sel)) 1)
    ((listp sel) (length sel))
    (t 0)))

(defun at-select:count-update (/ n)
  "按当前 pickfirst 选择更新状态栏 MODEMACRO，返回数量。"
  "整数"
  "(at-select:count-update)"
  (setq n (at-select:ai-selection-count nil))
  (setvar "MODEMACRO"
          (if (> n 0) (strcat "已选 " (itoa n) " 个") ""))
  n)

(defun at-select:count-reactor-callback (reactor args)
  "命令结束反应器回调：刷新选择计数。"
  nil
  (at-select:count-update))

(defun at-select:count-status-on ()
  "开启状态栏选择计数（命令结束时刷新，准实时）。"
  "T 或 nil"
  "(at-select:count-status-on)"
  (if *at-select:count-reactor*
      t
      (progn
        (setq *at-select:count-reactor*
              (vl-catch-all-apply
                'vlr-command-reactor
                (list nil
                      '((:vlr-commandEnded
                         . at-select:count-reactor-callback)))))
        (if (vl-catch-all-error-p *at-select:count-reactor*)
            (progn (setq *at-select:count-reactor* nil) nil)
            (progn (at-select:count-update) t)))))

(defun at-select:count-status-off ()
  "关闭状态栏选择计数。"
  "T 或 nil"
  "(at-select:count-status-off)"
  (if *at-select:count-reactor*
      (progn
        (vl-catch-all-apply 'vlr-remove (list *at-select:count-reactor*))
        (setq *at-select:count-reactor* nil)
        (setvar "MODEMACRO" "")
        t)
      nil))

(defun c:selcount (/ ss n)
  "命令入口：统计当前选择或新选对象数量，并显示到状态栏。"
  "无返回值（交互命令）"
  "(c:selcount)"
  (@::prompt "选择对象计数：显示在状态栏 MODEMACRO。")
  (setq ss (ssget "_I"))
  (if (null ss)
      (setq ss (ssget '((0 . "*")))))
  (setq n (if ss (sslength ss) 0))
  (setvar "MODEMACRO" (if (> n 0) (strcat "已选 " (itoa n) " 个") ""))
  (princ (strcat "\n已选择 " (itoa n) " 个对象。"))
  (princ))

(defun c:selcount-on ()
  "命令入口：开启状态栏选择计数。"
  (at-select:count-status-on)
  (princ))

(defun c:selcount-off ()
  "命令入口：关闭状态栏选择计数。"
  (at-select:count-status-off)
  (princ))

(princ)

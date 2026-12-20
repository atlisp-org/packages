;; base/task.lsp — 长任务事务包装（进度 / 阶段计时 / UNDO 组 / 系统变量恢复）
;;
;; 面向批量打印、批量导出、排版、碰撞检查等长流程；提供无交互 API，
;; 非交互环境下（命令不可用、无 at-runtime）自动降级，不中断调用方。
;;
;; 用法：
;;   (@task:begin "batch:export")
;;   (@task:progress 1 10 "export")
;;   (@task:checkpoint)
;;   (@task:end result)
;;   ;; 出错分支：
;;   (@task:abort "导出失败：文件不可写")
;;
;;   (@task:with "batch:export" (function (lambda () (do-work))))
;;     —— 自动 begin/end；fn 抛错时 abort 并原样返回错误对象。
;;
;; 任务栈放在 *@task-stack*（栈顶为当前任务），支持嵌套；栈空时 end/abort
;; 安静返回，不会破坏调用方状态。
(if (null *@task-stack*) (setq *@task-stack* nil))
(if (null *@task-state-vars*)
    (setq *@task-state-vars* '("CMDECHO" "OSMODE" "FILEDIA" "CLAYER")))

(defun @task:now (/ r ms)
  "任务计时毫秒值：优先 @:perf-now，其次 MILLISECS，最后 DATE。"
  "实数（毫秒）"
  "(@task:now)"
  (setq ms nil)
  (if @:perf-now
      (progn
        (setq r (vl-catch-all-apply '@:perf-now nil))
        (if (and (not (vl-catch-all-error-p r)) (numberp r))
            (setq ms r))))
  (if (null ms)
      (progn
        (setq r (vl-catch-all-apply 'getvar (list "MILLISECS")))
        (if (and (not (vl-catch-all-error-p r)) (numberp r))
            (setq ms r))))
  (if (null ms)
      (progn
        (setq r (vl-catch-all-apply 'getvar (list "DATE")))
        (if (and (not (vl-catch-all-error-p r)) (numberp r))
            (setq ms (* 86400000.0 r))
            (setq ms 0.0))))
  ms)

(defun @task:top ()
  "返回当前（栈顶）任务状态 alist；无任务返回 nil。"
  "alist / nil"
  "(@task:top)"
  (car *@task-stack*))

(defun @task:stack-depth ()
  "返回当前任务栈深度（嵌套层数）。"
  "整数"
  "(@task:stack-depth)"
  (length *@task-stack*))

(defun @task:active ()
  "返回当前任务名；无活动任务返回 nil。"
  "字符串 / nil"
  "(@task:active)"
  (if (@task:top)
      (cdr (assoc "name" (@task:top)))
      nil))

(defun @task:elapsed ()
  "返回当前任务已运行毫秒数；无活动任务返回 nil。"
  "实数（毫秒） / nil"
  "(@task:elapsed)"
  (if (@task:top)
      (- (@task:now) (cdr (assoc "start" (@task:top))))
      nil))

(defun @task:begin (name / state saved t0 undo-ok)
  "开始一个长任务：保存系统变量快照、开启 UNDO 组并把任务压栈。
name: 任务名（字符串，nil 时用 \"task\"）。
返回任务状态 alist；嵌套调用会压入新任务，由 @task:end/@task:abort 依次弹出。
示例: (@task:begin \"at-plot:batch\")"
  "任务状态 alist"
  "(@task:begin \"at-plot:batch\")"
  (if (null name) (setq name "task"))
  (setq t0 (@task:now))
  (setq saved nil)
  (if @:state-save
      (progn
        (setq saved (vl-catch-all-apply '@:state-save (list *@task-state-vars*)))
        (if (vl-catch-all-error-p saved) (setq saved nil))))
  (setq undo-ok (vl-catch-all-apply
                 '(lambda () (command "_.UNDO" "Begin"))
                 nil))
  (setq undo-ok (if (vl-catch-all-error-p undo-ok) nil T))
  (setq state (list (cons "name" name)
                    (cons "start" t0)
                    (cons "stage-start" t0)
                    (cons "stage" 0)
                    (cons "state" saved)
                    (cons "undo" undo-ok)))
  (setq *@task-stack* (cons state *@task-stack*))
  (princ (strcat "\n[task] begin " name " (depth "
                 (itoa (length *@task-stack*)) ")"))
  state)

(defun @task:progress (completed total label / name txt pct c s w h r)
  "报告当前任务进度：打印 [name] label completed/total。
completed/total: 已完成数/总数（total 为 nil 时只打印 completed）；
label: 阶段标签字符串（可为 nil）；
若已加载 at-runtime 叠加层且 total>0，同步刷新顶部进度条（失败静默忽略）。
返回 T。
示例: (@task:progress 3 10 \"plot\")"
  "T"
  "(@task:progress 3 10 \"plot\")"
  (setq name (if (@task:active) (@task:active) "task"))
  (setq txt (strcat "[" name "] "
                    (if (and label (/= "" (vl-princ-to-string label)))
                        (strcat (vl-princ-to-string label) " ")
                        "")
                    (if (numberp completed) (itoa (fix completed)) "0")))
  (if (numberp total)
      (setq txt (strcat txt "/" (itoa (fix total)))))
  (princ (strcat "\n" txt))
  (if (and @runtime:overlay-progress
           (numberp completed) (numberp total) (> total 0.0))
      (progn
        (setq pct (/ (float completed) (float total)))
        (setq c (vl-catch-all-apply 'getvar (list "VIEWCTR")))
        (setq s (vl-catch-all-apply 'getvar (list "VIEWSIZE")))
        (if (and (listp c) (numberp s) (> s 0.0))
            (progn
              (setq w (* 0.3 s)
                    h (* 0.03 s))
              (setq r (vl-catch-all-apply
                       '@runtime:overlay-progress
                       (list (- (car c) (/ w 2.0))
                             (- (cadr c) (/ h 2.0))
                             w h pct 1)))))))
  T)

(defun @task:checkpoint (/ top name now st stg elapsed total state)
  "更新当前任务阶段计数/计时并打印阶段耗时，返回任务总耗时（毫秒）。
无活动任务时返回 0.0。
示例: (@task:checkpoint)"
  "实数（毫秒）"
  "(@task:checkpoint)"
  (setq top (@task:top))
  (if (null top)
      (progn
        (princ "\n[task] checkpoint: 无活动任务")
        0.0)
      (progn
        (setq now (@task:now)
              name (cdr (assoc "name" top))
              st (cdr (assoc "stage" top))
              stg (1+ (if (numberp st) st 0))
              elapsed (- now (cdr (assoc "stage-start" top)))
              total (- now (cdr (assoc "start" top))))
        (setq state (list (cons "name" name)
                          (cons "start" (cdr (assoc "start" top)))
                          (cons "stage-start" now)
                          (cons "stage" stg)
                          (cons "state" (cdr (assoc "state" top)))
                          (cons "undo" (cdr (assoc "undo" top)))))
        (setq *@task-stack* (cons state (cdr *@task-stack*)))
        (princ (strcat "\n[" name "] stage " (itoa stg)
                       " +" (rtos elapsed 2 0) "ms (total "
                       (rtos total 2 0) "ms)"))
        total)))

(defun @task:finish (/ top)
  "内部：弹出栈顶任务，恢复系统变量快照并结束对应 UNDO 组。返回被弹出的状态。"
  "任务状态 alist / nil"
  "(@task:finish)"
  (setq top (car *@task-stack*))
  (if top
      (progn
        (setq *@task-stack* (cdr *@task-stack*))
        (if (and (cdr (assoc "state" top)) @:state-restore)
            (vl-catch-all-apply '@:state-restore (list (cdr (assoc "state" top)))))
        (if (cdr (assoc "undo" top))
            (vl-catch-all-apply
             '(lambda () (command "_.UNDO" "End"))
             nil))))
  top)

(defun @task:end (result / top name ms)
  "正常结束当前任务：恢复系统变量、结束 UNDO 组、弹出栈顶，打印耗时与结果。
返回 result（原样透传）；无活动任务时安静返回 result。
示例: (@task:end result)"
  "任意值（result）"
  "(@task:end my-result)"
  (setq top (@task:top))
  (if top
      (progn
        (setq name (cdr (assoc "name" top))
              ms (- (@task:now) (cdr (assoc "start" top))))
        (@task:finish)
        (princ (strcat "\n[" name "] done in " (rtos ms 2 0) "ms"
                       " result=" (vl-princ-to-string result))))
      (princ "\n[task] end: 无活动任务"))
  result)

(defun @task:abort (reason / top name ms msg)
  "中止当前任务：恢复系统变量、结束 UNDO 组、弹出栈顶并打印原因。
reason: 字符串或任意值（nil 时省略）。
返回 nil（不抛出错误；@task:with 会保留并返回原始错误对象）。
示例: (@task:abort \"文件不可写\")"
  "nil"
  "(@task:abort \"cancelled\")"
  (setq top (@task:top))
  (if top
      (progn
        (setq name (cdr (assoc "name" top))
              ms (- (@task:now) (cdr (assoc "start" top)))
              msg (if reason (vl-princ-to-string reason) ""))
        (@task:finish)
        (princ (strcat "\n[" name "] aborted after " (rtos ms 2 0) "ms"
                       (if (/= "" msg) (strcat ": " msg) ""))))
      (princ (strcat "\n[task] abort: 无活动任务"
                     (if reason (strcat " - " (vl-princ-to-string reason)) ""))))
  nil)

(defun @task:with (name fn / r)
  "在任务事务中执行无参函数 fn：自动 begin；成功则 end 并返回 fn 结果；
fn 抛错时 abort（恢复系统变量/结束 UNDO 组）并原样返回错误对象。
name: 任务名；fn: 无参函数（lambda 或符号）。
示例: (@task:with \"demo\" (function (lambda () 42)))"
  "fn 返回值 / vl-catch-all 错误对象 / nil"
  "(@task:with \"demo\" (function (lambda () 42)))"
  (@task:begin name)
  (if (null fn)
      (progn
        (@task:abort "fn 为 nil")
        nil)
      (progn
        (setq r (vl-catch-all-apply fn nil))
        (if (vl-catch-all-error-p r)
            (progn
              (@task:abort (vl-catch-all-error-message r))
              r)
            (@task:end r)))))

(princ)

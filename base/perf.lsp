;; base/perf.lsp — 应用包侧的性能指标 / 支持包入口
;;
;; 内核 1.23.51+ 提供 @::perf-measure / @::perf-record / @::diagnose-support-bundle。
;; 老内核或裁剪环境下这里必须安静降级：包的功能不能被“没有 perf”拖垮。
;;
;; 用法：
;;   (@:perf-measure "at-plot:plot" (function (lambda () (do-work))))
;;   (@:perf-record "sd1t:merge" ms)
;;   (@:support-bundle)   ; 返回支持包目录或 nil（需要 diagnose 模块）
(defun @:perf-available-p (/ r)
  "当前内核是否提供 perf 指标（存在且可调用）。"
  (setq r (vl-catch-all-apply
            (function (lambda () (@::subrp @::perf-measure)))
            nil))
  (and (not (vl-catch-all-error-p r)) r))

(defun @:perf-measure (name fn)
  "执行 fn 并把耗时记到指标 name；内核没有 perf 时只执行 fn。
返回 fn 的结果（包括错误对象），与内核 @::perf-measure 语义一致。"
  (if (@:perf-available-p)
    (@::perf-measure name fn)
    (vl-catch-all-apply fn nil)))

(defun @:perf-record (name ms)
  "记录一次耗时；内核没有 perf 时原样返回 ms。"
  (if (@:perf-available-p)
    (@::perf-record name ms)
    ms))

(defun @:perf-now (/ ms)
  "毫秒时间源：优先 MILLISECS，不可用退回 DATE（与内核一致）。"
  (setq ms (getvar "MILLISECS"))
  (if (numberp ms) ms (* 86400000.0 (getvar "date"))))

(defun @:perf-report (/ snap entry n)
  "在命令行打印当前最慢的若干指标（无 perf 时提示）。"
  (if (not (@:perf-available-p))
    (princ "\n[@lisp] perf metrics not available in this kernel.\n")
    (progn
      (setq snap (@::perf-snapshot) n 0)
      (princ "\n[@lisp] perf (slowest first):\n")
      (foreach entry snap
        (if (< n 12)
          (progn
            (princ (strcat "  " (car entry)
                           "  " (itoa (cadr entry)) "x"
                           "  mean " (rtos (caddr entry) 2 1) "ms"
                           "  max " (rtos (cadddr entry) 2 1) "ms"
                           "  p95 " (rtos (nth 4 entry) 2 1) "ms\n"))
            (setq n (1+ n)))))))
  (princ))

(defun @:support-bundle (/ ok)
  "按需加载 diagnose 模块并生成支持包；返回目录或 nil。"
  (setq ok (vl-catch-all-apply
             (function (lambda () (@::load-module 'diagnose)))
             nil))
  (if (or (vl-catch-all-error-p ok) (null ok))
    nil
    (vl-catch-all-apply '@::diagnose-support-bundle nil)))

(princ)

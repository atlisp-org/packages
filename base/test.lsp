;; base/test.lsp — 纯逻辑/状态自测（不依赖图元）
;;
;; 运行方式：
;;   1. CAD 中执行 @I base（或已安装 base 包）
;;   2. 加载本文件：(@:package-install "base") 后由 @:package-load 自动加载，
;;      也可手工 (load (strcat (@:package-path "base") "test.lsp"))
;;   3. 执行 (@:test-run)，逐项打印 PASS/FAIL 并返回结果表
;;
;; 覆盖：task.lsp（事务栈 / 嵌套 / 错误透传 / 空栈安全）、
;;       state.lsp（系统变量与视图状态保存恢复）、
;;       perf.lsp（指标接口存在/降级调用）。
;; 注意：本文件只定义函数，加载时无副作用；不测试打印/DCL 等重交互路径。

;; ---- push-var / pop-var 用法示例（与 condition.lsp 对应）----
(defun foobar1 ()
  "push-var / pop-var 成对使用示例。"
  (push-var nil)
  (pop-var))

(defun foobar2 ()
  "显式变量名示例：嵌套保存图层与默认变量。"
  (push-var '("clayer"))
  (push-var)
  (pop-var)
  (pop-var))

;; ---- 纯逻辑/状态自测入口 ----

(defun @:test-run (/ out d0 v r old s ok a b)
  "运行 base 纯逻辑与状态自测，打印 PASS/FAIL 并返回结果表。
每项格式：(名称 通过 期望 实际)。不修改图纸内容，结束后恢复任务栈与
CMDECHO 等被测试的系统变量。
示例: (@:test-run)"
  "结果表（列表的列表）"
  "(@:test-run)"
  (setq out nil
        d0 (@task:stack-depth))

  ;; T1：@task:with 正常路径返回 fn 结果并恢复栈深度
  (setq v (@task:with "selftest:ok" (function (lambda () 42))))
  (setq out (append out (list
    (list "T1 @task:with 成功返回值与栈恢复"
          (if (and (equal v 42) (= d0 (@task:stack-depth))) T nil)
          "42"
          (strcat (vl-princ-to-string v)
                  " depth=" (itoa (@task:stack-depth)))))))

  ;; T2：@task:with 出错时透传错误对象并恢复栈
  (setq r (@task:with "selftest:err"
                      (function (lambda () (car 1)))))
  (setq out (append out (list
    (list "T2 @task:with 错误透传与栈恢复"
          (if (and (vl-catch-all-error-p r) (= d0 (@task:stack-depth))) T nil)
          "error-object"
          (strcat (if (vl-catch-all-error-p r) "error-object" "no-error")
                  " depth=" (itoa (@task:stack-depth)))))))

  ;; T3：嵌套任务压栈/出栈与 active/stack-depth
  (@task:begin "selftest:outer")
  (@task:begin "selftest:inner")
  (setq a (@task:active)
        v (@task:stack-depth))
  (@task:end nil)
  (@task:end nil)
  (setq out (append out (list
    (list "T3 嵌套任务 active/stack-depth"
          (if (and (equal a "selftest:inner")
                   (= v (+ d0 2))
                   (= d0 (@task:stack-depth))) T nil)
          "inner/+2"
          (strcat (vl-princ-to-string a)
                  "/+" (itoa (- v d0))
                  " depth=" (itoa (@task:stack-depth)))))))

  ;; T4/T5：空栈时 end/abort/checkpoint 安全（仅顶层执行时验证）
  (if (= d0 0)
      (progn
        (setq r (@task:abort "selftest:empty"))
        (setq v (@task:end "keep"))
        (setq out (append out (list
          (list "T4 空栈 abort/end 安全"
                (if (and (equal r nil) (equal v "keep")
                         (= 0 (@task:stack-depth))) T nil)
                "nil/keep"
                (strcat (vl-princ-to-string r)
                        "/" (vl-princ-to-string v))))))
        (setq r (@task:checkpoint))
        (setq out (append out (list
          (list "T5 空栈 checkpoint 返回 0.0"
                (if (and (numberp r) (equal r 0.0)) T nil)
                "0.0" (vl-princ-to-string r))))))
      (progn
        (setq out (append out (list
          (list "T4 空栈 abort/end 安全" T "跳过(嵌套中)" (itoa d0)))))
        (setq out (append out (list
          (list "T5 空栈 checkpoint 返回 0.0" T "跳过(嵌套中)" (itoa d0)))))))

  ;; T6：@:with-state 正常路径恢复 CMDECHO
  (setq old (getvar "CMDECHO"))
  (setq r (@:with-state
            '("CMDECHO")
            (function (lambda ()
                        (setvar "CMDECHO" (if (= old 0) 1 0))
                        7))))
  (setq ok (and (equal r 7) (= (getvar "CMDECHO") old)))
  (setvar "CMDECHO" old)
  (setq out (append out (list
    (list "T6 @:with-state 恢复系统变量"
          (if ok T nil) (itoa old) (itoa (getvar "CMDECHO"))))))

  ;; T7：@:state-save / @:state-restore 保存恢复
  (setq s (@:state-save '("CMDECHO")))
  (setvar "CMDECHO" (if (= old 0) 1 0))
  (@:state-restore s)
  (setq ok (and (listp s) (= (getvar "CMDECHO") old)))
  (setq old (getvar "CMDECHO"))
  (setq out (append out (list
    (list "T7 @:state-save/restore"
          (if ok T nil) "restored" (vl-princ-to-string ok)))))

  ;; T8：@:perf-measure 返回 fn 结果；@:perf-now 返回数值
  (setq r (@:perf-measure "base:selftest"
                          (function (lambda () "ok"))))
  (setq v (@:perf-now))
  (setq out (append out (list
    (list "T8 perf-measure/perf-now 降级安全"
          (if (and (equal r "ok") (numberp v)) T nil)
          "ok/number"
          (strcat (vl-princ-to-string r)
                  "/" (if (numberp v) "number" (vl-princ-to-string v)))))))

  ;; T9：@:view-save 返回非空状态表且可恢复
  (setq s (@:view-save))
  (@:view-restore s)
  (setq out (append out (list
    (list "T9 @:view-save/restore"
          (if (and (listp s) (> (length s) 0)) T nil)
          "非空状态表"
          (strcat (if (listp s) (itoa (length s)) "nil") " 项")))))

  ;; T10：@task:progress 无交互返回 T
  (setq r (@task:progress 1 nil "selftest"))
  (setq out (append out (list
    (list "T10 @task:progress 无交互返回 T"
          (if (equal r T) T nil) "T" (vl-princ-to-string r)))))

  ;; 汇总打印
  (princ "\n=== base 纯逻辑自测 ===")
  (foreach row out
    (princ (strcat "\n  " (car row)
                   (if (cadr row) "  PASS" "  FAIL")
                   "  期望=" (vl-princ-to-string (caddr row))
                   "  实际=" (vl-princ-to-string (cadddr row)))))
  (princ)
  out)

(princ)

;;; ============================================================
;;; at-evac/test.lsp — 纯逻辑自测（不取图元）
;;; 运行：CAD 中 (at-evac:test-run)
;;; ============================================================
(vl-load-com)

(defun at-evac:test-agent (id arrival exit)
  "构造测试人员。"
  "alist"
  "(at-evac:test-agent 0 0.0 0)"
  (list (cons "id" id)
        (cons "source" 0)
        (cons "exit" exit)
        (cons "length" 40.0)
        (cons "arrival" arrival)
        (cons "path" (list 0))))

(defun at-evac:test-exit (name cap)
  "构造测试出口。"
  "alist"
  "(at-evac:test-exit \"E1\" 1.0)"
  (list (cons "name" name)
        (cons "capacity" cap)
        (cons "node" 0)
        (cons "dist" 0.0)))

(defun at-evac:test-run (/ ex agents r out evac)
  "运行纯逻辑算例，返回 (名称 通过 期望 实际) 表并打印。"
  "列表"
  "(at-evac:test-run)"
  (setq out nil)
  ;; T1：40m/1.2=33.333，出口能力 100 忽略服务时间
  (setq ex (list (at-evac:test-exit "E1" 10000.0))
        agents (list (at-evac:test-agent 0 33.3333 0))
        r (at-evac:run-queues agents ex 5)
        evac (cdr (assoc "evac-time" r)))
  (setq out (append out (list (list "T1 单走廊" (<= (abs (- evac 33.3333)) 0.01)
                                 33.3333 evac))))
  ;; T2：10 人、能力 1 人/s、同时到达 → 10s
  (setq agents nil)
  (setq agents (list (at-evac:test-agent 0 0.0 0)
                     (at-evac:test-agent 1 0.0 0)
                     (at-evac:test-agent 2 0.0 0)
                     (at-evac:test-agent 3 0.0 0)
                     (at-evac:test-agent 4 0.0 0)
                     (at-evac:test-agent 5 0.0 0)
                     (at-evac:test-agent 6 0.0 0)
                     (at-evac:test-agent 7 0.0 0)
                     (at-evac:test-agent 8 0.0 0)
                     (at-evac:test-agent 9 0.0 0)))
  (setq r (at-evac:run-queues agents (list (at-evac:test-exit "E1" 1.0)) 5)
        evac (cdr (assoc "evac-time" r)))
  (setq out (append out (list (list "T2 出口排队" (<= (abs (- evac 10.0)) 0.01)
                                 10.0 evac))))
  ;; T3：3 人、能力 0.5 人/s → 6s
  (setq agents (list (at-evac:test-agent 0 0.0 0)
                     (at-evac:test-agent 1 0.0 0)
                     (at-evac:test-agent 2 0.0 0)))
  (setq r (at-evac:run-queues agents (list (at-evac:test-exit "E1" 0.5)) 5)
        evac (cdr (assoc "evac-time" r)))
  (setq out (append out (list (list "T3 低能力" (<= (abs (- evac 6.0)) 0.01)
                                 6.0 evac))))
  ;; T4：预动作 60 + 33.333
  (setq agents (list (at-evac:test-agent 0 93.3333 0)))
  (setq r (at-evac:run-queues agents (list (at-evac:test-exit "E1" 10000.0)) 5)
        evac (cdr (assoc "evac-time" r)))
  (setq out (append out (list (list "T4 预动作" (<= (abs (- evac 93.3333)) 0.01)
                                 93.3333 evac))))
  ;; T5：t² 火灾 HRR
  (setq evac (at-evac:fire-hrr 10.0 0.01 1000.0))
  (setq out (append out (list (list "T5 t²火 HRR" (<= (abs (- evac 1.0)) 0.001)
                                 1.0 evac))))
  ;; T6：烟气层充满度随时间单调增加并封顶
  (setq evac (at-evac:smoke-layer-fraction 1000.0 0.01 100.0 0.01 0.0 100.0 3.0))
  (setq out (append out (list (list "T6 烟气层封顶" (<= (abs (- evac 1.0)) 0.001)
                                 1.0 evac))))
  ;; T7：排烟降低烟气层充满度
  (setq r (at-evac:smoke-layer-fraction 100.0 0.01 100.0 0.01 0.0 100.0 3.0)
        evac (at-evac:smoke-layer-fraction 100.0 0.01 100.0 0.01 5.0 100.0 3.0))
  (setq out (append out (list (list "T7 排烟折减" (and (> r 0.0) (< evac r))
                                 1.0 (if (< evac r) 1.0 0.0)))))
  ;; 打印
  (princ "\n=== at-evac 纯逻辑自测 ===")
  (foreach row out
    (princ (strcat "\n  " (car row)
                   (if (cadr row) "  PASS" "  FAIL")
                   "  期望=" (rtos (caddr row) 2 3)
                   "  实际=" (rtos (cadddr row) 2 3))))
  (princ)
  out)

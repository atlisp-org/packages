;;; ============================================================
;;; at-evac/fire.lsp — 与 at-validate 消防检查联动（E5）
;;; 把消防参数中的 corridors 转成疏散网络；出口/人员源由调用方提供。
;;; 不反向依赖 at-validate，只读取传入的 alist。
;;; ============================================================
(vl-load-com)

(defun at-evac:from-fire (fire-params exits sources
                          / params net)
  "把消防检查参数转成疏散仿真 params（网络模式）。
fire-params 需含 \"corridors\"（LINE/LWPOLYLINE ename 表）；
exits/sources 为疏散出口/人员源。"
  "alist 或 nil"
  "(at-evac:from-fire fire-params exits sources)"
  (setq net (cdr (assoc "corridors" fire-params)))
  (if (or (null net) (null exits) (null sources))
      (progn (princ "\nat-evac: 消防参数缺少 corridors/exits/sources。") nil)
    (progn
      (setq params
            (list (cons "network" net)
                  (cons "exits" exits)
                  (cons "sources" sources)
                  (cons "mode" "event")
                  (cons "speed" (@:get-config '@evac:speed))
                  (cons "pre-move" (@:get-config '@evac:pre-move))
                  (cons "exit-capacity" (@:get-config '@evac:exit-capacity))
                  (cons "density" (@:get-config '@evac:density))
                  (cons "queue-threshold" (@:get-config '@evac:queue-threshold))))
      ;; 消防参数中如带速度/预动作/容量，允许覆盖
      (foreach key '("speed" "pre-move" "exit-capacity" "density"
                     "queue-threshold" "max-agents")
        (if (cdr (assoc key fire-params))
            (setq params (at-evac:assoc-put params key
                                            (cdr (assoc key fire-params))))))
      params)))

(defun at-evac:fire-simulate (fire-params exits sources / params)
  "消防参数 → 疏散仿真，返回结果 alist 或 nil。"
  "alist 或 nil"
  "(at-evac:fire-simulate fire-params exits sources)"
  (setq params (at-evac:from-fire fire-params exits sources))
  (if params (at-evac:ai-simulate params) nil))

(defun at-evac:fire-simulate-csv (fire-params exits sources file / params)
  "消防参数 → 疏散仿真并写 CSV；成功返回路径。"
  "字符串或 nil"
  "(at-evac:fire-simulate-csv fire-params exits sources \"d:/evac.csv\")"
  (setq params (at-evac:from-fire fire-params exits sources))
  (if params (at-evac:simulate-csv params file) nil))

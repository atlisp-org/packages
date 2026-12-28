;;; ============================================================
;;; at-evac/fire.lsp — 与 at-validate 消防检查联动（E5）
;;; 把消防参数中的 corridors 转成疏散网络；出口/人员源由调用方提供。
;;; 可选依赖 at-validate：按需加载并自动调用 at-validate:ai-fire-check，
;;; 不增加 at-validate 硬依赖，不可用时退回仅用传入 alist 的旧行为。
;;; ============================================================
(vl-load-com)

(defun at-evac:ensure-validate (/ path f res)
  "按需加载 at-validate（可选依赖）；可用返回 T，否则 nil。"
  "T 或 nil"
  "(at-evac:ensure-validate)"
  (if at-validate:ai-fire-check
      T
    (progn
      (setq path (@::package-path "at-validate")
            f (findfile (strcat path "at-validate-whole.lsp")))
      (if (null f)
          (setq f (findfile (strcat path "fire.lsp"))))
      (if f
          (progn
            (setq res (vl-catch-all-apply 'load (list f "failure")))
            (if at-validate:ai-fire-check T nil))
        (progn
          (princ "\nat-evac: 未找到 at-validate 包，跳过消防规则检查。")
          nil)))))

(defun at-evac:fire-auto-check (fire-params / res)
  "自动调用 at-validate:ai-fire-check（按需加载，可选依赖）。
fire-params 为 at-validate:ai-fire-check 参数 alist（字符串键）。"
  "alist 或 nil"
  "(at-evac:fire-auto-check '((\"category\" . \"公共\")))"
  (if (null fire-params)
      nil
    (if (at-evac:ensure-validate)
        (progn
          (setq res (vl-catch-all-apply 'at-validate:ai-fire-check
                                        (list fire-params)))
          (if (vl-catch-all-error-p res)
              (progn
                (princ (strcat "\nat-evac: 调用 at-validate 失败: "
                               (vl-catch-all-error-message res)))
                nil)
            res))
      nil)))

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

(defun at-evac:fire-simulate (fire-params exits sources / params fc res)
  "消防参数 → 疏散仿真，返回结果 alist 或 nil。
自动按需加载并调用 at-validate:ai-fire-check，仿真结果追加 \"fire-check\"
字段（at-validate 不可用时该字段不出现，原结果保持不变）。"
  "alist 或 nil"
  "(at-evac:fire-simulate fire-params exits sources)"
  (setq params (at-evac:from-fire fire-params exits sources))
  (if params
      (progn
        (setq fc (at-evac:fire-auto-check fire-params)
              res (at-evac:ai-simulate params))
        (if (and res fc)
            (setq res (append res (list (cons "fire-check" fc))))
          res))
    nil))

(defun at-evac:fire-eval (fire-params exits sources / fc params sim)
  "自动组合 at-validate 消防检查与疏散仿真。
返回消防检查结果 alist，追加 \"evac-time\"（最不利总疏散时间 s，失败 nil）、
\"evac-unreachable\" 与 \"evac\"（完整仿真结果）；at-validate 不可用或
消防参数无效返回 nil。"
  "alist 或 nil"
  "(at-evac:fire-eval fire-params exits sources)"
  (setq fc (at-evac:fire-auto-check fire-params))
  (if (null fc)
      nil
    (progn
      (setq params (at-evac:from-fire fire-params exits sources)
            sim (if params (at-evac:ai-simulate params) nil))
      (append fc
              (list (cons "evac-time"
                          (if sim (cdr (assoc "evac-time" sim)) nil))
                    (cons "evac-unreachable"
                          (if sim (cdr (assoc "unreachable-count" sim)) nil))
                    (cons "evac" sim))))))

(defun at-evac:fire-simulate-csv (fire-params exits sources file / params)
  "消防参数 → 疏散仿真并写 CSV；成功返回路径。
自动按需调用 at-validate:ai-fire-check（结果不写入 CSV，保持列格式兼容）。"
  "字符串或 nil"
  "(at-evac:fire-simulate-csv fire-params exits sources \"d:/evac.csv\")"
  (setq params (at-evac:from-fire fire-params exits sources))
  (if params
      (progn
        (at-evac:fire-auto-check fire-params)
        (at-evac:simulate-csv params file))
    nil))

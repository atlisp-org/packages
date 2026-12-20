;;; ============================================================
;;; at-evac/evac.lsp — 疏散仿真入口、输入校验、结果组装
;;; 依据：packages/docs/feature-plan-20261208-evacuation.md
;;; 首版：网络 + 出口排队（事件驱动），方案级自检，非认证模型。
;;; 入口：at-evac:ai-simulate（AI，无交互）/ at-evac:simulate（交互）
;;; ============================================================
(vl-load-com)

(@:define-config '@evac:units-per-meter 1000.0 "图形单位/米（面积按平方换算）")
(@:define-config '@evac:node-tol 50.0 "网络节点合并容差（图形单位）")
(@:define-config '@evac:attach-tol 5000.0 "出口/人员源挂接容差（图形单位）")
(@:define-config '@evac:speed 1.2 "步行速度 m/s（示例，按项目标定）")
(@:define-config '@evac:pre-move 60.0 "预动作时间 s（示例）")
(@:define-config '@evac:mode "event" "仿真模式：event=事件排队；step=时间步+边容量")
(@:define-config '@evac:edge-capacity 0.0 "边通行能力 人/s；0=不限（仅 step 模式）")
(@:define-config '@evac:step-dt 0.5 "时间步长 s（step 模式）")
(@:define-config '@evac:max-time 3600.0 "最大仿真时间 s")
(@:define-config '@evac:grid-size 500.0 "E4 网格单元尺寸（图形单位）")
(@:define-config '@evac:grid-max-cells 40000 "E4 最大网格单元数")
(@:define-config '@evac:density-limit 2 "E4 单元人数阈值（超过降速）")
(@:define-config '@evac:density-factor 0.6 "E4 密度降速系数")
(@:define-config '@evac:grid-dt 1.0 "E4 时间步长 s（默认比 E3 粗，兼顾性能）")
(@:define-config '@evac:cache-grid T "E4 是否缓存同一布局的网格")
(@:define-config '@evac:cell-capacity 2 "E4 单元最大人数（>1 允许结伴）")
(@:define-config '@evac:pre-move-spread 0.0 "预动作时间离散范围 s（0=同时启动）")
(@:define-config '@evac:record-history nil "E4 是否记录逐时位置（动画用）")
(@:define-config '@evac:smoke-vis-low 10.0 "烟雾能见度低阈值 m")
(@:define-config '@evac:smoke-vis-critical 5.0 "烟雾能见度危险阈值 m")
(@:define-config '@evac:smoke-vis-block 2.0 "能见度低于此值视为不可用 m")
(@:define-config '@evac:smoke-co-limit 500.0 "CO 上限 ppm")
(@:define-config '@evac:smoke-temp-limit 60.0 "烟气温度上限 °C")
(@:define-config '@evac:smoke-dose-limit 30000.0 "CO 累计剂量上限 ppm·s")
(@:define-config '@evac:smoke-speed-low 0.6 "低能见度速度系数")
(@:define-config '@evac:smoke-speed-critical 0.3 "危险能见度速度系数")
(@:define-config '@evac:exit-capacity 1.3 "单个出口通行能力 人/s（示例）")
(@:define-config '@evac:density 0.5 "房间人数密度 人/m²（示例）")
(@:define-config '@evac:max-agents 1000 "最大仿真人数")
(@:define-config '@evac:queue-threshold 5 "瓶颈队列阈值（人）")
(@:define-config '@evac:draw-limit 200 "动画人数上限（E2）")
(@:define-config '@evac:anim-step 5.0 "动态演示仿真时间步 s/帧（越小帧越多）")
(@:define-config '@evac:anim-delay 1.0 "动态演示帧间隔 s（越大越慢）")
(@:define-config '@evac:anim-limit 40 "动态演示烟雾采样上限")

(@:add-menus
 '(("疏散仿真"
    ("疏散仿真" "(at-evac:simulate)")
    ("绘制人员" "(at-evac:draw-last)")
    ("疏散动画" "(at-evac:animate-last)")
    ("绘制烟雾" "(at-evac:draw-smoke-last)")
    ("烟雾耦合演示" "(at-evac:smoke-demo)")
    ("动态烟雾演示" "(at-evac:smoke-demo-animate)")
    ("CAE 场景对比演示" "(at-evac:cae-demo)")
    ("暂停动画" "(at-evac:overlay-pause)")
    ("继续动画" "(at-evac:overlay-resume)")
    ("停止动画" "(at-evac:overlay-stop)")
    ("清除叠加层" "(at-evac:overlay-end)")
    ("清空网格缓存" "(at-evac:grid-clear-cache)")
    ("参数/假设说明" "(at-evac:help)"))))

(setq at-evac:*last* nil)
(setq at-evac:*last-anim-mode* nil)

;;; ---------------------------------------------------------------
;;; 参数与输入
;;; ---------------------------------------------------------------

(defun at-evac:param (params key default / hit)
  "取 params 字段，缺省返回 default。"
  "任意值"
  "(at-evac:param '((\"speed\" . 1.2)) \"speed\" 1.0)"
  (setq hit (assoc key params))
  (if hit (cdr hit) default))

(defun at-evac:num-param (params key default / v)
  "取数值参数，非数字回退 default。"
  "实数"
  "(at-evac:num-param params \"speed\" 1.2)"
  (setq v (at-evac:param params key default))
  (if (numberp v) v default))

(defun at-evac:ceil-people (x)
  "人数向上取整（正数）。"
  "整数"
  "(at-evac:ceil-people 3.1) => 4"
  (if (numberp x) (fix (+ x 0.999)) 0))

(defun at-evac:room-area (e units / obj a)
  "闭合图元面积（m²）；失败 nil。"
  "实数或 nil"
  "(at-evac:room-area room 1000.0)"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (or (null obj) (vl-catch-all-error-p obj))
      nil
    (progn
      (setq a (vl-catch-all-apply 'vla-get-Area (list obj)))
      (if (and (numberp a) (> a 0.0) (numberp units) (> units 0.0))
          (/ a (* units units))
        nil))))

(defun at-evac:room-centroid (e / ed pts pair n)
  "闭合图元顶点平均点；失败 nil。"
  "点或 nil"
  "(at-evac:room-centroid room)"
  (setq ed (entget e) pts nil)
  (foreach pair ed
    (if (= (car pair) 10) (setq pts (cons (cdr pair) pts))))
  (setq n (length pts))
  (if (= n 0)
      nil
    (list (/ (apply '+ (mapcar 'car pts)) (float n))
          (/ (apply '+ (mapcar 'cadr pts)) (float n))
          0.0)))

(defun at-evac:normalize-exits (exits cap / res x p nm cap2 i)
  "把出口点/ alist 统一成 (name point capacity) 表。"
  "alist 或 nil"
  "(at-evac:normalize-exits exits 1.3)"
  (setq res nil i 0)
  (foreach x exits
    (setq p nil nm nil cap2 nil)
    (cond
      ((and (listp x) (listp (car x)) (assoc "point" x))
       (setq p (cdr (assoc "point" x))
             nm (cdr (assoc "name" x))
             cap2 (cdr (assoc "capacity" x))))
      ((and (listp x) (numberp (car x))) (setq p x))
      (t nil))
    (if (and p (listp p))
        (setq res (append res
                          (list (list (cons "name"
                                            (if (and nm (stringp nm) (/= nm ""))
                                                nm
                                              (strcat "E" (itoa (1+ i)))))
                                      (cons "point" p)
                                      (cons "capacity"
                                            (if (and (numberp cap2) (> cap2 0.0))
                                                cap2 cap)))))))
    (setq i (1+ i)))
  res)

(defun at-evac:normalize-sources (sources density units
                                  / res x p room cnt den area i)
  "把人员源统一成 (point count roomp) 表；房间缺人数时按密度估算。"
  "alist 或 nil"
  "(at-evac:normalize-sources sources 0.5 1000.0)"
  (setq res nil i 0)
  (foreach x sources
    (setq p nil room nil cnt nil den nil)
    (cond
      ((and (listp x) (listp (car x)) (assoc "room" x))
       (setq room (cdr (assoc "room" x))
             cnt (cdr (assoc "count" x))
             den (cdr (assoc "density" x)))
       (setq p (at-evac:room-centroid room))
       (if (and (null (numberp cnt)) room)
           (progn
             (setq area (at-evac:room-area room units))
             (if area
                 (setq cnt (at-evac:ceil-people
                            (* area (if (and (numberp den) (> den 0.0))
                                        den density))))))))
      ((and (listp x) (listp (car x)) (assoc "point" x))
       (setq p (cdr (assoc "point" x))
             cnt (cdr (assoc "count" x))))
      ((and (listp x) (numberp (car x)))
       (setq p x)))
    (if (and p (numberp cnt) (> cnt 0))
        (setq res (append res (list (list (cons "point" p)
                                          (cons "count" (at-evac:ceil-people cnt))
                                          (cons "room" room))))))
    (setq i (1+ i)))
  res)

(defun at-evac:validate-input (params / units density speed pre cap
                               network exits sources tol attach maxa th
                               mode edgecap dt max-time boundary obstacles
                               grid-size grid-max-cells density-limit
                               density-factor grid-dt cell-capacity
                               pre-spread smoke smoke-zones smoke-source
                               record-history)
  "校验并补默认参数；无效返回 nil 并 princ 原因。"
  "alist 或 nil"
  "(at-evac:validate-input params)"
  (setq units (at-evac:num-param params "units" (@:get-config '@evac:units-per-meter))
        density (at-evac:num-param params "density" (@:get-config '@evac:density))
        speed (at-evac:num-param params "speed" (@:get-config '@evac:speed))
        pre (at-evac:num-param params "pre-move" (@:get-config '@evac:pre-move))
        cap (at-evac:num-param params "exit-capacity" (@:get-config '@evac:exit-capacity))
        tol (at-evac:num-param params "tol" (@:get-config '@evac:node-tol))
        attach (at-evac:num-param params "attach-tol" (@:get-config '@evac:attach-tol))
        maxa (at-evac:num-param params "max-agents" (@:get-config '@evac:max-agents))
        th (at-evac:num-param params "queue-threshold" (@:get-config '@evac:queue-threshold))
        mode (at-evac:param params "mode" (@:get-config '@evac:mode))
        edgecap (at-evac:num-param params "edge-capacity"
                                   (@:get-config '@evac:edge-capacity))
        dt (at-evac:num-param params "step-dt" (@:get-config '@evac:step-dt))
        max-time (at-evac:num-param params "max-time" (@:get-config '@evac:max-time))
        boundary (at-evac:ent-list (at-evac:param params "boundary" nil))
        obstacles (at-evac:ent-list (at-evac:param params "obstacles" nil))
        grid-size (at-evac:num-param params "grid-size"
                                     (@:get-config '@evac:grid-size))
        grid-max-cells (at-evac:num-param
                        params "grid-max-cells"
                        (@:get-config '@evac:grid-max-cells))
        density-limit (at-evac:num-param
                       params "density-limit"
                       (@:get-config '@evac:density-limit))
        density-factor (at-evac:num-param
                        params "density-factor"
                        (@:get-config '@evac:density-factor))
        grid-dt (at-evac:num-param params "grid-dt"
                                   (@:get-config '@evac:grid-dt))
        cell-capacity (at-evac:num-param
                       params "cell-capacity"
                       (@:get-config '@evac:cell-capacity))
        pre-spread (at-evac:num-param
                    params "pre-move-spread"
                    (@:get-config '@evac:pre-move-spread))
        smoke (at-evac:param params "smoke" nil)
        smoke-zones (at-evac:param params "smoke-zones" nil)
        smoke-source (at-evac:param params "smoke-source" nil)
        record-history (at-evac:param params "record-history"
                                      (@:get-config '@evac:record-history))
        network (at-evac:ent-list (at-evac:param params "network" nil))
        exits (at-evac:normalize-exits (at-evac:param params "exits" nil) cap)
        sources (at-evac:normalize-sources (at-evac:param params "sources" nil)
                                           density units))
  (cond
    ((and (= mode "grid") (null boundary))
     (princ "\nat-evac: grid 模式未提供边界 boundary。") nil)
    ((and (/= mode "grid") (null network))
     (princ "\nat-evac: 未提供网络。") nil)
    ((null exits) (princ "\nat-evac: 未提供有效出口。") nil)
    ((null sources) (princ "\nat-evac: 未提供有效人员源。") nil)
    ((or (not (numberp units)) (<= units 0.0))
     (princ "\nat-evac: 单位换算无效。") nil)
    ((or (not (numberp speed)) (<= speed 0.0))
     (princ "\nat-evac: 速度无效。") nil)
    ((or (not (numberp pre)) (< pre 0.0))
     (princ "\nat-evac: 预动作时间无效。") nil)
    ((or (not (numberp cap)) (<= cap 0.0))
     (princ "\nat-evac: 出口能力无效。") nil)
    ((or (not (numberp maxa)) (<= maxa 0.0))
     (princ "\nat-evac: 最大人数无效。") nil)
    ((not (member mode '("event" "step" "grid")))
     (princ "\nat-evac: mode 须为 event/step/grid。") nil)
    ((or (not (numberp edgecap)) (< edgecap 0.0))
     (princ "\nat-evac: 边容量无效。") nil)
    ((or (not (numberp dt)) (<= dt 0.0))
     (princ "\nat-evac: 时间步长无效。") nil)
    ((or (not (numberp max-time)) (<= max-time 0.0))
     (princ "\nat-evac: 最大仿真时间无效。") nil)
    ((or (not (numberp grid-size)) (<= grid-size 0.0))
     (princ "\nat-evac: 网格尺寸无效。") nil)
    ((or (not (numberp grid-max-cells)) (<= grid-max-cells 0.0))
     (princ "\nat-evac: 网格单元上限无效。") nil)
    ((or (not (numberp grid-dt)) (<= grid-dt 0.0))
     (princ "\nat-evac: 网格时间步无效。") nil)
    ((or (not (numberp cell-capacity)) (< cell-capacity 1.0))
     (princ "\nat-evac: 单元人数上限无效。") nil)
    ((or (not (numberp pre-spread)) (< pre-spread 0.0))
     (princ "\nat-evac: 预动作离散范围无效。") nil)
    ((not (at-evac:smoke-valid-p smoke smoke-zones))
     (princ "\nat-evac: 烟雾数据格式无效。") nil)
    (t
     (list (cons "network" network)
           (cons "exits" exits)
           (cons "sources" sources)
           (cons "units" units)
           (cons "density" density)
           (cons "speed" speed)
           (cons "pre-move" pre)
           (cons "exit-capacity" cap)
           (cons "tol" tol)
           (cons "attach-tol" attach)
           (cons "max-agents" maxa)
           (cons "queue-threshold" th)
           (cons "mode" mode)
           (cons "edge-capacity" edgecap)
           (cons "step-dt" dt)
           (cons "max-time" max-time)
           (cons "boundary" boundary)
           (cons "obstacles" obstacles)
           (cons "grid-size" grid-size)
           (cons "grid-max-cells" grid-max-cells)
           (cons "density-limit" density-limit)
           (cons "density-factor" density-factor)
           (cons "grid-dt" grid-dt)
           (cons "cell-capacity" cell-capacity)
           (cons "pre-move-spread" pre-spread)
           (cons "smoke" smoke)
           (cons "smoke-zones" smoke-zones)
           (cons "smoke-source" smoke-source)
           (cons "record-history" record-history)))))

;;; ---------------------------------------------------------------
;;; 挂接
;;; ---------------------------------------------------------------

(defun at-evac:attach-exits (graph exits tol / res x near name cap)
  "出口挂最近节点；超出容差的出口跳过并提示。"
  "alist 或 nil"
  "(at-evac:attach-exits graph exits 100.0)"
  (setq res nil)
  (foreach x exits
    (setq name (cdr (assoc "name" x))
          cap (cdr (assoc "capacity" x))
          near (at-evac:nearest-node graph (cdr (assoc "point" x))))
    (if (and near (<= (cdr near) tol))
        (setq res (append res (list (list (cons "name" name)
                                          (cons "node" (car near))
                                          (cons "capacity" cap)
                                          (cons "dist" (cdr near))))))
      (princ (strcat "\nat-evac: 出口 " (if name name "") " 未挂接网络。"))))
  res)

(defun at-evac:attach-sources (graph sources tol
                                / valid invalid x near)
  "人员源挂最近节点；返回 valid/invalid 两个表。"
  "alist"
  "(at-evac:attach-sources graph sources 100.0)"
  (setq valid nil invalid nil)
  (foreach x sources
    (setq near (at-evac:nearest-node graph (cdr (assoc "point" x))))
    (if (and near (<= (cdr near) tol))
        (setq valid (append valid (list (list (cons "point" (cdr (assoc "point" x)))
                                             (cons "count" (cdr (assoc "count" x)))
                                             (cons "room" (cdr (assoc "room" x)))
                                             (cons "node" (car near))
                                             (cons "dist" (cdr near))))))
      (setq invalid (append invalid (list (list (cons "point" (cdr (assoc "point" x)))
                                                (cons "count" (cdr (assoc "count" x)))
                                                (cons "reason" "未挂接网络")))))))
  (list (cons "valid" valid) (cons "invalid" invalid)))

;;; ---------------------------------------------------------------
;;; 仿真
;;; ---------------------------------------------------------------

(defun at-evac:ai-simulate (params
                            / norm graph ex dij srcres valid invalid
                            total unrea agents id src node d exidx exinfo
                            exdist path len speed pre units assumptions
                            res rows src-index room-est i mode edgecap dt
                            max-time unfinished resstep)
  "AI 入口：疏散仿真（网络+出口排队），返回结果 alist 或 nil。
params 键：network / exits / sources / speed / pre-move / units / tol /
attach-tol / exit-capacity / density / max-agents / queue-threshold。"
  "alist 或 nil"
  "(at-evac:ai-simulate '((\"network\" . ents) (\"exits\" . ex)
   (\"sources\" . src) (\"speed\" . 1.2) (\"pre-move\" . 0)))"
  (setq norm (at-evac:validate-input params))
  (if (null norm)
      nil
    (if (= (cdr (assoc "mode" norm)) "grid")
        (at-evac:ai-simulate-grid norm)
      (progn
      (setq graph (at-evac:build-graph (cdr (assoc "network" norm))
                                       (cdr (assoc "tol" norm))))
      (if (null graph)
          (progn (princ "\nat-evac: 网络为空或曲线无效。") nil)
        (progn
          (setq ex (at-evac:attach-exits
                    graph (cdr (assoc "exits" norm))
                    (cdr (assoc "attach-tol" norm))))
          (if (null ex)
              (progn (princ "\nat-evac: 没有可用出口。") nil)
            (progn
              (setq dij (at-evac:dist-to-exits graph ex))
              (setq srcres (at-evac:attach-sources
                            graph (cdr (assoc "sources" norm))
                            (cdr (assoc "attach-tol" norm)))
                    valid (cdr (assoc "valid" srcres))
                    invalid (cdr (assoc "invalid" srcres)))
              (setq total 0 unrea 0)
              (foreach src valid
                (setq total (+ total (cdr (assoc "count" src)))))
              (foreach src invalid
                (setq total (+ total (cdr (assoc "count" src)))
                      unrea (+ unrea (cdr (assoc "count" src)))))
              (if (> total (cdr (assoc "max-agents" norm)))
                  (progn
                    (princ (strcat "\nat-evac: 人数 " (itoa total)
                                   " 超过上限 " (itoa (cdr (assoc "max-agents" norm)))))
                    nil)
                (progn
                  (setq speed (cdr (assoc "speed" norm))
                        pre (cdr (assoc "pre-move" norm))
                        units (cdr (assoc "units" norm))
                        mode (cdr (assoc "mode" norm))
                        edgecap (cdr (assoc "edge-capacity" norm))
                        dt (cdr (assoc "step-dt" norm))
                        max-time (cdr (assoc "max-time" norm))
                        agents nil
                        id 0
                        src-index 0
                        room-est nil)
                  (foreach src valid
                    (setq node (cdr (assoc "node" src))
                          d (cdr (assoc "dist" src))
                          exidx (cdr (assoc node (cdr (assoc "exit" dij))))
                          exinfo (if (numberp exidx) (nth exidx ex) nil))
                    (setq exdist (if exinfo (cdr (assoc "dist" exinfo)) nil))
                    (if (or (null exinfo) (null exdist))
                        (setq unrea (+ unrea (cdr (assoc "count" src))))
                      (progn
                        (setq path (at-evac:path-nodes dij node)
                              len (/ (+ (cdr (assoc node (cdr (assoc "dist" dij))))
                                        d exdist)
                                     units)
                              i 0)
                        (if (cdr (assoc "room" src)) (setq room-est T))
                        (while (< i (cdr (assoc "count" src)))
                          (setq agents (append
                                        agents
                                        (list (list (cons "id" id)
                                                    (cons "source" src-index)
                                                    (cons "node" node)
                                                    (cons "exit" exidx)
                                                    (cons "exit-name"
                                                          (cdr (assoc "name" exinfo)))
                                                    (cons "length" len)
                                                    (cons "path" path)
                                                    (cons "start-point"
                                                          (cdr (assoc "point" src)))
                                                    (cons "start-dist" (/ d units))
                                                    (cons "arrival"
                                                          (+ pre
                                                             (if (> (cdr (assoc "pre-move-spread" norm)) 0.0)
                                                                 (* (cdr (assoc "pre-move-spread" norm))
                                                                    (/ (rem id 100) 100.0))
                                                               0.0)
                                                             (/ len speed)))))))
                          (setq id (1+ id) i (1+ i)))))
                    (setq src-index (1+ src-index)))
                  (if (and (= mode "step") (> edgecap 0.0))
                      (setq res (at-evac:run-step
                                 agents graph ex units speed pre edgecap
                                 dt max-time
                                 (cdr (assoc "queue-threshold" norm))))
                    (setq res (at-evac:run-queues
                               agents ex
                               (cdr (assoc "queue-threshold" norm)))))
                  (if (null res)
                      (progn (princ "\nat-evac: 仿真失败。") nil)
                    (progn
                  (setq unfinished
                        (if (numberp (cdr (assoc "unfinished" res)))
                            (cdr (assoc "unfinished" res)) 0))
                  (setq assumptions
                        (list (strcat "速度 " (at-evac:fmt speed) " m/s")
                              (strcat "预动作 " (at-evac:fmt pre) " s")
                              (strcat "出口能力 " (at-evac:fmt
                                                  (cdr (assoc "exit-capacity" norm)))
                                      " 人/s")
                              (strcat "单位 " (at-evac:fmt units) " /m")
                              (if (= mode "step")
                                  (strcat "模式 step，边容量 "
                                          (at-evac:fmt edgecap) " 人/s")
                                "模式 event（出口排队）")
                              "方案级自检，非认证模型"))
                  (if room-est
                      (setq assumptions
                            (append assumptions (list "部分房间人数按密度估算"))))
                  (if (> (cdr (assoc "pre-move-spread" norm)) 0.0)
                      (setq assumptions
                            (append assumptions
                                    (list (strcat "预动作离散 0~"
                                                  (at-evac:fmt
                                                   (cdr (assoc "pre-move-spread" norm)))
                                                  " s")))))
                  (setq rows
                        (list (list "指标" "数值" "说明")
                              (list "总人数" (itoa total) "")
                              (list "已疏散" (itoa (cdr (assoc "evacuated" res))) "")
                              (list "不可达" (itoa unrea) "无路径或未挂接")
                              (list "总疏散时间(s)"
                                    (at-evac:fmt (cdr (assoc "evac-time" res))) "")
                              (list "平均时间(s)"
                                    (at-evac:fmt (cdr (assoc "avg-time" res))) "")
                              (list "中位时间(s)"
                                    (at-evac:fmt (cdr (assoc "median-time" res))) "")
                              (list "最大队列(人)"
                                    (itoa (cdr (assoc "max-queue" res))) "")))
                  (if (> unfinished 0)
                      (setq rows (append rows
                                         (list (list "未完成"
                                                     (itoa unfinished)
                                                     "达到最大仿真时间")))))
                  (foreach src (cdr (assoc "per-exit" res))
                    (setq rows (append rows
                                       (list (list (strcat "出口 " (car src))
                                                   (itoa (cadr src))
                                                   (strcat "清空 "
                                                           (at-evac:fmt (caddr src))
                                                           "s，队列 "
                                                           (itoa (nth 3 src))))))))
                  (setq res (append res
                                    (list (cons "total" total)
                                          (cons "unreachable-count" unrea)
                                          (cons "unreachable"
                                                (append (cdr (assoc "invalid" srcres))
                                                        nil))
                                          (cons "rows" rows)
                                          (cons "assumptions" assumptions)
                                          (cons "graph" graph)
                                          (cons "exits" ex)
                                          (cons "units" units)
                                          (cons "speed" speed)
                                          (cons "pre-move" pre)
                                          (cons "mode" mode)
                                          (cons "edge-capacity" edgecap)
                                          (cons "pre-move-spread"
                                                (cdr (assoc "pre-move-spread" norm)))
                                          (cons "unfinished" unfinished))))
                        (setq at-evac:*last* res)
                        res))))))))))))

;;; ---------------------------------------------------------------
;;; 报告/CSV
;;; ---------------------------------------------------------------

(defun at-evac:report-rows (result)
  "取结果中的汇总二维表。"
  "二维表或 nil"
  "(at-evac:report-rows result)"
  (if result (cdr (assoc "rows" result)) nil))

(defun at-evac:print-result (result / row line x pair)
  "命令行打印仿真摘要。"
  "nil"
  "(at-evac:print-result result)"
  (if result
      (progn
        (princ "\n=== 疏散仿真（方案级自检，非认证模型）===")
        (princ (strcat "\n  总人数 " (itoa (cdr (assoc "total" result)))
                       "，已疏散 " (itoa (cdr (assoc "evacuated" result)))
                       "，不可达 " (itoa (cdr (assoc "unreachable-count" result)))
                       (if (and (numberp (cdr (assoc "unfinished" result)))
                                (> (cdr (assoc "unfinished" result)) 0))
                           (strcat "，未完成 " (itoa (cdr (assoc "unfinished" result))))
                         "")
                       "，总时间 " (at-evac:fmt (cdr (assoc "evac-time" result))) "s"))
        (foreach row (cdr (assoc "rows" result))
          (setq line "")
          (foreach x row
            (setq line (strcat line (if (= line "") "" " | ") (if x x ""))))
          (princ (strcat "\n  " line)))
        (foreach pair (cdr (assoc "bottlenecks" result))
          (princ (strcat "\n  [瓶颈] " (car pair) " " (cadr pair)
                         " " (itoa (caddr pair)))))
        (foreach pair (cdr (assoc "assumptions" result))
          (princ (strcat "\n  假设：" pair))))
    (princ "\nat-evac: 无仿真结果。"))
  (princ))

(defun at-evac:csv-cell (x / s)
  "CSV 单元格转义。"
  "字符串"
  "(at-evac:csv-cell \"a,b\") => \"a，b\""
  (setq s (at-evac:fmt x))
  (while (vl-string-search "," s) (setq s (vl-string-subst "，" "," s)))
  (while (vl-string-search "\"" s) (setq s (vl-string-subst "”" "\"" s)))
  (while (vl-string-search "\n" s) (setq s (vl-string-subst " " "\n" s)))
  s)

(defun at-evac:simulate-csv (params file / res rows a)
  "仿真并写 CSV（汇总 + 每人明细）；成功返回路径。"
  "字符串或 nil"
  "(at-evac:simulate-csv params \"d:/evac.csv\")"
  (setq res (at-evac:ai-simulate params))
  (if (or (null res) (null file) (= file ""))
      (progn (princ "\nat-evac: 无结果或路径为空。") nil)
    (progn
      (setq rows (append (cdr (assoc "rows" res)) (list (list ""))))
      (setq rows (append rows
                         (list (list "编号" "源" "出口" "路径长度(m)"
                                     "到达(s)" "开始服务(s)" "完成(s)" "等待(s)"))))
      (foreach a (cdr (assoc "agents" res))
        (setq rows (append rows
                           (list (list (cdr (assoc "id" a))
                                       (cdr (assoc "source" a))
                                       (cdr (assoc "exit-name" a))
                                       (at-evac:fmt (cdr (assoc "length" a)))
                                       (at-evac:fmt (cdr (assoc "arrival" a)))
                                       (at-evac:fmt (cdr (assoc "start" a)))
                                       (at-evac:fmt (cdr (assoc "exit-time" a)))
                                       (at-evac:fmt (cdr (assoc "wait" a))))))))
      (at-evac:csv-save rows file))))

(defun at-evac:csv-save (rows file / fp row)
  "二维表写 CSV（UTF-8，无 BOM）。"
  "字符串或 nil"
  "(at-evac:csv-save rows \"d:/evac.csv\")"
  (if (or (null rows) (null file) (= file ""))
      (progn (princ "\nat-evac: 无数据或路径为空。") nil)
    (progn
      (setq fp (open file "w"))
      (if (null fp)
          (progn (princ (strcat "\nat-evac: 无法写入 " file)) nil)
        (progn
          (foreach row rows
            (write-line
             (at-evac:join (mapcar 'at-evac:csv-cell row) ",") fp))
          (close fp)
          (princ (strcat "\nat-evac: 已写入 " file))
          file)))))

(defun at-evac:join (lst sep / s x)
  "字符串表用分隔符拼接。"
  "字符串"
  "(at-evac:join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") (if x x "") (strcat s sep (if x x "")))))
  s)

;;; ---------------------------------------------------------------
;;; 交互
;;; ---------------------------------------------------------------

(defun at-evac:help ()
  "命令行打印参数/假设/限制。"
  "nil"
  "(at-evac:help)"
  (princ "\nat-evac: 方案级疏散自检（网络/网格 + 出口排队 + 简化烟雾），非认证模型。")
  (princ "\n参数：network / exits / sources / speed / pre-move / units / tol /")
  (princ "\n      attach-tol / exit-capacity / density / max-agents / queue-threshold")
  (princ "\n出口：(点) 或 ((\"name\" . \"E1\") (\"point\" . pt) (\"capacity\" . 1.3))")
  (princ "\n人员源：(点+人数) 或 ((\"room\" . ename) (\"count\" . 30) [(\"density\" . 0.5)])")
  (princ "\n入口：at-evac:ai-simulate / at-evac:simulate / at-evac:simulate-csv")
  (princ "\n限制：单层平面；不建模 CFD/双向耦合/火灾增长/行为/楼梯/电梯；参数需标定。")
  (princ "\ngrid 模式：boundary/obstacles/grid-size；同布局重复运行会复用网格缓存。")
  (princ "\n烟雾：smoke-zones / smoke / smoke-source；动画：smoke-demo-animate（定时器异步）。")
  (princ "\n动画控制：overlay-pause/resume/stop/end；状态：overlay-status。")
  (princ "\nAutoCAD 2021-2024 可加载 C# 瞬态叠加层；其它平台自动回退实体+REGEN。")
  (princ))

(defun at-evac:simulate (/ ss exits sources p cap cnt done
                          speed pre params res file)
  "交互命令：选网络/出口/人员源，运行并打印，可选 CSV。"
  "结果 alist 或 nil"
  "(at-evac:simulate)"
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,ARC"))))
  (if (null ss)
      (progn (princ "\nat-evac: 未选择网络。") nil)
    (progn
      (setq exits nil done nil)
      (while (not done)
        (setq p (getpoint "\n出口点（回车结束）："))
        (if p
            (progn
              (setq cap (getreal "\n出口能力 <1.3> 人/s："))
              (if (or (null cap) (<= cap 0.0)) (setq cap 1.3))
              (setq exits (append exits
                                  (list (list (cons "point" p)
                                              (cons "capacity" cap))))))
          (setq done T)))
      (setq sources nil done nil)
      (while (not done)
        (setq p (getpoint "\n人员源点（回车结束）："))
        (if p
            (progn
              (setq cnt (getint "\n人数 <10>："))
              (if (or (null cnt) (<= cnt 0)) (setq cnt 10))
              (setq sources (append sources
                                    (list (list (cons "point" p)
                                                (cons "count" cnt))))))
          (setq done T)))
      (setq speed (getreal "\n速度 m/s <1.2>："))
      (if (or (null speed) (<= speed 0.0)) (setq speed 1.2))
      (setq pre (getreal "\n预动作时间 s <60>："))
      (if (or (null pre) (< pre 0.0)) (setq pre 60.0))
      (setq params (list (cons "network" (at-evac:ent-list ss))
                         (cons "exits" exits)
                         (cons "sources" sources)
                         (cons "speed" speed)
                         (cons "pre-move" pre)))
      (setq res (at-evac:ai-simulate params))
      (at-evac:print-result res)
      (if res
          (progn
            (setq file (getfiled "保存疏散 CSV（取消=不保存）"
                                 "evac" "csv" 1))
            (if (and file (/= file ""))
                (at-evac:simulate-csv params file))))
      res)))

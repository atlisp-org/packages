;;; ============================================================
;;; at-evac/draw.lsp — 疏散仿真可视化（E2）
;;; 静态人员标记、按时间快照、动画、汇总文字。
;;; 动画为交互功能，AI 入口不调用；人员上限由 @evac:draw-limit 控制。
;;; ============================================================
(vl-load-com)

(@:define-config '@evac:draw-layer "0" "疏散可视化图层")
(@:define-config '@evac:draw-radius 100.0 "人员标记半径（图形单位）")
(@:define-config '@evac:draw-color "1" "人员标记颜色 ACI；nil=按出口")

(defun at-evac:erase (enames / n)
  "删除图元表（忽略已删除）。"
  "整数"
  "(at-evac:erase enames)"
  (setq n 0)
  (foreach e enames
    (if (and e (entget e)) (progn (entdel e) (setq n (1+ n)))))
  n)

(defun at-evac:node-pt (graph nid / hit)
  "取节点坐标。"
  "点或 nil"
  "(at-evac:node-pt graph 0)"
  (setq hit (assoc nid (cdr (assoc "nodes" graph))))
  (if hit (list (cadr hit) (caddr hit) 0.0) nil))

(defun at-evac:path-position (graph path dist units / pt p1 p2 seg rem)
  "沿路径节点走 dist 米后的点；超出返回末节点。"
  "点或 nil"
  "(at-evac:path-position graph path 10.0)"
  (if (or (null path) (null graph))
      nil
    (progn
      (setq rem dist pt (at-evac:node-pt graph (car path)))
      (setq p1 (car path) path (cdr path))
      (while (and path (> rem 0.0))
        (setq p2 (car path)
              seg (/ (at-evac:pt-dist (at-evac:node-pt graph p1)
                                      (at-evac:node-pt graph p2))
                     units))
        (if (<= rem seg)
            (progn
              (setq pt (polar (at-evac:node-pt graph p1)
                              (angle (at-evac:node-pt graph p1)
                                     (at-evac:node-pt graph p2))
                              (* rem units)))
              (setq rem 0.0))
          (progn
            (setq rem (- rem seg)
                  pt (at-evac:node-pt graph p2)
                  p1 p2
                  path (cdr path)))))
      pt)))

(defun at-evac:agent-position (result agent tt
                               / pre speed units start startd dist arrival
                               path exit-time hit)
  "人员在时间 t 的位置；已疏散返回 nil。"
  "点或 nil"
  "(at-evac:agent-position result agent 10.0)"
  (if (and (assoc "grid" result)
           (numberp (cdr (assoc "cell" agent))))
      (if (and (numberp (cdr (assoc "exit-time" agent)))
               (numberp tt)
               (>= tt (cdr (assoc "exit-time" agent))))
          nil
        (if (cdr (assoc "hist" agent))
            (progn
              (setq hit nil)
              (foreach pair (cdr (assoc "hist" agent))
                (if (and (null hit) (numberp (car pair))
                         (numberp tt) (<= (car pair) tt))
                    (setq hit pair)))
              (if hit
                  (at-evac:grid-cell-xy (cdr (assoc "grid" result))
                                        (cdr hit))
                (at-evac:grid-cell-xy (cdr (assoc "grid" result))
                                      (cdr (assoc "cell" agent)))))
          (at-evac:grid-cell-xy (cdr (assoc "grid" result))
                                (cdr (assoc "cell" agent)))))
  (progn
  (setq pre (cdr (assoc "pre-move" result))
        speed (cdr (assoc "speed" result))
        units (cdr (assoc "units" result))
        start (cdr (assoc "start-point" agent))
        startd (cdr (assoc "start-dist" agent))
        arrival (cdr (assoc "arrival" agent))
        exit-time (cdr (assoc "exit-time" agent))
        path (cdr (assoc "path" agent)))
  (cond
    ((or (null tt) (< tt pre)) start)
    ((and (numberp exit-time) (>= tt exit-time)) nil)
    ((and (numberp arrival) (>= tt arrival))
     (if path (at-evac:node-pt (cdr (assoc "graph" result)) (car (reverse path))) start))
    (t
     (setq dist (* speed (- tt pre)))
     (if (<= dist (if (numberp startd) startd 0.0))
         (if (and start path)
             (polar start
                    (angle start (at-evac:node-pt (cdr (assoc "graph" result))
                                                  (car path)))
                    (* dist units))
           start)
       (at-evac:path-position (cdr (assoc "graph" result))
                              path
                              (- dist (if (numberp startd) startd 0.0))
                              units)))))))

(defun at-evac:make-circle (pt r layer color / dxf)
  "画人员圆点。"
  "ename 或 nil"
  "(at-evac:make-circle '(0 0 0) 100.0 \"0\" 1)"
  (setq dxf (list (cons 0 "CIRCLE") (cons 8 layer) (cons 10 pt)
                  (cons 40 r) (if color (cons 62 color))))
  (entmakex (vl-remove nil dxf)))

(defun at-evac:draw-agents (result tt opts
                            / layer r color-by graph color n step i enames en)
  "在时间 tt 画人员标记；tt=nil 用开始时刻。opts 支持 layer/radius/color。
返回 ename 表。"
  "ename 表或 nil"
  "(at-evac:draw-agents result 30.0 nil)"
  (if (null result)
      (progn (princ "\nat-evac: 无仿真结果。") nil)
    (progn
      (setq layer (if (and opts (cdr (assoc "layer" opts)))
                      (cdr (assoc "layer" opts))
                    (@:get-config '@evac:draw-layer))
            r (if (and opts (numberp (cdr (assoc "radius" opts))))
                  (cdr (assoc "radius" opts))
                (@:get-config '@evac:draw-radius))
            color-by (if (and opts (cdr (assoc "color" opts)))
                         (cdr (assoc "color" opts))
                       (@:get-config '@evac:draw-color))
            graph (cdr (assoc "graph" result))
            n (length (cdr (assoc "agents" result)))
            step (if (and (> n (@:get-config '@evac:draw-limit)))
                     (fix (+ (/ (float n) (@:get-config '@evac:draw-limit)) 0.999))
                   1)
            i 0 enames nil)
      (foreach a (cdr (assoc "agents" result))
        (if (= (rem i step) 0)
            (progn
              (setq en (at-evac:agent-position
                        result a
                        (if tt tt (cdr (assoc "pre-move" result)))))
              (if en
                  (progn
                    (setq color (if (numberp color-by)
                                    color-by
                                  (nth (rem (cdr (assoc "exit" a)) 7)
                                       '(1 2 3 4 5 6 7))))
                    (setq enames (cons (at-evac:make-circle en r layer color)
                                       enames))))))
        (setq i (1+ i)))
      (reverse enames))))

(defun at-evac:draw-grid (result opts / grid walk nx ny step total n iy ix
                          enames d)
  "绘制网格距离场采样点（颜色按距离分档）；返回 ename 表。"
  "ename 表或 nil"
  "(at-evac:draw-grid result nil)"
  (if (or (null result) (null (assoc "grid" result)))
      (progn (princ "\nat-evac: 无网格结果。") nil)
    (progn
      (setq grid (cdr (assoc "grid" result))
            walk (cdr (assoc "walk" grid))
            nx (cdr (assoc "nx" grid))
            ny (cdr (assoc "ny" grid))
            iy 0 total 0)
      (foreach row walk
        (foreach x row (if (= 1 x) (setq total (1+ total)))))
      (setq step (if (> total (@:get-config '@evac:draw-limit))
                     (fix (+ (/ (float total) (@:get-config '@evac:draw-limit))
                             0.999))
                   1)
            enames nil iy 0)
      (while (< iy ny)
        (setq ix 0)
        (while (< ix nx)
          (if (and (= 1 (at-evac:grid-get grid "walk" iy ix))
                   (= 0 (rem (+ (* iy nx) ix) step)))
              (progn
                (setq d (at-evac:grid-get grid "dist" iy ix)
                      d (if (numberp d) (min 6 (fix (/ d 60.0))) 6))
                (setq enames
                      (cons (at-evac:make-circle
                             (at-evac:grid-cell-xy grid (+ (* iy nx) ix))
                             (* 0.12 (cdr (assoc "cs" grid)))
                             (@:get-config '@evac:draw-layer)
                             (1+ d))
                            enames))))
          (setq ix (1+ ix)))
        (setq iy (1+ iy)))
      (reverse enames))))

(defun at-evac:draw-smoke (result tt opts / grid smoke slice vrows crows
                           trows nx ny step iy ix vis co temp n i enames c
                           limit)
  "绘制时间 tt 的烟雾网格采样点（颜色按严重度）；返回 ename 表。"
  "ename 表或 nil"
  "(at-evac:draw-smoke result 30.0 nil)"
  (if (or (null result) (null (assoc "grid" result))
          (null (assoc "smoke" result)))
      (progn (princ "\nat-evac: 无烟雾/网格结果。") nil)
    (progn
      (setq grid (cdr (assoc "grid" result))
            smoke (cdr (assoc "smoke" result))
            slice (at-evac:smoke-slice smoke tt))
      (if (null slice)
          nil
        (progn
          (setq vrows (cdr (assoc "visibility" slice))
                crows (cdr (assoc "co" slice))
                trows (cdr (assoc "temp" slice))
                nx (cdr (assoc "nx" grid))
                ny (cdr (assoc "ny" grid))
                n 0 iy 0)
          ;; 统计有效烟雾单元，决定采样步长
          (while (< iy ny)
            (setq ix 0)
            (while (< ix nx)
              (setq vis (if vrows (nth ix (nth iy vrows)) 999.0)
                    co (if crows (nth ix (nth iy crows)) 0.0)
                    temp (if trows (nth ix (nth iy trows)) 20.0))
              (if (or (< vis 999.0) (> co 0.0) (> temp 20.0))
                  (setq n (1+ n)))
              (setq ix (1+ ix)))
            (setq iy (1+ iy)))
          (setq limit (if (and opts (numberp (cdr (assoc "limit" opts))))
                          (cdr (assoc "limit" opts))
                        (@:get-config '@evac:draw-limit)))
          (setq step (if (> n limit)
                         (fix (+ (/ (float n) limit) 0.999))
                       1))
          (setq enames nil iy 0 i 0)
          (while (< iy ny)
            (setq ix 0)
            (while (< ix nx)
              (setq vis (if vrows (nth ix (nth iy vrows)) 999.0)
                    co (if crows (nth ix (nth iy crows)) 0.0)
                    temp (if trows (nth ix (nth iy trows)) 20.0))
              (if (and (or (< vis 999.0) (> co 0.0) (> temp 20.0))
                       (= 0 (rem i step)))
                  (progn
                    (setq c (cond ((or (< vis 2.0) (> temp 60.0)
                                       (> co 500.0)) 1)
                                  ((< vis 5.0) 2)
                                  ((< vis 10.0) 3)
                                  (t 4)))
                    (setq enames
                          (cons (at-evac:make-circle
                                 (at-evac:grid-cell-xy grid (+ (* iy nx) ix))
                                 (* 0.15 (cdr (assoc "cs" grid)))
                                 (@:get-config '@evac:draw-layer) c)
                                enames))))
              (setq ix (1+ ix) i (1+ i)))
            (setq iy (1+ iy)))
          (reverse enames))))))

(defun at-evac:draw-smoke-last (/ res tt)
  "交互：绘制最近一次结果在指定时间的烟雾。"
  "ename 表或 nil"
  "(at-evac:draw-smoke-last)"
  (setq res at-evac:*last*)
  (if res
      (progn
        (setq tt (getreal "\n烟雾时间(s) <0>："))
        (at-evac:draw-smoke res (if tt tt 0.0) nil))
    (progn (princ "\nat-evac: 请先运行仿真。") nil)))

(defun at-evac:overlay-dll (/ base)
  "返回 at-evac C# 叠加层 DLL；未安装/非 2021-2024 返回 nil。"
  "路径或 nil"
  "(at-evac:overlay-dll)"
  (if (null @::package-path)
      nil
    (progn
      (setq base (vl-catch-all-apply
                  (function (lambda ()
                              (@::package-path "at-evac"))) nil))
      (if (vl-catch-all-error-p base)
          nil
        (progn
          (setq base (findfile (strcat base
                                      "net/2021-2024/at-evac-AutoCAD.dll")))
          (if (null base)
              (setq base (findfile
                          "W:/atlisp/packages/at-evac/net/2021-2024/at-evac-AutoCAD.dll")))
          base)))))

(defun at-evac:overlay-available-p (/ dll r)
  "检测/加载 C# 瞬态叠加层；失败返回 nil。"
  "T 或 nil"
  "(at-evac:overlay-available-p)"
  (if (member (type at-evac-overlay-frame) '(SUBR USUBR EXRXSUBR))
      T
    (if at-evac:*overlay-tried*
        nil
      (progn
        (setq at-evac:*overlay-tried* T
              dll (at-evac:overlay-dll))
        (if (null dll)
            nil
          (progn
            (setq r (vl-catch-all-apply
                     (function (lambda () (command-s "_.NETLOAD" dll))) nil))
            (and (not (vl-catch-all-error-p r))
                 (member (type at-evac-overlay-frame) '(SUBR USUBR EXRXSUBR)))))))))

(defun at-evac:overlay-begin ()
  "开始 C# 瞬态叠加层；不可用时返回 nil（调用方回退到实体+REGEN）。"
  "T 或 nil"
  "(at-evac:overlay-begin)"
  (if (at-evac:overlay-available-p)
      (not (vl-catch-all-error-p
            (vl-catch-all-apply 'at-evac-overlay-begin nil)))
    nil))

(defun at-evac:overlay-end ()
  "结束 C# 瞬态叠加层。"
  "nil"
  "(at-evac:overlay-end)"
  (if (member (type at-evac-overlay-end) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-evac-overlay-end nil)
    nil)
  nil)

(defun at-evac:smoke-circles (result tt opts / grid smoke slice vrows crows
                              trows nx ny cs limit step iy ix n i vis co temp
                              c p circles)
  "返回时间 tt 的烟雾圆点表：(x y r color) ...。"
  "点表"
  "(at-evac:smoke-circles result 30.0 nil)"
  (if (or (null result) (null (assoc "grid" result))
          (null (assoc "smoke" result)))
      nil
    (progn
      (setq grid (cdr (assoc "grid" result))
            smoke (cdr (assoc "smoke" result))
            slice (at-evac:smoke-slice smoke tt))
      (if (null slice)
          nil
        (progn
          (setq vrows (cdr (assoc "visibility" slice))
                crows (cdr (assoc "co" slice))
                trows (cdr (assoc "temp" slice))
                nx (cdr (assoc "nx" grid))
                ny (cdr (assoc "ny" grid))
                cs (cdr (assoc "cs" grid))
                n 0 iy 0)
          (while (< iy ny)
            (setq ix 0)
            (while (< ix nx)
              (setq vis (if vrows (nth ix (nth iy vrows)) 999.0)
                    co (if crows (nth ix (nth iy crows)) 0.0)
                    temp (if trows (nth ix (nth iy trows)) 20.0))
              (if (or (< vis 999.0) (> co 0.0) (> temp 20.0))
                  (setq n (1+ n)))
              (setq ix (1+ ix)))
            (setq iy (1+ iy)))
          (setq limit (if (and opts (numberp (cdr (assoc "limit" opts))))
                          (cdr (assoc "limit" opts))
                        (@:get-config '@evac:draw-limit)))
          (setq step (if (> n limit) (fix (+ (/ (float n) limit) 0.999)) 1))
          (setq circles nil iy 0 i 0)
          (while (< iy ny)
            (setq ix 0)
            (while (< ix nx)
              (setq vis (if vrows (nth ix (nth iy vrows)) 999.0)
                    co (if crows (nth ix (nth iy crows)) 0.0)
                    temp (if trows (nth ix (nth iy trows)) 20.0))
              (if (and (or (< vis 999.0) (> co 0.0) (> temp 20.0))
                       (= 0 (rem i step)))
                  (progn
                    (setq c (cond ((or (< vis 2.0) (> temp 60.0)
                                       (> co 500.0)) 1)
                                  ((< vis 5.0) 2)
                                  ((< vis 10.0) 3)
                                  (t 4)))
                    (setq p (at-evac:grid-cell-xy grid (+ (* iy nx) ix))
                          circles
                          (cons (list (car p) (cadr p) (* 0.15 cs) c)
                                circles))))
              (setq ix (1+ ix) i (1+ i)))
            (setq iy (1+ iy)))
          (reverse circles))))))

(defun at-evac:agent-circles (result tt opts / r color-by n step i circles p
                              color)
  "返回时间 tt 的人员圆点表：(x y r color) ...。"
  "点表"
  "(at-evac:agent-circles result 30.0 nil)"
  (if (null result)
      nil
    (progn
      (setq r (if (and opts (numberp (cdr (assoc "radius" opts))))
                  (cdr (assoc "radius" opts))
                (@:get-config '@evac:draw-radius))
            color-by (if (and opts (cdr (assoc "color" opts)))
                         (cdr (assoc "color" opts))
                       (@:get-config '@evac:draw-color))
            n (length (cdr (assoc "agents" result)))
            step (if (and (> n (@:get-config '@evac:draw-limit)))
                     (fix (+ (/ (float n) (@:get-config '@evac:draw-limit))
                             0.999))
                   1)
            i 0 circles nil)
      (foreach a (cdr (assoc "agents" result))
        (if (= (rem i step) 0)
            (progn
              (setq p (at-evac:agent-position
                       result a
                       (if tt tt (cdr (assoc "pre-move" result)))))
              (if p
                  (progn
                    (setq color (if (numberp color-by)
                                    color-by
                                  (nth (rem (cdr (assoc "exit" a)) 7)
                                       '(1 2 3 4 5 6 7))))
                    (setq circles (cons (list (car p) (cadr p) r color)
                                        circles))))))
        (setq i (1+ i)))
      (reverse circles))))

(defun at-evac:overlay-flat (circles / flat)
  "把 (x y r color) 圆点表展平后推给 C#；无点也清空上一帧。"
  "T 或 nil"
  "(at-evac:overlay-flat circles)"
  (setq flat (if circles (apply 'append circles) nil))
  (if flat
      (not (vl-catch-all-error-p
            (vl-catch-all-apply 'at-evac-overlay-frame flat)))
    (not (vl-catch-all-error-p
          (vl-catch-all-apply 'at-evac-overlay-frame nil)))))

(defun at-evac:overlay-status (/ r)
  "返回 C# 叠加层状态：running/paused/done/active/inactive。"
  "字符串"
  "(at-evac:overlay-status)"
  (if (member (type at-evac-overlay-status) '(SUBR USUBR EXRXSUBR))
      (progn
        (setq r (vl-catch-all-apply 'at-evac-overlay-status nil))
        (if (listp r) (car r) r))
    "inactive"))

(defun at-evac:overlay-pause ()
  "暂停 C# 定时器动画。"
  "nil"
  "(at-evac:overlay-pause)"
  (if (member (type at-evac-overlay-pause) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-evac-overlay-pause nil))
  nil)

(defun at-evac:overlay-resume ()
  "继续 C# 定时器动画。"
  "nil"
  "(at-evac:overlay-resume)"
  (if (member (type at-evac-overlay-resume) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-evac-overlay-resume nil))
  nil)

(defun at-evac:overlay-stop ()
  "停止 C# 定时器，保留当前叠加层。"
  "nil"
  "(at-evac:overlay-stop)"
  (if (member (type at-evac-overlay-stop) '(SUBR USUBR EXRXSUBR))
      (vl-catch-all-apply 'at-evac-overlay-stop nil))
  nil)

(defun at-evac:overlay-start (result opts / tnow end step delay o circles flat
                              spec row interval frames r)
  "把整段动画帧一次性交给 C# 定时器；返回帧数或 nil。"
  "整数或 nil"
  "(at-evac:overlay-start result opts)"
  (if (or (null result) (not (at-evac:overlay-available-p)))
      nil
    (progn
      (setq end (cdr (assoc "evac-time" result))
            step (if (and opts (numberp (cdr (assoc "step" opts))))
                     (cdr (assoc "step" opts)) 5.0)
            delay (if (and opts (numberp (cdr (assoc "delay" opts))))
                      (cdr (assoc "delay" opts)) 1.0)
            o (if (and opts (numberp (cdr (assoc "limit" opts))))
                  opts (append opts (list (cons "limit" 40))))
            interval (* 1000.0 delay)
            spec (strcat (vl-princ-to-string interval) ";")
            tnow 0.0 frames 0)
      (while (<= tnow (+ end step))
        (setq circles (append (at-evac:smoke-circles result tnow o)
                              (at-evac:agent-circles result tnow o)))
        (setq flat (if circles (apply 'append circles) nil)
              row "")
        (foreach v flat (setq row (strcat row (vl-princ-to-string v) " ")))
        (setq spec (strcat spec row ";")
              frames (1+ frames)
              tnow (+ tnow step)))
      (setq r (vl-catch-all-apply 'at-evac-overlay-start (list interval spec)))
      (if (and (not (vl-catch-all-error-p r))
               (or (and (listp r) (stringp (car r))
                        (= (car r) "ok"))
                   (and (stringp r) (= r "ok"))))
          (progn
            (setq at-evac:*last-anim-mode* "overlay-timer")
            frames)
        nil))))

(defun at-evac:animate-smoke-async (result opts / n)
  "启动 C# 定时器动画；叠加层不可用时回退到同步动画。"
  "帧数或 nil"
  "(at-evac:animate-smoke-async result opts)"
  (if (null result)
      nil
    (progn
      (setq n (at-evac:overlay-start result opts))
      (if n n (at-evac:animate-smoke result opts)))))

(defun at-evac:overlay-push (result tt opts / circles)
  "把 smoke+agents 当前帧推给 C# 叠加层，不创建数据库实体。"
  "T 或 nil"
  "(at-evac:overlay-push result 30.0 nil)"
  (setq circles (append (at-evac:smoke-circles result tt opts)
                        (at-evac:agent-circles result tt opts)))
  (at-evac:overlay-flat circles))

(defun at-evac:animate-result (result opts
                               / tnow end step delay enames frames ov)
  "对已有结果做动画；优先 C# 瞬态叠加层，失败回退实体+REGEN。Ctrl+C 可中断。"
  "帧数或 nil"
  "(at-evac:animate-result result nil)"
  (if (null result)
      nil
    (progn
      (setq end (cdr (assoc "evac-time" result))
            step (if (and opts (numberp (cdr (assoc "step" opts))))
                     (cdr (assoc "step" opts)) 1.0)
            delay (if (and opts (numberp (cdr (assoc "delay" opts))))
                      (cdr (assoc "delay" opts)) 0.05)
            tnow 0.0 frames 0 ov (at-evac:overlay-begin))
      (setq at-evac:*last-anim-mode* (if ov "overlay" "regen"))
      (while (<= tnow (+ end step))
        (if ov
            (at-evac:overlay-flat
             (at-evac:agent-circles result tnow opts))
          (progn
            (setq enames (at-evac:draw-agents result tnow opts))
            (command "_.REGEN")))
        (setq frames (1+ frames))
        (sleep delay)
        (if (not ov) (at-evac:erase enames))
        (setq tnow (+ tnow step)))
      (if ov (at-evac:overlay-end))
      (princ (strcat "\nat-evac: 动画结束，共 " (itoa frames) " 帧。"))
      frames)))

(defun at-evac:animate (params opts)
  "运行仿真并动画；opts 支持 step/delay/layer/radius/color。"
  "帧数或 nil"
  "(at-evac:animate params nil)"
  (at-evac:animate-result (at-evac:ai-simulate params) opts))

(defun at-evac:draw-last (/ res tt)
  "交互：绘制最近一次仿真在指定时间的人员位置。"
  "ename 表或 nil"
  "(at-evac:draw-last)"
  (setq res at-evac:*last*)
  (if (null res)
      (progn (princ "\nat-evac: 请先运行仿真。") nil)
    (progn
      (setq tt (getreal (strcat "\n时间(s) <"
                               (at-evac:fmt (cdr (assoc "pre-move" res)))
                               ">：")))
      (if (null tt) (setq tt (cdr (assoc "pre-move" res))))
      (at-evac:draw-agents res tt nil))))

(defun at-evac:animate-last (/ res)
  "交互：动画最近一次仿真结果。"
  "帧数或 nil"
  "(at-evac:animate-last)"
  (setq res at-evac:*last*)
  (if res
      (at-evac:animate-result res nil)
    (progn (princ "\nat-evac: 请先运行仿真。") nil)))

(defun at-evac:make-text (str pt h layer / dxf)
  "画单行文字。"
  "ename 或 nil"
  "(at-evac:make-text \"文字\" '(0 0 0) 2.5 \"0\")"
  (setq dxf (list (cons 0 "TEXT") (cons 8 layer) (cons 10 pt)
                  (cons 40 h) (cons 1 (if str str ""))))
  (entmakex (vl-remove nil dxf)))

(defun at-evac:animate-smoke (result opts / tnow end step delay frames
                              se ae o ov)
  "烟雾+人员逐时动画；优先 C# 瞬态叠加层，失败回退实体+REGEN。\nCtrl+C 可中断；opts 支持 step/delay/limit/radius。"
  "帧数或 nil"
  "(at-evac:animate-smoke result nil)"
  (if (null result)
      nil
    (progn
      (setq end (cdr (assoc "evac-time" result))
            step (if (and opts (numberp (cdr (assoc "step" opts))))
                     (cdr (assoc "step" opts)) 5.0)
            delay (if (and opts (numberp (cdr (assoc "delay" opts))))
                      (cdr (assoc "delay" opts)) 1.0)
            o (if (and opts (numberp (cdr (assoc "limit" opts))))
                  opts (append opts (list (cons "limit" 40))))
            tnow 0.0 frames 0
            ov (at-evac:overlay-begin))
      (setq at-evac:*last-anim-mode* (if ov "overlay" "regen"))
      (while (<= tnow (+ end step))
        (if ov
            (at-evac:overlay-push result tnow o)
          (progn
            (setq se (at-evac:draw-smoke result tnow o)
                  ae (at-evac:draw-agents result tnow o))
            (command "_.REGEN")))
        (setq frames (1+ frames))
        (sleep delay)
        (if (not ov) (at-evac:erase (append se ae)))
        (setq tnow (+ tnow step)))
      (if ov (at-evac:overlay-end))
      (princ (strcat "\nat-evac: 烟雾动画结束，共 " (itoa frames) " 帧。"))
      frames)))

(defun at-evac:animate-smoke-last (/ res)
  "交互：动画最近一次烟雾/疏散结果（默认 5s/帧，烟雾上限 40 点）。"
  "帧数或 nil"
  "(at-evac:animate-smoke-last)"
  (setq res at-evac:*last*)
  (if res
      (at-evac:animate-smoke
       res (list (cons "step" (@:get-config '@evac:anim-step))
                 (cons "delay" (@:get-config '@evac:anim-delay))
                 (cons "limit" (@:get-config '@evac:anim-limit))
                 (cons "radius" 300.0)))
    (progn (princ "\nat-evac: 请先运行仿真。") nil)))

(defun at-evac:draw-report (result pt h / layer rows i enames line y)
  "把汇总表画成文字（每行一个 TEXT），返回 ename 表。"
  "ename 表或 nil"
  "(at-evac:draw-report result '(0 0 0) 2.5)"
  (if (or (null result) (null pt))
      (progn (princ "\nat-evac: 无结果或插入点。") nil)
    (progn
      (setq layer (@:get-config '@evac:draw-layer)
            h (if (and (numberp h) (> h 0.0)) h 2.5)
            rows (cdr (assoc "rows" result))
            i 0 enames nil)
      (foreach row rows
        (setq line (at-evac:join row " | ")
              y (- (cadr pt) (* i h 1.8)))
        (setq enames (cons (at-evac:make-text line (list (car pt) y 0) h layer)
                           enames))
        (setq i (1+ i)))
      (reverse enames))))

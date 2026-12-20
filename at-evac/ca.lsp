;;; ============================================================
;;; at-evac/ca.lsp — E4 元胞自动机疏散
;;; 网格上按距离场下坡移动；单元冲突等待；出口按能力服务。
;;; 简化：一格最多一人；确定性优先级；密度降速。
;;; ============================================================
(vl-load-com)

(defun at-evac:ca-occ-add (occ cell delta / hit)
  "占用表加减。"
  "alist"
  "(at-evac:ca-occ-add occ 0 1)"
  (setq hit (assoc cell occ))
  (cond
    (hit
     (if (<= (+ (cdr hit) delta) 0)
         (vl-remove hit occ)
       (at-evac:assoc-put occ cell (+ (cdr hit) delta))))
    ((> delta 0) (append occ (list (cons cell delta))))
    (t occ)))

(defun at-evac:ca-occ-count (occ cell / hit)
  "取单元占用数。"
  "整数"
  "(at-evac:ca-occ-count occ 0)"
  (setq hit (assoc cell occ))
  (if hit (cdr hit) 0))

(defun at-evac:grid-closest-exit (grid cell / best bestd pair d)
  "按单元中心距离取最近出口索引。"
  "整数或 nil"
  "(at-evac:grid-closest-exit grid 0)"
  (setq best nil bestd nil)
  (foreach pair (cdr (assoc "exit" grid))
    (setq d (at-evac:pt-dist (at-evac:grid-cell-xy grid cell)
                             (at-evac:grid-cell-xy grid (car pair))))
    (if (or (null best) (< d bestd))
        (setq best (cdr pair) bestd d)))
  best)

(defun at-evac:ca-move (a grid occ exits tnow speed dt cellm
                        density-limit density-factor cell-cap smoke zones
                        / cell cnt budget acc cand target blocked
                        sm vis co temp dose tsm)
  "移动一个网格人员；返回 (agent occ blocked smoke)。"
  "列表"
  "(at-evac:ca-move a grid occ exits 10.0 1.2 0.5 0.5 2 0.6 2 nil nil)"
  (setq cell (cdr (assoc "cell" a)))
  (if (at-evac:grid-exit-of grid cell)
      (progn
        (setq a (at-evac:agent-put a "state" "exit")
              a (at-evac:agent-put a "arrival" tnow)
              a (at-evac:agent-put a "exit"
                                   (at-evac:grid-exit-of grid cell)))
        (list a occ nil nil))
    (progn
      (setq sm (at-evac:smoke-cell grid smoke zones tnow cell)
            vis (cdr (assoc "visibility" sm))
            co (cdr (assoc "co" sm))
            temp (cdr (assoc "temp" sm))
            dose (+ (cdr (assoc "co-dose" a)) (* co dt)))
      (if (and (cdr (assoc "active" sm))
               (> dose (@:get-config '@evac:smoke-dose-limit)))
          (setq a (at-evac:agent-put a "state" "incap")))
      (if (and (cdr (assoc "active" sm))
               (or (> temp (@:get-config '@evac:smoke-temp-limit))
                   (> co (@:get-config '@evac:smoke-co-limit))
                   (< vis (@:get-config '@evac:smoke-vis-block))))
          (setq a (at-evac:agent-put a "state" "incap")))
      (setq a (at-evac:agent-put a "co-dose" dose))
      (if (cdr (assoc "active" sm))
          (setq a (at-evac:agent-put a "exposed" T)))
      (if (= (cdr (assoc "state" a)) "incap")
          (list a occ nil sm)
        (progn
          (setq cnt (at-evac:ca-occ-count occ cell)
                budget (/ (* speed dt) cellm)
                budget (* budget (at-evac:smoke-speed-factor sm)))
          (if (> cnt density-limit) (setq budget (* budget density-factor)))
          (setq acc (+ (cdr (assoc "acc" a)) budget) blocked nil)
          (while (>= acc 1.0)
            (setq cand (at-evac:best-neighbor grid cell))
            (if (null cand)
                (setq acc 0.0 blocked T)
              (progn
                (setq target (at-evac:grid-exit-of grid cand)
                      tsm (at-evac:smoke-cell grid smoke zones tnow cand))
                (if (or (at-evac:smoke-blocked-p tsm)
                        (and (null target)
                             (>= (at-evac:ca-occ-count occ cand) cell-cap)))
                    (progn
                      (if (at-evac:smoke-blocked-p tsm)
                          (setq a (at-evac:agent-put a "smoke-blocked" T)
                                a (at-evac:agent-put a "exposed" T)))
                      (setq acc 0.0 blocked T))
                  (progn
                    (setq occ (at-evac:ca-occ-add occ cell -1))
                    (if (null target)
                        (setq occ (at-evac:ca-occ-add occ cand 1)))
                    (setq cell cand
                          a (at-evac:agent-put a "cell" cell)
                          acc (- acc 1.0))
                    (if target
                        (setq a (at-evac:agent-put a "state" "exit")
                              a (at-evac:agent-put a "arrival" tnow)
                              a (at-evac:agent-put a "exit" target)
                              a (at-evac:agent-put
                                 a "exit-name"
                                 (cdr (assoc "name" (nth target exits))))
                              acc 0.0)))))))
          (setq a (at-evac:agent-put a "acc" acc))
          (list a occ blocked sm))))))

(defun at-evac:run-ca (agents grid exits units speed pre dt max-time
                        threshold density-limit density-factor cell-cap spread
                        smoke zones record
                        / exit-next done-count exit-free exit-maxq
                        tnow done total m a st idx occ r qcount maxq evac
                        times avg per-exit bottlenecks unfinished cellm
                        exit-count sm maxco minvis exposed
                        incap smblocked cell)
  "网格 CA 仿真；返回与 run-queues 兼容结果（mode=grid）。"
  "alist"
  "(at-evac:run-ca agents grid exits 1000.0 1.2 60.0 0.5 3600 5 2 0.6 2 0.0 nil nil nil)"
  (if (or (null grid) (null exits)
          (not (numberp dt)) (<= dt 0.0))
      (progn (princ "\nat-evac: 网格仿真参数无效。") nil)
    (progn
      (setq m (length exits)
            exit-next nil done-count nil exit-free nil exit-maxq nil
            tnow 0.0 done 0 total (length agents) maxq 0
            maxco 0.0 minvis 999.0 exposed 0 incap 0 smblocked 0
            cellm (/ (cdr (assoc "cs" grid)) units))
      (setq idx 0)
      (while (< idx m)
        (setq exit-next (append exit-next (list 0.0))
              done-count (append done-count (list 0))
              exit-free (append exit-free (list 0.0))
              exit-maxq (append exit-maxq (list 0)))
        (setq idx (1+ idx)))
      ;; 初始化人员与占用
      (setq occ nil)
      (setq agents
            (mapcar
             (function
              (lambda (a)
                (setq cellm (cdr (assoc "cell" a)))
                (setq idx (at-evac:grid-exit-of grid cellm))
                (if (null idx)
                    (setq idx (at-evac:grid-closest-exit grid cellm)))
                (setq a (at-evac:agent-put a "acc" 0.0)
                      a (at-evac:agent-put
                         a "release"
                         (+ pre (* spread (/ (rem (cdr (assoc "id" a)) 100)
                                             100.0))))
                      a (at-evac:agent-put a "arrival" pre)
                      a (at-evac:agent-put a "exit-time" nil)
                      a (at-evac:agent-put a "exit" idx)
                      a (at-evac:agent-put a "co-dose" 0.0)
                      a (at-evac:agent-put a "exposed" nil)
                      a (at-evac:agent-put a "smoke-blocked" nil)
                      a (at-evac:agent-put a "hist" nil)
                      a (at-evac:agent-put
                         a "state"
                         (if (at-evac:grid-exit-of grid cellm) "exit" "move")))
                (if (= (cdr (assoc "state" a)) "move")
                    (setq occ (at-evac:ca-occ-add occ cellm 1)))
                a))
             agents))
      (while (and (<= tnow max-time) (< done total))
        (setq qcount 0)
        (setq agents
              (mapcar
               (function
                (lambda (a)
                  (setq st (cdr (assoc "state" a)))
                  (cond
                    ((= st "done") a)
                    ((= st "exit")
                     (setq idx (cdr (assoc "exit" a))
                           cell (cdr (assoc "cell" a))
                           sm (at-evac:smoke-cell grid smoke zones tnow cell))
                     (if (cdr (assoc "active" sm))
                         (progn
                           (setq a (at-evac:agent-put a "exposed" T))
                           (if (< (cdr (assoc "visibility" sm)) minvis)
                               (setq minvis (cdr (assoc "visibility" sm))))
                           (if (> (cdr (assoc "co" sm)) maxco)
                               (setq maxco (cdr (assoc "co" sm))))))
                     (if (at-evac:smoke-blocked-p sm)
                         (setq a (at-evac:agent-put a "smoke-blocked" T))
                       (if (and (numberp idx) (< idx m)
                                (>= tnow (nth idx exit-next)))
                           (progn
                             (setq a (at-evac:agent-put a "start" tnow)
                                   a (at-evac:agent-put
                                      a "exit-time"
                                      (+ tnow (/ 1.0 (cdr (assoc "capacity"
                                                                 (nth idx exits))))))
                                   a (at-evac:agent-put
                                      a "wait" (- tnow (cdr (assoc "arrival" a))))
                                   a (at-evac:agent-put a "state" "done"))
                             (setq done (1+ done)
                                   exit-next (at-evac:list-set
                                              exit-next idx
                                              (cdr (assoc "exit-time" a)))
                                   done-count (at-evac:list-set
                                               done-count idx
                                               (1+ (nth idx done-count)))
                                   exit-free (at-evac:list-set
                                              exit-free idx
                                              (max (nth idx exit-free)
                                                   (cdr (assoc "exit-time" a))))))
                           nil))
                     a)
                    ((= st "move")
                     (if (< tnow (cdr (assoc "release" a)))
                         a
                       (progn
                         (setq r (at-evac:ca-move
                                  a grid occ exits tnow speed dt
                                  (/ (cdr (assoc "cs" grid)) units)
                                  density-limit density-factor cell-cap
                                  smoke zones)
                               a (car r) occ (cadr r)
                               sm (cadddr r))
                         (if (and sm (cdr (assoc "active" sm)))
                             (progn
                               (if (< (cdr (assoc "visibility" sm)) minvis)
                                   (setq minvis (cdr (assoc "visibility" sm))))
                               (if (> (cdr (assoc "co" sm)) maxco)
                                   (setq maxco (cdr (assoc "co" sm))))))
                         (if (= (cdr (assoc "state" a)) "incap")
                             (setq occ (at-evac:ca-occ-add
                                        occ (cdr (assoc "cell" a)) -1)))
                         (if (caddr r) (setq qcount (1+ qcount)))
                         a)))
                    (t a)))
                )
               agents))
        (if record
            (setq agents
                  (mapcar
                   (function
                    (lambda (a)
                      (at-evac:agent-put
                       a "hist"
                       (cons (cons tnow (cdr (assoc "cell" a)))
                             (cdr (assoc "hist" a))))))
                   agents)))
        ;; 出口排队统计：先统计本步各出口排队人数，再取最大值
        (setq exit-count nil idx 0)
        (while (< idx m)
          (setq exit-count (append exit-count (list 0)) idx (1+ idx)))
        (foreach a agents
          (if (= (cdr (assoc "state" a)) "exit")
              (progn
                (setq idx (cdr (assoc "exit" a)))
                (if (and (numberp idx) (< idx m))
                    (setq exit-count
                          (at-evac:list-set exit-count idx
                                            (1+ (nth idx exit-count))))))))
        (setq idx 0)
        (foreach x exit-count
          (if (> x (nth idx exit-maxq))
              (setq exit-maxq (at-evac:list-set exit-maxq idx x)))
          (setq idx (1+ idx)))
        (if (> qcount maxq) (setq maxq qcount))
        (setq tnow (+ tnow dt)))
      ;; 结果
      (setq evac 0.0)
      (foreach x exit-free (if (> x evac) (setq evac x)))
      (foreach x exit-maxq (if (> x maxq) (setq maxq x)))
      (setq per-exit nil idx 0)
      (foreach ex exits
        (setq per-exit (append per-exit
                               (list (list (cdr (assoc "name" ex))
                                           (nth idx done-count)
                                           (nth idx exit-free)
                                           (nth idx exit-maxq)))))
        (setq idx (1+ idx)))
      (setq bottlenecks nil)
      (foreach row per-exit
        (if (> (nth 3 row) threshold)
            (setq bottlenecks (append bottlenecks
                                      (list (list (car row) "出口排队" (nth 3 row)))))))
      (setq times nil)
      (foreach a agents
        (if (and (= (cdr (assoc "state" a)) "done")
                 (numberp (cdr (assoc "exit-time" a))))
            (setq times (cons (cdr (assoc "exit-time" a)) times))))
      (setq avg (if times (/ (apply '+ times) (float (length times))) 0.0)
            unfinished (- total done))
      (foreach a agents
        (if (cdr (assoc "exposed" a)) (setq exposed (1+ exposed)))
        (if (= (cdr (assoc "state" a)) "incap") (setq incap (1+ incap)))
        (if (cdr (assoc "smoke-blocked" a)) (setq smblocked (1+ smblocked))))
      (list (cons "evacuated" done)
            (cons "unfinished" unfinished)
            (cons "evac-time" evac)
            (cons "avg-time" avg)
            (cons "median-time" (at-evac:median times))
            (cons "max-queue" maxq)
            (cons "smoke-exposed" exposed)
            (cons "incapacitated" incap)
            (cons "smoke-blocked" smblocked)
            (cons "max-co" maxco)
            (cons "min-visibility" minvis)
            (cons "per-exit" per-exit)
            (cons "bottlenecks" bottlenecks)
            (cons "agents" agents)
            (cons "mode" "grid")))))

(defun at-evac:grid-source-agents (grid src src-index start-id
                                    / cell cnt idx agents dd)
  "为一个人员源生成网格人员；返回 (agents . next-id) 或 nil。"
  "点对或 nil"
  "(at-evac:grid-source-agents grid src 0 0)"
  (setq cell (at-evac:grid-nearest-cell grid (cdr (assoc "point" src))))
  (if (null cell)
      nil
    (progn
      (setq dd (at-evac:grid-dist grid cell))
      (if (or (null dd) (>= dd 999999.0))
          nil
    (progn
      (setq cnt (cdr (assoc "count" src))
            idx (at-evac:grid-exit-of grid cell))
      (if (null idx) (setq idx (at-evac:grid-closest-exit grid cell)))
      (setq agents nil)
      (while (> cnt 0)
        (setq agents
              (append agents
                      (list (list (cons "id" start-id)
                                  (cons "source" src-index)
                                  (cons "cell" cell)
                                  (cons "exit" idx)
                                  (cons "length" 0.0)
                                  (cons "path" nil)
                                  (cons "start-point" (cdr (assoc "point" src)))
                                  (cons "start-dist" 0.0)
                                  (cons "arrival" 0.0)))))
        (setq start-id (1+ start-id) cnt (1- cnt)))
      (cons agents start-id))))))

(defun at-evac:ai-simulate-grid (norm
                                 / grid exits sources total unrea agents
                                 id src-index src pair res rows
                                 assumptions unfinished smoke smoke-source
                                 smoke-model)
  "E4 网格仿真入口（由 ai-simulate 调用）；返回结果 alist 或 nil。"
  "alist 或 nil"
  "(at-evac:ai-simulate-grid norm)"
  (setq exits (cdr (assoc "exits" norm)))
  (setq grid (at-evac:build-grid-cached
              (cdr (assoc "boundary" norm))
              (cdr (assoc "obstacles" norm))
              exits
              (cdr (assoc "grid-size" norm))
              (cdr (assoc "units" norm))
              (cdr (assoc "grid-max-cells" norm))))
  (if (null grid)
      nil
    (progn
      (setq smoke (cdr (assoc "smoke" norm))
            smoke-source (cdr (assoc "smoke-source" norm))
            smoke-model "")
      (if (and (null smoke) smoke-source)
          (progn
            (if (stringp (cdr (assoc "model" smoke-source)))
                (setq smoke-model (strcase (cdr (assoc "model" smoke-source)))))
            (if (member smoke-model '("T2" "GROWTH" "FIRE-GROWTH"))
                (setq smoke (at-evac:smoke-growth-slices grid smoke-source))
              (setq smoke (at-evac:smoke-source-slices grid smoke-source)))))
      (setq sources (cdr (assoc "sources" norm))
            total 0 unrea 0 agents nil id 0 src-index 0)
      (foreach src sources
        (setq pair (at-evac:grid-source-agents grid src src-index id))
        (if pair
            (progn
              (setq agents (append agents (car pair))
                    id (cdr pair)
                    total (+ total (cdr (assoc "count" src))))
            )
          (setq unrea (+ unrea (cdr (assoc "count" src)))))
        (setq src-index (1+ src-index)))
      (setq total (+ total unrea))
      (if (> total (cdr (assoc "max-agents" norm)))
          (progn
            (princ (strcat "\nat-evac: 人数 " (itoa total)
                           " 超过上限 " (itoa (cdr (assoc "max-agents" norm)))))
            nil)
        (progn
          (setq res (at-evac:run-ca
                     agents grid exits
                     (cdr (assoc "units" norm))
                     (cdr (assoc "speed" norm))
                     (cdr (assoc "pre-move" norm))
                     (cdr (assoc "grid-dt" norm))
                     (cdr (assoc "max-time" norm))
                     (cdr (assoc "queue-threshold" norm))
                     (cdr (assoc "density-limit" norm))
                     (cdr (assoc "density-factor" norm))
                     (cdr (assoc "cell-capacity" norm))
                     (cdr (assoc "pre-move-spread" norm))
                     smoke
                     (cdr (assoc "smoke-zones" norm))
                     (cdr (assoc "record-history" norm))))
          (if (null res)
              (progn (princ "\nat-evac: 网格仿真失败。") nil)
            (progn
              (setq unfinished (cdr (assoc "unfinished" res)))
              (setq assumptions
                    (list (strcat "模式 grid，网格 "
                                  (itoa (cdr (assoc "nx" grid))) "x"
                                  (itoa (cdr (assoc "ny" grid))))
                          (strcat "单元尺寸 "
                                  (at-evac:fmt (cdr (assoc "grid-size" norm)))
                                  " 图形单位")
                          (strcat "速度 " (at-evac:fmt (cdr (assoc "speed" norm)))
                                  " m/s")
                          (strcat "预动作 "
                                  (at-evac:fmt (cdr (assoc "pre-move" norm))) " s")
                          (strcat "网格时间步 "
                                  (at-evac:fmt (cdr (assoc "grid-dt" norm))) " s")
                          (strcat "单元人数上限 "
                                  (at-evac:fmt (cdr (assoc "cell-capacity" norm))))
                          (if (or smoke (cdr (assoc "smoke-zones" norm)))
                              (cond
                                ((and smoke-source
                                      (member smoke-model '("T2" "GROWTH" "FIRE-GROWTH")))
                                 "烟雾由 t² 火+烟气层模型生成（非 CFD）")
                                (smoke-source "烟雾由火源径向模型生成（非 CFD）")
                                (t "已启用烟雾耦合（单向，烟→人）"))
                            "未启用烟雾耦合")
                          "单元冲突按顺序等待；方案级自检，非认证模型"))
              (setq rows
                    (list (list "指标" "数值" "说明")
                          (list "总人数" (itoa total) "")
                          (list "已疏散" (itoa (cdr (assoc "evacuated" res))) "")
                          (list "不可达" (itoa unrea) "未挂接网格")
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
                                     (list (list "未完成" (itoa unfinished)
                                                 "达到最大仿真时间")))))
              (if (> (cdr (assoc "smoke-exposed" res)) 0)
                  (setq rows
                        (append rows
                                (list (list "烟雾暴露"
                                            (itoa (cdr (assoc "smoke-exposed" res)))
                                            "进入烟雾单元")
                                      (list "失能"
                                            (itoa (cdr (assoc "incapacitated" res)))
                                            "CO/温度/剂量")
                                      (list "烟封锁等待"
                                            (itoa (cdr (assoc "smoke-blocked" res)))
                                            "出口被烟封锁")
                                      (list "最低能见度(m)"
                                            (at-evac:fmt
                                             (cdr (assoc "min-visibility" res))) "")
                                      (list "最高CO(ppm)"
                                            (at-evac:fmt
                                             (cdr (assoc "max-co" res))) "")))))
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
                                      (cons "unreachable" nil)
                                      (cons "rows" rows)
                                      (cons "assumptions" assumptions)
                                      (cons "grid" grid)
                                      (cons "exits" exits)
                                      (cons "units" (cdr (assoc "units" norm)))
                                      (cons "speed" (cdr (assoc "speed" norm)))
                                      (cons "pre-move" (cdr (assoc "pre-move" norm)))
                                      (cons "mode" "grid")
                                      (cons "unfinished" unfinished)
                                      (cons "smoke" smoke))))
              (setq at-evac:*last* res)
              res)))))))

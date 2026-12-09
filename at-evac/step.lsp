;;; ============================================================
;;; at-evac/step.lsp — E3 边容量/时间步模型
;;; 在走廊网络边上加入通行能力令牌；时间步推进，处理节点/出口排队。
;;; 首版简化：边容量为全网络统一值；不建模反向流/密度/个体差异。
;;; ============================================================
(vl-load-com)

(defun at-evac:find-edge (graph n1 n2 / best e)
  "查找连接 n1/n2 的最短边，返回 (eid . 长度) 或 nil。"
  "点对或 nil"
  "(at-evac:find-edge graph 0 1)"
  (setq best nil)
  (foreach e (cdr (assoc "edges" graph))
    (if (or (and (= (nth 1 e) n1) (= (nth 2 e) n2))
            (and (= (nth 1 e) n2) (= (nth 2 e) n1)))
        (if (or (null best) (< (nth 3 e) (cdr best)))
            (setq best (cons (car e) (nth 3 e))))))
  best)

(defun at-evac:path-edges (graph path / res p1 p2 e)
  "路径节点表 → ((边id . 长度) ...)。"
  "点对表或 nil"
  "(at-evac:path-edges graph path)"
  (setq res nil)
  (while (and path (cdr path))
    (setq p1 (car path) p2 (cadr path)
          e (at-evac:find-edge graph p1 p2))
    (if e (setq res (append res (list e))))
    (setq path (cdr path)))
  res)

(defun at-evac:agent-put (agent key val)
  "设置人员字段。"
  "alist"
  "(at-evac:agent-put agent \"state\" \"move\")"
  (at-evac:assoc-put agent key val))

(defun at-evac:run-step (agents graph exits units speed pre edge-cap
                          dt max-time threshold
                          / edge-next exit-next done-count exit-free exit-maxq
                          tnow done total m edge-interval a idx eid elen
                          st seg pos x interval start maxq qcount
                          exit-count times avg evac per-exit bottlenecks
                          edge-count edge-maxq pair hit)
  "时间步 + 边容量模拟（E3）。返回与 run-queues 兼容的 alist。"
  "alist"
  "(at-evac:run-step agents graph exits 1000.0 1.2 60.0 1.0 0.5 3600 5)"
  (if (or (null agents) (null exits)
          (not (numberp edge-cap)) (<= edge-cap 0.0)
          (not (numberp dt)) (<= dt 0.0))
      (progn (princ "\nat-evac: 时间步参数无效。") nil)
    (progn
      (setq m (length exits)
            edge-interval (/ 1.0 edge-cap)
            edge-next nil
            exit-next nil done-count nil exit-free nil exit-maxq nil
            tnow 0.0 done 0 total (length agents) maxq 0)
      (setq idx 0)
      (while (< idx m)
        (setq exit-next (append exit-next (list 0.0))
              done-count (append done-count (list 0))
              exit-free (append exit-free (list 0.0))
              exit-maxq (append exit-maxq (list 0)))
        (setq idx (1+ idx)))
      ;; 初始化人员
      (setq agents
            (mapcar
             (function
              (lambda (a)
                (setq a (at-evac:agent-put a "edge-list"
                                           (at-evac:path-edges
                                            graph (cdr (assoc "path" a))))
                      a (at-evac:agent-put a "seg" 0)
                      a (at-evac:agent-put a "pos" 0.0)
                      a (at-evac:agent-put a "release" pre)
                      a (at-evac:agent-put a "arrival" pre)
                      a (at-evac:agent-put a "exit-time" nil)
                      a (at-evac:agent-put a "state"
                                           (if (cdr (assoc "edge-list" a))
                                               "queue" "exit")))
                a))
             agents))
      ;; 时间推进
      (while (and (<= tnow max-time) (< done total))
        (setq agents
              (mapcar
               (function
                (lambda (a)
                  (setq st (cdr (assoc "state" a)))
                  (cond
                    ((= st "done") a)
                    ((= st "exit")
                     (setq idx (cdr (assoc "exit" a))
                           interval (if (and (nth idx exits)
                                             (> (cdr (assoc "capacity"
                                                            (nth idx exits))) 0.0))
                                        (/ 1.0 (cdr (assoc "capacity"
                                                           (nth idx exits))))
                                      0.0)
                           start (if (>= tnow (nth idx exit-next))
                                     tnow (nth idx exit-next)))
                     (if (>= tnow (nth idx exit-next))
                         (progn
                           (setq a (at-evac:agent-put a "start" start)
                                 a (at-evac:agent-put
                                    a "exit-time" (+ start interval))
                                 a (at-evac:agent-put
                                    a "wait" (- start (cdr (assoc "arrival" a))))
                                 a (at-evac:agent-put a "state" "done"))
                           (setq done (1+ done)
                                 exit-next (at-evac:list-set
                                            exit-next idx (+ start interval))
                                 done-count (at-evac:list-set
                                             done-count idx
                                             (1+ (nth idx done-count)))
                                 exit-free (at-evac:list-set
                                            exit-free idx
                                            (max (nth idx exit-free)
                                                 (+ start interval)))))
                       nil)
                     a)
                    ((= st "queue")
                     (setq eid (car (nth (cdr (assoc "seg" a))
                                         (cdr (assoc "edge-list" a)))))
                     (if (and eid
                              (>= tnow (max (cdr (assoc "release" a))
                                            (if (setq x (assoc eid edge-next))
                                                (cdr x) 0.0))))
                         (progn
                           (setq edge-next (at-evac:assoc-put
                                            edge-next eid (+ tnow edge-interval))
                                 a (at-evac:agent-put a "state" "move")
                                 a (at-evac:agent-put a "pos" 0.0)))
                       nil)
                     a)
                    ((= st "move")
                     (setq seg (cdr (assoc "seg" a))
                           elen (/ (cdr (nth seg (cdr (assoc "edge-list" a))))
                                   units)
                           pos (+ (cdr (assoc "pos" a)) (* speed dt)))
                     (if (>= pos elen)
                         (if (< (1+ seg) (length (cdr (assoc "edge-list" a))))
                             (progn
                               (setq a (at-evac:agent-put a "seg" (1+ seg))
                                     a (at-evac:agent-put a "pos" 0.0)
                                     a (at-evac:agent-put a "state" "queue")
                                     a (at-evac:agent-put a "release" tnow)))
                           (progn
                             (setq a (at-evac:agent-put a "arrival" tnow)
                                   a (at-evac:agent-put a "state" "exit"))))
                       (setq a (at-evac:agent-put a "pos" pos)))
                     a)
                    (t a)))
                )
               agents))
        ;; 统计排队（全局与分出口）
        (setq qcount 0 exit-count nil idx 0)
        (while (< idx m)
          (setq exit-count (append exit-count (list 0)) idx (1+ idx)))
        (foreach a agents
          (setq st (cdr (assoc "state" a)))
          (if (member st '("queue" "exit")) (setq qcount (1+ qcount)))
          (if (= st "exit")
              (progn
                (setq idx (cdr (assoc "exit" a)))
                (if (and (numberp idx) (< idx m))
                    (setq exit-count
                          (at-evac:list-set exit-count idx
                                            (1+ (nth idx exit-count))))))))
        (if (> qcount maxq) (setq maxq qcount))
        (setq idx 0)
        (foreach x exit-count
          (if (> x (nth idx exit-maxq))
              (setq exit-maxq (at-evac:list-set exit-maxq idx x)))
          (setq idx (1+ idx)))
        ;; 边排队统计
        (setq edge-count nil)
        (foreach a agents
          (if (= (cdr (assoc "state" a)) "queue")
              (progn
                (setq eid (car (nth (cdr (assoc "seg" a))
                                    (cdr (assoc "edge-list" a)))))
                (if eid
                    (setq edge-count
                          (at-evac:assoc-put
                           edge-count eid
                           (1+ (if (setq hit (assoc eid edge-count))
                                   (cdr hit) 0))))))))
        (foreach pair edge-count
          (setq hit (assoc (car pair) edge-maxq))
          (if (or (null hit) (> (cdr pair) (cdr hit)))
              (setq edge-maxq (at-evac:assoc-put
                               edge-maxq (car pair) (cdr pair)))))
        (setq tnow (+ tnow dt)))
      ;; 结果
      (foreach x exit-maxq (if (> x maxq) (setq maxq x)))
      (setq evac 0.0)
      (foreach x exit-free (if (> x evac) (setq evac x)))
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
      (foreach pair edge-maxq
        (if (> (cdr pair) threshold)
            (setq bottlenecks
                  (append bottlenecks
                          (list (list (strcat "边" (itoa (car pair)))
                                      "边排队" (cdr pair)))))))
      (setq times nil)
      (foreach a agents
        (if (and (= (cdr (assoc "state" a)) "done")
                 (numberp (cdr (assoc "exit-time" a))))
            (setq times (cons (cdr (assoc "exit-time" a)) times))))
      (setq avg (if times (/ (apply '+ times) (float (length times))) 0.0))
      (list (cons "evacuated" done)
            (cons "unfinished" (- total done))
            (cons "evac-time" evac)
            (cons "avg-time" avg)
            (cons "median-time" (at-evac:median times))
            (cons "max-queue" maxq)
            (cons "per-exit" per-exit)
            (cons "edge-maxq" edge-maxq)
            (cons "bottlenecks" bottlenecks)
            (cons "agents" agents)
            (cons "mode" "step")))))

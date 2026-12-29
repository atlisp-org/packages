;;; ============================================================
;;; networkx/mst-flow.lsp — 最小生成树与网络流常用算法（P1）
;;; 依赖 graph.lsp 中的图结构、边列表与 alist 工具。
;;; 节点用 equal 比较；边列表元素为 (u v w) 或 (u v cap cost)。
;;; ============================================================

;;; ---------------------------------------------------------------
;;; 内部：边排序 / 并查集
;;; ---------------------------------------------------------------

(defun networkx:sort-edges (edges / sorted e out done)
  "内部：按权重升序稳定排序边列表（简单插入排序）。"
  "排序后的边列表"
  "(networkx:sort-edges '((\"A\" \"B\" 2.0) (\"B\" \"C\" 1.0)))"
  (setq sorted nil)
  (foreach e edges
    (setq out nil done nil)
    (foreach s sorted
      (if (and (not done) (< (caddr e) (caddr s)))
          (setq out (append out (list e s))
                done T)
        (setq out (append out (list s)))))
    (if (not done)
        (setq out (append out (list e))))
    (setq sorted out))
  sorted)

(defun networkx:uf-find (x parent / cur p)
  "内部：并查集查找根节点（路径未压缩，图规模较小时足够）。"
  "根节点"
  "(networkx:uf-find \"A\" '((\"A\" . \"A\")))"
  (setq cur x)
  (setq p (networkx:alist-get cur parent))
  (while (and p (not (equal cur p)))
    (setq cur p
          p (networkx:alist-get cur parent)))
  cur)

;;; ---------------------------------------------------------------
;;; 最小生成树（Kruskal / Prim）
;;; ---------------------------------------------------------------

(defun networkx:kruskal (g / nodes sorted parent accepted u v ru rv)
  "用 Kruskal 算法求最小生成树/最小生成森林，返回边列表 ((u v w) ...)。
无向图与有向图均按底层无向边处理；图不连通时返回各连通分量的生成树（森林）。
无边或空图返回 nil。"
  "边列表或 nil"
  "(networkx:kruskal g)"
  (if (null g)
      nil
    (progn
      (setq nodes (networkx:graph-nodes g)
            sorted (networkx:sort-edges (networkx:edge-list g))
            parent nil
            accepted nil)
      (foreach n nodes
        (setq parent (networkx:alist-put n n parent)))
      (foreach e sorted
        (setq u (car e) v (cadr e))
        (if (not (equal u v))
            (progn
              (if (null (assoc u parent))
                  (setq parent (networkx:alist-put u u parent)))
              (if (null (assoc v parent))
                  (setq parent (networkx:alist-put v v parent)))
              (setq ru (networkx:uf-find u parent)
                    rv (networkx:uf-find v parent))
              (if (not (equal ru rv))
                  (setq parent (networkx:alist-put rv ru parent)
                        accepted (cons e accepted))))))
      (if accepted (reverse accepted) nil))))

(defun networkx:prim (g start / nodes edges visited accepted grow best
                      u v w su sv next-node)
  "用 Prim 算法求从 start 开始的最小生成树，返回边列表 ((u v w) ...)。
start 缺省取图的首个节点；图不连通时只返回 start 所在连通分量的生成树。
空图、无边或 start 不存在返回 nil。"
  "边列表或 nil"
  "(networkx:prim g \"A\")"
  (if (null g)
      nil
    (progn
      (setq nodes (networkx:graph-nodes g)
            edges (networkx:edge-list g))
      (cond
        ((null nodes) nil)
        ((null start) (setq start (car nodes))))
      (if (or (null (assoc start (networkx:graph-adj g)))
              (null edges))
          nil
        (progn
          (setq visited (list start)
                accepted nil
                grow T)
          (while (and grow (< (length visited) (length nodes)))
            (setq best nil)
            (foreach e edges
              (setq u (car e) v (cadr e) w (caddr e))
              (if (and (not (equal u v))
                       (or (and (member u visited)
                                (not (member v visited)))
                           (and (member v visited)
                                (not (member u visited)))))
                  (if (or (null best) (< w (caddr best)))
                      (setq best e))))
            (if (null best)
                (setq grow nil)
              (progn
                (setq su (car best) sv (cadr best))
                (setq next-node (if (member sv visited) su sv))
                (setq visited (append visited (list next-node))
                      accepted (cons best accepted)))))
          (if accepted (reverse accepted) nil))))))

(defun networkx:mst-weight (edges / total)
  "计算最小生成树边列表的权重和；edges 为 ((u v w) ...)。空列表返回 0.0。"
  "实数"
  "(networkx:mst-weight '((\"A\" \"B\" 2.0))) => 2.0"
  (setq total 0.0)
  (if (listp edges)
      (foreach e edges
        (if (and (listp e) (numberp (caddr e)))
            (setq total (+ total (caddr e))))))
  total)

;;; ---------------------------------------------------------------
;;; 最大流（Edmonds-Karp）/ 最小割
;;; 图边权重作为容量；有向图按有向边，无向图双向容量。
;;; 残量网络用嵌套 alist 表示：((u . ((v . 残量) ...)) ...)
;;; ---------------------------------------------------------------

(defun networkx:flow-res-add (u v delta res / row old newv)
  "内部：残量子图中把 u->v 的残量增加 delta，返回新残量网络。"
  "残量网络"
  "(networkx:flow-res-add \"A\" \"B\" 1.0 nil)"
  (setq row (cdr (assoc u res))
        old (cdr (assoc v row))
        newv (+ (if (numberp old) old 0.0) delta))
  (setq row (networkx:alist-put v newv row))
  (networkx:alist-put u row res))

(defun networkx:flow-res-cap (u v res / row pair)
  "内部：取残量网络中 u->v 的剩余容量，缺失返回 nil。"
  "实数或 nil"
  "(networkx:flow-res-cap \"A\" \"B\" nil)"
  (setq row (cdr (assoc u res))
        pair (assoc v row))
  (if pair (cdr pair) nil))

(defun networkx:flow-res-init (g / res)
  "内部：按图的边权重初始化残量网络（容量取边权）。"
  "残量网络"
  "(networkx:flow-res-init g)"
  (setq res nil)
  (foreach row (networkx:graph-adj g)
    (foreach nb (cdr row)
      (setq res (networkx:flow-res-add (car row) (car nb) (cdr nb) res))))
  res)

(defun networkx:flow-edmonds-karp (g source sink / res total cont queue
                                   visited prev cur row nb cap mincap
                                   u path-ok)
  "内部：Edmonds-Karp 最大流，返回 (残量网络 最大流值)。"
  "(残量网络 实数)"
  "(networkx:flow-edmonds-karp g \"S\" \"T\")"
  (setq res (networkx:flow-res-init g)
        total 0.0
        cont T)
  (while cont
    (setq queue (list source)
          visited (list source)
          prev nil)
    (while (and queue (not (member sink visited)))
      (setq cur (car queue)
            queue (cdr queue)
            row (cdr (assoc cur res)))
      (foreach nb row
        (setq cap (cdr nb))
        (if (and (numberp cap)
                 (> cap 1e-12)
                 (not (member (car nb) visited)))
            (setq visited (cons (car nb) visited)
                  prev (networkx:alist-put (car nb) cur prev)
                  queue (append queue (list (car nb)))))))
    (if (not (member sink visited))
        (setq cont nil)
      (progn
        (setq mincap nil cur sink)
        (while (not (equal cur source))
          (setq u (networkx:alist-get cur prev)
                cap (networkx:flow-res-cap u cur res))
          (if (or (null mincap) (< cap mincap))
              (setq mincap cap))
          (setq cur u))
        (setq cur sink)
        (while (not (equal cur source))
          (setq u (networkx:alist-get cur prev))
          (setq res (networkx:flow-res-add u cur (- mincap) res))
          (setq res (networkx:flow-res-add cur u mincap res))
          (setq cur u))
        (setq total (+ total mincap)))))
  (list res total))

(defun networkx:max-flow (g source sink / adj result)
  "用 Edmonds-Karp 求从 source 到 sink 的最大流，返回最大流值（实数）或 nil。
图边权重当作容量（缺省 1.0，非正容量不参与增广）。
有向图按有向边计算；无向图每条边双向可用。
source/sink 相同、不存在于图中或参数无效返回 nil；不连通返回 0.0。"
  "实数或 nil"
  "(networkx:max-flow g \"S\" \"T\")"
  (if (or (null g) (null source) (null sink) (equal source sink))
      nil
    (progn
      (setq adj (networkx:graph-adj g))
      (if (or (null (assoc source adj))
              (null (assoc sink adj)))
          nil
        (progn
          (setq result (networkx:flow-edmonds-karp g source sink))
          (cadr result))))))

(defun networkx:min-cut (g source sink / adj result res nodes cap
                         reachable queue cur row nb e cut cutcap
                         s-set t-set)
  "求最小割，返回 (源侧节点 汇侧节点 割边列表 割容量) 或 nil。
基于最大流残量网络求 source 可达节点集 S；割边为原图中从 S 指向非 S 的边。
有向图只统计正向割边；无向图每条跨越割的边统计一次。
参数无效或节点不存在返回 nil。"
  "(列表 列表 列表 实数) 或 nil"
  "(networkx:min-cut g \"S\" \"T\")"
  (if (or (null g) (null source) (null sink) (equal source sink))
      nil
    (progn
      (setq adj (networkx:graph-adj g))
      (if (or (null (assoc source adj))
              (null (assoc sink adj)))
          nil
        (progn
          (setq result (networkx:flow-edmonds-karp g source sink)
                res (car result)
                nodes (networkx:graph-nodes g)
                reachable (list source)
                queue (list source))
          (while queue
            (setq cur (car queue)
                  queue (cdr queue)
                  row (cdr (assoc cur res)))
            (foreach nb row
              (setq cap (cdr nb))
              (if (and (numberp cap)
                       (> cap 1e-12)
                       (not (member (car nb) reachable)))
                  (setq reachable (cons (car nb) reachable)
                        queue (append queue (list (car nb)))))))
          (setq s-set (reverse reachable)
                t-set nil
                cut nil
                cutcap 0.0)
          (foreach n nodes
            (if (not (member n reachable))
                (setq t-set (append t-set (list n)))))
          (foreach e (networkx:edge-list g)
            (setq cap (caddr e))
            (if (and (member (car e) reachable)
                     (not (member (cadr e) reachable))
                     (not (equal (car e) (cadr e))))
                (setq cut (cons e cut)
                      cutcap (+ cutcap (if (numberp cap) cap 0.0)))))
          (list s-set t-set (reverse cut) cutcap))))))

;;; ---------------------------------------------------------------
;;; 最小费用最大流（Bellman-Ford 逐次最短路）
;;; 边列表格式：((u v cap cost) ...)；不含平行边/反向边。
;;; ---------------------------------------------------------------

(defun networkx:mcf-put (u v pair res / row)
  "内部：设置最小费用流残量网络中的 u->v 弧（pair 为 (残量 . 费用)）。"
  "残量网络"
  "(networkx:mcf-put \"A\" \"B\" '(0.0 . -1.0) nil)"
  (setq row (cdr (assoc u res)))
  (setq row (networkx:alist-put v pair row))
  (networkx:alist-put u row res))

(defun networkx:mcf-get (u v res / row pair)
  "内部：取最小费用流残量网络中 u->v 的弧 (残量 . 费用)，缺失返回 nil。"
  "(实数 . 实数) 或 nil"
  "(networkx:mcf-get \"A\" \"B\" nil)"
  (setq row (cdr (assoc u res))
        pair (assoc v row))
  (if pair (cdr pair) nil))

(defun networkx:mcf-init (edges / res e u v cap cost pair)
  "内部：按边列表 ((u v cap cost) ...) 初始化最小费用流残量网络。"
  "残量网络"
  "(networkx:mcf-init '((\"A\" \"B\" 1.0 0.0)))"
  (setq res nil)
  (foreach e edges
    (if (and (listp e) (>= (length e) 2) (car e) (cadr e))
        (progn
          (setq u (car e)
                v (cadr e)
                cap (if (numberp (caddr e)) (caddr e) 1.0)
                cost (if (numberp (cadddr e)) (cadddr e) 0.0))
          (if (> cap 0.0)
              (progn
                (setq res (networkx:mcf-put u v (cons cap cost) res))
                (if (null (networkx:mcf-get v u res))
                    (setq res (networkx:mcf-put v u (cons 0.0 (- cost)) res))))))))
  res)

(defun networkx:min-cost-max-flow (edges source sink / res total-flow total-cost
                                   cont dist prev changed iter limit
                                   row u v nb du cap cost nd alt
                                   mincap cur pair rpair n)
  "用逐次最短路（Bellman-Ford）求最小费用最大流，返回 (流量 费用) 或 nil。
edges 为 ((u v cap cost) ...)：cap 缺省 1.0，cost 缺省 0.0；
cap 须为正；不支持同一对节点间的平行边或反向边。
source 等于 sink 或参数无效返回 nil；无可用路径返回 (0.0 0.0)。"
  "(实数 实数) 或 nil"
  "(networkx:min-cost-max-flow '((\"S\" \"T\" 2.0 1.0)) \"S\" \"T\")"
  (if (or (not (listp edges)) (null source) (null sink) (equal source sink))
      nil
    (progn
      (setq res (networkx:mcf-init edges)
            total-flow 0.0
            total-cost 0.0
            cont T)
      (while cont
        (setq dist (list (cons source 0.0))
              prev nil
              changed T
              iter 0
              limit (max 1 (length res)))
        (while (and changed (< iter limit))
          (setq changed nil
                iter (1+ iter))
          (foreach row res
            (setq u (car row)
                  du (networkx:alist-get u dist))
            (if du
                (foreach nb (cdr row)
                  (setq v (car nb)
                        cap (car (cdr nb))
                        cost (cdr (cdr nb)))
                  (if (> cap 1e-12)
                      (progn
                        (setq nd (+ du cost)
                              alt (networkx:alist-get v dist))
                        (if (or (null alt) (< nd alt))
                            (setq dist (networkx:alist-put v nd dist)
                                  prev (networkx:alist-put v u prev)
                                  changed T))))))))
        (if (null (assoc sink dist))
            (setq cont nil)
          (progn
            (setq mincap nil cur sink)
            (while (not (equal cur source))
              (setq u (networkx:alist-get cur prev)
                    pair (networkx:mcf-get u cur res)
                    cap (car pair))
              (if (or (null mincap) (< cap mincap))
                  (setq mincap cap))
              (setq cur u))
            (setq cur sink)
            (while (not (equal cur source))
              (setq u (networkx:alist-get cur prev)
                    pair (networkx:mcf-get u cur res)
                    cost (cdr pair)
                    rpair (networkx:mcf-get cur u res))
              (setq res (networkx:mcf-put u cur
                                          (cons (- (car pair) mincap) cost)
                                          res))
              (if rpair
                  (setq res (networkx:mcf-put cur u
                                              (cons (+ (car rpair) mincap)
                                                    (cdr rpair))
                                              res))
                (setq res (networkx:mcf-put cur u
                                            (cons mincap (- cost))
                                            res)))
              (setq total-cost (+ total-cost (* mincap cost)))
              (setq cur u))
            (setq total-flow (+ total-flow mincap))))
      (list total-flow total-cost)))))

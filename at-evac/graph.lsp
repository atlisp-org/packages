;;; ============================================================
;;; at-evac/graph.lsp — 疏散网络建图与最短路
;;; 依据：packages/docs/feature-plan-20261208-evacuation.md §6.1~6.3
;;; 支持 LINE / LWPOLYLINE / ARC；节点按容差合并，边权为曲线长度。
;;; 返回结构使用字符串键，避免本方言 :key 求值为 nil。
;;; ============================================================
(vl-load-com)

;;; ---------------------------------------------------------------
;;; 基础
;;; ---------------------------------------------------------------

(defun at-evac:ent-list (ss / res i n)
  "选择集 / ename / ename 列表统一成 ename 列表。"
  "ename 列表或 nil"
  "(at-evac:ent-list (ssget))"
  (cond
    ((null ss) nil)
    ((listp ss) ss)
    ((= (type ss) 'ENAME) (list ss))
    ((= (type ss) 'PICKSET)
     (setq res nil i 0 n (sslength ss))
     (while (< i n)
       (setq res (cons (ssname ss i) res))
       (setq i (1+ i)))
     (reverse res))
    (t nil)))

(defun at-evac:pt-dist (p1 p2)
  "两点平面距离（忽略 Z）。"
  "实数"
  "(at-evac:pt-dist '(0 0) '(3 4)) => 5.0"
  (distance (list (car p1) (cadr p1) 0.0)
            (list (car p2) (cadr p2) 0.0)))

(defun at-evac:seg-length (p1 p2 bulge / chord theta r)
  "线段/圆弧段长度：bulge=0 用弦长，否则按圆弧公式。"
  "实数"
  "(at-evac:seg-length '(0 0) '(1 1) 0) => 1.414"
  (setq chord (at-evac:pt-dist p1 p2))
  (if (or (null (numberp bulge)) (= bulge 0.0))
      chord
    (progn
      (setq theta (* 4.0 (atan (abs bulge))))
      (if (< (abs (sin (/ theta 2.0))) 1e-9)
          chord
        (progn
          (setq r (/ chord (* 2.0 (sin (/ theta 2.0)))))
          (* r theta))))))

(defun at-evac:lw-verts (ed / verts cur b pair)
  "解析 LWPOLYLINE 的 ((点 . 凸度) ...)。"
  "点对表"
  "(at-evac:lw-verts (entget (car (entsel))))"
  (setq verts nil cur nil b 0.0)
  (foreach pair ed
    (cond
      ((= (car pair) 10)
       (if cur (setq verts (cons (cons cur b) verts)))
       (setq cur (cdr pair) b 0.0))
      ((= (car pair) 42) (setq b (cdr pair)))))
  (if cur (setq verts (cons (cons cur b) verts)))
  (reverse verts))

(defun at-evac:curve-segments (e / ed typ pts segs p1 p2 b i n closed)
  "取曲线线段表 ((p1 p2 长度) ...)；不支持的类型返回 nil。"
  "线段表或 nil"
  "(at-evac:curve-segments (car (entsel)))"
  (setq ed (entget e) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LINE")
     (setq p1 (cdr (assoc 10 ed)) p2 (cdr (assoc 11 ed)))
     (list (list p1 p2 (at-evac:pt-dist p1 p2))))
    ((= typ "ARC")
     (list (list (vlax-curve-getStartPoint e)
                 (vlax-curve-getEndPoint e)
                 (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)))))
    ((= typ "LWPOLYLINE")
     (setq pts (at-evac:lw-verts ed)
           closed (if (and (assoc 70 ed) (= 1 (cdr (assoc 70 ed)))) T nil)
           segs nil i 0 n (length pts))
     (while (< i (1- n))
       (setq p1 (car (nth i pts))
             b (cdr (nth i pts))
             p2 (car (nth (1+ i) pts)))
       (setq segs (cons (list p1 p2 (at-evac:seg-length p1 p2 b)) segs))
       (setq i (1+ i)))
     (if (and closed (> n 1))
         (progn
           (setq p1 (car (nth (1- n) pts))
                 b (cdr (nth (1- n) pts))
                 p2 (car (nth 0 pts)))
           (setq segs (cons (list p1 p2 (at-evac:seg-length p1 p2 b)) segs))))
     (reverse segs))
    (t nil)))

;;; ---------------------------------------------------------------
;;; 建图
;;; ---------------------------------------------------------------

(defun at-evac:node-find (nodes pt tol / hit pair d)
  "按容差查找节点 id；找不到返回 nil。"
  "整数或 nil"
  "(at-evac:node-find nodes '(0 0) 50.0)"
  (setq hit nil)
  (foreach pair nodes
    (if (null hit)
        (progn
          (setq d (at-evac:pt-dist pt (list (cadr pair) (caddr pair))))
          (if (<= d tol) (setq hit (car pair))))))
  hit)

(defun at-evac:node-add (nodes pt tol / id)
  "加入节点，返回 (新节点表 . id)。"
  "点对"
  "(at-evac:node-add nodes '(0 0) 50.0)"
  (setq id (at-evac:node-find nodes pt tol))
  (if id
      (cons nodes id)
    (progn
      (setq id (length nodes))
      (cons (append nodes (list (list id (car pt) (cadr pt)))) id))))

(defun at-evac:adj-add (adj nid nbr eid / pair)
  "无向邻接表加边。"
  "alist"
  "(at-evac:adj-add adj 0 1 0)"
  (setq pair (assoc nid adj))
  (if pair
      (subst (cons nid (cons (cons nbr eid) (cdr pair))) pair adj)
    (append adj (list (list nid (cons nbr eid))))))

(defun at-evac:build-graph (ents tol / nodes edges adj e segs r n1 n2 eid len)
  "从 LINE/LWPOLYLINE/ARC 构建图，返回字符串键 alist（nodes/edges/adj）。
tol 为节点合并容差（图形单位）。"
  "alist 或 nil"
  "(at-evac:build-graph (ssget) 50.0)"
  (setq nodes nil edges nil adj nil)
  (foreach e (at-evac:ent-list ents)
    (foreach seg (at-evac:curve-segments e)
      (setq len (caddr seg))
      (if (and (numberp len) (> len 0.0))
          (progn
            (setq r (at-evac:node-add nodes (car seg) tol)
                  nodes (car r) n1 (cdr r))
            (setq r (at-evac:node-add nodes (cadr seg) tol)
                  nodes (car r) n2 (cdr r))
            (if (/= n1 n2)
                (progn
                  (setq eid (length edges)
                        edges (append edges (list (list eid n1 n2 len)))
                        adj (at-evac:adj-add adj n1 n2 eid)
                        adj (at-evac:adj-add adj n2 n1 eid))))))))
  (if nodes
      (list (cons "nodes" nodes)
            (cons "edges" edges)
            (cons "adj" adj))
    nil))

(defun at-evac:nearest-node (graph pt / best bestd pair d)
  "最近节点，返回 (id . 距离) 或 nil。"
  "点对或 nil"
  "(at-evac:nearest-node graph '(0 0))"
  (setq best nil bestd nil)
  (foreach pair (cdr (assoc "nodes" graph))
    (setq d (at-evac:pt-dist pt (list (cadr pair) (caddr pair))))
    (if (or (null best) (< d bestd))
        (setq best (car pair) bestd d)))
  (if best (cons best bestd) nil))

(defun at-evac:edge-length (graph eid / hit)
  "按边 id 取长度。"
  "实数或 nil"
  "(at-evac:edge-length graph 0)"
  (setq hit (assoc eid (cdr (assoc "edges" graph))))
  (if hit (nth 3 hit) nil))

(defun at-evac:adj-of (graph nid / hit)
  "取节点邻接表 ((邻居 . 边id) ...)。"
  "alist 或 nil"
  "(at-evac:adj-of graph 0)"
  (setq hit (assoc nid (cdr (assoc "adj" graph))))
  (if hit (cdr hit) nil))

;;; ---------------------------------------------------------------
;;; 多源最短路
;;; ---------------------------------------------------------------

(defun at-evac:assoc-put (alist key val / hit)
  "设置 alist 键值（不存在则追加）。"
  "alist"
  "(at-evac:assoc-put '((0 . 1)) 0 2)"
  (setq hit (assoc key alist))
  (if hit
      (subst (cons key val) hit alist)
    (append alist (list (cons key val)))))

(defun at-evac:dist-to-exits (graph exits / nodes n dist prev ex visited
                              i best bestd pair hit d nd cur nbr eid)
  "多源 Dijkstra：所有出口距离 0，返回 dist/prev/exit 三个 alist。"
  "alist 或 nil"
  "(at-evac:dist-to-exits graph exits)"
  (setq nodes (cdr (assoc "nodes" graph))
        n (length nodes)
        dist nil prev nil ex nil visited nil i 0)
  ;; 初始化出口节点
  (setq i 0)
  (foreach pair exits
    (setq dist (at-evac:assoc-put dist (cdr (assoc "node" pair)) 0.0)
          prev (at-evac:assoc-put prev (cdr (assoc "node" pair)) nil)
          ex (at-evac:assoc-put ex (cdr (assoc "node" pair)) i))
    (setq i (1+ i)))
  ;; O(V^2) Dijkstra
  (setq i 0)
  (while (< i n)
    (setq best nil bestd nil)
    (foreach pair nodes
      (if (not (member (car pair) visited))
          (progn
            (setq hit (assoc (car pair) dist))
            (if (and hit (or (null best) (< (cdr hit) bestd)))
                (setq best (car pair) bestd (cdr hit))))))
    (if (null best)
        (setq i n)
      (progn
        (setq visited (cons best visited))
        (setq d (cdr (assoc best dist)))
        (foreach edge (at-evac:adj-of graph best)
          (setq nbr (car edge)
                eid (cdr edge)
                nd (+ d (at-evac:edge-length graph eid)))
          (setq hit (assoc nbr dist))
          (if (or (null hit) (< nd (cdr hit)))
              (progn
                (setq dist (at-evac:assoc-put dist nbr nd)
                      prev (at-evac:assoc-put prev nbr best)
                      ex (at-evac:assoc-put ex nbr (cdr (assoc best ex)))))))
        (setq i (1+ i)))))
  (list (cons "dist" dist) (cons "prev" prev) (cons "exit" ex)))

(defun at-evac:path-nodes (dij node / res cur)
  "从节点沿 prev 回溯到出口，返回节点 id 表（含起终点）。"
  "整数表或 nil"
  "(at-evac:path-nodes dij 3)"
  (if (null (assoc node (cdr (assoc "dist" dij))))
      nil
    (progn
      (setq res nil cur node)
      (while cur
        (setq res (cons cur res))
        (setq cur (cdr (assoc cur (cdr (assoc "prev" dij))))))
      (reverse res))))

;;; ============================================================
;;; networkx/graph.lsp — 通用图结构与路径算法（P0-1）
;;; 图表示：字符串键 alist
;;;   (("adj" . ((节点 . ((邻接节点 . 权重) ...)) ...))
;;;    ("nodes" . (节点 ...))
;;;    ("directed" . nil))
;;; 节点用 equal 比较，可为字符串/数字/符号/列表；边输入格式
;;;   ((a b) ...) 或 ((a b w) ...)，默认权重 1.0；无向边双向加入。
;;; 依赖：无（纯 AutoLISP 逻辑）
;;; ============================================================

;;; ---------------------------------------------------------------
;;; 内部 alist / 列表工具
;;; ---------------------------------------------------------------

(defun networkx:alist-get (key alist / pair)
  "内部：取 alist 中 key 对应的值（equal 比较），缺失返回 nil。"
  "任意值或 nil"
  "(networkx:alist-get \"a\" '((\"a\" . 1))) => 1"
  (setq pair (assoc key alist))
  (if pair (cdr pair) nil))

(defun networkx:alist-put (key val alist / pair)
  "内部：返回把 key 设为 val 的新 alist（已存在则替换）。"
  "新 alist"
  "(networkx:alist-put \"a\" 2 '((\"a\" . 1))) => ((\"a\" . 2))"
  (setq pair (assoc key alist))
  (if pair
      (subst (cons key val) pair alist)
    (cons (cons key val) alist)))

(defun networkx:remove-one (item lst / done out)
  "内部：从 lst 中删除第一个与 item equal 的元素。"
  "新列表"
  "(networkx:remove-one 2 '(1 2 3)) => (1 3)"
  (setq done nil out nil)
  (foreach x lst
    (if (and (not done) (equal x item))
        (setq done T)
      (setq out (cons x out))))
  (reverse out))

(defun networkx:last-elem (lst)
  "内部：取列表末元素（规避 last 返回原子的问题）。"
  "末元素或 nil"
  "(networkx:last-elem '(1 2 3)) => 3"
  (if lst (car (reverse lst)) nil))

(defun networkx:member-ci (item lst / hit)
  "内部：大小写不敏感判断字符串 item 是否在 lst 中。"
  "T 或 nil"
  "(networkx:member-ci \"abc\" '(\"ABC\")) => T"
  (setq hit nil)
  (foreach x lst
    (if (and (null hit) (stringp x) (stringp item)
             (= (strcase x) (strcase item)))
        (setq hit T)))
  (if hit T nil))

;;; ---------------------------------------------------------------
;;; 图结构与增改
;;; ---------------------------------------------------------------

(defun networkx:graph-set (g adj nodes / directed)
  "内部：用新的邻接表/节点表重建图结构。"
  "图结构"
  "(networkx:graph-set g adj nodes)"
  (setq directed (cdr (assoc "directed" g)))
  (list (cons "adj" adj)
        (cons "nodes" nodes)
        (cons "directed" (if directed T))))

(defun networkx:graph-empty (directed)
  "创建空图。directed 为真时建为有向图（默认无向）。
返回图结构 alist。"
  "图结构"
  "(networkx:graph-empty nil)"
  (list (cons "adj" nil)
        (cons "nodes" nil)
        (cons "directed" (if directed T))))

(defun networkx:graph-adj (g)
  "取图的邻接表（(节点 . ((邻接 . 权重) ...)) ...）。"
  "alist"
  "(networkx:graph-adj (networkx:graph-empty nil)) => nil"
  (networkx:alist-get "adj" g))

(defun networkx:graph-nodes (g)
  "取图的节点列表。"
  "节点列表"
  "(networkx:graph-nodes (networkx:graph-build '(1 2) '((1 2)))) => (1 2)"
  (networkx:alist-get "nodes" g))

(defun networkx:graph-directed-p (g)
  "图是否为有向图，返回 T 或 nil。"
  "T 或 nil"
  "(networkx:graph-directed-p (networkx:graph-empty nil)) => nil"
  (if (cdr (assoc "directed" g)) T nil))

(defun networkx:add-node (g node / adj nodes)
  "向图添加节点（已存在则原样返回）。node 不能为 nil。
返回新的图结构。"
  "图结构"
  "(networkx:add-node (networkx:graph-empty nil) \"A\")"
  (if (or (null g) (null node))
      g
    (progn
      (setq adj (networkx:graph-adj g)
            nodes (networkx:graph-nodes g))
      (if (assoc node adj)
          g
        (networkx:graph-set g
                            (networkx:alist-put node nil adj)
                            (if (member node nodes)
                                nodes
                              (append nodes (list node))))))))

(defun networkx:add-edge (g a b weight / adj directed p row)
  "向图添加一条边（端点自动建节点）。无向图双向加入。
weight 为数字时作为权重，否则默认 1.0。返回新的图结构。"
  "图结构"
  "(networkx:add-edge (networkx:graph-empty nil) \"A\" \"B\" 2.0)"
  (if (or (null g) (null a) (null b))
      g
    (progn
      (setq p (if (numberp weight) weight 1.0))
      (setq g (networkx:add-node (networkx:add-node g a) b)
            adj (networkx:graph-adj g)
            directed (networkx:graph-directed-p g)
            row (networkx:alist-put b p (cdr (assoc a adj)))
            adj (networkx:alist-put a row adj))
      (if (not directed)
          (setq row (networkx:alist-put a p (cdr (assoc b adj)))
                adj (networkx:alist-put b row adj)))
      (networkx:graph-set g adj (networkx:graph-nodes g)))))

(defun networkx:graph-build-directed (nodes edges directed / g e w)
  "按节点列表与边列表建图（directed 为真时有向图，否则无向图）。
edges 元素为 (a b) 或 (a b w)，权重缺省 1.0；边端点自动补充为节点。
有向图每条边只按 a->b 方向加入；最短路、全部路径等均沿边的方向走，
不能逆行（反向不可达返回 nil）。AutoLISP 不支持可选参数，需要显式传入
directed（nil 等价于 graph-build 的无向图）。
返回图结构。"
  "图结构"
  "(networkx:graph-build-directed '(\"A\" \"B\") '((\"A\" \"B\" 2.0)) T)"
  (setq g (networkx:graph-empty directed))
  (foreach n nodes
    (if n (setq g (networkx:add-node g n))))
  (foreach e edges
    (if (and (listp e) (>= (length e) 2) (car e) (cadr e))
        (progn
          (setq w (if (and (caddr e) (numberp (caddr e))) (caddr e) 1.0))
          (setq g (networkx:add-edge g (car e) (cadr e) w)))))
  g)

(defun networkx:graph-build (nodes edges)
  "按节点列表与边列表建无向图（保留两参数契约）。
edges 元素为 (a b) 或 (a b w)，权重缺省 1.0；无向边双向加入。
建有向图请用 (networkx:graph-build-directed nodes edges T)
（AutoLISP 不支持可选参数，不能省略第三个实参）。
返回图结构。"
  "图结构"
  "(networkx:graph-build '(\"A\" \"B\") '((\"A\" \"B\" 2.0)))"
  (networkx:graph-build-directed nodes edges nil))

;;; ---------------------------------------------------------------
;;; 查询
;;; ---------------------------------------------------------------

(defun networkx:neighbors (g node / row)
  "取节点 node 的邻接节点列表（不存在返回 nil）。"
  "节点列表"
  "(networkx:neighbors g \"A\") => (\"B\" \"C\")"
  (setq row (cdr (assoc node (networkx:graph-adj g))))
  (if row (mapcar 'car row) nil))

(defun networkx:neighbors-weights (g node / row)
  "取节点 node 的带权邻接表 ((邻接 . 权重) ...)。"
  "alist"
  "(networkx:neighbors-weights g \"A\") => ((\"B\" . 2.0))"
  (setq row (cdr (assoc node (networkx:graph-adj g))))
  (if row row nil))

(defun networkx:edge-weight (g a b / row pair)
  "取边 a-b 的权重；边不存在返回 nil。"
  "实数或 nil"
  "(networkx:edge-weight g \"A\" \"B\") => 2.0"
  (setq row (cdr (assoc a (networkx:graph-adj g))))
  (setq pair (assoc b row))
  (if pair (cdr pair) nil))

(defun networkx:has-negative-weight-p (g / found)
  "内部：图中是否存在负权边。"
  "T 或 nil"
  "(networkx:has-negative-weight-p g)"
  (setq found nil)
  (foreach row (networkx:graph-adj g)
    (foreach nb (cdr row)
      (if (and (numberp (cdr nb)) (< (cdr nb) 0.0))
          (setq found T))))
  (if found T nil))

(defun networkx:path-length (g path / total ok prev cur w)
  "计算路径（节点列表）的权重和。任一相邻边不存在返回 nil。
单节点路径返回 0.0。"
  "实数或 nil"
  "(networkx:path-length g '(\"A\" \"B\")) => 2.0"
  (if (or (null path) (not (listp path)))
      nil
    (progn
      (setq total 0.0 ok T prev nil)
      (foreach cur path
        (if prev
            (progn
              (setq w (networkx:edge-weight g prev cur))
              (if (null w)
                  (setq ok nil)
                (if (numberp w) (setq total (+ total w)) (setq ok nil)))))
        (setq prev cur))
      (if ok total nil))))

;;; ---------------------------------------------------------------
;;; 最短路（Dijkstra 非负权 / Bellman-Ford 负权）
;;; ---------------------------------------------------------------

(defun networkx:edge-list (g / edges row)
  "内部：把邻接表展开为边列表 ((u v w) ...)。"
  "边列表"
  "(networkx:edge-list g) => ((\"A\" \"B\" 2.0))"
  (setq edges nil)
  (foreach row (networkx:graph-adj g)
    (foreach nb (cdr row)
      (setq edges (cons (list (car row) (car nb) (cdr nb)) edges))))
  (reverse edges))

(defun networkx:bellman-ford (g start end / adj nodes edges dist prev
                              changed iter edge u v w du nd alt bad path)
  "用 Bellman-Ford 求 start 到 end 的最短路径，返回节点列表或 nil。
支持负权边；有向图只沿 a->b 方向松弛，不逆行。
若存在从 start 可达且能到达 end 的负权环，打印提示并返回 nil。
start 不存在或不可达返回 nil。"
  "节点列表或 nil"
  "(networkx:bellman-ford g \"A\" \"C\")"
  (cond
    ((null g) nil)
    ((or (null start) (null end)) nil)
    ((null (assoc start (networkx:graph-adj g))) nil)
    ((equal start end) (list start))
    (t
     (setq adj (networkx:graph-adj g)
           nodes (networkx:graph-nodes g)
           edges (networkx:edge-list g)
           dist (list (cons start 0.0))
           prev nil
           changed T
           iter 0)
     (while (and changed (< iter (1- (length nodes))))
       (setq changed nil
             iter (1+ iter))
       (foreach edge edges
         (setq u (car edge)
               v (cadr edge)
               w (caddr edge)
               du (networkx:alist-get u dist))
         (if du
             (progn
               (setq nd (+ du w)
                     alt (networkx:alist-get v dist))
               (if (or (null alt) (< nd alt))
                   (setq dist (networkx:alist-put v nd dist)
                         prev (networkx:alist-put v u prev)
                         changed T))))))
     (setq bad nil)
     (foreach edge edges
       (if (null bad)
           (progn
             (setq u (car edge)
                   v (cadr edge)
                   w (caddr edge)
                   du (networkx:alist-get u dist))
             (if du
                 (progn
                   (setq nd (+ du w)
                         alt (networkx:alist-get v dist))
                   (if (and (or (null alt) (< nd alt))
                            (networkx:connected-p g v end))
                       (setq bad T)))))))
     (cond
       (bad
        (princ "\nnetworkx: 检测到影响最短路的负权环，无法给出最短路径。")
        nil)
       ((null (assoc end dist)) nil)
       (t
        (setq path (list end)
              u (networkx:alist-get end prev))
        (while (and u (not (equal u start)))
          (setq path (cons u path)
                u (networkx:alist-get u prev)))
        (if (equal u start)
            (cons start path)
          nil))))))

(defun networkx:bellman-ford-len (g start end / path len)
  "用 Bellman-Ford 求最短路径及其权重和，返回 (路径 长度) 或 nil。"
  "(路径 实数) 或 nil"
  "(networkx:bellman-ford-len g \"A\" \"C\")"
  (setq path (networkx:bellman-ford g start end))
  (if path
      (progn
        (setq len (networkx:path-length g path))
        (if len (list path len) nil))
    nil))

(defun networkx:shortest-path (g start end / adj dist prev u du row unvisited
                               cand minval nd alt path)
  "求 start 到 end 的最短路径，返回节点列表或 nil。
无负权边时使用 Dijkstra；存在负权边时自动改用 Bellman-Ford。
有向图只沿边的方向走，反向不可达返回 nil；无向图双向可走。
（负权环影响结果时打印提示并返回 nil。）start 不存在或不可达返回 nil。"
  "节点列表或 nil"
  "(networkx:shortest-path g \"A\" \"C\")"
  (cond
    ((null g) nil)
    ((or (null start) (null end)) nil)
    ((null (assoc start (networkx:graph-adj g))) nil)
    ((equal start end) (list start))
    ((networkx:has-negative-weight-p g)
     (networkx:bellman-ford g start end))
    (t
     (setq adj (networkx:graph-adj g)
           unvisited (networkx:graph-nodes g)
           dist (list (cons start 0.0))
           prev nil)
     (while unvisited
       (setq u nil minval nil)
       (foreach cand unvisited
         (setq du (networkx:alist-get cand dist))
         (if (and du (or (null minval) (< du minval)))
             (setq u cand minval du)))
       (if (null u)
           (setq unvisited nil)
         (progn
           (setq unvisited (networkx:remove-one u unvisited))
           (if (equal u end)
               (setq unvisited nil)
             (progn
               (setq row (cdr (assoc u adj)))
               (foreach nb row
                 (setq nd (+ minval (cdr nb)))
                 (if (member (car nb) unvisited)
                     (progn
                       (setq alt (networkx:alist-get (car nb) dist))
                       (if (or (null alt) (< nd alt))
                           (setq dist (networkx:alist-put (car nb) nd dist)
                                 prev (networkx:alist-put (car nb) u prev)))))))))))
     (if (null (assoc end dist))
         nil
       (progn
         (setq path nil u end)
         (while u
           (setq path (cons u path))
           (if (equal u start)
               (setq u nil)
             (setq u (networkx:alist-get u prev))))
         (if (and path (equal (car path) start)) path nil))))))

(defun networkx:shortest-path-len (g start end / path len)
  "求最短路径及其权重和，返回 (路径 长度) 或 nil。"
  "(路径 实数) 或 nil"
  "(networkx:shortest-path-len g \"A\" \"C\")"
  (setq path (networkx:shortest-path g start end))
  (if path
      (progn
        (setq len (networkx:path-length g path))
        (if len (list path len) nil))
    nil))

;;; ---------------------------------------------------------------
;;; 全部简单路径 / 必经点路径
;;; ---------------------------------------------------------------

(defun networkx:all-paths-dfs (g cur end visited path acc maxn / res row nb)
  "内部：DFS 收集简单路径（path 为逆序前缀）。"
  "累积路径列表"
  "(networkx:all-paths-dfs g start end (list start) nil nil 50)"
  (if (equal cur end)
      (cons (reverse (cons cur path)) acc)
    (if (>= (length acc) maxn)
        acc
      (progn
        (setq res acc
              row (cdr (assoc cur (networkx:graph-adj g))))
        (foreach nb row
          (if (< (length res) maxn)
              (if (not (member (car nb) visited))
                  (setq res (networkx:all-paths-dfs
                             g (car nb) end
                             (cons (car nb) visited)
                             (cons cur path)
                             res maxn)))))
        res))))

(defun networkx:all-paths (g start end max-paths / maxn res)
  "返回从 start 到 end 的所有简单路径列表（DFS + 已访问集合）。
有向图只沿边的方向走，不逆行；无向图双向可走。
max-paths 为上限（缺省 50，<=0 或非数字按 50）。找不到返回 nil。"
  "路径列表或 nil"
  "(networkx:all-paths g \"A\" \"C\" 50)"
  (setq maxn (if (and (numberp max-paths) (> max-paths 0))
                 (fix max-paths)
               50))
  (cond
    ((null g) nil)
    ((or (null start) (null end)) nil)
    ((null (assoc start (networkx:graph-adj g))) nil)
    ((null (assoc end (networkx:graph-adj g))) nil)
    (t
     (setq res (networkx:all-paths-dfs g start end (list start) nil nil maxn))
     (if res (reverse res) nil))))

(defun networkx:simple-path-p (path / seen ok)
  "内部：路径是否不含重复节点（简单路径）。"
  "T 或 nil"
  "(networkx:simple-path-p '(\"A\" \"B\")) => T"
  (setq seen nil ok T)
  (foreach node path
    (if (member node seen)
        (setq ok nil)
      (setq seen (cons node seen))))
  (if ok T nil))

(defun networkx:segment-pairs (seq / pairs prev)
  "内部：节点序列 -> 相邻点对 ((a b) (b c) ...)。"
  "点对列表"
  "(networkx:segment-pairs '(1 2 3)) => ((1 2) (2 3))"
  (setq pairs nil prev nil)
  (foreach x seq
    (if prev
        (setq pairs (append pairs (list (list prev x)))))
    (setq prev x))
  pairs)

(defun networkx:combine-paths (prefixes segs maxn / out p s combined)
  "内部：把已有前缀路径与下一段路径拼接（去掉重复的衔接点），
只保留简单路径，最多 maxn 条。"
  "拼接后的路径列表"
  "(networkx:combine-paths '((1)) '((1 2)) 50) => ((1 2))"
  (setq out nil)
  (foreach p prefixes
    (foreach s segs
      (if (< (length out) maxn)
          (if (equal (networkx:last-elem p) (car s))
              (progn
                (setq combined (append p (cdr s)))
                (if (networkx:simple-path-p combined)
                    (setq out (cons combined out))))))))
  (if out (reverse out) nil))

(defun networkx:paths-with-waypoints (g start end waypoints max-paths
                                      / maxn wps seq pairs res segs ok pair)
  "返回从 start 到 end 且按顺序经过 waypoints 的简单路径列表。
waypoints 为必经点列表（nil 等价于 all-paths）。max-paths 缺省 50。
任一段不可达返回 nil。"
  "路径列表或 nil"
  "(networkx:paths-with-waypoints g \"A\" \"D\" '(\"B\") 50)"
  (setq maxn (if (and (numberp max-paths) (> max-paths 0))
                 (fix max-paths)
               50))
  (cond
    ((null g) nil)
    ((or (null start) (null end)) nil)
    ((null waypoints) (networkx:all-paths g start end maxn))
    (t
     (setq wps (if (listp waypoints) waypoints (list waypoints)))
     (setq seq (append (list start) wps (list end)))
     (setq pairs (networkx:segment-pairs seq)
           res (list (list start))
           ok T)
     (foreach pair pairs
       (if ok
           (progn
             (setq segs (networkx:all-paths g (car pair) (cadr pair) maxn))
             (if (null segs)
                 (setq ok nil res nil)
               (progn
                 (setq res (networkx:combine-paths res segs maxn))
                 (if (null res) (setq ok nil)))))))
     res)))

;;; ---------------------------------------------------------------
;;; 连通性 / 校验
;;; ---------------------------------------------------------------

(defun networkx:connected-p (g a b / visited queue cur row hit)
  "判断节点 a 与 b 是否连通（BFS），返回 T 或 nil。
有向图按从 a 出发的可达性判断（只走正向边）；无向图等价于双向连通。"
  "T 或 nil"
  "(networkx:connected-p g \"A\" \"C\")"
  (cond
    ((null g) nil)
    ((or (null a) (null b)) nil)
    ((equal a b) T)
    ((null (assoc a (networkx:graph-adj g))) nil)
    (t
     (setq visited (list a)
           queue (list a)
           hit nil)
     (while (and queue (null (member b visited)))
       (setq cur (car queue)
             queue (cdr queue))
       (setq row (cdr (assoc cur (networkx:graph-adj g))))
       (foreach nb row
         (if (not (member (car nb) visited))
             (setq visited (cons (car nb) visited)
                   queue (append queue (list (car nb)))))))
     (if (member b visited) T nil))))

(defun networkx:components (g / remaining comps comp queue visited cur row start-node)
  "返回图的连通分量列表（每个分量为节点列表）。"
  "节点列表的列表"
  "(networkx:components (networkx:graph-build '(\"A\" \"B\" \"C\") '((\"A\" \"B\"))))"
  (setq remaining (networkx:graph-nodes g)
        comps nil)
  (while remaining
    (setq start-node (car remaining)
          comp (list start-node)
          queue (list start-node)
          visited (list start-node))
    (while queue
      (setq cur (car queue)
            queue (cdr queue))
      (setq row (cdr (assoc cur (networkx:graph-adj g))))
      (foreach nb row
        (if (not (member (car nb) visited))
            (setq visited (cons (car nb) visited)
                  comp (cons (car nb) comp)
                  queue (append queue (list (car nb)))))))
    (setq comps (cons (reverse comp) comps))
    (foreach x visited
      (setq remaining (networkx:remove-one x remaining))))
  (if comps (reverse comps) nil))

(defun networkx:validate-edges (edges / idx errs e w)
  "校验边列表，返回 ((序号 错误说明) ...)，全部合法返回 nil。
检查：边必须是至少 2 元素的表、端点非 nil、权重为数字且非负。"
  "((整数 字符串) ...) 或 nil"
  "(networkx:validate-edges '((1 2) (3 nil) (4 5 -1)))"
  (setq idx 0 errs nil)
  (foreach e edges
    (cond
      ((not (listp e))
       (setq errs (cons (list idx "边不是列表") errs)))
      ((< (length e) 2)
       (setq errs (cons (list idx "边缺少端点") errs)))
      ((null (car e))
       (setq errs (cons (list idx "起点为 nil") errs)))
      ((null (cadr e))
       (setq errs (cons (list idx "终点为 nil") errs)))
      (t
       (setq w (caddr e))
       (if (and w (not (numberp w)))
           (setq errs (cons (list idx "权重不是数字") errs)))
       (if (and (numberp w) (< w 0.0))
           (setq errs (cons (list idx "权重为负数") errs)))))
    (setq idx (1+ idx)))
  (if errs (reverse errs) nil))

;;; ---------------------------------------------------------------
;;; 图导出 / 导入（P2，供 at-wire 等包持久化）
;;; 导出 alist 键统一用字符串：
;;;   (("format" . "networkx-graph") ("version" . 1)
;;;    ("directed" . T/nil) ("nodes" . (...)) ("edges" . ((u v w) ...)))
;;; 无向图导出时每条边只保留一次（不展开反向边），孤立节点保留。
;;; ---------------------------------------------------------------

(defun networkx:pair-seen-p (a b seen / hit)
  "内部：无向边 (a b) 是否已在 seen（按无向等价，含 a=b）中出现。"
  "T 或 nil"
  "(networkx:pair-seen-p \"A\" \"B\" '((\"B\" \"A\"))) => T"
  (setq hit nil)
  (foreach p seen
    (if (or (and (equal (car p) a) (equal (cadr p) b))
            (and (equal (car p) b) (equal (cadr p) a)))
        (setq hit T)))
  (if hit T nil))

(defun networkx:graph-edges (g / out seen row u v w)
  "取图的去重边列表 ((u v w) ...)，用于导出/持久化。
有向图按方向各保留一条；无向图每条无向边只保留一次（不展开反向边）；
自环保留一次；孤立节点不在边列表中（由节点列表保留）。"
  "边列表"
  "(networkx:graph-edges (networkx:graph-build '(\"A\" \"B\") '((\"A\" \"B\" 2.0))))"
  (setq out nil seen nil)
  (foreach row (networkx:graph-adj g)
    (setq u (car row))
    (foreach nb (cdr row)
      (setq v (car nb)
            w (cdr nb))
      (if (networkx:graph-directed-p g)
          (setq out (cons (list u v w) out))
        (if (not (networkx:pair-seen-p u v seen))
            (setq seen (cons (list u v) seen)
                  out (cons (list u v w) out))))))
  (if out (reverse out) nil))

(defun networkx:graph-to-alist (g)
  "把图导出为可持久化的 alist（边表 + 节点表 + 方向），供 at-wire 等包保存。
格式：((\"format\" . \"networkx-graph\") (\"version\" . 1)
       (\"directed\" . T/nil) (\"nodes\" . (节点 ...))
       (\"edges\" . ((u v w) ...)))
g 为 nil 时返回 nil。无向图边表不重复反向边；孤立节点保留。
可用 networkx:graph-from-alist 还原为图结构。"
  "alist 或 nil"
  "(networkx:graph-to-alist g)"
  (if (null g)
      nil
    (list (cons "format" "networkx-graph")
          (cons "version" 1)
          (cons "directed" (if (networkx:graph-directed-p g) T nil))
          (cons "nodes" (networkx:graph-nodes g))
          (cons "edges" (networkx:graph-edges g)))))

(defun networkx:graph-from-alist (alist / directed nodes edges)
  "从 networkx:graph-to-alist 导出的 alist 还原图结构。
也兼容直接传入内部图 alist（含 \"adj\" 键）或仅含 \"nodes\"/\"edges\"/\"directed\"
的简化 alist；缺失 \"directed\" 按无向图处理，缺失节点表/边表按空表处理。
alist 非表或非法格式返回 nil（不报错、不产生交互）。"
  "图结构或 nil"
  "(networkx:graph-from-alist (networkx:graph-to-alist g))"
  (cond
    ((null alist) (networkx:graph-empty nil))
    ((not (listp alist)) nil)
    (t
     (setq directed (cdr (assoc "directed" alist)))
     (if (assoc "adj" alist)
         ;; 内部图结构：按邻接表重建（保留方向/边权/节点）
         (progn
           (setq nodes (networkx:alist-get "nodes" alist))
           (networkx:graph-set
            (list (cons "adj" nil)
                  (cons "nodes" nil)
                  (cons "directed" (if directed T)))
            (cdr (assoc "adj" alist))
            (if nodes nodes (mapcar 'car (cdr (assoc "adj" alist))))))
       (progn
         (setq nodes (networkx:alist-get "nodes" alist)
               edges (networkx:alist-get "edges" alist))
         (if (and (null nodes) (null edges) (null directed)
                  (null (assoc "directed" alist))
                  (null (assoc "nodes" alist))
                  (null (assoc "edges" alist)))
             nil
           (networkx:graph-build-directed
            (if (listp nodes) nodes nil)
            (if (listp edges) edges nil)
            directed)))))))

(defun networkx:graph-export (g)
  "networkx:graph-to-alist 的别名：导出可持久化 alist。"
  "alist 或 nil"
  "(networkx:graph-export g)"
  (networkx:graph-to-alist g))

(defun networkx:graph-import (alist)
  "networkx:graph-from-alist 的别名：从导出 alist 还原图结构。"
  "图结构或 nil"
  "(networkx:graph-import (networkx:graph-to-alist g))"
  (networkx:graph-from-alist alist))

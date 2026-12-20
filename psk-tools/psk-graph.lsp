;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; psk-tools/psk-graph.lsp — 管网图算法：连通分量 / 连通检查 / 起终点路径
;;
;; 复用通用 networkx 包的图算法 API（懒加载，不 require at-runtime）：
;;   networkx:graph-build nodes edges
;;   networkx:shortest-path graph start end
;;   networkx:shortest-path-len graph start end   -> (path length)
;;   networkx:all-paths graph start end max-paths
;;   networkx:paths-with-waypoints graph start end waypoints max-paths
;;   networkx:connected-p graph a b
;;   networkx:components graph
;;
;; 若 networkx 未安装或缺少新图算法 API：返回 nil 并 princ 提示。
;; 容差配置：全局 @psk:graph-tol（缺省 1.0），端点按该容差量化成节点。
;; 提供无交互 AI 入口 psk:ai-* 与菜单「管道2」的交互命令；失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null @psk:graph-tol) (setq @psk:graph-tol 1.0))

;; ============ 公共辅助 ============

(defun psk:graph-tol-value ()
  "读取构图容差 @psk:graph-tol（缺省 1.0）。"
  "实数"
  "(psk:graph-tol-value)"
  (if (and (numberp @psk:graph-tol) (> @psk:graph-tol 0.0))
      (float @psk:graph-tol)
      1.0))

(defun psk:graph-net-ensure (/ r)
  "确保通用图算法 API (networkx:graph-build) 可用；缺失时打印提示并返回 nil。"
  "T / nil"
  "(psk:graph-net-ensure)"
  (if (null networkx:graph-build)
      (setq r (vl-catch-all-apply 'require (list 'networkx:*))))
  (if networkx:graph-build
      T
      (progn
        (princ "\n[psk] 管网分析需要 networkx 包图算法 API (networkx:graph-build)。")
        nil)))

(defun psk:graph-pt2 (pt)
  "把点归一化为二维实数点 (x y)。"
  "二维点"
  "(psk:graph-pt2 '(1 2 3))"
  (list (float (car pt)) (float (cadr pt))))

(defun psk:graph-round (v tol / q)
  "把实数 v 按容差 tol 取整到网格（四舍五入，支持负数）。"
  "实数"
  "(psk:graph-round 12.3 1.0)"
  (setq q (/ (float v) tol))
  (if (< q 0.0)
      (setq q (fix (- q 0.5)))
      (setq q (fix (+ q 0.5))))
  (* tol (float q)))

(defun psk:graph-quant (pt tol)
  "按容差 tol 把点量化成节点坐标。"
  "二维点"
  "(psk:graph-quant '(12 8) 1.0)"
  (list (psk:graph-round (car pt) tol)
        (psk:graph-round (cadr pt) tol)))

(defun psk:graph-poly-segs (pts closed / n i res)
  "折线点表转线段表；closed 为真且点数>2 时补首尾闭合段。"
  "线段表 ((p1 p2) ...)"
  "(psk:graph-poly-segs '((0 0) (10 0)) nil)"
  (setq n (length pts))
  (if (< n 2)
      nil
      (progn
        (setq i 0 res nil)
        (while (< i (1- n))
          (setq res (cons (list (nth i pts) (nth (1+ i) pts)) res))
          (setq i (1+ i)))
        (if (and closed (> n 2)
                 (not (equal (car pts) (car (reverse pts)) 1e-9)))
            (setq res (cons (list (car (reverse pts)) (car pts)) res)))
        (reverse res))))

(defun psk:graph-ent-segs (ent / typ ed p10 p11 pts next)
  "从 LINE / LWPOLYLINE / POLYLINE 图元提取线段表（二维点）。"
  "线段表 / nil"
  "(psk:graph-ent-segs (car (entsel)))"
  (if (not (eq 'ename (type ent)))
      nil
      (progn
        (setq ed (entget ent)
              typ (cdr (assoc 0 ed)))
        (cond
         ((= typ "LINE")
          (setq p10 (psk:graph-pt2 (cdr (assoc 10 ed)))
                p11 (psk:graph-pt2 (cdr (assoc 11 ed))))
          (if (equal p10 p11 1e-9) nil (list (list p10 p11))))
         ((= typ "LWPOLYLINE")
          (setq pts (mapcar 'psk:graph-pt2
                            (mapcar 'cdr
                                    (vl-remove-if-not
                                     '(lambda (x) (= 10 (car x)))
                                     ed))))
          (psk:graph-poly-segs pts (= 1 (logand 1 (cdr (assoc 70 ed))))))
         ((= typ "POLYLINE")
          (setq next (entnext ent) pts nil)
          (while (and next (= "VERTEX" (cdr (assoc 0 (entget next)))))
            (setq pts (append pts
                              (list (psk:graph-pt2 (cdr (assoc 10 (entget next)))))))
            (setq next (entnext next)))
          (psk:graph-poly-segs pts (= 1 (logand 1 (cdr (assoc 70 ed))))))
         (T nil)))))

(defun psk:graph-segments (lines / first segs)
  "把线图元 / ename 表 / 折线点表 / 线段表统一成线段表 ((p1 p2) ...)（二维点）。
lines 支持：
  - 单个 ename（LINE/LWPOLYLINE/POLYLINE）
  - ename 列表
  - 折线点表 ((x y) (x y) ...) / ((x y z) ...)
  - 线段表 (((x y) (x y)) ...)"
  "线段表 / nil"
  "(psk:graph-segments '((0 0) (10 0)))"
  (cond
   ((null lines) nil)
   ((eq 'ename (type lines))
    (psk:graph-ent-segs lines))
   ((listp lines)
    (setq first (car lines))
    (cond
     ((numberp first)
      (psk:graph-poly-segs (mapcar 'psk:graph-pt2 lines) nil))
     ((eq 'ename (type first))
      (setq segs nil)
      (foreach e lines
        (if (eq 'ename (type e))
            (setq segs (append segs (psk:graph-ent-segs e)))))
      segs)
     ((listp first)
      (cond
       ((listp (car first))
        (setq segs nil)
        (foreach seg lines
          (if (and (listp seg) (>= (length seg) 2)
                   (listp (car seg)) (listp (cadr seg)))
              (setq segs (append segs
                                 (list (list (psk:graph-pt2 (car seg))
                                             (psk:graph-pt2 (cadr seg))))))))
        segs)
       ((numberp (car first))
        (psk:graph-poly-segs (mapcar 'psk:graph-pt2 lines) nil))
       (T nil)))
     (T nil)))
   (T nil)))

(defun psk:graph-collect (lines tol / segs nodes edges a b w)
  "由输入线段构建量化节点表与带权边表，返回 (nodes edges segs)。"
  "(节点表 边表 线段表)"
  "(psk:graph-collect '((0 0) (10 0)) 1.0)"
  (setq segs (psk:graph-segments lines)
        nodes nil
        edges nil)
  (foreach seg segs
    (setq a (psk:graph-quant (car seg) tol)
          b (psk:graph-quant (cadr seg) tol))
    (if (not (equal a b 1e-9))
        (progn
          (if (null (member a nodes)) (setq nodes (append nodes (list a))))
          (if (null (member b nodes)) (setq nodes (append nodes (list b))))
          (setq w (distance (psk:graph-pt2 (car seg)) (psk:graph-pt2 (cadr seg))))
          (setq edges (append edges (list (list a b w)))))))
  (list nodes edges segs))

(defun psk:graph-build-ctx (lines tol / data nodes edges r)
  "内部：构建网络安全图上下文 (graph nodes edges)；失败返回 nil 并 princ 提示。"
  "(graph nodes edges) / nil"
  "(psk:graph-build-ctx '((0 0) (10 0)) 1.0)"
  (if (null (psk:graph-net-ensure))
      nil
      (progn
        (setq data (psk:graph-collect lines tol)
              nodes (car data)
              edges (cadr data))
        (if (or (null nodes) (null edges))
            (progn
              (princ "\n[psk] 未找到可用的线段。")
              nil)
            (progn
              (setq r (vl-catch-all-apply 'networkx:graph-build (list nodes edges)))
              (if (vl-catch-all-error-p r)
                  (progn
                    (princ (strcat "\n[psk] networkx:graph-build 失败: "
                                   (vl-catch-all-error-message r)))
                    nil)
                  (list r nodes edges)))))))

(defun psk:graph-node-pt (node nodes / v)
  "把图节点转换为三维点 (x y 0.0)；node 可为点表或节点序号。"
  "三维点 / nil"
  "(psk:graph-node-pt '(0 0) nil)"
  (cond
   ((and (listp node) (numberp (car node)))
    (list (float (car node)) (float (cadr node)) 0.0))
   ((and (numberp node) (listp nodes))
    (setq v (nth node nodes))
    (if v (list (float (car v)) (float (cadr v)) 0.0) nil))
   (T nil)))

(defun psk:graph-edge-weight (a b edges / w)
  "在边表 ((a b w) ...) 中查找 a-b 边权；找不到返回 nil。"
  "实数 / nil"
  "(psk:graph-edge-weight '(0 0) '(10 0) nil)"
  (foreach e edges
    (if (or (and (equal a (car e) 1e-6) (equal b (cadr e) 1e-6))
            (and (equal a (cadr e) 1e-6) (equal b (car e) 1e-6)))
        (setq w (caddr e))))
  w)

(defun psk:graph-path-length (path edges / total i a b w)
  "按边表权重累加路径长度；缺边时用节点欧氏距离兜底。"
  "实数"
  "(psk:graph-path-length nil nil)"
  (setq total 0.0 i 0)
  (while (< i (1- (length path)))
    (setq a (nth i path) b (nth (1+ i) path))
    (setq w (psk:graph-edge-weight a b edges))
    (if (null w)
        (if (and (listp a) (listp b))
            (setq w (distance (psk:graph-pt2 a) (psk:graph-pt2 b)))
            (setq w 0.0)))
    (setq total (+ total w)
          i (1+ i)))
  total)

(defun psk:graph-nearest (nodes pt tol / best bestd d)
  "在节点表中找与 pt 距离最近且不超过 tol 的节点；无则 nil。"
  "节点 / nil"
  "(psk:graph-nearest nil '(0 0) 1.0)"
  (setq best nil bestd nil)
  (foreach n nodes
    (setq d (distance (psk:graph-pt2 pt) (psk:graph-pt2 n)))
    (if (and (<= d tol)
             (or (null bestd) (< d bestd)))
        (setq best n bestd d)))
  best)

(defun psk:graph-deg-add (deg node / pair)
  "内部：节点度数 alist 累加 1。"
  "度数 alist"
  "(psk:graph-deg-add nil '(0 0))"
  (if (setq pair (assoc node deg))
      (subst (cons node (1+ (cdr pair))) pair deg)
      (append deg (list (cons node 1)))))

;; ============ 1. 建图 / 连通分量 ============

(defun psk:ai-network-build (lines / tol ctx)
  "AI 调用入口：由线图元/线段表构建管网图（端点按容差量化，权重取线长）。
lines: 线图元 ename、ename 表、折线点表或线段表 ((p1 p2) ...)；
容差取全局 @psk:graph-tol（缺省 1.0）。
返回 networkx 图结构；未找到线段或未安装 networkx（新图算法 API）返回 nil。
示例: (psk:ai-network-build (pickset:to-list (ssget '((0 . \"LINE\")))))"
  "networkx 图结构 / nil"
  "(psk:ai-network-build '((0 0) (10 0) (10 10)))"
  (setq tol (psk:graph-tol-value)
        ctx (psk:graph-build-ctx lines tol))
  (if ctx (car ctx) nil))

(defun psk:ai-network-components (lines / tol ctx graph r)
  "AI 调用入口：返回管网连通分量统计 alist：
  ((\"count\" . 分量数) (\"components\" . 分量节点表列表))
lines: 同 psk:ai-network-build。未安装 networkx 或无线段返回 nil。
示例: (psk:ai-network-components lines)"
  "alist / nil"
  "(psk:ai-network-components '((0 0) (10 0)))"
  (setq tol (psk:graph-tol-value)
        ctx (psk:graph-build-ctx lines tol))
  (if (null ctx)
      nil
      (progn
        (setq graph (car ctx))
        (setq r (vl-catch-all-apply 'networkx:components (list graph)))
        (if (vl-catch-all-error-p r)
            (progn
              (princ (strcat "\n[psk] networkx:components 失败: "
                             (vl-catch-all-error-message r)))
              nil)
            (progn
              (if (null r) (setq r nil))
              (list (cons "count" (length r))
                    (cons "components" r)))))))

(defun psk:ai-network-check (lines / tol segs nodes edges deg issues a b
                              isolated skip)
  "AI 调用入口：检查管网断点/悬空端点/孤立线段（不依赖 networkx）。
lines: 同 psk:ai-network-build；容差取 @psk:graph-tol。
返回问题表 ((code pt msg) ...)，code 为 \"DANGLING\" / \"ISOLATED\" /
\"ZERO\"；无问题返回 nil。
示例: (psk:ai-network-check '((0 0) (10 0)))"
  "((code pt msg) ...) / nil"
  "(psk:ai-network-check lines)"
  (setq tol (psk:graph-tol-value)
        segs (psk:graph-segments lines)
        nodes nil
        edges nil
        deg nil
        issues nil
        isolated nil
        skip nil)
  (if (null segs)
      nil
      (progn
        (foreach seg segs
          (setq a (psk:graph-quant (car seg) tol)
                b (psk:graph-quant (cadr seg) tol))
          (if (equal a b 1e-9)
              (setq issues (cons (list "ZERO"
                                       (list (float (car (psk:graph-pt2 (car seg))))
                                             (float (cadr (psk:graph-pt2 (car seg))))
                                             0.0)
                                       "零长度线段")
                                 issues))
              (progn
                (if (null (member a nodes)) (setq nodes (append nodes (list a))))
                (if (null (member b nodes)) (setq nodes (append nodes (list b))))
                (setq edges (append edges (list (list a b)))))))
        (foreach e edges
          (setq a (car e) b (cadr e))
          (setq deg (psk:graph-deg-add deg a))
          (setq deg (psk:graph-deg-add deg b)))
        ;; 孤立线段：两端度数均为 1
        (foreach e edges
          (setq a (car e) b (cadr e))
          (if (and (= 1 (cdr (assoc a deg))) (= 1 (cdr (assoc b deg))))
              (progn
                (setq isolated (cons (list "ISOLATED"
                                           (list (/ (+ (car a) (car b)) 2.0)
                                                 (/ (+ (cadr a) (cadr b)) 2.0)
                                                 0.0)
                                           "孤立线段")
                                     isolated))
                (if (null (member a skip)) (setq skip (append skip (list a))))
                (if (null (member b skip)) (setq skip (append skip (list b)))))))
        ;; 其余度数为 1 的节点：悬空端点
        (foreach pair deg
          (if (and (= 1 (cdr pair))
                   (null (member (car pair) skip)))
              (setq issues (cons (list "DANGLING"
                                       (psk:graph-node-pt (car pair) nodes)
                                       "悬空端点")
                                 issues))))
        (setq issues (append (reverse issues) (reverse isolated)))
        (if issues issues nil))))

;; ============ 2. 起终点路径 ============

(defun psk:ai-network-path (lines start end waypoints / tol ctx graph nodes edges
                             sn en wps w r path len pts bad)
  "AI 调用入口：求管网中起点到终点（可经若干必经点）的路径。
lines: 同 psk:ai-network-build；
start / end: 起终点坐标（映射到容差内最近节点）；
waypoints: 必经点坐标表（nil 表示不限制）。
返回 alist：((\"path\" . 节点表) (\"length\" . 长度) (\"points\" . 三维点表))；
起终点不在容差内、无路径或未安装 networkx 返回 nil。
示例: (psk:ai-network-path lines '(0 0) '(100 0) nil)"
  "alist / nil"
  "(psk:ai-network-path lines '(0 0) '(100 0) nil)"
  (setq tol (psk:graph-tol-value)
        ctx (psk:graph-build-ctx lines tol))
  (if (null ctx)
      nil
      (progn
        (setq graph (car ctx)
              nodes (cadr ctx)
              edges (caddr ctx))
        (setq sn (psk:graph-nearest nodes start tol)
              en (psk:graph-nearest nodes end tol))
        (if (or (null sn) (null en))
            (progn
              (princ "\n[psk] 起终点不在管网节点容差范围内。")
              nil)
            (progn
              ;; 必经点映射到最近节点
              (setq wps nil bad nil)
              (foreach wp waypoints
                (setq w (psk:graph-nearest nodes wp tol))
                (if w
                    (setq wps (append wps (list w)))
                    (setq bad T)))
              (if bad
                  (progn
                    (princ "\n[psk] 必经点不在管网节点容差范围内。")
                    nil)
                  (progn
                    (setq r nil)
                    (if wps
                        (setq r (vl-catch-all-apply
                                 'networkx:paths-with-waypoints
                                 (list graph sn en wps 1)))
                        (if networkx:shortest-path-len
                            (setq r (vl-catch-all-apply
                                     'networkx:shortest-path-len
                                     (list graph sn en)))
                            (if networkx:shortest-path
                                (setq r (vl-catch-all-apply
                                         'networkx:shortest-path
                                         (list graph sn en))))))
                    (if (vl-catch-all-error-p r)
                        (progn
                          (princ (strcat "\n[psk] networkx 路径计算失败: "
                                         (vl-catch-all-error-message r)))
                          nil)
                        (if (null r)
                            nil
                            (progn
                              ;; 结果可能为 (path length) / 路径 / 路径列表
                              (if (and (listp r) (listp (car r)) (listp (caar r)))
                                  (setq path (car r))
                                  (setq path r))
                              (if (or (null path) (not (listp path)))
                                  nil
                                  (progn
                                    (setq len (psk:graph-path-length path edges))
                                    (setq pts (mapcar
                                               '(lambda (x)
                                                  (psk:graph-node-pt x nodes))
                                               path))
                                    (list (cons "path" path)
                                          (cons "length" len)
                                          (cons "points" pts))))))))))))))

;; ============ 3. 交互命令 ============

(defun psk:network-check (/ ss ents issues)
  "管网连通检查（交互）：选择管线后报告悬空端点/孤立线段，返回问题表或 nil。"
  "问题表 / nil"
  "(psk:network-check)"
  (princ "\n选择管线(LINE/LWPOLYLINE/POLYLINE): ")
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
  (if (null ss)
      (setq ss (ssget "_X" '((0 . "LINE,LWPOLYLINE,POLYLINE")))))
  (setq ents (if ss (pickset:to-list ss) nil))
  (if (null ents)
      (progn
        (princ "\n未找到管线图元。")
        nil)
      (progn
        (setq issues (psk:ai-network-check ents))
        (if issues
            (progn
              (princ (strcat "\n管网检查：发现 " (itoa (length issues)) " 个问题。"))
              (foreach it issues
                (princ (strcat "\n  " (car it) " @ "
                               (vl-princ-to-string (cadr it))
                               " " (caddr it))))
              issues)
            (progn
              (princ "\n管网检查：未发现断点/悬空端点。")
              nil)))))

(princ)

;; networkx/test.lsp — 纯逻辑自测（不依赖 CAD 图元）
;; 用法（CAD 中，先安装/加载 networkx 包）:
;;   (load "networkx/test.lsp")
;;   (networkx:test-run)
;;
;; 返回值：T 全部通过 / nil 有失败。

(setq networkx:*test-pass* 0
      networkx:*test-fail* 0
      networkx:*test-fails* nil)

(defun networkx:test-check (name cond)
  "内部：记录一条断言结果。"
  "T 或 nil"
  "(networkx:test-check \"示例\" T)"
  (if cond
      (progn (setq networkx:*test-pass* (1+ networkx:*test-pass*)) T)
    (progn
      (setq networkx:*test-fail* (1+ networkx:*test-fail*)
            networkx:*test-fails* (cons name networkx:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun networkx:test-near (name got exp tol)
  "内部：数值近似断言。"
  "T 或 nil"
  "(networkx:test-near \"长度\" 2.0 2.0 1e-9)"
  (networkx:test-check name
                       (and (numberp got)
                            (<= (abs (- got exp)) tol))))

(defun networkx:test-run (/ g g2 p res comps errs wg ok al al2)
  "运行 networkx 纯逻辑自测，返回 T 表示全部通过。"
  "T 或 nil"
  "(networkx:test-run)"
  (setq networkx:*test-pass* 0
        networkx:*test-fail* 0
        networkx:*test-fails* nil)
  (princ "\n=== networkx 纯逻辑自测 ===")

  ;; 图构建 / 节点 / 边
  (setq g (networkx:graph-build '("A" "B" "C" "D")
                                '(("A" "B") ("B" "C" 2.5) ("C" "D" 1.5))))
  (networkx:test-check "graph-build 4 节点" (= 4 (length (networkx:graph-nodes g))))
  (networkx:test-near "默认权重 1.0" (networkx:edge-weight g "A" "B") 1.0 1e-9)
  (networkx:test-near "显式权重" (networkx:edge-weight g "B" "C") 2.5 1e-9)
  (networkx:test-near "无向边反向权重" (networkx:edge-weight g "C" "B") 2.5 1e-9)
  (networkx:test-check "不存在边返回 nil" (null (networkx:edge-weight g "A" "D")))
  (setq res (networkx:neighbors g "B"))
  (networkx:test-check "neighbors B"
                       (and (= 2 (length res))
                            (member "A" res)
                            (member "C" res)))
  (networkx:test-near "path-length 直接路径"
                      (networkx:path-length g '("A" "B" "C" "D")) 5.0 1e-9)
  (networkx:test-check "path-length 缺边返回 nil"
                       (null (networkx:path-length g '("A" "D"))))

  ;; add-node / add-edge
  (setq g2 (networkx:graph-empty nil))
  (setq g2 (networkx:add-node g2 "X"))
  (networkx:test-check "add-node 后节点数" (= 1 (length (networkx:graph-nodes g2))))
  (setq g2 (networkx:add-edge g2 "X" "Y" 3.0))
  (networkx:test-check "add-edge 自动建端点" (= 2 (length (networkx:graph-nodes g2))))
  (networkx:test-near "add-edge 权重" (networkx:edge-weight g2 "Y" "X") 3.0 1e-9)

  ;; 最短路径
  (setq res (networkx:shortest-path g "A" "D"))
  (networkx:test-check "shortest-path A->D" (equal '("A" "B" "C" "D") res))
  (setq res (networkx:shortest-path-len g "A" "D"))
  (networkx:test-check "shortest-path-len 有结果" (and res (= 2 (length res))))
  (networkx:test-near "shortest-path-len 长度" (cadr res) 5.0 1e-9)
  (networkx:test-check "不可达返回 nil"
                       (null (networkx:shortest-path g2 "X" "Z")))
  (networkx:test-check "start=end 返回单点"
                       (equal '("A") (networkx:shortest-path g "A" "A")))

  ;; 负权
  (setq wg (networkx:graph-build '("A" "B") '(("A" "B" -1.0))))
  (princ "\n  （下面一行负权环提示属于预期输出）")
  (networkx:test-check "无向负权边形成负权环返回 nil"
                       (null (networkx:shortest-path wg "A" "B")))

  ;; Bellman-Ford / 有向负权边
  (setq wg (networkx:graph-build-directed
            '("A" "B" "C" "D")
            '(("A" "B" 1.0) ("A" "C" 2.0)
              ("C" "B" -2.0) ("B" "D" 2.0))
            T))
  (setq res (networkx:bellman-ford wg "A" "D"))
  (networkx:test-check "bellman-ford 负权最短路"
                       (equal '("A" "C" "B" "D") res))
  (setq res (networkx:bellman-ford-len wg "A" "D"))
  (networkx:test-check "bellman-ford-len 返回路径与长度"
                       (and res (equal '("A" "C" "B" "D") (car res))))
  (networkx:test-near "bellman-ford-len 负权长度"
                      (cadr res) 2.0 1e-9)
  (networkx:test-check "shortest-path 负权自动转 Bellman-Ford"
                       (equal '("A" "C" "B" "D")
                              (networkx:shortest-path wg "A" "D")))
  (setq res (networkx:shortest-path-len wg "A" "D"))
  (networkx:test-near "shortest-path-len 负权长度"
                      (cadr res) 2.0 1e-9)
  (networkx:test-check "bellman-ford 不可达返回 nil"
                       (null (networkx:bellman-ford wg "D" "A")))

  ;; 有向图：建图方向与最短路规则
  (setq wg (networkx:graph-build-directed
            '("A" "B" "C" "D")
            '(("A" "B" 10.0) ("A" "C" 2.0)
              ("C" "B" 1.0) ("B" "D" 2.0))
            T))
  (networkx:test-check "有向图 directed-p" (networkx:graph-directed-p wg))
  (networkx:test-near "有向边正向权重" (networkx:edge-weight wg "A" "B") 10.0 1e-9)
  (networkx:test-check "有向边不自动反向" (null (networkx:edge-weight wg "B" "A")))
  (networkx:test-check "有向图最短路沿边方向"
                       (equal '("A" "C" "B" "D")
                              (networkx:shortest-path wg "A" "D")))
  (setq res (networkx:shortest-path-len wg "A" "D"))
  (networkx:test-near "有向图最短路径长度"
                      (cadr res) 5.0 1e-9)
  (networkx:test-check "有向图反向不可达返回 nil"
                       (null (networkx:shortest-path wg "D" "A")))
  (networkx:test-check "有向图 path-length 不允许逆行"
                       (null (networkx:path-length wg '("D" "B"))))
  (networkx:test-check "有向图 all-paths 只走正向边"
                       (and (= 2 (length (networkx:all-paths wg "A" "D" 50)))
                            (null (networkx:all-paths wg "D" "A" 50))))
  (networkx:test-check "有向图 connected-p 只按正向可达"
                       (and (networkx:connected-p wg "A" "D")
                            (null (networkx:connected-p wg "D" "A"))))
  (setq g2 (networkx:graph-build-directed
            '("A" "B") '(("A" "B" 2.0)) nil))
  (networkx:test-check "graph-build-directed nil 建无向图"
                       (null (networkx:graph-directed-p g2)))
  (networkx:test-near "graph-build-directed nil 双向加边"
                      (networkx:edge-weight g2 "B" "A") 2.0 1e-9)

  ;; 负权环
  (setq wg (networkx:graph-build-directed
            '("A" "B")
            '(("A" "B" 1.0) ("B" "A" -2.0))
            T))
  (princ "\n  （下面一行负权环提示属于预期输出）")
  (networkx:test-check "bellman-ford 负权环返回 nil"
                       (null (networkx:bellman-ford wg "A" "B")))
  ;; 负权环不可达/不影响终点
  (setq wg (networkx:graph-build-directed
            '("A" "B" "C" "D")
            '(("A" "B" 1.0) ("B" "A" -2.0) ("C" "D" 1.0))
            T))
  (networkx:test-check "bellman-ford 不受无关负权环影响"
                       (equal '("C" "D")
                              (networkx:bellman-ford wg "C" "D")))

  ;; 全部简单路径
  (setq g2 (networkx:graph-build '("A" "B" "C" "D")
                                 '(("A" "B" 1.0) ("B" "D" 1.0)
                                   ("A" "C" 1.0) ("C" "D" 1.0))))
  (networkx:test-check "all-paths 菱形 2 条"
                       (= 2 (length (networkx:all-paths g2 "A" "D" 50))))
  (networkx:test-check "all-paths max-paths 限制"
                       (= 1 (length (networkx:all-paths g2 "A" "D" 1))))
  (networkx:test-check "all-paths 不可达 nil"
                       (null (networkx:all-paths g "A" "ZZ" 50)))

  ;; 必经点路径
  (setq g2 (networkx:graph-build '("A" "B" "C" "D")
                                 '(("A" "B" 1.0) ("B" "C" 1.0)
                                   ("A" "C" 10.0))))
  (networkx:test-check "无必经点最短路 A->B"
                       (equal '("A" "B") (networkx:shortest-path g2 "A" "B")))
  (setq res (networkx:paths-with-waypoints g2 "A" "B" '("C") 50))
  (networkx:test-check "paths-with-waypoints 经过 C"
                       (and (= 1 (length res))
                            (equal '("A" "C" "B") (car res))))
  (setq res (networkx:paths-with-waypoints g2 "A" "C" '("B") 50))
  (networkx:test-check "paths-with-waypoints A->C 经 B"
                       (and (= 1 (length res))
                            (equal '("A" "B" "C") (car res))))
  (networkx:test-check "paths-with-waypoints 不可达 nil"
                       (null (networkx:paths-with-waypoints g2 "A" "D" '("C") 50)))

  ;; 连通性 / 连通分量
  (networkx:test-check "connected-p A C" (networkx:connected-p g "A" "C"))
  (networkx:test-check "connected-p A 孤立" (null (networkx:connected-p g2 "A" "D")))
  (setq g2 (networkx:graph-build '("A" "B" "C" "D")
                                 '(("A" "B") ("C" "D"))))
  (setq comps (networkx:components g2))
  (networkx:test-check "components 2 个分量" (= 2 (length comps)))
  (networkx:test-check "components 每分量 2 点"
                       (and (= 2 (length (car comps)))
                            (= 2 (length (cadr comps)))))

  ;; 节点类型：数字 / 符号 / 列表
  (setq g2 (networkx:graph-build (list 1 2 'sym '(1 2))
                                 (list (list 1 'sym 2.0)
                                       (list 'sym '(1 2) 0.5))))
  (networkx:test-check "数字/符号/列表节点可建图"
                       (= 4 (length (networkx:graph-nodes g2))))
  (networkx:test-near "列表节点最短路长度"
                      (cadr (networkx:shortest-path-len g2 1 '(1 2))) 2.5 1e-9)

  ;; 边校验
  (networkx:test-check "validate-edges 合法返回 nil"
                       (null (networkx:validate-edges '(("A" "B" 1.0)))))
  (setq errs (networkx:validate-edges '(("A" "B") ("A" nil) (1 2 -1.0))))
  (networkx:test-check "validate-edges 发现问题" (= 2 (length errs)))

  ;; 最小生成树（Kruskal / Prim）
  (setq g (networkx:graph-build
           '("A" "B" "C" "D")
           '(("A" "B" 1.0) ("B" "C" 2.0) ("A" "C" 3.0)
             ("C" "D" 4.0) ("B" "D" 5.0))))
  (setq res (networkx:kruskal g))
  (networkx:test-check "kruskal 边数 n-1" (= 3 (length res)))
  (networkx:test-near "kruskal 权重和" (networkx:mst-weight res) 7.0 1e-9)
  (setq res (networkx:prim g "A"))
  (networkx:test-check "prim 边数 n-1" (= 3 (length res)))
  (networkx:test-near "prim 权重和" (networkx:mst-weight res) 7.0 1e-9)
  (setq g2 (networkx:graph-build '("A" "B" "C" "D")
                                 '(("A" "B" 1.0) ("C" "D" 1.0))))
  (networkx:test-check "kruskal 不连通森林 2 条边"
                       (= 2 (length (networkx:kruskal g2))))
  (networkx:test-check "prim 空图返回 nil"
                       (null (networkx:prim (networkx:graph-empty nil) nil)))

  ;; 最大流 / 最小割
  (setq g (networkx:graph-build-directed
           '("S" "A" "B" "T")
           '(("S" "A" 3.0) ("S" "B" 2.0) ("A" "B" 1.0)
             ("A" "T" 2.0) ("B" "T" 3.0))
           T))
  (networkx:test-near "max-flow 经典网络"
                      (networkx:max-flow g "S" "T") 5.0 1e-9)
  (setq res (networkx:min-cut g "S" "T"))
  (networkx:test-check "min-cut 返回四元组"
                       (and res (= 4 (length res))))
  (networkx:test-near "min-cut 容量等于最大流"
                      (cadddr res) 5.0 1e-9)
  (networkx:test-check "max-flow 不连通返回 0"
                       (networkx:test-near
                        "max-flow 无路径 0"
                        (networkx:max-flow
                         (networkx:graph-build-directed '("A" "B") nil T)
                         "A" "B") 0.0 1e-9))
  (networkx:test-near "无向图最大流"
                      (networkx:max-flow
                       (networkx:graph-build '("A" "B" "C")
                                             '(("A" "B" 2.0) ("B" "C" 2.0)
                                               ("A" "C" 1.0)))
                       "A" "C")
                      3.0 1e-9)

  ;; 最小费用最大流
  (setq res (networkx:min-cost-max-flow
             '(("S" "A" 2.0 1.0) ("S" "B" 2.0 2.0)
               ("A" "T" 2.0 1.0) ("B" "T" 2.0 1.0))
             "S" "T"))
  (networkx:test-near "min-cost-max-flow 流量" (car res) 4.0 1e-9)
  (networkx:test-near "min-cost-max-flow 费用" (cadr res) 10.0 1e-9)
  (setq res (networkx:min-cost-max-flow
             '(("S" "A" 1.0 1.0) ("A" "T" 1.0 1.0)
               ("S" "B" 1.0 10.0) ("B" "T" 1.0 1.0))
             "S" "A"))
  (networkx:test-near "min-cost-max-flow 指定汇点流量" (car res) 1.0 1e-9)
  (networkx:test-near "min-cost-max-flow 指定汇点费用" (cadr res) 1.0 1e-9)

  ;; 图导出 / 导入（P2）
  (setq g (networkx:graph-build '("A" "B" "C" "ISO")
                                '(("A" "B" 2.5) ("B" "C" 1.0))))
  (setq al (networkx:graph-to-alist g))
  (networkx:test-check "graph-to-alist 格式标记"
                       (equal "networkx-graph"
                              (cdr (assoc "format" al))))
  (networkx:test-check "graph-to-alist 无向标记为 nil"
                       (null (cdr (assoc "directed" al))))
  (networkx:test-check "graph-to-alist 边表不重复反向边"
                       (= 2 (length (cdr (assoc "edges" al)))))
  (networkx:test-check "graph-to-alist 保留孤立节点"
                       (member "ISO" (cdr (assoc "nodes" al))))
  (setq g2 (networkx:graph-from-alist al))
  (networkx:test-near "graph-from-alist 还原无向边双向权重"
                      (networkx:edge-weight g2 "B" "A") 2.5 1e-9)
  (networkx:test-near "graph-from-alist 还原最短路长度"
                      (cadr (networkx:shortest-path-len g2 "A" "C")) 3.5 1e-9)
  (networkx:test-check "graph-from-alist 保留孤立节点"
                       (and (member "ISO" (networkx:graph-nodes g2))
                            (= 4 (length (networkx:graph-nodes g2)))))
  (setq wg (networkx:graph-build-directed
            '("A" "B" "C")
            '(("A" "B" 1.0) ("B" "A" 2.0) ("B" "C" 3.0))
            T))
  (setq al2 (networkx:graph-to-alist wg))
  (networkx:test-check "有向图导出保留双向边"
                       (= 3 (length (cdr (assoc "edges" al2)))))
  (setq g2 (networkx:graph-from-alist al2))
  (networkx:test-check "有向图导入保持方向"
                       (and (networkx:graph-directed-p g2)
                            (null (networkx:edge-weight g2 "C" "B"))
                            (null (networkx:shortest-path g2 "C" "A"))))
  (networkx:test-near "有向图导入保持各异权重"
                      (networkx:edge-weight g2 "B" "A") 2.0 1e-9)
  (networkx:test-check "空图导出导入往返"
                       (null (networkx:graph-nodes
                              (networkx:graph-from-alist
                               (networkx:graph-to-alist
                                (networkx:graph-empty nil))))))
  (networkx:test-check "导出 nil 图返回 nil"
                       (null (networkx:graph-to-alist nil)))
  (networkx:test-check "导入非法 alist 返回 nil"
                       (null (networkx:graph-from-alist 123)))
  (networkx:test-check "graph-export/import 别名可用"
                       (equal (networkx:graph-edges g2)
                              (networkx:graph-edges
                               (networkx:graph-import
                                (networkx:graph-export g2)))))
  (networkx:test-check "graph-from-alist 兼容内部图结构"
                       (equal (networkx:graph-edges g)
                              (networkx:graph-edges
                               (networkx:graph-from-alist g))))

  (setq ok (zerop networkx:*test-fail*))
  (princ (strcat "\n结果: " (itoa networkx:*test-pass*) " 通过 / "
                 (itoa networkx:*test-fail*) " 失败"))
  (if (not ok)
      (progn (princ "\n失败项: ")
             (foreach x (reverse networkx:*test-fails*)
               (princ (strcat x " ")))))
  (princ)
  ok)

(princ "\n;; networkx tests loaded. Run (networkx:test-run).\n")

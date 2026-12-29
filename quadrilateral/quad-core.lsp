;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; quadrilateral/quad-core.lsp — 四边形识别纯函数
;; 与 CAD 图元解耦：输入线段端点表 / 多段线顶点表，输出四边形顶点序列。
;; 不访问 entget / ssget / 命令，可在 test.lsp 中直接做纯逻辑自测。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun quadrilateral:pt3 (p / z)
  "内部：把点统一为 3D 点 (x y z)。"
  "3D 点 / nil"
  "(quadrilateral:pt3 '(1 2))"
  (if p
      (progn
        (setq z (caddr p))
        (if (null z) (setq z 0.0))
        (list (car p) (cadr p) z))
      nil))

(defun quadrilateral:norm-pairs (pairs closed / first last)
  "内部：首尾点重合时去掉重复末点并视为闭合。返回 (表 是否闭合)。"
  "((..) T) 或 ((..) nil)"
  "(quadrilateral:norm-pairs nil nil)"
  (if (> (length pairs) 1)
      (progn
        (setq first (car (car pairs))
              last (car (car (reverse pairs))))
        (if (< (distance first last) 0.001)
            (list (reverse (cdr (reverse pairs))) T)
            (list pairs closed)))
      (list pairs closed)))

(defun quadrilateral:poly-quad (pairs closed / pts ok)
  "内部：闭合且为 4 个直线顶点的多段线直接返回 4 点表，否则 nil。"
  "4 点表 / nil"
  "(quadrilateral:poly-quad nil nil)"
  (if (and closed (= 4 (length pairs)))
      (progn
        (setq pts nil ok T)
        (foreach x pairs
          (if (/= 0.0 (cdr x)) (setq ok nil))
          (setq pts (append pts (list (car x)))))
        (if ok pts nil))
      nil))

(defun quadrilateral:pairs-edges (pairs closed tag / edges i n x p1 p2 bg)
  "内部（纯函数）：把多段线中非弧段（凸度为 0）的直线段转为边表 (标签 起点 终点)。"
  "(标签 起点 终点) 表"
  "(quadrilateral:pairs-edges nil nil nil)"
  (setq edges nil i 0 n (length pairs))
  (while (< i n)
    (setq x (nth i pairs)
          p1 (car x)
          bg (cdr x))
    (if (and (= 0.0 bg)
             (or (< (1+ i) n) closed))
        (progn
          (if (< (1+ i) n)
              (setq p2 (car (nth (1+ i) pairs)))
              (setq p2 (car (car pairs))))
          (if (and p2 (>= (distance p1 p2) 0.001))
              (setq edges (cons (list tag p1 p2) edges)))))
    (setq i (1+ i)))
  (reverse edges))

(defun quadrilateral:poly-edges (pairs closed ename)
  "内部：把多段线中非弧段（凸度为 0）的直线段转为边表 (图元 起点 终点)。"
  "(图元 起点 终点) 表"
  "(quadrilateral:poly-edges nil nil nil)"
  (quadrilateral:pairs-edges pairs closed ename))

(defun quadrilateral:core-segments (pairs closed / edges i n x p1 p2 bg)
  "内部（纯函数）：取多段线 (点 . 凸度) 顶点表中非弧直线段的端点对。"
  "((起点 终点) ...)"
  "(quadrilateral:core-segments nil nil)"
  (setq edges nil i 0 n (length pairs))
  (while (< i n)
    (setq x (nth i pairs)
          p1 (car x)
          bg (cdr x))
    (if (and (= 0.0 bg)
             (or (< (1+ i) n) closed))
        (progn
          (if (< (1+ i) n)
              (setq p2 (car (nth (1+ i) pairs)))
              (setq p2 (car (car pairs))))
          (if (and p2 (>= (distance p1 p2) 0.001))
              (setq edges (cons (list p1 p2) edges)))))
    (setq i (1+ i)))
  (reverse edges))

(defun quadrilateral:segments->edges (segments / i res)
  "内部（纯函数）：把线段端点表 ((p1 p2) ...) 加序号标签转为 (标签 p1 p2) 表。"
  "((序号 p1 p2) ...)"
  "(quadrilateral:segments->edges nil)"
  (setq i 0 res nil)
  (foreach s segments
    (setq res (cons (list i (car s) (cadr s)) res)
          i (1+ i)))
  (reverse res))

(defun quadrilateral:vadd (pt verts / i n)
  "内部：按 0.001 容差把点加入顶点表，返回 (索引 新顶点表)。"
  "(整数 点表)"
  "(quadrilateral:vadd '(0 0 0) nil)"
  (setq i 0 n (length verts))
  (while (and (< i n) (>= (distance (nth i verts) pt) 0.001))
    (setq i (1+ i)))
  (if (< i n)
      (list i verts)
      (list n (append verts (list pt)))))

(defun quadrilateral:list-set (lst idx val / i res)
  "内部：替换表中第 idx 项（0 基）。"
  "表"
  "(quadrilateral:list-set '(nil nil) 1 T)"
  (setq i 0 res nil)
  (foreach x lst
    (setq res (cons (if (= i idx) val x) res)
          i (1+ i)))
  (reverse res))

(defun quadrilateral:adj-edge (lst target / r)
  "内部：在邻接表中查找目标顶点的边索引，返回整数或 nil。"
  "整数 / nil"
  "(quadrilateral:adj-edge nil 0)"
  (setq r (assoc target lst))
  (if r (cdr r) nil))

(defun quadrilateral:min4-p (s a b c)
  "内部：保证每个 4 环只从最小顶点且按固定方向被记录一次。"
  "T / nil"
  "(quadrilateral:min4-p 0 1 2 3)"
  (and (< s a) (< s b) (< s c) (< a c)))

(defun quadrilateral:distinct4-p (e1 e2 e3 e4)
  "内部：判断 4 条边索引互不相同。"
  "T / nil"
  "(quadrilateral:distinct4-p 1 2 3 4)"
  (if (and (/= e1 e2) (/= e1 e3) (/= e1 e4)
           (/= e2 e3) (/= e2 e4) (/= e3 e4))
      T
      nil))

(defun quadrilateral:graph-quads (edges / verts iedges adj i r ei idx1 idx2
                                          na nb nc e4 a b c n quads)
  "内部（纯函数）：由边表 (标签 起点 终点) 按端点容差建图，返回 4 环点表/标签表。"
  "((4点表 标签表) ...)"
  "(quadrilateral:graph-quads nil)"
  (setq verts nil iedges nil ei 0)
  (foreach e edges
    (setq r (quadrilateral:vadd (cadr e) verts)
          idx1 (car r)
          verts (cadr r))
    (setq r (quadrilateral:vadd (caddr e) verts)
          idx2 (car r)
          verts (cadr r))
    (if (/= idx1 idx2)
        (setq iedges (append iedges (list (list idx1 idx2 ei)))))
    (setq ei (1+ ei)))
  ;; 建邻接表：每项为 ((邻点 . 边索引) ...)
  (setq adj nil i 0)
  (while (< i (length verts))
    (setq adj (cons nil adj) i (1+ i)))
  (setq adj (reverse adj))
  (foreach x iedges
    (setq adj (quadrilateral:list-set adj (car x)
                (cons (cons (cadr x) (caddr x)) (nth (car x) adj))))
    (setq adj (quadrilateral:list-set adj (cadr x)
                (cons (cons (car x) (caddr x)) (nth (cadr x) adj)))))
  ;; 枚举 4 环
  (setq quads nil i 0 n (length verts))
  (while (< i n)
    (foreach na (nth i adj)
      (setq a (car na))
      (foreach nb (nth a adj)
        (setq b (car nb))
        (if (and (/= b i) (/= b a))
            (foreach nc (nth b adj)
              (setq c (car nc))
              (if (and (/= c i) (/= c a) (/= c b))
                  (progn
                    (setq e4 (quadrilateral:adj-edge (nth c adj) i))
                    (if (and e4
                             (quadrilateral:min4-p i a b c)
                             (quadrilateral:distinct4-p (cdr na) (cdr nb)
                                                        (cdr nc) e4))
                        (setq quads
                              (cons
                               (list
                                (list (nth i verts) (nth a verts)
                                      (nth b verts) (nth c verts))
                                (list (car (nth (cdr na) edges))
                                      (car (nth (cdr nb) edges))
                                      (car (nth (cdr nc) edges))
                                      (car (nth e4 edges))))
                               quads))))))))) ;; 4 个不同顶点已排除三边形死环
    (setq i (1+ i)))
  (reverse quads))

(defun quadrilateral:find-quads (segments preset / edges res g)
  "纯函数：输入线段端点表 ((p1 p2) ...) 与直接识别的 4 点表，输出四边形顶点序列表。"
  "((p1 p2 p3 p4) ...)"
  "(quadrilateral:find-quads '(((0 0 0) (100 0 0)) ((100 0 0) (100 50 0)) ((100 50 0) (0 50 0)) ((0 50 0) (0 0 0))) nil)"
  (setq edges (quadrilateral:segments->edges segments)
        res nil)
  (foreach q preset
    (setq res (append res (list q))))
  (foreach g (quadrilateral:graph-quads edges)
    (setq res (append res (list (car g)))))
  res)

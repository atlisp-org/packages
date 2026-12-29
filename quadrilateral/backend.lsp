;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; quadrilateral/backend.lsp — 四边形识别与标注
;; 识别来源：LINE、闭合/开放 LWPOLYLINE、旧式 POLYLINE 的直线段。
;; 识别方式：按端点容差建图，查找由 4 个不同顶点构成的简单环。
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

(defun quadrilateral:lw-pairs (e / d rev)
  "内部：按顺序读取 LWPOLYLINE 的 (顶点 . 凸度) 表。"
  "((3D点 . 凸度) ...)"
  "(quadrilateral:lw-pairs (car (entsel)))"
  (setq d (entget e) rev nil)
  (foreach x d
    (cond
      ((= 10 (car x))
       (setq rev (cons (cons (quadrilateral:pt3 (cdr x)) 0.0) rev)))
      ((= 42 (car x))
       (if rev
           (setq rev (cons (cons (caar rev) (cdr x)) (cdr rev)))))))
  (reverse rev))

(defun quadrilateral:old-pairs (e / sub vd pairs pt bg)
  "内部：按顺序读取旧式 POLYLINE 的 VERTEX 子图元 (顶点 . 凸度) 表。"
  "((3D点 . 凸度) ...)"
  "(quadrilateral:old-pairs (car (entsel)))"
  (setq sub (entnext e) pairs nil)
  (while (and sub
              (/= "SEQEND" (cdr (assoc 0 (entget sub)))))
    (setq vd (entget sub))
    (if (= "VERTEX" (cdr (assoc 0 vd)))
        (progn
          (setq pt (cdr (assoc 10 vd))
                bg (cdr (assoc 42 vd)))
          (if (null bg) (setq bg 0.0))
          (if pt
              (setq pairs (cons (cons (quadrilateral:pt3 pt) bg) pairs)))))
    (setq sub (entnext sub)))
  (reverse pairs))

(defun quadrilateral:closed-flag (e / fl)
  "内部：取多段线的闭合标志（组码 70 位 1）。"
  "T / nil"
  "(quadrilateral:closed-flag (car (entsel)))"
  (setq fl (cdr (assoc 70 (entget e))))
  (if fl (= 1 (logand 1 fl)) nil))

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

(defun quadrilateral:poly-edges (pairs closed ename / edges i n x p1 p2 bg)
  "内部：把多段线中非弧段（凸度为 0）的直线段转为边表 (图元 起点 终点)。"
  "(图元 起点 终点) 表"
  "(quadrilateral:poly-edges nil nil nil)"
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
              (setq edges (cons (list ename p1 p2) edges)))))
    (setq i (1+ i)))
  (reverse edges))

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
  "内部：由边表 (图元 起点 终点) 按端点容差建图，返回 4 环点表/图元表。"
  "((4点表 图元表) ...)"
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

(defun quadrilateral:offset-value (scale1 cfg / o)
  "内部：计算标注偏移距离 = 比例 × 偏移系数（系数缺省/非法时用 750）。"
  "数值"
  "(quadrilateral:offset-value 1.0 nil)"
  (if (not (numberp scale1)) (setq scale1 1.0))
  (setq o (cond
            ((and (numberp cfg) (> cfg 0)) (float cfg))
            ((and (stringp cfg)
                  (/= "" cfg)
                  (> (atof cfg) 0))
             (atof cfg))
            (t 750.0)))
  (* scale1 o))

(defun quadrilateral:dimstyle-name (cfg / nm)
  "内部：校验标注样式名；为空或样式表中不存在时返回 nil（沿用当前 DIMSTYLE）。"
  "样式名 / nil"
  "(quadrilateral:dimstyle-name \"\")"
  (setq nm (if (and (stringp cfg) (/= "" cfg)) cfg nil))
  (if (and nm (/= "" nm) (tblsearch "DIMSTYLE" nm))
      nm
      nil))

(defun quadrilateral:dim-one (p1 p2 off1 style1 / pt-mid en d)
  "内部：按偏移距离和标注样式创建一条对齐标注，返回图元名。"
  "图元名 / nil"
  "(quadrilateral:dim-one '(0 0 0) '(100 0 0) 750.0 nil)"
  (setq pt-mid (polar p1 (angle p1 p2) (* 0.5 (distance p1 p2))))
  (setq en (entity:dimaligned
             p1 p2
             (polar pt-mid (+ (angle p1 p2) (* 0.5 pi)) off1)))
  (if (and en (stringp style1) (/= "" style1))
      (progn
        (setq d (entget en))
        (if (assoc 3 d)
            (setq d (subst (cons 3 style1) (assoc 3 d) d))
            (setq d (append d (list (cons 3 style1)))))
        (if (not (entmod d))
            (princ (strcat "\nquadrilateral: 写入标注样式失败: " style1)))))
  en)

(defun quadrilateral:annotate-quad (pts scale1 / p0 p1 p2 p3 p4 off1 style1 cfg-style)
  "内部：标注四边形 4 条边和 2 条对角线的对齐尺寸。"
  "nil"
  "(quadrilateral:annotate-quad nil 1)"
  (setq p0 (nth 0 pts)
        p1 (nth 1 pts)
        p2 (nth 2 pts)
        p3 (nth 3 pts)
        p4 p0)
  (setq off1 (quadrilateral:offset-value
               scale1
               (@:get-config 'quadrilateral:dim-offset))
        cfg-style (@:get-config 'quadrilateral:dimstyle)
        style1 (quadrilateral:dimstyle-name cfg-style))
  (if (and cfg-style (/= cfg-style "") (null style1))
      (princ (strcat "\nquadrilateral: 标注样式不存在，改用当前样式: "
                     (vl-princ-to-string cfg-style))))
  (quadrilateral:dim-one p0 p1 off1 style1)
  (quadrilateral:dim-one p1 p2 off1 style1)
  (quadrilateral:dim-one p2 p3 off1 style1)
  (quadrilateral:dim-one p3 p4 off1 style1)
  (quadrilateral:dim-one p0 p2 off1 style1)
  (quadrilateral:dim-one p1 p3 off1 style1)
  (princ))

(defun quadrilateral:dim-backend ( / evalcode scale1 ss d typ e p1 p2 pairs closed
                                    pts edges quads gquads result valid)
  "查找四边形并标注边长与对角线长度"
  ;; 检查权限；执行码无效时打印提示并取消标注，不中断当前 CAD 命令环境
  (setq evalcode (@:get-config 'quadrilateral:evalcode)
        valid T)
  (cond
    ((= evalcode "DEMO")
     (alert "当前使用的是测试版本，执行数量会有限制!\n"))
    ((/= evalcode (@:get-eval-code "quadrilateral"))
     (setq valid nil)
     (princ "\nquadrilateral: 执行码无效，已取消标注。")))
  (if valid
      (progn
  (setq scale1 (@:get-config 'quadrilateral:scale))
  (setq edges nil
        quads nil)
  (setq ss (ssget "x" '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
  (if ss
      (foreach e (pickset:to-list ss)
        (setq d (entget e)
              typ (cdr (assoc 0 d)))
        (cond
          ((= typ "LINE")
           (setq p1 (quadrilateral:pt3 (cdr (assoc 10 d)))
                 p2 (quadrilateral:pt3 (cdr (assoc 11 d))))
           (if (and p1 p2 (>= (distance p1 p2) 0.001))
               (setq edges (append edges (list (list e p1 p2))))))
          ((= typ "LWPOLYLINE")
           (setq pairs (quadrilateral:lw-pairs e)
                 closed (quadrilateral:closed-flag e))
           (setq pairs (quadrilateral:norm-pairs pairs closed))
           (setq closed (cadr pairs)
                 pairs (car pairs))
           (if (setq pts (quadrilateral:poly-quad pairs closed))
               (setq quads (append quads (list (list pts (list e)))))
               (setq edges (append edges
                                   (quadrilateral:poly-edges pairs closed e)))))
          ((= typ "POLYLINE")
           (setq pairs (quadrilateral:old-pairs e)
                 closed (quadrilateral:closed-flag e))
           (setq pairs (quadrilateral:norm-pairs pairs closed))
           (setq closed (cadr pairs)
                 pairs (car pairs))
           (if (setq pts (quadrilateral:poly-quad pairs closed))
               (setq quads (append quads (list (list pts (list e)))))
               (setq edges (append edges
                                   (quadrilateral:poly-edges pairs closed e))))))))
  (setq gquads (quadrilateral:graph-quads edges))
  (setq quads (append quads gquads))
  ;; 逐个标注；DEMO 版最多标注 6 个四边形
  (setq result nil)
  (foreach q quads
    (if (or (/= evalcode "DEMO")
            (< (length result) 6))
        (progn
          (setq result (append result (list q)))
          (quadrilateral:annotate-quad (car q) scale1))))
  (princ)))
  (princ))

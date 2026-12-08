;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-hatch/hatch-extra.lsp — 填充按边界实体分层
;; 复用 at-hatch:hatch-loops（91/92/75 组码解析）取边界环，
;; 计算填充内部一点，找包含该点的闭合边界实体，把填充移到其图层。
;; AI 入口 at-hatch:ai-hatch-to-boundary-layer，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null pickset:to-list) (require 'pickset:*))
(vl-load-com)

(@:add-menus
 '(("填充工具2"
    ("填充分层" "(at-hatch:hatch-to-layer)"))))

;; ============ 点表工具 ============

(defun at-hatch:poly-centroid (pts / n sx sy p)
  "点表顶点平均值（重心近似）。"
  "三维点或 nil"
  "(at-hatch:poly-centroid '((0 0) (10 0) (10 10)))"
  (setq n 0 sx 0.0 sy 0.0)
  (foreach p pts
    (setq sx (+ sx (car p)) sy (+ sy (cadr p)) n (1+ n)))
  (if (> n 0) (list (/ sx n) (/ sy n) 0.0) nil))

(defun at-hatch:poly-bbox (pts / p mnx mny mxx mxy)
  "点表包围盒 (minx miny maxx maxy)。"
  "四元素表或 nil"
  "(at-hatch:poly-bbox '((0 0) (10 10)))"
  (if pts
      (progn
        (setq mnx (car (car pts)) mxx mnx
              mny (cadr (car pts)) mxy mny)
        (foreach p pts
          (setq mnx (min mnx (car p)) mxx (max mxx (car p))
                mny (min mny (cadr p)) mxy (max mxy (cadr p))))
        (list mnx mny mxx mxy))))

(defun at-hatch:poly-area2 (pts / bb)
  "点表包围盒面积（用于挑最贴近的边界）。"
  "实数"
  "(at-hatch:poly-area2 '((0 0) (10 0) (10 10)))"
  (setq bb (at-hatch:poly-bbox pts))
  (if bb (* (- (caddr bb) (car bb)) (- (cadddr bb) (cadr bb))) 0.0))

(defun at-hatch:pt-in-poly (pt pts / x y i j n xi yi xj yj inside)
  "射线法判断点是否在点表多边形内（忽略凸度弧，按直边处理）。"
  "T 或 nil"
  "(at-hatch:pt-in-poly '(5 5) '((0 0) (10 0) (10 10) (0 10)))"
  (setq x (car pt) y (cadr pt) n (length pts) i 0 inside nil)
  (if (>= n 3)
      (progn
        (setq j (1- n))
        (while (< i n)
          (setq xi (car (nth i pts)) yi (cadr (nth i pts))
                xj (car (nth j pts)) yj (cadr (nth j pts)))
          (if (or (and (< yi y) (>= yj y)) (and (< yj y) (>= yi y)))
              (if (< x (+ xi (/ (* (- xj xi) (- y yi)) (- yj yi))))
                  (setq inside (not inside))))
          (setq j i i (1+ i)))
        inside)))

;; ============ 边界几何 ============

(defun at-hatch:closed-pts (en / d typ flag pts v)
  "取闭合二维/三维多段线的顶点表；非闭合或非多段线返回 nil。"
  "点表或 nil"
  "(at-hatch:closed-pts (car (entsel)))"
  (setq d (entget en))
  (if (null d)
      nil
      (progn
        (setq typ (cdr (assoc 0 d)) flag (cdr (assoc 70 d)))
        (cond
          ((= typ "LWPOLYLINE")
           (if (= 0 (logand 1 (if (numberp flag) flag 0)))
               nil
               (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= 10 (car x))) d))))
          ((= typ "POLYLINE")
           (if (= 0 (logand 1 (if (numberp flag) flag 0)))
               nil
               (progn
                 (setq v (entnext en) pts nil)
                 (while (and v (= "VERTEX" (cdr (assoc 0 (setq d (entget v))))))
                   (setq pts (cons (cdr (assoc 10 d)) pts))
                   (setq v (entnext v)))
                 (reverse pts))))
          (t nil)))))

(defun at-hatch:interior-pt (loops / pts cen bb m i n a b res)
  "取填充第一个外部环内部的一点（重心/包围盒中心/边中点向重心微调）。"
  "三维点或 nil"
  "(at-hatch:interior-pt (at-hatch:hatch-loops (car (entsel))))"
  (setq pts (car (car loops)))
  (if (or (null pts) (< (length pts) 3))
      nil
      (progn
        (setq cen (at-hatch:poly-centroid pts)
              bb (at-hatch:poly-bbox pts)
              res nil)
        (if (at-hatch:pt-in-poly cen pts) (setq res cen))
        (if (and (null res) bb)
            (progn
              (setq m (list (/ (+ (car bb) (caddr bb)) 2.0)
                            (/ (+ (cadr bb) (cadddr bb)) 2.0) 0.0))
              (if (at-hatch:pt-in-poly m pts) (setq res m))))
        (if (null res)
            (progn
              (setq n (length pts) i 0)
              (while (and (< i n) (null res))
                (setq a (nth i pts)
                      b (nth (if (= i (1- n)) 0 (1+ i)) pts))
                (setq m (list (/ (+ (car a) (car b)) 2.0)
                              (/ (+ (cadr a) (cadr b)) 2.0) 0.0))
                (setq m (list (+ (car m) (* 0.01 (- (car cen) (car m))))
                              (+ (cadr m) (* 0.01 (- (cadr cen) (cadr m))))
                              0.0))
                (if (at-hatch:pt-in-poly m pts) (setq res m))
                (setq i (1+ i)))))
        (if (null res) (setq res cen))
        res)))

(defun at-hatch:find-boundary (pt cands / res best en d typ c r pts ar)
  "在闭合曲线候选表里找包含 pt 且包围盒面积最小的实体（最贴近的边界）。"
  "ename 或 nil"
  "(at-hatch:find-boundary '(0 0 0) (pickset:to-list (ssget \"_X\" '((0 . \"CIRCLE\")))))"
  (setq res nil best nil)
  (foreach en cands
    (setq d (entget en))
    (if d
        (progn
          (setq typ (cdr (assoc 0 d)) ar nil)
          (cond
            ((= typ "CIRCLE")
             (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d)))
             (if (and (numberp r)
                      (<= (distance (list (car pt) (cadr pt) 0.0)
                                    (list (car c) (cadr c) 0.0))
                          r))
                 (setq ar (* pi r r))))
            (t
             (setq pts (at-hatch:closed-pts en))
             (if (and pts (at-hatch:pt-in-poly pt pts))
                 (setq ar (at-hatch:poly-area2 pts)))))
          (if (and ar (or (null best) (< ar best)))
              (setq best ar res en)))))
  res)

(defun at-hatch:probe-near (loops / pts ss res en)
  "兜底：用填充边界环做交叉窗口探测边界实体（排除 HATCH）。"
  "ename 或 nil"
  "(at-hatch:probe-near (at-hatch:hatch-loops (car (entsel))))"
  (setq pts (car (car loops)) res nil)
  (if (and pts (>= (length pts) 3))
      (progn
        (setq ss (ssget "_CP" pts
                        '((0 . "LINE,ARC,CIRCLE,ELLIPSE,SPLINE,LWPOLYLINE,POLYLINE,REGION"))))
        (if ss
            (foreach en (pickset:to-list ss)
              (if (null res) (setq res en))))
        res)))

;; ============ AI 入口 ============

(defun at-hatch:hatch-ent-list (hatches)
  "内部：把 nil/填充 ename/选择集/ename 表规范化；nil 表示全图填充。"
  "ename 表或 nil"
  "(at-hatch:hatch-ent-list nil)"
  (if hatches
      (at-hatch:norm-ents hatches)
      (pickset:to-list (ssget "_X" '((0 . "HATCH"))))))

(defun at-hatch:ai-hatch-to-boundary-layer (hatches / lst cands res e loops pt
                                            be d lay)
  "把填充移到其边界实体所在的图层（AI 入口，无交互）。
   hatches: nil(全图填充)/填充 ename/选择集/ename 表。
   边界环由 at-hatch:hatch-loops 解析 91/92/75 组码取得，取内部一点后
   在闭合多段线/圆中找包含该点且最贴近的边界；兜底用边界环做交叉窗口探测。
   找不到边界时保持原图层。
   返回 (填充 . 图层) 点对表，失败返回 nil。
   示例: (at-hatch:ai-hatch-to-boundary-layer
            (pickset:to-list (ssget '((0 . \"HATCH\")))))"
  "点对表或 nil"
  "(at-hatch:ai-hatch-to-boundary-layer nil)"
  (setq lst (at-hatch:hatch-ent-list hatches))
  (if (null lst)
      (progn (princ " at-hatch:ai-hatch-to-boundary-layer: 图中没有填充") nil)
      (progn
        (setq cands (pickset:to-list
                     (ssget "_X" '((0 . "LWPOLYLINE,POLYLINE,CIRCLE"))))
              res nil)
        (foreach e lst
          (setq d (entget e)
                loops (if (and d (= "HATCH" (cdr (assoc 0 d))))
                          (at-hatch:hatch-loops e))
                pt (if loops (at-hatch:interior-pt loops)))
          (if pt
              (progn
                (setq be (at-hatch:find-boundary pt cands))
                (if (null be) (setq be (at-hatch:probe-near loops)))
                (if be
                    (progn
                      (setq d (entget be)
                            lay (cdr (assoc 8 d)))
                      (if (and lay (/= lay "") (tblsearch "LAYER" lay))
                          (progn
                            (entmod (subst (cons 8 lay) (assoc 8 (entget e))
                                           (entget e)))
                            (setq res (cons (cons e lay) res)))))))))
        (princ (strcat " 已处理 " (itoa (length res)) " 个填充"))
        (if res (reverse res) nil))))

;; ============ 交互命令 ============

(defun at-hatch:hatch-to-layer (/ ss res)
  "填充分层：选择填充，把每个填充移到其边界实体所在图层。
   返回 nil。"
  "nil"
  "(at-hatch:hatch-to-layer)"
  (setq ss (ssget '((0 . "HATCH"))))
  (if ss
      (progn
        (command "_.UNDO" "Begin")
        (setq res (at-hatch:ai-hatch-to-boundary-layer (pickset:to-list ss)))
        (command "_.UNDO" "End")
        (if res
            (princ (strcat "\n已把 " (itoa (length res)) " 个填充移到边界图层"))
            (princ "\n未找到边界实体，填充图层未变")))
      (princ "\n未选择填充，命令取消。"))
  (princ))

(princ)

;; ============ 检查填充（补充） ============

(defun at-hatch:ai-check (hatches / res e d n assoc)
  "检查填充：返回问题表 ((填充 . 问题) ...)。
   问题：\"无边界\"（91=0）、\"未关联\"（71=0）。
   无问题时返回 nil。"
  "list 或 nil"
  "(at-hatch:ai-check (ssget '((0 . \"HATCH\"))))"
  (setq res nil)
  (foreach e (if (eq 'pickset (type hatches)) (pickset:to-list hatches) hatches)
    (setq d (entget e))
    (if (and d (= "HATCH" (cdr (assoc 0 d))))
        (progn
          (setq n (cdr (assoc 91 d))
                assoc (cdr (assoc 71 d)))
          (if (or (null n) (<= n 0))
              (setq res (cons (cons e "无边界") res))
              (if (or (null assoc) (= assoc 0))
                  (setq res (cons (cons e "未关联") res)))))))
  (if res (reverse res) nil))

;;; ============================================================
;;; at-wrap/wrap-geom.lsp — 曲线采样、截取、偏移（纯几何）
;;; 支持 LINE / LWPOLYLINE / POLYLINE / ARC / CIRCLE / SPLINE / ELLIPSE / HELIX
;;; 说明：不调用 vlax-curve-isCurve（ZWCAD 不可用），按 DXF 类型判断。
;;; 入口：at-wrap:curve-points / curve-length / sub-curve-points /
;;;       offset-points / opt
;;; ============================================================
(vl-load-com)
(if (null entity:getdxf) (require 'entity:*))

(defun at-wrap:trim (s)
  "内部：去掉字符串首尾空白；非字符串返回空串。"
  "字符串"
  "(at-wrap:trim \"  A \") => \"A\""
  (if (stringp s) (vl-string-trim " \t\r\n" s) ""))

(defun at-wrap:to-ename (ent / res)
  "内部：ename / VLA 对象统一转为 ename；无法转换返回 nil。"
  "ename 或 nil"
  "(at-wrap:to-ename (entlast))"
  (cond
    ((null ent) nil)
    ((= (type ent) 'ENAME) ent)
    ((= (type ent) 'VLA-OBJECT)
     (setq res (vl-catch-all-apply 'vlax-vla-object->ename (list ent)))
     (if (vl-catch-all-error-p res) nil res))
    (t nil)))

(defun at-wrap:pt3 (p)
  "内部：二维/三维点规范化为三维点 (x y z)；无效返回 nil。"
  "三维点或 nil"
  "(at-wrap:pt3 '(1 2)) => '(1.0 2.0 0.0)"
  (if (listp p)
      (cond
        ((>= (length p) 3)
         (list (float (car p)) (float (cadr p)) (float (caddr p))))
        ((= (length p) 2)
         (list (float (car p)) (float (cadr p)) 0.0))
        ((= (length p) 1) (list (float (car p)) 0.0 0.0))
        (t nil))
    nil))

(defun at-wrap:lerp (p q f / p3 q3)
  "内部：两点按比例 f 线性插值，返回三维点。"
  "三维点或 nil"
  "(at-wrap:lerp '(0 0 0) '(10 0 0) 0.5) => '(5.0 0.0 0.0)"
  (setq p3 (at-wrap:pt3 p)
        q3 (at-wrap:pt3 q))
  (if (and p3 q3)
      (list (+ (car p3) (* (- (car q3) (car p3)) f))
            (+ (cadr p3) (* (- (cadr q3) (cadr p3)) f))
            (+ (caddr p3) (* (- (caddr q3) (caddr p3)) f)))
    nil))

(defun at-wrap:dxftype (ent / e ed)
  "内部：取图元 DXF 类型名（大写）；无效图元返回 nil。"
  "字符串或 nil"
  "(at-wrap:dxftype (entlast)) => \"LINE\""
  (setq e (at-wrap:to-ename ent))
  (if e
      (progn
        (setq ed (entget e))
        (if ed (strcase (cdr (assoc 0 ed))) nil))
    nil))

(defun at-wrap:curve-p (ent / typ)
  "判断图元是否为受支持的曲线（按 DXF 类型判断，不用 vlax-curve-isCurve）。"
  "T 或 nil"
  "(at-wrap:curve-p (car (entsel)))"
  (setq typ (at-wrap:dxftype ent))
  (if (and typ
           (member typ '("LINE" "LWPOLYLINE" "POLYLINE"
                         "ARC" "CIRCLE" "SPLINE" "ELLIPSE" "HELIX")))
      T
    nil))

(defun at-wrap:closed-p (ent / e typ ed flag a1 a2)
  "判断曲线是否为闭合曲线（CIRCLE、整椭圆或闭合的多段线）。"
  "T 或 nil"
  "(at-wrap:closed-p (car (entsel)))"
  (setq e (at-wrap:to-ename ent)
        typ (at-wrap:dxftype ent))
  (cond
    ((null e) nil)
    ((= typ "CIRCLE") T)
    ((= typ "ELLIPSE")
     (setq ed (entget e)
           a1 (cdr (assoc 40 ed))
           a2 (cdr (assoc 41 ed)))
     (if (and (numberp a1) (numberp a2)
              (< (abs (- (- a2 a1) (* 2.0 pi))) 1e-3))
         T nil))
    ((or (= typ "LWPOLYLINE") (= typ "POLYLINE"))
     (setq ed (entget e)
           flag (cdr (assoc 70 ed)))
     (if (and (numberp flag) (= 1 (logand 1 flag))) T nil))
    (t nil)))

(defun at-wrap:poly-vertices (e typ / ed out sub vd)
  "内部：取多段线/样条的控制点或顶点表（三维点表）。"
  "点表或 nil"
  "(at-wrap:poly-vertices (entlast) \"LWPOLYLINE\")"
  (cond
    ((null e) nil)
    ((= typ "LWPOLYLINE")
     (setq ed (entget e)
           out nil)
     (foreach x ed
       (if (= 10 (car x))
           (setq out (cons (at-wrap:pt3 (cdr x)) out))))
     (if out (reverse out) nil))
    ((= typ "POLYLINE")
     (setq sub (entnext e)
           out nil)
     (while (and sub
                 (setq vd (entget sub))
                 (= "VERTEX" (strcase (cdr (assoc 0 vd)))))
       (setq out (cons (at-wrap:pt3 (cdr (assoc 10 vd))) out)
             sub (entnext sub)))
     (if out (reverse out) nil))
    ((= typ "SPLINE")
     (setq ed (entget e)
           out nil)
     (foreach x ed
       (if (= 10 (car x))
           (setq out (cons (at-wrap:pt3 (cdr x)) out))))
     (if out (reverse out) nil))
    ((= typ "HELIX")
     ;; HELIX 派生自 SPLINE：取 AcDbHelix 子类标记之前的组码 10 控制点
     (setq ed (entget e)
           out nil)
     (while (and ed
                 (not (and (consp (car ed)) (= 100 (car (car ed)))
                           (= "ACDBHELIX" (strcase (cdr (car ed)))))))
       (if (= 10 (car (car ed)))
           (setq out (cons (at-wrap:pt3 (cdr (car ed))) out)))
       (setq ed (cdr ed)))
     (if out (reverse out) nil))
    (t nil)))

(defun at-wrap:poly-length (pts closed / n i acc p q seg)
  "内部：折线点表按直线段累计长度；closed 非 nil 时加闭合段。"
  "实数"
  "(at-wrap:poly-length '((0 0) (10 0) (10 10)) nil) => 20.0"
  (setq n (length pts))
  (if (< n 2)
      0.0
    (progn
      (setq i 0 acc 0.0)
      (while (< i n)
        (setq p (nth i pts)
              q (if (= i (1- n))
                    (if closed (nth 0 pts) nil)
                  (nth (1+ i) pts)))
        (if q (setq seg (distance p q) acc (+ acc seg)))
        (setq i (1+ i)))
      acc)))

(defun at-wrap:walk-poly (pts d closed / n i acc p q seg res)
  "内部：沿折线点表按距离 d 取点（直线段近似，有端点在端点）。"
  "三维点或 nil"
  "(at-wrap:walk-poly '((0 0) (100 0)) 50 nil) => '(50.0 0.0 0.0)"
  (setq n (length pts))
  (cond
    ((< n 1) nil)
    ((< n 2) (at-wrap:pt3 (car pts)))
    (t
     (setq d (max 0.0 d)
           i 0
           acc 0.0
           res nil)
     (while (and (< i n) (null res))
       (setq p (nth i pts))
       (cond
         ((and (= i (1- n)) (not closed))
          (setq res (at-wrap:pt3 p)))
         (t
          (setq q (if (= i (1- n)) (nth 0 pts) (nth (1+ i) pts))
                seg (distance p q))
          (if (>= (+ acc seg) d)
              (setq res (if (> seg 1e-12)
                            (at-wrap:lerp p q (/ (max 0.0 (- d acc)) seg))
                          (at-wrap:pt3 p)))
            (setq acc (+ acc seg)))))
       (setq i (1+ i)))
     (if res res (at-wrap:pt3 (car (reverse pts)))))))

(defun at-wrap:ellipse-point (cen maj minor ang / ct st)
  "内部：按参数 ang 计算椭圆上点 P(ang)=cen+maj*cos(ang)+minor*sin(ang)。"
  "三维点"
  "(at-wrap:ellipse-point '(0 0 0) '(100 0 0) '(0 50 0) 0.0)"
  (setq ct (cos ang) st (sin ang))
  (list (+ (car cen) (* (car maj) ct) (* (car minor) st))
        (+ (cadr cen) (* (cadr maj) ct) (* (cadr minor) st))
        (+ (caddr cen) (* (caddr maj) ct) (* (caddr minor) st))))

(defun at-wrap:ellipse-data (e / ed cen majv ratio n nx ny nz nn
                             mx my mz minor p0 p1)
  "内部：解析 ELLIPSE 图元，返回 (中心 长轴向量 短轴向量 起始参数 结束参数)。"
  "列表或 nil"
  "(at-wrap:ellipse-data (car (entsel)))"
  (setq ed (entget e))
  (if (null ed)
      nil
    (progn
      (setq cen (cdr (assoc 10 ed))
            majv (cdr (assoc 11 ed))
            ratio (cdr (assoc 42 ed))
            n (cdr (assoc 210 ed))
            p0 (cdr (assoc 40 ed))
            p1 (cdr (assoc 41 ed)))
      (if (and cen majv)
          (progn
            (setq cen (at-wrap:pt3 cen)
                  majv (at-wrap:pt3 majv)
                  ratio (if (and (numberp ratio) (> ratio 0.0)) (float ratio) 1.0)
                  n (if (and (listp n) (>= (length n) 2))
                        (at-wrap:pt3 n)
                      '(0.0 0.0 1.0))
                  nx (car n) ny (cadr n) nz (caddr n)
                  nn (sqrt (+ (* nx nx) (* ny ny) (* nz nz))))
            (if (< nn 1e-12)
                (setq nx 0.0 ny 0.0 nz 1.0 nn 1.0))
            (setq nx (/ nx nn) ny (/ ny nn) nz (/ nz nn)
                  mx (car majv) my (cadr majv) mz (caddr majv)
                  ;; 短轴向量 = ratio * (法线 x 长轴)
                  minor (list (* ratio (- (* ny mz) (* nz my)))
                              (* ratio (- (* nz mx) (* nx mz)))
                              (* ratio (- (* nx my) (* ny mx)))))
            (if (null p0) (setq p0 0.0))
            (if (null p1) (setq p1 (+ p0 (* 2.0 pi))))
            (if (and (numberp p0) (numberp p1) (> (abs (- p1 p0)) 1e-12))
                (list cen majv minor p0 p1)
              nil))
        nil))))

(defun at-wrap:ellipse-arc-length (cen maj minor t0 t1
                                   / span n i prev cur acc dt tt)
  "内部：数值积分椭圆参数区间 [t0,t1] 的弧长（分段折线逼近）。"
  "实数或 nil"
  "(at-wrap:ellipse-arc-length '(0 0 0) '(100 0 0) '(0 50 0) 0.0 (* 2.0 pi))"
  (if (or (null cen) (null maj) (null minor)
          (not (numberp t0)) (not (numberp t1)))
      nil
    (progn
      (setq span (- t1 t0)
            n (fix (+ 0.5 (* 512.0 (/ (abs span) (* 2.0 pi))))))
      (if (< n 32) (setq n 32))
      (if (> n 2048) (setq n 2048))
      (setq dt (/ span n)
            prev (at-wrap:ellipse-point cen maj minor t0)
            i 0
            acc 0.0)
      (while (< i n)
        (setq tt (+ t0 (* dt (1+ i)))
              cur (at-wrap:ellipse-point cen maj minor tt)
              acc (+ acc (distance prev cur))
              prev cur
              i (1+ i)))
      acc)))

(defun at-wrap:ellipse-point-at-dist (e d
                                      / data cen maj minor p0 p1 span n dt
                                        i prev cur seg acc res)
  "内部：在 ELLIPSE 上取距起点（参数 p0）弧长 d 处的三维点。"
  "三维点或 nil"
  "(at-wrap:ellipse-point-at-dist (car (entsel)) 10.0)"
  (setq data (at-wrap:ellipse-data e))
  (if (null data)
      nil
    (progn
      (setq cen (nth 0 data)
            maj (nth 1 data)
            minor (nth 2 data)
            p0 (nth 3 data)
            p1 (nth 4 data)
            span (- p1 p0)
            n (fix (+ 0.5 (* 512.0 (/ (abs span) (* 2.0 pi))))))
      (if (< n 32) (setq n 32))
      (if (> n 2048) (setq n 2048))
      (setq dt (/ span n)
            acc 0.0
            i 0
            res nil
            prev (at-wrap:ellipse-point cen maj minor p0))
      (if (<= d 0.0)
          (setq res prev)
        (while (and (< i n) (null res))
          (setq cur (at-wrap:ellipse-point cen maj minor (+ p0 (* dt (1+ i))))
                seg (distance prev cur))
          (if (and (> seg 1e-12) (>= (+ acc seg) d))
              (setq res (at-wrap:ellipse-point
                         cen maj minor
                         (+ p0 (* dt (+ i (/ (- d acc) seg))))))
            (setq acc (+ acc seg)
                  prev cur
                  i (1+ i)))))
      (if (null res)
          (setq res (at-wrap:ellipse-point cen maj minor p1)))
      res)))

(defun at-wrap:fallback-length (e typ / ed cen r a1 a2 sweep pts data)
  "内部：按 DXF 数据计算曲线长度（vlax 不可用时的兜底）。"
  "实数或 nil"
  "(at-wrap:fallback-length (entlast) \"LINE\")"
  (setq ed (entget e))
  (if (null ed)
      nil
    (cond
      ((= typ "LINE")
       (distance (cdr (assoc 10 ed)) (cdr (assoc 11 ed))))
      ((= typ "ARC")
       (setq cen (cdr (assoc 10 ed))
             r (cdr (assoc 40 ed))
             a1 (cdr (assoc 50 ed))
             a2 (cdr (assoc 51 ed)))
       (if (and cen (numberp r) (numberp a1) (numberp a2))
           (progn
             (setq sweep (- a2 a1))
             (if (<= sweep 0.0) (setq sweep (+ sweep (* 2.0 pi))))
             (* r sweep))
         nil))
      ((= typ "CIRCLE")
       (setq r (cdr (assoc 40 ed)))
       (if (numberp r) (* 2.0 pi r) nil))
      ((= typ "ELLIPSE")
       (setq data (at-wrap:ellipse-data e))
       (if data
           (at-wrap:ellipse-arc-length
            (nth 0 data) (nth 1 data) (nth 2 data)
            (nth 3 data) (nth 4 data))
         nil))
      ((member typ '("LWPOLYLINE" "POLYLINE" "SPLINE" "HELIX"))
       (setq pts (at-wrap:poly-vertices e typ))
       (if (and pts (>= (length pts) 2))
           (at-wrap:poly-length
            pts
            (and (member typ '("LWPOLYLINE" "POLYLINE"))
                 (at-wrap:closed-p e)))
         nil))
      (t nil))))

(defun at-wrap:curve-length (ent / e typ len ep)
  "取曲线长度。
  ent: 曲线图元 ename / VLA 对象，支持 LINE/LWPOLYLINE/POLYLINE/
       ARC/CIRCLE/SPLINE/ELLIPSE/HELIX；非曲线或无效返回 nil。
  说明: LINE 用两端距离；圆/弧直接按半径与角度计算；多段线/样条优先
        用 vlax-curve，失败时退回顶点折线长度（ZWCAD 兼容）。
  返回: 实数或 nil。
  示例: (at-wrap:curve-length (car (entsel)))"
  "实数或 nil"
  "(at-wrap:curve-length (car (entsel))) => 100.0"
  (setq e (at-wrap:to-ename ent))
  (if (or (null e) (not (at-wrap:curve-p e)))
      nil
    (progn
      (setq typ (at-wrap:dxftype e))
      (cond
        ((member typ '("LINE" "ARC" "CIRCLE"))
         (at-wrap:fallback-length e typ))
        (t
         (setq ep (vl-catch-all-apply 'vlax-curve-getEndParam (list e)))
         (if (vl-catch-all-error-p ep)
             (at-wrap:fallback-length e typ)
           (progn
             (setq len (vl-catch-all-apply 'vlax-curve-getDistAtParam
                                           (list e ep)))
             (if (and len (not (vl-catch-all-error-p len))
                      (numberp len) (>= len 0.0))
                 len
               (at-wrap:fallback-length e typ)))))))))

(defun at-wrap:fallback-point (e typ d len / ed cen r a1 ang pts)
  "内部：按 DXF 数据取曲线上距起点 d 处的点（vlax 不可用时的兜底）。"
  "三维点或 nil"
  "(at-wrap:fallback-point (entlast) \"LINE\" 50.0 100.0)"
  (setq ed (entget e))
  (if (null ed)
      nil
    (cond
      ((= typ "LINE")
       (if (> len 0.0)
           (at-wrap:lerp (cdr (assoc 10 ed)) (cdr (assoc 11 ed)) (/ d len))
         (at-wrap:pt3 (cdr (assoc 10 ed)))))
      ((or (= typ "ARC") (= typ "CIRCLE"))
       (setq cen (cdr (assoc 10 ed))
             r (cdr (assoc 40 ed))
             a1 (if (= typ "ARC") (cdr (assoc 50 ed)) 0.0))
       (if (and cen (numberp r) (> r 0.0))
           (progn
             (setq ang (+ a1 (/ d r)))
             (list (+ (car cen) (* r (cos ang)))
                   (+ (cadr cen) (* r (sin ang)))
                   (caddr cen)))
         nil))
      ((= typ "ELLIPSE")
       (at-wrap:ellipse-point-at-dist e d))
      ((member typ '("LWPOLYLINE" "POLYLINE" "SPLINE" "HELIX"))
       (setq pts (at-wrap:poly-vertices e typ))
       (if pts
           (at-wrap:walk-poly pts d (and (not (member typ '("SPLINE" "HELIX")))
                                         (at-wrap:closed-p e)))
         nil))
      (t nil))))

(defun at-wrap:point-at-dist (ent d typ len / e res)
  "取曲线上距起点距离为 d 的点（三维点）。
  说明: 优先 vlax-curve-getPointAtDist；失败时按 DXF 类型兜底。
  ent: 曲线 ename；d: 距离；typ/len 可 nil（内部自动补）。
  返回: 三维点或 nil。
  示例: (at-wrap:point-at-dist (car (entsel)) 50.0 nil nil)"
  "三维点或 nil"
  "(at-wrap:point-at-dist (car (entsel)) 50.0 nil nil)"
  (setq e (at-wrap:to-ename ent))
  (if (null e)
      nil
    (progn
      (if (null typ) (setq typ (at-wrap:dxftype e)))
      (if (null len) (setq len (at-wrap:curve-length e)))
      (if (or (null len) (<= len 0.0))
          nil
        (progn
          (if (< d 0.0) (setq d 0.0))
          (if (> d len) (setq d len))
          (setq res (vl-catch-all-apply 'vlax-curve-getPointAtDist
                                        (list e d)))
          (if (and res (not (vl-catch-all-error-p res))
                   (listp res) (numberp (car res)))
              (at-wrap:pt3 res)
            (at-wrap:fallback-point e typ d len)))))))

(defun at-wrap:sample-distances (d0 d1 step / span res d)
  "内部：在 [d0,d1] 内按步长生成距离表（含两端，最多 2001 个）。"
  "实数表或 nil"
  "(at-wrap:sample-distances 0.0 10.0 5.0) => (0.0 5.0 10.0)"
  (if (or (null d0) (null d1) (not (numberp d0))
          (not (numberp d1)) (>= d0 d1))
      nil
    (progn
      (setq span (- d1 d0))
      (if (or (null step) (not (numberp step)) (<= step 0.0))
          (setq step (/ span 64.0)))
      (if (< step (/ span 2000.0))
          (setq step (/ span 2000.0)))
      (setq res nil
            d d0)
      (while (< d d1)
        (setq res (cons d res)
              d (+ d step)))
      (setq res (cons d1 res))
      (reverse res))))

(defun at-wrap:drop-closed-end (pts / tol rev res)
  "内部：闭合采样点表若首尾重合（容差 1e-6）则循环去掉末尾重复点。"
  "点表"
  "(at-wrap:drop-closed-end '((0 0) (1 0) (1 1) (0 0)))"
  (setq tol 1e-6
        res pts)
  (while (and res (>= (length res) 2)
              (< (distance (car res) (car (reverse res))) tol))
    (setq rev (reverse res)
          res (reverse (cdr rev))))
  res)

(defun at-wrap:curve-points (ent step / e len typ dists pts)
  "按步长把曲线采样成点表（三维点）。
  ent: 曲线 ename / VLA，支持 LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE/ELLIPSE/HELIX。
  step: 采样步长（绘图单位）；nil 或 <=0 时按曲线长度取 32 等分。
  说明: 闭合曲线（CIRCLE/整椭圆/闭合多段线）不重复末尾起点；弧/样条/椭圆优先
        vlax-curve-getPointAtDist，失败时按类型兜底。
  返回: 三维点表；非曲线/无法采样返回 nil。
  示例: (at-wrap:curve-points (car (entsel)) 100.0)"
  "三维点表或 nil"
  "(at-wrap:curve-points (car (entsel)) 100.0)"
  (setq e (at-wrap:to-ename ent))
  (if (or (null e) (not (at-wrap:curve-p e)))
      nil
    (progn
      (setq len (at-wrap:curve-length e))
      (if (or (null len) (<= len 0.0))
          nil
        (progn
          (setq typ (at-wrap:dxftype e))
          (if (or (null step) (not (numberp step)) (<= step 0.0))
              (setq step (/ len 32.0)))
          (setq dists (at-wrap:sample-distances 0.0 len step)
                pts nil)
          (foreach d dists
            (setq pts (cons (at-wrap:point-at-dist e d typ len) pts)))
          (setq pts (vl-remove nil (reverse pts)))
          (if (at-wrap:closed-p e)
              (setq pts (at-wrap:drop-closed-end pts)))
          (if (>= (length pts) 2) pts nil))))))

(defun at-wrap:sub-curve-points (ent start-dist end-dist step
                                 / e len typ s1 e1 pts dists)
  "截取曲线上距离区间 [start-dist, end-dist] 的点表（三维点）。
  ent: 曲线 ename / VLA；start-dist: 起始距离（nil=0）；
  end-dist: 结束距离（nil=曲线全长）；step: 采样步长（nil=区间 64 等分）。
  返回: 三维点表（含两端）；区间无效/非曲线返回 nil。
  示例: (at-wrap:sub-curve-points (car (entsel)) 100.0 400.0 50.0)"
  "三维点表或 nil"
  "(at-wrap:sub-curve-points (car (entsel)) 100.0 400.0 50.0)"
  (setq e (at-wrap:to-ename ent))
  (if (or (null e) (not (at-wrap:curve-p e)))
      nil
    (progn
      (setq len (at-wrap:curve-length e))
      (if (or (null len) (<= len 0.0))
          nil
        (progn
          (setq s1 (if (numberp start-dist)
                       (max 0.0 (min (float start-dist) len))
                     0.0)
                e1 (if (numberp end-dist)
                       (max 0.0 (min (float end-dist) len))
                     len))
          (if (>= s1 e1)
              nil
            (progn
              (setq typ (at-wrap:dxftype e))
              (if (or (null step) (not (numberp step)) (<= step 0.0))
                  (setq step (/ (- e1 s1) 64.0)))
              (setq dists (at-wrap:sample-distances s1 e1 step)
                    pts nil)
              (foreach d dists
                (setq pts (cons (at-wrap:point-at-dist e d typ len) pts)))
              (setq pts (vl-remove nil (reverse pts)))
              (if (>= (length pts) 2) pts nil))))))))

(defun at-wrap:tangent-at (ent d len typ
                           / e eps d0 d1 p0 p1 dx dy dl)
  "取曲线上距离 d 处的单位切向量（x y 0）。
  ent: 曲线；d: 距离；len/typ 可 nil 自动获取。
  返回: 单位向量表 (ux uy 0.0)；失败返回 (1.0 0.0 0.0)。
  示例: (at-wrap:tangent-at (car (entsel)) 50.0 nil nil)"
  "三维向量表"
  "(at-wrap:tangent-at (car (entsel)) 50.0 nil nil)"
  (setq e (at-wrap:to-ename ent))
  (if (null e)
      '(1.0 0.0 0.0)
    (progn
      (if (null typ) (setq typ (at-wrap:dxftype e)))
      (if (or (null len) (not (numberp len))) (setq len (at-wrap:curve-length e)))
      (if (or (null len) (<= len 0.0))
          '(1.0 0.0 0.0)
        (progn
          (setq eps (max 1e-4 (min (* len 1e-4) 1e-2)))
          (if (>= eps (/ len 2.0)) (setq eps (/ len 4.0)))
          (setq d0 (max 0.0 (- d eps))
                d1 (min len (+ d eps)))
          (setq p0 (at-wrap:point-at-dist e d0 typ len)
                p1 (at-wrap:point-at-dist e d1 typ len))
          (if (and p0 p1)
              (progn
                (setq dx (- (car p1) (car p0))
                      dy (- (cadr p1) (cadr p0))
                      dl (sqrt (+ (* dx dx) (* dy dy))))
                (if (> dl 1e-12)
                    (list (/ dx dl) (/ dy dl) 0.0)
                  '(1.0 0.0 0.0)))
            '(1.0 0.0 0.0)))))))

(defun at-wrap:side-point (ent d len typ off
                           / e p tx)
  "取曲线上距离 d 处沿左法线偏移 off 的点（off>0 左，off<0 右）。
  ent: 曲线；d: 距离；len/typ 可 nil；off: 法向偏移距离。
  返回: 三维点；失败返回 nil。
  示例: (at-wrap:side-point (car (entsel)) 50.0 nil nil 20.0)"
  "三维点或 nil"
  "(at-wrap:side-point (car (entsel)) 50.0 nil nil 20.0)"
  (setq e (at-wrap:to-ename ent))
  (if (null e)
      nil
    (progn
      (if (null typ) (setq typ (at-wrap:dxftype e)))
      (if (or (null len) (not (numberp len)))
          (setq len (at-wrap:curve-length e)))
      (setq p (at-wrap:point-at-dist e d typ len))
      (if (null p)
          nil
        (progn
          (setq tx (at-wrap:tangent-at e d len typ))
          (list (+ (car p) (* off (- (cadr tx))))
                (+ (cadr p) (* off (car tx)))
                (caddr p)))))))

(defun at-wrap:seg-left-normal (p q / dx dy dl)
  "内部：线段 p→q 的单位左法线（三维向量）。"
  "三维向量表"
  "(at-wrap:seg-left-normal '(0 0 0) '(10 0 0)) => '(0.0 1.0 0.0)"
  (setq dx (- (car q) (car p))
        dy (- (cadr q) (cadr p))
        dl (sqrt (+ (* dx dx) (* dy dy))))
  (if (> dl 1e-12)
      (list (/ (- dy) dl) (/ dx dl) 0.0)
    '(0.0 0.0 0.0)))

(defun at-wrap:move-pt (p n d)
  "内部：点 p 沿法线 n 平移距离 d，返回三维点。"
  "三维点"
  "(at-wrap:move-pt '(0 0 0) '(0 1 0) 5.0) => '(0.0 5.0 0.0)"
  (list (+ (car p) (* (car n) d))
        (+ (cadr p) (* (cadr n) d))
        (+ (caddr p) (* (caddr n) d))))

(defun at-wrap:offset-one-side (pts dist closed
                                / n i p prv nxt n1 n2 mx my ml
                                  bx by den factor off res)
  "内部：折线点表沿左法线偏移 dist（负值为右），带斜接限制（miter=4）。"
  "点表或 nil"
  "(at-wrap:offset-one-side '((0 0) (100 0)) 10.0 nil)"
  (setq n (length pts))
  (if (< n 1)
      nil
    (progn
      (setq i 0
            res nil)
      (while (< i n)
        (setq p (at-wrap:pt3 (nth i pts)))
        (cond
          ((= n 1) (setq off p))
          ((and (not closed) (= i 0))
           (setq nxt (at-wrap:pt3 (nth 1 pts))
                 n1 (at-wrap:seg-left-normal p nxt)
                 off (at-wrap:move-pt p n1 dist)))
          ((and (not closed) (= i (1- n)))
           (setq prv (at-wrap:pt3 (nth (1- i) pts))
                 n1 (at-wrap:seg-left-normal prv p)
                 off (at-wrap:move-pt p n1 dist)))
          (t
           (setq prv (at-wrap:pt3
                      (if (= i 0) (nth (1- n) pts) (nth (1- i) pts)))
                 nxt (at-wrap:pt3
                      (if (= i (1- n)) (nth 0 pts) (nth (1+ i) pts)))
                 n1 (at-wrap:seg-left-normal prv p)
                 n2 (at-wrap:seg-left-normal p nxt))
           (setq mx (+ (car n1) (car n2))
                 my (+ (cadr n1) (cadr n2))
                 ml (sqrt (+ (* mx mx) (* my my))))
           (cond
             ;; n1/n2 为零向量（重复点）时退化到另一侧法线，避免斜接失真
             ((< (sqrt (+ (* (car n1) (car n1))
                          (* (cadr n1) (cadr n1)))) 1e-9)
              (if (< (sqrt (+ (* (car n2) (car n2))
                              (* (cadr n2) (cadr n2)))) 1e-9)
                  (setq off p)
                (setq off (at-wrap:move-pt p n2 dist))))
             ((< (sqrt (+ (* (car n2) (car n2))
                          (* (cadr n2) (cadr n2)))) 1e-9)
              (setq off (at-wrap:move-pt p n1 dist)))
             ((< ml 1e-9)
              (setq off (at-wrap:move-pt p n1 dist)))
             (t
              (setq bx (/ mx ml)
                    by (/ my ml)
                    den (+ (* bx (car n1)) (* by (cadr n1))))
              ;; 斜接限制：miter length <= 4 * dist
              (if (< den 0.25) (setq den 0.25))
              (setq factor (/ dist den))
              (setq off (list (+ (car p) (* bx factor))
                              (+ (cadr p) (* by factor))
                              (caddr p)))))))
        (setq res (cons off res)
              i (1+ i)))
      (reverse res))))

(defun at-wrap:offset-points (pts width side
                              / half sd left right)
  "沿折线点表偏移生成包覆带边界点。
  pts: 三维/二维点表（>=2 点）；width: 包覆带总宽度（两侧各偏移 width/2）；
  side: 字符串 \"left\"/\"right\"/\"both\"（nil 视为 both）。
  说明: 折线顶点用平分线斜接，斜接长度限制为 4 倍偏移距离（miter limit）。
        本函数对开放折线两端用相邻段法线；闭合曲线内部由 ai-strip
        直接调用闭合斜接实现。
  返回: side 为 \"left\"/\"right\" 时返回点表；
        \"both\" 时返回 (左侧点表 右侧点表)；参数无效返回 nil。
  示例: (at-wrap:offset-points '((0 0) (100 0)) 20 \"both\")"
  "点表或 (左侧点表 右侧点表) 或 nil"
  "(at-wrap:offset-points '((0 0) (100 0)) 20 \"both\")"
  (if (or (null pts) (not (listp pts)) (< (length pts) 2)
          (null width) (not (numberp width)) (<= width 0.0))
      nil
    (progn
      (setq half (/ (float width) 2.0)
            sd (strcase (at-wrap:trim (if (stringp side) side "both")))
            left (at-wrap:offset-one-side pts half nil)
            right (at-wrap:offset-one-side pts (- half) nil))
      (cond
        ((= sd "LEFT") left)
        ((= sd "RIGHT") right)
        (t (list left right))))))

;;; ---------------------------------------------------------------
;;; 碰撞/重叠检测几何（纯逻辑）
;;; ---------------------------------------------------------------

(defun at-wrap:cross2 (a b c)
  "内部：二维叉积 (b-a) x (c-a)，用于线段相交定向判断。"
  "实数"
  "(at-wrap:cross2 '(0 0) '(10 0) '(5 5)) => 50.0"
  (- (* (- (car b) (car a)) (- (cadr c) (cadr a)))
     (* (- (cadr b) (cadr a)) (- (car c) (car a)))))

(defun at-wrap:on-seg-p (p a b eps / minx maxx miny maxy)
  "内部：点 p 是否在线段 ab 的包围盒内（配合叉积判断共线点在线段上）。"
  "T 或 nil"
  "(at-wrap:on-seg-p '(5 0) '(0 0) '(10 0) 1e-7) => T"
  (setq minx (min (car a) (car b))
        maxx (max (car a) (car b))
        miny (min (cadr a) (cadr b))
        maxy (max (cadr a) (cadr b)))
  (if (and (>= (car p) (- minx eps)) (<= (car p) (+ maxx eps))
           (>= (cadr p) (- miny eps)) (<= (cadr p) (+ maxy eps)))
      T
    nil))

(defun at-wrap:seg-intersect-p (a b c d / o1 o2 o3 o4 eps)
  "判断两条二维线段 ab 与 cd 是否相交（含端点接触/共线重叠）。
  a/b/c/d: 二维或三维点；返回 T 或 nil。
  示例: (at-wrap:seg-intersect-p '(0 0) '(10 0) '(5 -5) '(5 5)) => T"
  "T 或 nil"
  "(at-wrap:seg-intersect-p '(0 0) '(10 0) '(5 -5) '(5 5))"
  (setq eps 1e-7
        o1 (at-wrap:cross2 a b c)
        o2 (at-wrap:cross2 a b d)
        o3 (at-wrap:cross2 c d a)
        o4 (at-wrap:cross2 c d b))
  (cond
    ((and (< (* o1 o2) 0.0) (< (* o3 o4) 0.0)) T)
    ((and (<= (abs o1) eps) (at-wrap:on-seg-p c a b eps)) T)
    ((and (<= (abs o2) eps) (at-wrap:on-seg-p d a b eps)) T)
    ((and (<= (abs o3) eps) (at-wrap:on-seg-p a c d eps)) T)
    ((and (<= (abs o4) eps) (at-wrap:on-seg-p b c d eps)) T)
    (t nil)))

(defun at-wrap:pt-seg-dist (p a b / dx dy l2 t1 qx qy ddx ddy)
  "点 p 到二维线段 ab 的最短距离（返回实数）。
  p/a/b: 二维或三维点。
  示例: (at-wrap:pt-seg-dist '(5 5) '(0 0) '(10 0)) => 5.0"
  "实数"
  "(at-wrap:pt-seg-dist '(5 5) '(0 0) '(10 0))"
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a))
        l2 (+ (* dx dx) (* dy dy)))
  (if (< l2 1e-24)
      (progn
        (setq ddx (- (car p) (car a))
              ddy (- (cadr p) (cadr a)))
        (sqrt (+ (* ddx ddx) (* ddy ddy))))
    (progn
      (setq t1 (/ (+ (* (- (car p) (car a)) dx)
                     (* (- (cadr p) (cadr a)) dy))
                  l2))
      (if (< t1 0.0) (setq t1 0.0))
      (if (> t1 1.0) (setq t1 1.0))
      (setq qx (+ (car a) (* t1 dx))
            qy (+ (cadr a) (* t1 dy))
            ddx (- (car p) qx)
            ddy (- (cadr p) qy))
      (sqrt (+ (* ddx ddx) (* ddy ddy))))))

(defun at-wrap:seg-dist (a b c d / res d1 d2 d3 d4)
  "两条二维线段 ab 与 cd 的最短距离（相交返回 0.0）。
  示例: (at-wrap:seg-dist '(0 0) '(10 0) '(0 5) '(10 5)) => 5.0"
  "实数"
  "(at-wrap:seg-dist '(0 0) '(10 0) '(0 5) '(10 5))"
  (if (at-wrap:seg-intersect-p a b c d)
      0.0
    (progn
      (setq res (at-wrap:pt-seg-dist a c d)
            d1 (at-wrap:pt-seg-dist b c d)
            d2 (at-wrap:pt-seg-dist c a b)
            d3 (at-wrap:pt-seg-dist d a b))
      (if (< d1 res) (setq res d1))
      (if (< d2 res) (setq res d2))
      (if (< d3 res) (setq res d3))
      res)))

(defun at-wrap:pts-box (pts / b p)
  "计算点表的二维包围盒 (minx miny maxx maxy)；无有效点返回 nil。
  示例: (at-wrap:pts-box '((0 0) (10 5))) => (0.0 0.0 10.0 5.0)"
  "四元素实数表或 nil"
  "(at-wrap:pts-box '((0 0) (10 5)))"
  (setq b nil)
  (if (listp pts)
      (foreach p pts
        (if (and (listp p) (numberp (car p)) (numberp (cadr p)))
            (if (null b)
                (setq b (list (float (car p)) (float (cadr p))
                              (float (car p)) (float (cadr p))))
              (setq b (list (min (nth 0 b) (car p))
                            (min (nth 1 b) (cadr p))
                            (max (nth 2 b) (car p))
                            (max (nth 3 b) (cadr p))))))))
  b)

(defun at-wrap:boxes-hit-p (b1 b2 tol
                            / t1)
  "判断两个包围盒 (minx miny maxx maxy) 在容差 tol 下是否接触/重叠。"
  "T 或 nil"
  "(at-wrap:boxes-hit-p '(0 0 10 10) '(8 8 20 20) 0.0) => T"
  (setq t1 (if (numberp tol) tol 0.0))
  (if (and b1 b2
           (<= (nth 0 b1) (+ (nth 2 b2) t1))
           (>= (nth 2 b1) (- (nth 0 b2) t1))
           (<= (nth 1 b1) (+ (nth 3 b2) t1))
           (>= (nth 3 b1) (- (nth 1 b2) t1)))
      T
    nil))

(defun at-wrap:poly-segs (pts closed / n i p q res)
  "把点表转成线段表 ((p q) ...)，closed 非 nil 时追加闭合段。
  pts: 点表（>=2 点）；返回 (p q) 线段表或 nil。
  示例: (at-wrap:poly-segs '((0 0) (10 0) (10 10)) nil)"
  "线段表或 nil"
  "(at-wrap:poly-segs '((0 0) (10 0) (10 10)) nil)"
  (setq n (if (listp pts) (length pts) 0))
  (if (< n 2)
      nil
    (progn
      (setq i 0 res nil)
      (while (< i n)
        (setq p (nth i pts)
              q (if (= i (1- n))
                    (if closed (nth 0 pts) nil)
                  (nth (1+ i) pts)))
        (if (and p q)
            (setq res (cons (list p q) res)))
        (setq i (1+ i)))
      (if res (reverse res) nil))))

(defun at-wrap:segs-collide-p (segs1 segs2 tol / hit s1 s2 t1)
  "判断两组线段表在容差 tol 内是否相交或距离 <= tol。"
  "T 或 nil"
  "(at-wrap:segs-collide-p (list '((0 0) (10 0))) (list '((5 -5) (5 5))) 0.0) => T"
  (setq t1 (if (numberp tol) tol 0.0)
        hit nil)
  (if (and segs1 segs2)
      (foreach s1 segs1
        (foreach s2 segs2
          (if (and (not hit)
                   (<= (at-wrap:seg-dist (car s1) (cadr s1)
                                         (car s2) (cadr s2))
                       t1))
              (setq hit T)))))
  (if hit T nil))

(defun at-wrap:polys-collide-p (pts1 closed1 pts2 closed2 tol
                                / segs1 segs2 b1 b2 t1)
  "判断两条折线（点表 + 闭合标志）在容差 tol 内是否碰撞/重叠（纯逻辑）。
  tol: 距离容差；返回 T 或 nil。
  示例: (at-wrap:polys-collide-p '((0 0) (10 0)) nil '((5 -5) (5 5)) nil 0.0) => T"
  "T 或 nil"
  "(at-wrap:polys-collide-p '((0 0) (10 0)) nil '((5 -5) (5 5)) nil 0.0)"
  (setq t1 (if (numberp tol) tol 0.0)
        segs1 (at-wrap:poly-segs pts1 closed1)
        segs2 (at-wrap:poly-segs pts2 closed2)
        b1 (at-wrap:pts-box pts1)
        b2 (at-wrap:pts-box pts2))
  (if (or (null segs1) (null segs2)
          (not (at-wrap:boxes-hit-p b1 b2 t1)))
      nil
    (at-wrap:segs-collide-p segs1 segs2 t1)))

(defun at-wrap:pts-near-poly-p (pts poly closed tol / segs hit p s t1)
  "判断点表 pts 中是否有任一点到折线 poly（闭合标志 closed）的距离 <= tol。"
  "T 或 nil"
  "(at-wrap:pts-near-poly-p '((5 1)) '((0 0) (10 0)) nil 2.0) => T"
  (setq t1 (if (numberp tol) tol 0.0)
        segs (at-wrap:poly-segs poly closed)
        hit nil)
  (if (and segs (listp pts))
      (foreach p pts
        (foreach s segs
          (if (and (not hit)
                   (<= (at-wrap:pt-seg-dist p (car s) (cadr s)) t1))
              (setq hit T)))))
  (if hit T nil))

(defun at-wrap:opt (opts key default / pair)
  "从字符串键 alist 中读取选项（键名大小写不敏感）。
  opts: alist，如 '((\"layer\" . \"WRAP\") (\"interval\" . 50.0))；
  key: 字符串键名；default: 不存在或值为 nil 时的默认值。
  返回: 选项值或 default。
  示例: (at-wrap:opt '((\"side\" . \"left\")) \"side\" \"both\") => \"left\""
  "任意值"
  "(at-wrap:opt '((\"side\" . \"left\")) \"side\" \"both\")"
  (if (and (listp opts) (stringp key))
      (progn
        (setq pair nil)
        (foreach it opts
          (if (and (null pair) (consp it) (stringp (car it))
                   (= (strcase (car it)) (strcase key)))
              (setq pair it)))
        (if pair
            (if (null (cdr pair)) default (cdr pair))
          default))
    default))

(princ)

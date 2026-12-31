;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-elec/elec-route.lsp — 智能配电管线/回路走向 + 桥架绘制 + 碰撞避让
;; 与 @elec:ai-system-diagram 共用 AT_MEP XDATA（NODE/EDGE），拓扑可回读。
;; 无交互 AI 入口：
;;   @elec:ai-circuit-route / ai-route-circuits / ai-tray / ai-circuit-clash
;;   @elec:ai-route-selftest
;; 支持与 P0-3 点位结果联动：opts 的 points 可直接传点位 alist 表。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null layer:make) (require 'layer:*))
(if (null @elec:sys-put-xdata) (require 'elec-system))

(defun @elec:er-opt (opts key default / hit)
  "读取字符串键选项，缺失返回 default。"
  "任意值"
  "(@elec:er-opt nil \"layer\" \"ELEC-CIRCUIT\")"
  (setq hit (if (listp opts) (assoc key opts) nil))
  (if hit (cdr hit) default))

(defun @elec:er-pt (p)
  "规范化点为 3D 实数表，非法返回 nil。"
  "3D 点或 nil"
  "(@elec:er-pt '(0 0))"
  (if (and (listp p) (numberp (car p)) (numberp (cadr p)))
      (list (float (car p)) (float (cadr p))
            (if (numberp (nth 2 p)) (float (nth 2 p)) 0.0))
    nil))

(defun @elec:er-make-poly (pts lay / data)
  "创建轻量多段线，返回 ename 或 nil。"
  "ename 或 nil"
  "(@elec:er-make-poly '((0 0) (10 0)) \"ELEC-CIRCUIT\")"
  (if (< (length pts) 2)
      nil
      (progn
        (@elec:sys-ensure-layer lay 4)
        (setq data (list (cons 0 "LWPOLYLINE")
                         (cons 100 "AcDbEntity")
                         (cons 8 lay)
                         (cons 100 "AcDbPolyline")
                         (cons 90 (length pts))
                         (cons 70 0)))
        (foreach p pts
          (setq data (append data
                             (list (cons 10 (list (float (car p)) (float (cadr p))))))))
        (entmakex (vl-remove nil data)))))

(defun @elec:er-make-line (p1 p2 lay / e)
  "创建 LINE 图元，返回 ename 或 nil。"
  "ename 或 nil"
  "(@elec:er-make-line '(0 0) '(10 0) \"ELEC-TRAY\")"
  (@elec:sys-ensure-layer lay 4)
  (setq e (entmakex
           (vl-remove nil
                      (list (cons 0 "LINE") (cons 8 lay)
                            (cons 10 (list (float (car p1)) (float (cadr p1)) 0.0))
                            (cons 11 (list (float (car p2)) (float (cadr p2)) 0.0))))))
  e)

(defun @elec:er-length (pts / len a b)
  "折线长度。"
  "实数"
  "(@elec:er-length '((0 0) (10 0) (10 5)))"
  (setq len 0.0 a nil)
  (foreach b pts
    (if a (setq len (+ len (distance a b))))
    (setq a b))
  len)

(defun @elec:er-seg-intersect (p1 p2 p3 p4 / x1 y1 x2 y2 x3 y3 x4 y4
                               den rx ry tt u)
  "两线段交点，平行/共线返回 nil。"
  "2D 点或 nil"
  "(@elec:er-seg-intersect '(0 0) '(10 10) '(0 10) '(10 0))"
  (setq x1 (float (car p1)) y1 (float (cadr p1))
        x2 (float (car p2)) y2 (float (cadr p2))
        x3 (float (car p3)) y3 (float (cadr p3))
        x4 (float (car p4)) y4 (float (cadr p4))
        den (- (* (- x2 x1) (- y4 y3)) (* (- y2 y1) (- x4 x3))))
  (if (< (abs den) 1e-9)
      nil
      (progn
        (setq rx (- x3 x1) ry (- y3 y1)
              tt (/ (- (* rx (- y4 y3)) (* ry (- x4 x3))) den)
              u (/ (- (* rx (- y2 y1)) (* ry (- x2 x1))) den))
        (if (and (>= tt -1e-9) (<= tt (+ 1.0 1e-9))
                 (>= u -1e-9) (<= u (+ 1.0 1e-9)))
            (list (+ x1 (* tt (- x2 x1))) (+ y1 (* tt (- y2 y1))) 0.0)
          nil))))

(defun @elec:er-seg-rect-p (p1 p2 minp maxp / e1 e2 e3 e4 hit)
  "线段是否与轴对齐矩形相交。"
  "T 或 nil"
  "(@elec:er-seg-rect-p '(0 5) '(10 5) '(2 0) '(5 10))"
  (setq e1 (list (car minp) (cadr minp) 0.0)
        e2 (list (car maxp) (cadr minp) 0.0)
        e3 (list (car maxp) (cadr maxp) 0.0)
        e4 (list (car minp) (cadr maxp) 0.0))
  (if (or (and (>= (car p1) (car minp) (- 1e-9)) (<= (car p1) (car maxp) (+ 1e-9))
               (>= (cadr p1) (cadr minp) (- 1e-9)) (<= (cadr p1) (cadr maxp) (+ 1e-9)))
          (and (>= (car p2) (car minp) (- 1e-9)) (<= (car p2) (car maxp) (+ 1e-9))
               (>= (cadr p2) (cadr minp) (- 1e-9)) (<= (cadr p2) (cadr maxp) (+ 1e-9))))
      (quote T)
    (progn
      (setq hit (or (@elec:er-seg-intersect p1 p2 e1 e2)
                    (@elec:er-seg-intersect p1 p2 e2 e3)
                    (@elec:er-seg-intersect p1 p2 e3 e4)
                    (@elec:er-seg-intersect p1 p2 e4 e1)))
      (if hit (quote T) nil))))

(defun @elec:er-seg-circle-pt (p1 p2 cen rad / dx dy fx fy a b c disc t1 t2 res)
  "线段与圆碰撞点，无碰撞返回 nil。"
  "2D 点或 nil"
  "(@elec:er-seg-circle-pt '(0 0) '(10 0) '(5 0) 1.0)"
  (setq dx (- (car p2) (car p1)) dy (- (cadr p2) (cadr p1))
        fx (- (car p1) (car cen)) fy (- (cadr p1) (cadr cen))
        a (+ (* dx dx) (* dy dy))
        b (* 2.0 (+ (* fx dx) (* fy dy)))
        c (- (+ (* fx fx) (* fy fy)) (* rad rad)))
  (if (< a 1e-12)
      (if (<= (distance (list (car p1) (cadr p1)) cen) rad)
          (list (car p1) (cadr p1) 0.0) nil)
    (progn
      (setq disc (- (* b b) (* 4.0 a c)))
      (if (>= disc 0.0)
          (progn
            (setq disc (sqrt disc)
                  t1 (/ (- (- b) disc) (* 2.0 a))
                  t2 (/ (+ (- b) disc) (* 2.0 a)))
            (if (and (>= t1 0.0) (<= t1 1.0))
                (setq res (list (+ (car p1) (* t1 dx)) (+ (cadr p1) (* t1 dy)) 0.0))
              (if (and (>= t2 0.0) (<= t2 1.0))
                  (setq res (list (+ (car p1) (* t2 dx)) (+ (cadr p1) (* t2 dy)) 0.0)))))
        (setq res nil))
      (if (and (null res)
               (or (<= (distance (list (car p1) (cadr p1)) cen) rad)
                   (<= (distance (list (car p2) (cadr p2)) cen) rad)))
          (setq res (list (car p1) (cadr p1) 0.0)))
      res)))

(defun @elec:er-obstacle-hit (p1 p2 obs / typ minp maxp cen rad)
  "线段与障碍物（rect/circle）碰撞点。"
  "2D 点或 nil"
  "(@elec:er-obstacle-hit '(0 0) '(10 0) '((\"type\" . \"circle\") (\"center\" . (5 0)) (\"radius\" . 2)))"
  (setq typ (cdr (assoc "type" obs)))
  (cond
    ((= typ "rect")
     (setq minp (cdr (assoc "min" obs)) maxp (cdr (assoc "max" obs)))
     (if (and (listp minp) (listp maxp) (@elec:er-seg-rect-p p1 p2 minp maxp))
         (list (car p1) (cadr p1) 0.0)
       nil))
    ((= typ "circle")
     (setq cen (cdr (assoc "center" obs)) rad (cdr (assoc "radius" obs)))
     (if (and (listp cen) (numberp rad) (> rad 0.0))
         (@elec:er-seg-circle-pt p1 p2 cen rad)
       nil))
    (T nil)))

(defun @elec:er-hits (pts obstacles / n a b obs)
  "统计路线与障碍物的碰撞数。"
  "整数"
  "(@elec:er-hits '((0 0) (10 0)) nil)"
  (setq n 0)
  (if (listp obstacles)
      (foreach obs obstacles
        (foreach a pts
          (foreach b (cdr (member a pts))
            (if (@elec:er-obstacle-hit a b obs) (setq n (1+ n)))))))
  n)

(defun @elec:er-poly-xdata (en / r)
  "读取图元 AT_MEP XDATA。"
  "字符串表或 nil"
  "(@elec:er-poly-xdata e)"
  (setq r (vl-catch-all-apply '@elec:sys-get-xdata (list en)))
  (if (or (null r) (vl-catch-all-error-p r)) nil r))

(defun @elec:ai-circuit-route (from to circuit opts / p1 p2 lay sys typ
                              obstacles c1 c2 h1 h2 pts chosen lg en id
                              from-id to-id size hi r)
  "AI 入口：绘制单条回路走向（正交折线，遇障碍自动换向避让）并写 EDGE。
from/to 起止点；circuit 回路号；opts 可传 obstacles/layer/system/id/
from-id/to-id/size。返回 alist：entity/id/points/length/degraded。"
  "alist 或 nil"
  "(@elec:ai-circuit-route '(0 0) '(3000 2000) \"WL-01\" nil)"
  (setq p1 (@elec:er-pt from) p2 (@elec:er-pt to))
  (if (or (null p1) (null p2))
      (progn (princ "\n[elec] 回路走向起止点非法。") nil)
      (progn
        (setq lay (@elec:er-opt opts "layer" "ELEC-CIRCUIT")
              sys (@elec:er-opt opts "system" "ELEC")
              typ (@elec:er-opt opts "type" "WIRE")
              obstacles (@elec:er-opt opts "obstacles" nil)
              from-id (@elec:er-opt opts "from-id" "PANEL")
              to-id (@elec:er-opt opts "to-id"
                                  (if (stringp circuit) circuit "DEVICE"))
              size (@elec:er-opt opts "size" ""))
        (cond
          ((or (< (abs (- (car p1) (car p2))) 1e-6)
               (< (abs (- (cadr p1) (cadr p2))) 1e-6))
           (setq pts (list p1 p2) hi (@elec:er-hits pts obstacles)))
          (T
           (setq c1 (list (car p2) (cadr p1) 0.0)
                 c2 (list (car p1) (cadr p2) 0.0)
                 h1 (@elec:er-hits (list p1 c1 p2) obstacles)
                 h2 (@elec:er-hits (list p1 c2 p2) obstacles))
           (if (and (<= h1 h2) (= h1 0))
               (setq pts (list p1 c1 p2) hi 0)
             (if (= h2 0)
                 (setq pts (list p1 c2 p2) hi 0)
               (if (<= h1 h2)
                   (setq pts (list p1 c1 p2) hi h1)
                 (setq pts (list p1 c2 p2) hi h2))))))
        (setq chosen pts
              lg (@elec:er-length chosen)
              en (@elec:er-make-poly chosen lay))
        (if (null en)
            (progn (princ "\n[elec] 回路走向图元创建失败。") nil)
            (progn
              (setq id (if (and (@elec:er-opt opts "id" nil)
                                (stringp (@elec:er-opt opts "id" nil)))
                           (@elec:er-opt opts "id" nil)
                         (strcat "E-" (cdr (assoc 5 (entget en))))))
              (setq r (@elec:sys-put-xdata
                       en (list "EDGE" id typ sys from-id to-id size lg)))
              (list (cons "entity" en)
                    (cons "id" id)
                    (cons "points" chosen)
                    (cons "length" lg)
                    (cons "from" from-id)
                    (cons "to" to-id)
                    (cons "degraded"
                          (if (> hi 0)
                              (list (list (cons "code" "OBSTACLE_NOT_AVOIDED")
                                          (cons "target" (if (stringp circuit) circuit ""))
                                          (cons "message" "两条正交路径均与障碍物相交，请调整点位或手工避让")))
                            nil))))))))

(defun @elec:er-node (id typ name model system pt lay / p3 en rad)
  "创建带 NODE XDATA 的小圆节点，返回 ename 或 nil。"
  "ename 或 nil"
  "(@elec:er-node \"PANEL\" \"PANEL\" \"配电箱\" \"AL\" \"ELEC\" '(0 0) \"ELEC-ROUTE\")"
  (setq p3 (@elec:er-pt pt))
  (if (or (null p3) (null id) (= id ""))
      nil
      (progn
        (@elec:sys-ensure-layer lay 4)
        (setq rad 100.0
              en (@elec:sys-make-circle p3 rad lay))
        (if en
            (@elec:sys-put-xdata en (list "NODE" id typ name model system "1" "1"
                                          (car p3) (cadr p3))))
        en)))

(defun @elec:er-dev-points (sel opts / pts spec ent ins tag circ nm pt id ky out)
  "收集点位规格：opts points 优先，其次从选择集 INSERT 属性读取回路号。"
  "list"
  "(@elec:er-dev-points nil nil)"
  (setq out nil
        pts (@elec:er-opt opts "points" nil)
        tag (@elec:er-opt opts "circuit-tag" (@elec:attr-tag "circuit")))
  (if (listp pts)
      (foreach spec pts
        (if (listp spec)
            (progn
              (setq circ (or (cdr (assoc "circuit" spec)) (cdr (assoc "回路号" spec)) "")
                    pt (@elec:er-pt (cdr (assoc "pt" spec)))
                    id (cdr (assoc "id" spec))
                    nm (cdr (assoc "name" spec))
                    model (cdr (assoc "model" spec)))
              (if (and pt (stringp circ) (/= (vl-string-trim " \t" circ) ""))
                  (setq out (append out
                                    (list (list (cons "id" (if (and (stringp id) (/= id ""))
                                                               id
                                                             (strcat "D-" (itoa (1+ (length out))))))
                                                (cons "pt" pt)
                                                (cons "circuit" (vl-string-trim " \t" circ))
                                                (cons "name" (if (stringp nm) nm "设备"))
                                                (cons "model" (if (stringp model) model ""))))))))))
    nil)
  (if (null pts)
      (progn
        (if (null sel)
            (setq ins (ssget "_X" '((0 . "INSERT"))))
          (setq ins sel))
        (foreach ent (if (and ins (p:picksetp ins))
                         (pickset:to-list ins)
                       (if (listp ins) ins nil))
          (if (and (entget ent) (= "INSERT" (entity:getdxf ent 0)))
              (progn
                (setq circ (@elec:et-attr ent (list tag "回路号" "CIRCUIT"))
                      pt (@elec:er-pt (entity:getdxf ent 10))
                      nm (@elec:et-block-name ent)
                      ky (cdr (assoc 5 (entget ent))))
                (if (and pt circ (stringp circ) (/= (vl-string-trim " \t" circ) ""))
                    (setq out (append out
                                      (list (list (cons "id" (strcat "D-" (if ky ky (itoa (1+ (length out))))))
                                                  (cons "pt" pt)
                                                  (cons "circuit" (vl-string-trim " \t" circ))
                                                  (cons "name" nm)
                                                  (cons "model" nm)
                                                  (cons "entity" ent)))))))))))
  out)

(defun @elec:er-groups (devs / out circ hit d)
  "按回路号分组点位规格。"
  "list"
  "(@elec:er-groups nil)"
  (setq out nil)
  (foreach d devs
    (setq circ (cdr (assoc "circuit" d)) hit (assoc circ out))
    (if hit
        (setq out (subst (cons circ (append (cdr hit) (list d))) hit out))
      (setq out (append out (list (cons circ (list d)))))))
  out)

(defun @elec:ai-route-circuits (sel opts / devs groups panel-pt panel-id panel-name
                                panel-org group circ devs2 routes nodes
                                degraded en i prev cur hit rt lay obs nodes-ens)
  "AI 入口：按设备回路号自动连接配电箱→插座/开关/灯具并回读拓扑。
sel 为 nil 或选择集/图元表；opts 可传 points（P0-3 点位 alist 表，字段
id/pt/circuit/name/model）、panel（alist id/pt/name，或 ename）、
obstacles/layer/circuit-tag。无配电箱时按同回路链式连接并明确降级。
返回 alist：routes/edges/nodes/circuits/degraded。"
  "alist"
  "(@elec:ai-route-circuits nil nil)"
  (setq lay (@elec:er-opt opts "layer" "ELEC-CIRCUIT")
        obs (@elec:er-opt opts "obstacles" nil)
        devs (@elec:er-dev-points sel opts)
        groups (@elec:er-groups devs)
        panel-pt nil panel-id "PANEL" panel-name "配电箱")
  ;; 解析配电箱：opts panel 显式 alist/ename，或按配置在图中/选择集查找
  (if (and opts (assoc "panel" opts))
      (progn
        (setq panel-org (cdr (assoc "panel" opts)))
        (cond
          ((and (listp panel-org) (assoc "pt" panel-org))
           (setq panel-pt (@elec:er-pt (cdr (assoc "pt" panel-org)))
                 panel-id (if (cdr (assoc "id" panel-org))
                              (cdr (assoc "id" panel-org)) "PANEL")
                 panel-name (if (cdr (assoc "name" panel-org))
                                (cdr (assoc "name" panel-org)) "配电箱")))
          ((p:enamep panel-org)
           (setq panel-pt (@elec:er-pt (entity:getdxf panel-org 10))
                 panel-name (@elec:et-block-name panel-org)
                 panel-id (strcat "PANEL-" (cdr (assoc 5 (entget panel-org))))))))
    (if (null panel-pt)
        (progn
          ;; 从全图 INSERT 中找配电箱块
          (setq en (ssget "_X" '((0 . "INSERT"))))
          (if en
              (foreach e (pickset:to-list en)
                (if (null panel-pt)
                    (progn
                      (setq hit (@elec:et-block-name e))
                      (if (and (stringp hit)
                               (or (= hit (@:get-config '@elec:panel-blkname))
                                   (vl-string-search "配电箱" hit)))
                          (setq panel-pt (@elec:er-pt (entity:getdxf e 10))
                                panel-name hit
                                panel-id (strcat "PANEL-" (cdr (assoc 5 (entget e)))))))))))))
  ;; 若选择集里有面板但全图未找到（如临时数据），仅靠 opts/全图
  (setq routes nil nodes nil degraded nil nodes-ens nil)
  (if panel-pt
      (progn
        (setq en (@elec:er-node panel-id "PANEL" panel-name "AL" "ELEC"
                                panel-pt (@elec:er-opt opts "node-layer" "ELEC-ROUTE")))
        (if en (setq nodes (list (cons "id" panel-id) (cons "entity" en))
                    nodes-ens (list en)))))
  (foreach grp groups
    (setq circ (car grp) devs2 (cdr grp))
    (if (null devs2)
        nil
      (progn
        ;; 创建设备节点
        (foreach d devs2
          (setq en (@elec:er-node (cdr (assoc "id" d)) "DEVICE"
                                  (cdr (assoc "name" d)) (cdr (assoc "model" d))
                                  "ELEC" (cdr (assoc "pt" d))
                                  (@elec:er-opt opts "node-layer" "ELEC-ROUTE")))
          (if en (setq nodes-ens (append nodes-ens (list en)))))
        (cond
          (panel-pt
           (foreach d devs2
             (setq rt (@elec:ai-circuit-route
                       panel-pt (cdr (assoc "pt" d)) circ
                       (list (cons "layer" lay)
                             (cons "obstacles" obs)
                             (cons "system" "ELEC")
                             (cons "type" "WIRE")
                             (cons "from-id" panel-id)
                             (cons "to-id" (cdr (assoc "id" d)))
                             (cons "size" (if (and (stringp circ) circ) circ "")))))
             (if rt
                 (progn
                   (setq routes (append routes (list rt)))
                   (foreach dg (cdr (assoc "degraded" rt))
                     (setq degraded (append degraded (list dg)))))))
          ((cdr devs2)
           ;; 无配电箱：同回路链式连接并明确降级
           (setq i 0 prev nil)
           (foreach d devs2
             (setq cur (@elec:er-pt (cdr (assoc "pt" d))))
             (if prev
                 (progn
                   (setq rt (@elec:ai-circuit-route
                             prev cur circ
                             (list (cons "layer" lay)
                                   (cons "obstacles" obs)
                                   (cons "system" "ELEC")
                                   (cons "type" "WIRE")
                                   (cons "from-id" prev)
                                   (cons "to-id" (cdr (assoc "id" d))))))
                   (if rt
                       (setq routes (append routes (list rt))))))
             (setq prev (cdr (assoc "id" d))
                   i (1+ i)))
           (setq degraded (append degraded
                                  (list (list (cons "code" "NO_PANEL_CHAINED")
                                              (cons "target" (if (stringp circ) circ ""))
                                              (cons "message" "未找到配电箱，同回路设备按链式连接")))))
          (T
           (setq degraded (append degraded
                                  (list (list (cons "code" "NO_SOURCE")
                                              (cons "target" (if (stringp circ) circ ""))
                                              (cons "message" "单设备回路无配电箱，未生成连线"))))))))))))
  (list (cons "routes" routes)
        (cons "edges" (length routes))
        (cons "nodes" (length nodes-ens))
        (cons "node-entities" nodes-ens)
        (cons "circuits" (length groups))
        (cons "degraded" degraded)))

(defun @elec:er-offset-poly (pts half / n i prev next cur n1 n2 nx ny nl out
                            p np a b)
  "折线顶点法向偏移（简单平均法向）。"
  "点表"
  "(@elec:er-offset-poly '((0 0) (10 0)) 150.0)"
  (setq n (length pts) i 0 out nil)
  (while (< i n)
    (setq cur (nth i pts)
          prev (if (> i 0) (nth (1- i) pts) nil)
          next (if (< (1+ i) n) (nth (1+ i) pts) nil))
    (setq nx 0.0 ny 0.0)
    (if next
        (progn
          (setq a (- (car next) (car cur)) b (- (cadr next) (cadr cur))
                nl (sqrt (+ (* a a) (* b b))))
          (if (> nl 1e-9)
              (setq nx (+ nx (/ (- b) nl)) ny (+ ny (/ a nl))))))
    (if prev
        (progn
          (setq a (- (car cur) (car prev)) b (- (cadr cur) (cadr prev))
                nl (sqrt (+ (* a a) (* b b))))
          (if (> nl 1e-9)
              (setq nx (+ nx (/ (- b) nl)) ny (+ ny (/ a nl))))))
    (setq nl (sqrt (+ (* nx nx) (* ny ny))))
    (if (> nl 1e-9)
        (setq nx (/ nx nl) ny (/ ny nl))
      (setq nx 0.0 ny 1.0))
    (setq np (list (+ (car cur) (* nx half)) (+ (cadr cur) (* ny half)) 0.0))
    (setq out (append out (list np))
          i (1+ i)))
  out)

(defun @elec:ai-tray (pts width opts / p3s w lay hw pid rung sp line-id
                      center left right rungs total len a b dx dy seglen
                      dist step pt1 pt2 side-id en i)
  "AI 入口：绘制电缆桥架（中心线 + 双侧边线 + 横档）并写 EDGE(TRAY)。
pts 路径顶点；width 桥架宽度（默认 300）；opts 可传 layer/rung-spacing/
id/system/from-id/to-id/layer。返回 alist：entity/entities/id/width/length/degraded。"
  "alist 或 nil"
  "(@elec:ai-tray '((0 0) (5000 0)) 300.0 nil)"
  (setq p3s nil)
  (foreach p pts
    (if (@elec:er-pt p) (setq p3s (append p3s (list (@elec:er-pt p))))))
  (if (< (length p3s) 2)
      (progn (princ "\n[elec] 桥架顶点不足。") nil)
      (progn
        (setq w (if (and (numberp width) (> width 0.0)) (float width) 300.0)
              lay (@elec:er-opt opts "layer" "ELEC-TRAY")
              sp (@elec:er-opt opts "rung-spacing" 600.0)
              hw (/ w 2.0)
              len (@elec:er-length p3s))
        (if (or (not (numberp sp)) (<= sp 0.0)) (setq sp 600.0))
        (setq center (@elec:er-make-poly p3s lay)
              left (@elec:er-make-poly (@elec:er-offset-poly p3s hw) lay)
              right (@elec:er-make-poly (@elec:er-offset-poly p3s (- hw)) lay))
        (if (null center)
            (progn (princ "\n[elec] 桥架创建失败。") nil)
            (progn
              ;; 横档
              (setq rungs nil i 0)
              (while (< i (1- (length p3s)))
                (setq a (nth i p3s) b (nth (1+ i) p3s)
                      dx (- (car b) (car a)) dy (- (cadr b) (cadr a))
                      seglen (sqrt (+ (* dx dx) (* dy dy))))
                (if (> seglen 1e-9)
                    (progn
                      (setq dist 0.0)
                      (while (<= dist seglen)
                        (setq pt1 (list (+ (car a) (* (/ dx seglen) dist)) (+ (cadr a) (* (/ dy seglen) dist)) 0.0)
                              pt2 (list (- (car pt1) (* (/ dy seglen) hw)) (+ (cadr pt1) (* (/ dx seglen) hw)) 0.0)
                              pt1 (list (+ (car pt1) (* (/ dy seglen) hw)) (- (cadr pt1) (* (/ dx seglen) hw)) 0.0))
                        (setq en (@elec:er-make-line pt1 pt2 lay))
                        (if en (setq rungs (append rungs (list en))))
                        (setq dist (+ dist sp)))))
                (setq i (1+ i)))
              (setq line-id (if (and (@elec:er-opt opts "id" nil) (stringp (@elec:er-opt opts "id" nil)))
                                (@elec:er-opt opts "id" nil)
                              (strcat "T-" (cdr (assoc 5 (entget center))))))
              (@elec:sys-put-xdata
               center (list "EDGE" line-id "TRAY"
                            (@elec:er-opt opts "system" "ELEC")
                            (@elec:er-opt opts "from-id" "")
                            (@elec:er-opt opts "to-id" "")
                            (rtos w 2 0) len))
              (list (cons "entity" center)
                    (cons "entities" (append (list center) (if left (list left)) (if right (list right)) rungs))
                    (cons "sides" (append (if left (list left)) (if right (list right))))
                    (cons "rungs" rungs)
                    (cons "id" line-id)
                    (cons "width" w)
                    (cons "length" len)
                    (cons "degraded" nil)))))))

(defun @elec:er-route-specs (routes / out en vals pts lst)
  "把显式路线或图元收集为路线 alist 表。"
  "list"
  "(@elec:er-route-specs nil)"
  (cond
    ((listp routes)
     (setq out nil)
     (foreach r routes
       (if (and (listp r) (assoc "points" r))
           (setq out (append out (list r)))))
     out)
    (T
     (setq out nil
           en (ssget "_X" '((0 . "LWPOLYLINE,LINE"))))
     (if en
         (foreach e (pickset:to-list en)
           (setq vals (@elec:er-poly-xdata e))
           (if (and vals (= (car vals) "EDGE"))
               (progn
                 (setq pts (vl-catch-all-apply 'entity:get-points (list e)))
                 (if (or (null pts) (vl-catch-all-error-p pts)) (setq pts nil))
                 (if pts
                     (setq out (append out
                                       (list (list (cons "id" (nth 1 vals))
                                                   (cons "system" (nth 3 vals))
                                                   (cons "type" (nth 2 vals))
                                                   (cons "points" pts))))))))))
     out)))

(defun @elec:ai-circuit-clash (routes obstacles / specs pairs degraded
                               r1 r2 p1 p2 q1 q2 hit a b obs i j)
  "AI 入口：电气回路/桥架碰撞与避让报告（路线交叉 + 与障碍物碰撞）。
routes 为 nil（扫描 ELEC-CIRCUIT/ELEC-TRAY 带 EDGE 图元）或路线 alist；
obstacles 同 wsad（rect/circle）。返回 alist：schema/total/pairs/degraded。"
  "alist"
  "(@elec:ai-circuit-clash nil nil)"
  (setq specs (@elec:er-route-specs routes)
        pairs nil degraded nil i 0)
  (if (null specs)
      (setq degraded (list (list (cons "code" "NO_ELECTRICAL_ROUTES")
                                 (cons "message" "未找到带拓扑数据的电气回路/桥架")))))
  (while (< i (length specs))
    (setq r1 (nth i specs) j (1+ i))
    (while (< j (length specs))
      (setq r2 (nth j specs))
      (if (not (equal (cdr (assoc "system" r1)) (cdr (assoc "system" r2))))
          (foreach a (cdr (assoc "points" r1))
            (foreach b (cdr (member a (cdr (assoc "points" r1))))
              (foreach q1 (cdr (assoc "points" r2))
                (foreach q2 (cdr (member q1 (cdr (assoc "points" r2))))
                  (setq hit (@elec:er-seg-intersect a b q1 q2))
                  (if hit
                      (setq pairs (append pairs
                                          (list (list (cons "id-a" (cdr (assoc "id" r1)))
                                                      (cons "id-b" (cdr (assoc "id" r2)))
                                                      (cons "type" "route-cross")
                                                      (cons "point" hit)
                                                      (cons "suggestion"
                                                            (list (cons "dx" 0.0) (cons "dy" 300.0)
                                                                  (cons "message" "交叉，建议调整走向或翻弯避让"))))))))))))))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (if (listp obstacles)
      (foreach r specs
        (foreach obs obstacles
          (setq p1 nil)
          (foreach p2 (cdr (assoc "points" r))
            (if p1
                (progn
                  (setq hit (@elec:er-obstacle-hit p1 p2 obs))
                  (if hit
                      (setq pairs (append pairs
                                          (list (list (cons "id-a" (cdr (assoc "id" r)))
                                                      (cons "id-b" (if (cdr (assoc "id" obs))
                                                                       (cdr (assoc "id" obs)) "OBSTACLE"))
                                                      (cons "type" "obstacle")
                                                      (cons "point" hit)
                                                      (cons "suggestion"
                                                            (list (cons "dx" 200.0) (cons "dy" 200.0)
                                                                  (cons "message" "与障碍物碰撞，建议绕行")))))))))
            (setq p1 p2)))))
  (list (cons "schema" "atlisp.mep-clash.v1")
        (cons "total" (length pairs))
        (cons "pairs" pairs)
        (cons "degraded" degraded)))

(defun @elec:ai-route-selftest (/ res route tray clash topo nodes edges conns
                               bad pts ledg deg2)
  "AI 自测：回路走向避让/桥架/回路连线+拓扑/碰撞/无配电箱降级，最后清理。"
  "alist"
  "(@elec:ai-route-selftest)"
  (setq bad nil)
  ;; 1) 单条走向避让：障碍在 (1500 0)，应走 (0 2000) 折点
  (setq route (@elec:ai-circuit-route
               '(0 0) '(3000 2000) "WL-01"
               (list (cons "obstacles"
                           (list (list (cons "id" "O1") (cons "type" "circle")
                                       (cons "center" '(1500 0)) (cons "radius" 100.0)))))))
  (if (or (null route)
          (/= (length (cdr (assoc "points" route))) 3)
          (> (abs (- (cadr (nth 1 (cdr (assoc "points" route)))) 2000.0)) 1e-6))
      (setq bad (append bad (list "route-avoid"))))
  ;; 2) 桥架
  (setq tray (@elec:ai-tray '((0 5000) (5000 5000)) 300.0 nil))
  (if (or (null tray) (null (cdr (assoc "entity" tray)))
          (< (length (cdr (assoc "rungs" tray))) 2))
      (setq bad (append bad (list "tray"))))
  ;; 3) 回路连线 + 拓扑回读（点位联动：插座/开关/灯具）
  (setq res (@elec:ai-route-circuits
             nil
             (list (cons "panel" (list (cons "id" "PANEL") (cons "pt" '(0 0)) (cons "name" "配电箱")))
                   (cons "points"
                         (list (list (cons "id" "S1") (cons "pt" '(3000 0)) (cons "circuit" "WL-01") (cons "name" "插座"))
                               (list (cons "id" "S2") (cons "pt" '(3000 1000)) (cons "circuit" "WL-01") (cons "name" "插座"))
                               (list (cons "id" "K1") (cons "pt" '(3000 2000)) (cons "circuit" "WL-02") (cons "name" "开关"))
                               (list (cons "id" "L1") (cons "pt" '(6000 2000)) (cons "circuit" "WL-02") (cons "name" "灯具")))))))
  (if (or (null res) (/= (cdr (assoc "edges" res)) 4))
      (setq bad (append bad (list "routes"))))
  ;; 拓扑回读：所有生成的路线+节点
  (setq topo nil)
  (if res
      (progn
        (setq nodes (cdr (assoc "node-entities" res)))
        (foreach rt (cdr (assoc "routes" res))
          (setq nodes (append nodes (list (cdr (assoc "entity" rt))))))
        (setq topo (@elec:ai-mep-topology nodes)
              edges (length (cdr (assoc "edges" topo)))
              conns (length (cdr (assoc "connections" topo))))
        (if (or (/= edges 4) (/= conns 4))
            (setq bad (append bad (list "topology"))))))
  ;; 4) 碰撞报告
  (setq clash (@elec:ai-circuit-clash
               (list (list (cons "id" "W1") (cons "system" "ELEC")
                           (cons "points" '((0 0) (1000 0))))
                     (list (cons "id" "T1") (cons "system" "TRAY")
                           (cons "points" '((500 -500) (500 500)))))
               (list (list (cons "id" "O1") (cons "type" "rect")
                           (cons "min" '(100 -100)) (cons "max" '(200 100))))))
  (if (< (cdr (assoc "total" clash)) 2)
      (setq bad (append bad (list "clash"))))
  ;; 5) 无配电箱显式降级
  (setq ledg (@elec:ai-route-circuits
              nil
              (list (cons "points"
                          (list (list (cons "id" "A1") (cons "pt" '(0 0)) (cons "circuit" "WL-09") (cons "name" "插座"))
                                (list (cons "id" "A2") (cons "pt" '(2000 0)) (cons "circuit" "WL-09") (cons "name" "插座")))))))
  (if (null (cdr (assoc "degraded" ledg)))
      (setq bad (append bad (list "degraded"))))
  ;; 清理
  (foreach key (list route tray)
    (if key
        (if (assoc "entities" key)
            (foreach e (cdr (assoc "entities" key))
              (if (and e (entget e)) (vl-catch-all-apply 'entdel (list e))))
          (if (and (cdr (assoc "entity" key)) (entget (cdr (assoc "entity" key))))
              (vl-catch-all-apply 'entdel (list (cdr (assoc "entity" key))))))))
  (foreach key (list res ledg)
    (if key
        (progn
          (foreach e (cdr (assoc "node-entities" key))
            (if (and e (entget e)) (vl-catch-all-apply 'entdel (list e))))
          (foreach rt (cdr (assoc "routes" key))
            (setq e (cdr (assoc "entity" rt)))
            (if (and e (entget e)) (vl-catch-all-apply 'entdel (list e)))))))
  (list (cons "ok" (if (null bad) T nil))
        (cons "edges" (if res (cdr (assoc "edges" res)) 0))
        (cons "clash" (cdr (assoc "total" clash)))
        (cons "degraded" (if ledg (cdr (assoc "degraded" ledg)) nil))
        (cons "failed" bad)))

(princ)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-wsad/piping.lsp — 给排水管线深化：管线走向/立管/检查口/穿线点/引线标注
;; 与 at-wsad/mep.lsp 共用 AT_MEP XDATA 协议（NODE/EDGE），拓扑可回读。
;; 无交互 AI 入口：
;;   @wsad:ai-pipe-route / ai-pipe-riser / ai-pipe-cleanout / ai-pipe-penetration
;;   @wsad:ai-pipe-leader / ai-pipe-clash / ai-pipe-topology / ai-piping-selftest
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null layer:make) (require 'layer:*))
(if (null @wsad:mep-put-xdata) (require 'mep))

(defun @wsad:pp-opt (opts key default / hit)
  "读取字符串键选项，缺失返回 default。"
  "任意值"
  "(@wsad:pp-opt '((\"layer\" . \"MEP-PIPE\")) \"layer\" \"MEP-PIPE\")"
  (setq hit (if (listp opts) (assoc key opts) nil))
  (if hit (cdr hit) default))

(defun @wsad:pp-pt (p)
  "规范化点为 3D 实数表，非法返回 nil。"
  "3D 点或 nil"
  "(@wsad:pp-pt '(0 0))"
  (if (and (listp p) (numberp (car p)) (numberp (cadr p)))
      (list (float (car p)) (float (cadr p))
            (if (numberp (nth 2 p)) (float (nth 2 p)) 0.0))
    nil))

(defun @wsad:pp-make-poly (pts lay / data)
  "创建轻量多段线，返回 ename 或 nil。"
  "ename 或 nil"
  "(@wsad:pp-make-poly '((0 0) (10 0)) \"MEP-PIPE\")"
  (if (< (length pts) 2)
      nil
      (progn
        (@wsad:mep-ensure-layer lay 3)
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

(defun @wsad:pp-length (pts / len a b)
  "折线长度。"
  "实数"
  "(@wsad:pp-length '((0 0) (10 0) (10 5)))"
  (setq len 0.0 a nil)
  (foreach b pts
    (if a (setq len (+ len (distance a b))))
    (setq a b))
  len)

(defun @wsad:pp-seg-intersect (p1 p2 p3 p4 / x1 y1 x2 y2 x3 y3 x4 y4
                               den rx ry tt u)
  "线段 p1p2 与 p3p4 的交点（含端点），平行/共线返回 nil。"
  "2D 点或 nil"
  "(@wsad:pp-seg-intersect '(0 0) '(10 10) '(0 10) '(10 0))"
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

(defun @wsad:pp-seg-rect-p (p1 p2 minp maxp / hit e1 e2 e3 e4)
  "线段是否与轴对齐矩形相交（端点在内或与四边相交）。"
  "T 或 nil"
  "(@wsad:pp-seg-rect-p '(0 5) '(10 5) '(2 0) '(5 10))"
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
      (setq hit (or (@wsad:pp-seg-intersect p1 p2 e1 e2)
                    (@wsad:pp-seg-intersect p1 p2 e2 e3)
                    (@wsad:pp-seg-intersect p1 p2 e3 e4)
                    (@wsad:pp-seg-intersect p1 p2 e4 e1)))
      (if hit (quote T) nil))))

(defun @wsad:pp-seg-circle-pt (p1 p2 cen rad / dx dy fx fy a b c
                              disc t1 t2 t0 res)
  "线段与圆（含内部）的最近交点，无碰撞返回 nil。"
  "2D 点或 nil"
  "(@wsad:pp-seg-circle-pt '(0 0) '(10 0) '(5 0) 1.0)"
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
      (if (< disc 0.0)
          nil
          (progn
            (setq disc (sqrt disc)
                  t1 (/ (- (- b) disc) (* 2.0 a))
                  t2 (/ (+ (- b) disc) (* 2.0 a))
                  t0 (cond ((and (>= t1 0.0) (<= t1 1.0)) t1)
                           ((and (>= t2 0.0) (<= t2 1.0)) t2)
                           ((< t1 0.0) 0.0)
                           (T 1.0)))
            (if (and (or (>= t0 0.0) (<= t0 1.0)))
                (if (or (<= (distance (list (car p1) (cadr p1)) cen) rad)
                        (<= (distance (list (car p2) (cadr p2)) cen) rad)
                        (and (>= t1 0.0) (<= t1 1.0))
                        (and (>= t2 0.0) (<= t2 1.0)))
                    (setq res (list (+ (car p1) (* t0 dx))
                                    (+ (cadr p1) (* t0 dy)) 0.0)))
                (setq res nil))
            res)))))

(defun @wsad:pp-closest-seg-pt (p1 p2 cen / dx dy a t0)
  "线段上距 cen 最近的点。"
  "2D 点"
  "(@wsad:pp-closest-seg-pt '(0 0) '(10 0) '(5 5))"
  (setq dx (- (car p2) (car p1)) dy (- (cadr p2) (cadr p1))
        a (+ (* dx dx) (* dy dy)))
  (if (< a 1e-12)
      (list (car p1) (cadr p1) 0.0)
    (progn
      (setq t0 (/ (+ (* (- (car cen) (car p1)) dx)
                     (* (- (cadr cen) (cadr p1)) dy)) a))
      (if (< t0 0.0) (setq t0 0.0))
      (if (> t0 1.0) (setq t0 1.0))
      (list (+ (car p1) (* t0 dx)) (+ (cadr p1) (* t0 dy)) 0.0))))

(defun @wsad:pp-edge-xdata (en / r)
  "读取图的 AT_MEP XDATA。"
  "字符串表或 nil"
  "(@wsad:pp-edge-xdata e)"
  (setq r (vl-catch-all-apply '@wsad:mep-get-xdata (list en)))
  (if (or (null r) (vl-catch-all-error-p r)) nil r))

(defun @wsad:ai-pipe-route (pts size system from to opts / p3s layer en id len
                            typ lay r)
  "AI 入口：绘制给排水管线（多段线）并写 AT_MEP EDGE 连接关系。
pts 顶点表；size 管径如 \"DN50\"；system 系统如 \"JW\"/\"PW\"/\"FL\"；
from/to 起止节点编号；opts 可传 ((\"layer\" . \"MEP-PIPE\") (\"id\" . \"E1\"))。
返回 alist：entity/id/length/degraded；pts 少于 2 点返回 nil。"
  "alist 或 nil"
  "(@wsad:ai-pipe-route '((0 0) (3000 0)) \"DN50\" \"JW\" \"P1\" \"P2\" nil)"
  (setq p3s nil)
  (foreach p pts
    (if (@wsad:pp-pt p) (setq p3s (append p3s (list (@wsad:pp-pt p))))))
  (if (< (length p3s) 2)
      (progn (princ "\n[wsad] 管线顶点不足，未绘制。") nil)
      (progn
        (setq lay (@wsad:pp-opt opts "layer" "MEP-PIPE")
              typ (@wsad:pp-opt opts "type" "PIPE")
              id (@wsad:pp-opt opts "id"
                               (strcat "E-" (if (stringp from) from "?")
                                       "-" (if (stringp to) to "?")))
              len (@wsad:pp-length p3s)
              en (@wsad:pp-make-poly p3s lay))
        (if (null en)
            (progn (princ "\n[wsad] 管线图元创建失败。") nil)
            (progn
              (setq r (@wsad:mep-put-xdata
                       en (list "EDGE" id typ (if (stringp system) system "JW")
                                (if (stringp from) from "") (if (stringp to) to "")
                                (if (stringp size) size "") len)))
              (list (cons "entity" en)
                    (cons "id" id)
                    (cons "length" len)
                    (cons "degraded" nil)))))))

(defun @wsad:ai-pipe-node (id typ name model system qty floor pt opts
                           / lay p3 en r ents rad)
  "AI 内部：创建带 NODE XDATA 的管线节点符号与标注。"
  "alist 或 nil"
  "(@wsad:ai-pipe-node \"R1\" \"RISER\" \"立管\" \"DN100\" \"JW\" 1 1 '(0 0) nil)"
  (setq p3 (@wsad:pp-pt pt))
  (if (or (null p3) (not (stringp id)) (= id ""))
      (progn (princ "\n[wsad] 节点参数非法。") nil)
      (progn
        (setq lay (@wsad:pp-opt opts "layer" "MEP-PIPE")
              rad (* 120.0 (@wsad:pp-scale opts))
              en (@wsad:mep-make-circle p3 rad lay))
        (if (null en)
            nil
            (progn
              (setq ents (list en)
                    r (@wsad:mep-put-xdata
                       en (list "NODE" id typ name model system qty floor
                                (car p3) (cadr p3))))
              (setq en (@wsad:mep-make-text (strcat id " " name)
                                            (list (+ (car p3) (* rad 1.4))
                                                  (+ (cadr p3) (* rad 0.4)) 0.0)
                                            (* rad 0.9) lay))
              (if en (setq ents (append ents (list en))))
              (list (cons "entity" (car ents))
                    (cons "entities" ents)
                    (cons "id" id)
                    (cons "type" typ)
                    (cons "xdata" (if r T nil))))))))

(defun @wsad:pp-scale (opts / s)
  "读取符号缩放系数，非法返回 1.0。"
  "实数"
  "(@wsad:pp-scale nil)"
  (setq s (@wsad:pp-opt opts "scale" 1.0))
  (if (and (numberp s) (> s 0.0)) (float s) 1.0))

(defun @wsad:ai-pipe-riser (id pt opts / p3 lay s r extra)
  "AI 入口：绘制给排水立管符号（双圆+立管号）并写 NODE(RISER)。
opts 可传 system/size/floor/layer/scale/name。
返回 alist：entity/entities/id/type/xdata。"
  "alist 或 nil"
  "(@wsad:ai-pipe-riser \"R1\" '(0 0) '((\"system\" . \"JW\") (\"size\" . \"DN100\")))"
  (setq p3 (@wsad:pp-pt pt)
        lay (@wsad:pp-opt opts "layer" "MEP-PIPE")
        s (@wsad:pp-scale opts)
        r (@wsad:ai-pipe-node id "RISER" (@wsad:pp-opt opts "name" "立管")
                              (@wsad:pp-opt opts "size" "DN100")
                              (@wsad:pp-opt opts "system" "JW")
                              1 (@wsad:pp-opt opts "floor" 1) p3 opts))
  (if r
      (progn
        (setq extra (@wsad:mep-make-circle p3 (* 55.0 s) lay))
        (if extra
            (setq r (subst (append (cdr (assoc "entities" r)) (list extra))
                           (assoc "entities" r) r)))
        r)
    nil))

(defun @wsad:ai-pipe-cleanout (id pt opts / r en extra)
  "AI 入口：绘制检查口符号并写 NODE(CLEANOUT)；返回节点 alist 或 nil。"
  "alist 或 nil"
  "(@wsad:ai-pipe-cleanout \"C1\" '(1000 0) nil)"
  (setq r (@wsad:ai-pipe-node id "CLEANOUT" (@wsad:pp-opt opts "name" "检查口")
                             (@wsad:pp-opt opts "size" "DN100")
                             (@wsad:pp-opt opts "system" "JW")
                             1 (@wsad:pp-opt opts "floor" 1) pt opts))
  (if r
      (progn
        (setq en (@wsad:pp-pt pt)
              extra (@wsad:mep-make-line
                     (list (- (car en) 85.0) (- (cadr en) 85.0) 0.0)
                     (list (+ (car en) 85.0) (+ (cadr en) 85.0) 0.0)
                     (@wsad:pp-opt opts "layer" "MEP-PIPE")))
        (if extra
            (setq r (subst (append (cdr (assoc "entities" r)) (list extra))
                           (assoc "entities" r) r)))
        r)
    nil))

(defun @wsad:ai-pipe-penetration (id pt opts / r p3 lay s e1 e2)
  "AI 入口：绘制穿墙套管/穿线点符号并写 NODE(PENETRATION)；返回节点 alist 或 nil。"
  "alist 或 nil"
  "(@wsad:ai-pipe-penetration \"P1\" '(2000 0) '((\"size\" . \"DN80\")))"
  (setq r (@wsad:ai-pipe-node id "PENETRATION"
                             (@wsad:pp-opt opts "name" "穿线点")
                             (@wsad:pp-opt opts "size" "DN80")
                             (@wsad:pp-opt opts "system" "JW")
                             1 (@wsad:pp-opt opts "floor" 1) pt opts))
  (if r
      (progn
        (setq p3 (@wsad:pp-pt pt)
              lay (@wsad:pp-opt opts "layer" "MEP-PIPE")
              s (@wsad:pp-scale opts))
        (setq e1 (@wsad:mep-make-line
                  (list (- (car p3) (* 90.0 s)) (- (cadr p3) (* 90.0 s)) 0.0)
                  (list (+ (car p3) (* 90.0 s)) (+ (cadr p3) (* 90.0 s)) 0.0) lay)
              e2 (@wsad:mep-make-line
                  (list (- (car p3) (* 90.0 s)) (+ (cadr p3) (* 90.0 s)) 0.0)
                  (list (+ (car p3) (* 90.0 s)) (- (cadr p3) (* 90.0 s)) 0.0) lay))
        (if e1
            (setq r (subst (append (cdr (assoc "entities" r)) (list e1))
                           (assoc "entities" r) r)))
        (if e2
            (setq r (subst (append (cdr (assoc "entities" r)) (list e2))
                           (assoc "entities" r) r)))
        r)
    nil))

(defun @wsad:pp-label-text (text / out v)
  "拼装管线标注文字：字符串直接用，alist 按 系统/管径/材质/标高 拼接。"
  "字符串"
  "(@wsad:pp-label-text '((\"系统\" . \"JW\") (\"管径\" . \"DN50\")))"
  (cond
    ((null text) "")
    ((stringp text) text)
    ((listp text)
     (setq out "")
     (foreach key '("系统" "管径" "材质" "标高")
       (setq v (cdr (assoc key text)))
       (if (and v (not (equal v "")))
           (setq out (if (= out "") (vl-princ-to-string v)
                       (strcat out " " (vl-princ-to-string v))))))
     out)
    (T (vl-princ-to-string text))))

(defun @wsad:ai-pipe-leader (pt text opts / p3 label off ox oy lay h
                             knee end pt2 k2 e1 e2 e3 res)
  "AI 入口：万能管线引线标注（点位→引线→水平引线→文字）。
pt 为被标注点；text 可为字符串或 alist（系统/管径/材质/标高）；
opts 可传 offset=(dx dy) 默认 (900 600)、layer 默认 MEP-ANNO、height 默认 250。
返回 alist：label/entities；pt 非法或文字为空返回 nil。"
  "alist 或 nil"
  "(@wsad:ai-pipe-leader '(1000 0) '((\"系统\" . \"JW\") (\"管径\" . \"DN50\")) nil)"
  (setq p3 (@wsad:pp-pt pt)
        label (@wsad:pp-label-text text)
        off (@wsad:pp-opt opts "offset" '(900 600)))
  (if (or (null p3) (= label "") (not (listp off)) (< (length off) 2))
      (progn (princ "\n[wsad] 引线标注参数非法或文字为空。") nil)
      (progn
        (setq ox (if (numberp (car off)) (float (car off)) 900.0)
              oy (if (numberp (cadr off)) (float (cadr off)) 600.0)
              lay (@wsad:pp-opt opts "layer" "MEP-ANNO")
              h (@wsad:pp-opt opts "height" 250.0))
        (if (or (not (numberp h)) (<= h 0.0)) (setq h 250.0))
        (setq knee (list (+ (car p3) ox) (+ (cadr p3) oy) 0.0)
              end (list (+ (car knee) (* (+ (strlen label) 2) h 0.7))
                        (cadr knee) 0.0))
        (@wsad:mep-ensure-layer lay 2)
        (setq e1 (@wsad:mep-make-line p3 knee lay)
              e2 (@wsad:mep-make-line knee end lay)
              e3 (@wsad:mep-make-text label
                                      (list (+ (car knee) (* h 0.3))
                                            (+ (cadr knee) (* h 0.2)) 0.0)
                                      h lay)
              res (list e1 e2))
        (if e3 (setq res (append res (list e3))))
        (list (cons "label" label)
              (cons "entities" res)
              (cons "degraded" (if (and e1 e2 e3) nil
                                   (list (list (cons "code" "LEADER_PARTIAL")
                                               (cons "target" label)))))))))

(defun @wsad:pp-route-specs (routes / out got vals pts e)
  "把显式路线表或图元选择集规范化为路线 alist 表（id/system/type/points）。"
  "list"
  "(@wsad:pp-route-specs nil)"
  (cond
    ((null routes)
     (setq out nil got (ssget "_X" '((8 . "MEP-PIPE"))))
     (if got
         (foreach e (pickset:to-list got)
           (setq vals (@wsad:pp-edge-xdata e))
           (if (and vals (= (car vals) "EDGE"))
               (progn
                 (setq pts (vl-catch-all-apply 'entity:get-points (list e)))
                 (if (or (null pts) (vl-catch-all-error-p pts)) (setq pts nil))
                 (if pts
                     (setq out (append out
                                       (list (list (cons "id" (nth 1 vals))
                                                   (cons "system" (nth 3 vals))
                                                   (cons "type" (nth 2 vals))
                                                   (cons "from" (nth 4 vals))
                                                   (cons "to" (nth 5 vals))
                                                   (cons "points" pts))))))))))
     out)
    ((listp routes)
     (setq out nil)
     (foreach r routes
       (if (and (listp r) (assoc "points" r))
           (setq out (append out (list r)))))
     out)
    (T nil)))

(defun @wsad:pp-obstacle-hit (p1 p2 obs / typ hit minp maxp cen rad)
  "检测线段与障碍物（rect/circle）是否相交，返回交点或 nil。"
  "2D 点或 nil"
  "(@wsad:pp-obstacle-hit '(0 0) '(10 0) '((\"type\" . \"circle\") (\"center\" . (5 0)) (\"radius\" . 2)))"
  (setq typ (cdr (assoc "type" obs)))
  (cond
    ((= typ "rect")
     (setq minp (cdr (assoc "min" obs)) maxp (cdr (assoc "max" obs)))
     (if (and (listp minp) (listp maxp))
         (if (@wsad:pp-seg-rect-p p1 p2 minp maxp)
             (@wsad:pp-closest-seg-pt p1 p2
                                      (list (/ (+ (car minp) (car maxp)) 2.0)
                                            (/ (+ (cadr minp) (cadr maxp)) 2.0)))
           nil)
       nil))
    ((= typ "circle")
     (setq cen (cdr (assoc "center" obs))
               rad (cdr (assoc "radius" obs)))
     (if (and (listp cen) (numberp rad) (> rad 0.0))
         (@wsad:pp-seg-circle-pt p1 p2 cen rad)
       nil))
    (T nil)))

(defun @wsad:pp-suggest (pt obs / typ cen rad minp maxp cx cy dx dy d s)
  "生成避让建议：点位与障碍物中心连线反向偏移。"
  "alist 或 nil"
  "(@wsad:pp-suggest '(5 0) '((\"type\" . \"circle\") (\"center\" . (5 0)) (\"radius\" . 2)))"
  (setq typ (cdr (assoc "type" obs)) s nil)
  (cond
    ((= typ "circle")
     (setq cen (cdr (assoc "center" obs)) rad (cdr (assoc "radius" obs)))
     (if (and (listp cen) (numberp rad))
         (progn
           (setq dx (- (car pt) (car cen)) dy (- (cadr pt) (cadr cen))
                 d (sqrt (+ (* dx dx) (* dy dy))))
           (if (< d 1e-6) (setq dx 1.0 dy 0.0 d 1.0))
           (setq s (+ rad (* rad 0.25)))
           (setq s (list (cons "dx" (* (/ dx d) s))
                         (cons "dy" (* (/ dy d) s))
                         (cons "message" (strcat "向外偏移约 " (rtos s 2 1))))))))
    ((= typ "rect")
     (setq minp (cdr (assoc "min" obs)) maxp (cdr (assoc "max" obs)))
     (if (and (listp minp) (listp maxp))
         (progn
           (setq cx (/ (+ (car minp) (car maxp)) 2.0)
                 cy (/ (+ (cadr minp) (cadr maxp)) 2.0)
                 dx (- (car pt) cx) dy (- (cadr pt) cy)
                 d (sqrt (+ (* dx dx) (* dy dy))))
           (if (< d 1e-6) (setq dx 1.0 dy 0.0 d 1.0))
           (setq s (list (cons "dx" (* (/ dx d) 200.0))
                         (cons "dy" (* (/ dy d) 200.0))
                         (cons "message" "沿障碍物外侧偏移"))))))
    (T nil))
  s)

(defun @wsad:ai-pipe-clash (routes obstacles / specs i j r1 r2
                            rp1 rp2 hit sug pairs a b
                            pts1 pts2 degraded)
  "AI 入口：管线碰撞/避让报告（管线间交叉 + 管线与障碍物碰撞）。
routes 为 nil=扫描 MEP-PIPE 图层带 EDGE XDATA 的管线，或路线 alist 表
（((\"id\" . \"E1\") (\"system\" . \"JW\") (\"points\" . ((0 0) (10 0)))) ...)）；
obstacles 为障碍物表（rect: min/max 或 circle: center/radius）。
返回 alist：schema/total/pairs/degraded，每条碰撞含 suggestion 避让建议。"
  "alist"
  "(@wsad:ai-pipe-clash nil nil)"
  (setq specs (@wsad:pp-route-specs routes)
        pairs nil degraded nil total 0
        i 0)
  (if (null specs)
      (setq degraded (list (list (cons "code" "NO_PIPE_ROUTES")
                                 (cons "message" "未找到带拓扑数据的管线")))))
  ;; 管线间交叉
  (while (< i (length specs))
    (setq r1 (nth i specs) j (1+ i))
    (while (< j (length specs))
      (setq r2 (nth j specs))
      (if (not (equal (cdr (assoc "system" r1)) (cdr (assoc "system" r2))))
          (progn
            (setq pts1 (cdr (assoc "points" r1))
                  pts2 (cdr (assoc "points" r2)))
            (foreach a pts1
              (foreach b (cdr (member a pts1))
                (foreach rp1 pts2
                  (foreach rp2 (cdr (member rp1 pts2))
                    (setq hit (@wsad:pp-seg-intersect a b rp1 rp2))
                    (if hit
                        (setq pairs (append pairs
                                            (list (list (cons "id-a" (cdr (assoc "id" r1)))
                                                        (cons "id-b" (cdr (assoc "id" r2)))
                                                        (cons "type" "pipe-cross")
                                                        (cons "point" hit)
                                                        (cons "suggestion"
                                                              (list (cons "dx" 0.0)
                                                                    (cons "dy" 300.0)
                                                                    (cons "message" "不同系统交叉，建议翻弯/调整标高避让")))))))))))))))
      (setq j (1+ j)))
    (setq i (1+ i))
  ;; 管线与障碍物
  (if (listp obstacles)
      (progn
        (foreach r specs
          (setq pts1 (cdr (assoc "points" r)))
          (foreach obs obstacles
            (foreach a pts1
              (foreach b (cdr (member a pts1))
                (setq hit (@wsad:pp-obstacle-hit a b obs))
                (if hit
                    (progn
                      (setq sug (@wsad:pp-suggest hit obs))
                      (setq pairs (append pairs
                                          (list (list (cons "id-a" (cdr (assoc "id" r)))
                                                      (cons "id-b" (if (cdr (assoc "id" obs))
                                                                       (cdr (assoc "id" obs)) "OBSTACLE"))
                                                      (cons "type" "obstacle")
                                                      (cons "point" hit)
                                                      (cons "suggestion" sug)))))))))))))
  (list (cons "schema" "atlisp.mep-clash.v1")
        (cons "total" (length pairs))
        (cons "pairs" pairs)
        (cons "degraded" degraded)))

(defun @wsad:ai-pipe-topology (sel / topo base degraded ss ents vals ed
                               dangling ids nodeids nd)
  "AI 入口：回读给排水管线/节点拓扑（atlisp.mep-topology.v1）。
复用 @wsad:ai-mep-topology，并补充未实现拓扑/缺失 XDATA 的明确降级说明。
返回 alist：schema/discipline/nodes/edges/connections/grids/system_nodes/system_edges/degraded。"
  "alist"
  "(@wsad:ai-pipe-topology nil)"
  (setq topo (vl-catch-all-apply '@wsad:ai-mep-topology (list sel)))
  (if (or (null topo) (vl-catch-all-error-p topo))
      (progn (princ "\n[wsad] 拓扑回读失败。") nil)
      (progn
        (setq degraded nil
              base (list (cons "schema" (cdr (assoc "schema" topo)))
                         (cons "discipline" (if (cdr (assoc "discipline" topo))
                                                (cdr (assoc "discipline" topo))
                                              "plumb"))
                         (cons "nodes" (cdr (assoc "nodes" topo)))
                         (cons "edges" (cdr (assoc "edges" topo)))
                         (cons "connections" (cdr (assoc "connections" topo)))
                         (cons "grids" (if (assoc "grids" topo)
                                           (cdr (assoc "grids" topo)) nil))
                         (cons "system_nodes" (if (assoc "system_nodes" topo)
                                                  (cdr (assoc "system_nodes" topo)) nil))
                         (cons "system_edges" (if (assoc "system_edges" topo)
                                                  (cdr (assoc "system_edges" topo)) nil))))
        (if (null sel)
            (progn
              (setq ss (ssget "_X" '((8 . "MEP-PIPE") (0 . "LWPOLYLINE,LINE"))))
              (setq ents (if ss (pickset:to-list ss) nil)))
          (setq ents (@wsad:mep-sel-list sel)))
        (foreach en ents
          (if (and (entget en)
                   (= "MEP-PIPE" (cdr (assoc 8 (entget en)))))
              (progn
                (setq vals (@wsad:pp-edge-xdata en))
                (if (or (null vals) (not (= (car vals) "EDGE")))
                    (setq degraded
                          (append degraded
                                  (list (list (cons "code" "PIPE_WITHOUT_TOPOLOGY")
                                              (cons "target" (cdr (assoc 5 (entget en))))
                                              (cons "message" "管线缺少 AT_MEP 拓扑数据，未纳入连接关系")))))))))
        (setq nodeids nil)
        (foreach nd (cdr (assoc "nodes" base))
          (setq nodeids (append nodeids (list (cdr (assoc "id" nd))))))
        (setq dangling nil)
        (foreach ed (cdr (assoc "edges" base))
          (foreach id (list (cdr (assoc "from" ed)) (cdr (assoc "to" ed)))
            (if (and id (not (equal id "")) (null (member id nodeids)))
                (if (null (member id dangling))
                    (setq dangling (append dangling (list id)))))))
        (foreach id dangling
          (setq degraded
                (append degraded
                        (list (list (cons "code" "DANGLING_NODE")
                                    (cons "target" id)
                                    (cons "message" "边引用了未绘制节点的编号，拓扑不完整"))))))
        (append base (list (cons "degraded" degraded))))))

(defun @wsad:ai-piping-selftest (/ r1 r2 r3 n1 n2 n3 ents lead clash topo
                                 n m conns ok bad e)
  "AI 自测：立管/检查口/穿线点/管线/引线/碰撞/拓扑回读，最后清理全部图元。"
  "alist"
  "(@wsad:ai-piping-selftest)"
  (setq bad nil)
  (setq n1 (@wsad:ai-pipe-riser "R1" '(0 0) '(("system" . "JW") ("size" . "DN100")))
        n2 (@wsad:ai-pipe-cleanout "C1" '(1000 0) '(("system" . "JW")))
        n3 (@wsad:ai-pipe-penetration "T1" '(2000 0) '(("system" . "JW")))
        r1 (@wsad:ai-pipe-route '((0 0) (1000 0) (2000 0)) "DN50" "JW" "R1" "C1" nil)
        r2 (@wsad:ai-pipe-route '((500 -500) (500 500)) "DN75" "PW" "C1" "T1" nil))
  (setq lead (@wsad:ai-pipe-leader '(1000 0)
                                   '(("系统" . "JW") ("管径" . "DN50") ("材质" . "PPR"))
                                   nil))
  (if (null r1) (setq bad (append bad (list "route1"))))
  (if (null n1) (setq bad (append bad (list "riser"))))
  (if (null n2) (setq bad (append bad (list "cleanout"))))
  (if (null n3) (setq bad (append bad (list "penetration"))))
  (if (null lead) (setq bad (append bad (list "leader"))))
  (setq ents nil)
  (foreach k (list n1 n2 n3 r1 r2)
    (if k (setq ents (append ents (list (cdr (assoc "entity" k)))))))
  (setq topo (@wsad:ai-pipe-topology ents)
        n (length (cdr (assoc "nodes" topo)))
        m (length (cdr (assoc "edges" topo)))
        conns (cdr (assoc "connections" topo)))
  (if (not (and (= n 3) (= m 2) (= (length conns) 2)))
      (setq bad (append bad (list "topology"))))
  (setq clash (@wsad:ai-pipe-clash
               (list (list (cons "id" "A") (cons "system" "JW")
                           (cons "points" '((0 0) (1000 0))))
                     (list (cons "id" "B") (cons "system" "PW")
                           (cons "points" '((500 -500) (500 500)))))
               (list (list (cons "id" "O1") (cons "type" "circle")
                           (cons "center" '(700 0)) (cons "radius" 50.0)))))
  (if (< (cdr (assoc "total" clash)) 2)
      (setq bad (append bad (list "clash"))))
  (setq r3 (@wsad:ai-pipe-route '((0 2000) (1000 2000)) "DN50" "JW" "X1" "X2" nil))
  (setq topo (@wsad:ai-pipe-topology (list (cdr (assoc "entity" r3)))))
  (if (null (cdr (assoc "degraded" topo)))
      (setq bad (append bad (list "degraded"))))
  (foreach k (list n1 n2 n3 r1 r2 r3)
    (if k
        (progn
          (if (assoc "entities" k)
              (foreach x (cdr (assoc "entities" k))
                (if (and x (entget x)) (vl-catch-all-apply 'entdel (list x))))
            (progn
              (setq e (cdr (assoc "entity" k)))
              (if (and e (entget e)) (vl-catch-all-apply 'entdel (list e))))))))
  (if lead
      (foreach x (cdr (assoc "entities" lead))
        (if (and x (entget x)) (vl-catch-all-apply 'entdel (list x)))))
  (list (cons "ok" (if (null bad) T nil))
        (cons "nodes" n) (cons "edges" m)
        (cons "clash" (cdr (assoc "total" clash)))
        (cons "failed" bad)
        (cons "degraded" (cdr (assoc "degraded" topo)))))

(princ)

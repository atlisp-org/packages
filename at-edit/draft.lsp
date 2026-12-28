;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-edit 制图辅助 - draft.lsp
;; 复现三领设计 SLdesign 的常用制图命令：
;;   平行线 pxx / 等分画线 div-lin / 曲线垂线 aypercurve1 / 两点圆弧 2parc /
;;   移动到2P中心 sl-m2p / 复制到2P中心 sl-c2p / 定距移 py / 定距复制 pyfz /
;;   连线、弧、多段线 sl-jf
;; 命令: C:PXX / C:DIVLIN / C:AYPER / C:2PARC / C:M2P / C:C2P / C:MOVEBY /
;;       C:COPYBY / C:SLJF
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(@:add-menu "迷你编辑" "--" "--")
(@:add-menu "迷你编辑" "平行线" "(at-edit:parallel-line)")
(@:add-menu "迷你编辑" "等分画线" "(at-edit:divide-line)")
(@:add-menu "迷你编辑" "曲线垂线" "(at-edit:perp-curve)")
(@:add-menu "迷你编辑" "两点圆弧" "(at-edit:arc-2pt)")
(@:add-menu "迷你编辑" "移动到2P中心" "(at-edit:move-to-mid)")
(@:add-menu "迷你编辑" "复制到2P中心" "(at-edit:copy-to-mid)")
(@:add-menu "迷你编辑" "定距移" "(at-edit:move-by)")
(@:add-menu "迷你编辑" "定距复制" "(at-edit:copy-by)")
(@:add-menu "迷你编辑" "连线成多段线" "(at-edit:join-chains)")
(@:add-menu "迷你编辑" "--" "--")
(@:add-menu "迷你编辑" "Z坐标归零" "(c:zzz0)")
(@:add-menu "迷你编辑" "细线矩形" "(at-edit:thin-rect)")

;;; ---------------------------------------------------------------
;;; 内部工具
;;; ---------------------------------------------------------------

(defun at-edit:draft-ents (ents / res)
  "内部：把选择集/单个图元/列表统一为有效 ename 列表。"
  "ename 列表或 nil"
  "(at-edit:draft-ents (ssget))"
  (cond
    ((null ents) nil)
    ((eq 'pickset (type ents)) (pickset:to-list ents))
    ((p:enamep ents)
     (if (entget ents) (list ents) nil))
    ((listp ents)
     (setq res nil)
     (foreach e ents
       (if (and (p:enamep e) (entget e)) (setq res (cons e res))))
     (reverse res))
    (t nil)))

(defun at-edit:draft-layer (ents layer)
  "内部：把图元（单个或列表）放到指定图层，layer 为空则不动。返回 ents。
  图层不存在时自动创建。"
  "图元或图元列表"
  "(at-edit:draft-layer (entlast) \"rectangle\")"
  (if (and layer (/= layer ""))
      (progn
        (if (null (tblsearch "layer" layer)) (layer:make layer 7 nil nil))
        (foreach e (if (listp ents) ents (list ents))
          (if (p:enamep e) (entity:putdxf e 8 layer)))))
  ents)

(defun at-edit:draft-box-center (ents / box)
  "内部：图元列表包围盒中心点，失败返回 nil。"
  "点表或 nil"
  "(at-edit:draft-box-center (pickset:to-list (ssget)))"
  (setq box (vl-catch-all-apply 'pickset:getbox (list ents 0.0)))
  (if (or (vl-catch-all-error-p box) (null box))
      nil
      (point:mid (car box) (cadr box))))

(defun at-edit:translate-ents (ents vec / res o r)
  "内部：按向量平移图元，返回成功个数。"
  "Int"
  "(at-edit:translate-ents (pickset:to-list (ssget)) '(10 0 0))"
  (setq res 0)
  (foreach e ents
    (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
    (if (not (vl-catch-all-error-p o))
        (progn
          (setq r (vl-catch-all-apply 'vla-move
                                      (list o (vlax-3d-point '(0.0 0.0 0.0))
                                            (vlax-3d-point vec))))
          (if (not (vl-catch-all-error-p r)) (setq res (1+ res))))))
  res)

(defun at-edit:clone-ents (ents / res o n)
  "内部：复制图元，返回新图元列表。"
  "ename 列表"
  "(at-edit:clone-ents (pickset:to-list (ssget)))"
  (setq res nil)
  (foreach e ents
    (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
    (if (not (vl-catch-all-error-p o))
        (progn
          (setq n (vl-catch-all-apply 'vla-copy (list o)))
          (if (not (vl-catch-all-error-p n))
              (setq res (cons (vlax-vla-object->ename n) res))))))
  (reverse res))

;;; ---------------------------------------------------------------
;;; 平行线 / 等分画线 / 曲线垂线 / 两点圆弧
;;; ---------------------------------------------------------------

(defun at-edit:ai-parallel-line (p1 p2 num gap side layer / u n i a b res)
  "AI 入口：以 p1->p2 为基准线，绘制 num 条平行线，返回直线图元列表。
  p1/p2: 基准线两端点；num: 条数（>=1）；
  gap: 间距（图面单位）；side: 1 = 左侧（p1->p2 逆时针方向），-1 = 右侧；
  layer: 图层名，nil/空串用当前图层。
  示例: (at-edit:ai-parallel-line '(0 0) '(100 0) 3 500 -1 nil)"
  "ename 列表或 nil"
  "(at-edit:ai-parallel-line (getpoint) (getpoint) 3 500 1 nil)"
  (cond
    ((or (null p1) (null p2) (not (numberp num)) (not (numberp gap)))
     (princ "at-edit: 平行线 - 缺少端点/条数/间距")
     nil)
    ((null (setq u (at-edit:unit p1 p2)))
     (princ "at-edit: 平行线 - 两点重合")
     nil)
    (t
     (if (null layer:make) (require 'layer:*))
     (setq n (at-edit:perp u)
           side (if (equal side -1) -1.0 1.0)
           i 1
           res nil)
     (while (<= i (fix num))
       (setq a (list (+ (car p1) (* side gap i (car n)))
                     (+ (cadr p1) (* side gap i (cadr n)))
                     (if (caddr p1) (caddr p1) 0.0))
             b (list (+ (car p2) (* side gap i (car n)))
                     (+ (cadr p2) (* side gap i (cadr n)))
                     (if (caddr p2) (caddr p2) 0.0)))
       (setq res (cons (entity:make-line a b) res))
       (setq i (1+ i)))
     (setq res (vl-remove nil (reverse res)))
     (at-edit:draft-layer res layer))))

(defun at-edit:ai-divide-line (p1 p2 num tick layer / u n line i p a b res)
  "AI 入口：画一条线并等分，返回 (基准线 刻度表)，失败返回 nil。
  p1/p2: 起终点；num: 等分段数（>=2）；
  tick: 刻度线长度（图面单位，0/nil 时不画刻度）；
  layer: 图层名，nil/空串用当前图层。
  示例: (at-edit:ai-divide-line '(0 0) '(1000 0) 4 100 nil)"
  "列表或 nil"
  "(at-edit:ai-divide-line (getpoint) (getpoint) 4 100 nil)"
  (cond
    ((or (null p1) (null p2) (not (numberp num)) (< num 2))
     (princ "at-edit: 等分画线 - 需要两个端点和 >=2 的段数")
     nil)
    ((null (setq u (at-edit:unit p1 p2)))
     (princ "at-edit: 等分画线 - 两点重合")
     nil)
    (t
     (if (null layer:make) (require 'layer:*))
     (setq n (at-edit:perp u)
           line (entity:make-line p1 p2)
           i 1
           res nil)
     (at-edit:draft-layer line layer)
     (if (and (numberp tick) (> tick 0.0))
         (while (< i (fix num))
           (setq p (list (+ (car p1) (* i (/ (- (car p2) (car p1)) num)))
                         (+ (cadr p1) (* i (/ (- (cadr p2) (cadr p1)) num)))
                         (if (caddr p1) (caddr p1) 0.0))
                 a (list (+ (car p) (* 0.5 (car n) tick))
                         (+ (cadr p) (* 0.5 (cadr n) tick))
                         (caddr p))
                 b (list (- (car p) (* 0.5 (car n) tick))
                         (- (cadr p) (* 0.5 (cadr n) tick))
                         (caddr p)))
           (setq res (cons (entity:make-line a b) res))
           (setq i (1+ i))))
     (setq res (vl-remove nil res))
     (at-edit:draft-layer res layer)
     (list line res))))

(defun at-edit:ai-perp-curve (ent pt layer / obj foot res)
  "AI 入口：从点 pt 向曲线作垂线，返回 (垂线 垂足)，失败返回 nil。
  ent: 曲线图元（LINE/ARC/CIRCLE/LWPOLYLINE/SPLINE/ELLIPSE）；
  pt: 线外一点；layer: 图层名，nil 用当前图层。
  示例: (at-edit:ai-perp-curve (car (entsel)) '(500 500 0) nil)"
  "列表或 nil"
  "(at-edit:ai-perp-curve (car (entsel)) (getpoint) nil)"
  (setq obj (if (p:enamep ent)
                (vl-catch-all-apply 'vlax-ename->vla-object (list ent))))
  (cond
    ((or (null obj) (vl-catch-all-error-p obj))
     (princ "at-edit: 曲线垂线 - 图元无效")
     nil)
    ((null pt)
     (princ "at-edit: 曲线垂线 - 缺少点")
     nil)
    (t
     (if (null layer:make) (require 'layer:*))
     (setq foot (vl-catch-all-apply 'vlax-curve-getClosestPointTo (list obj pt)))
     (cond
       ((or (vl-catch-all-error-p foot) (null foot))
        (princ "at-edit: 曲线垂线 - 无法求垂足")
        nil)
       ((< (distance foot pt) 1e-8) nil)
       (t
        (setq res (entity:make-line pt foot))
        (at-edit:draft-layer res layer)
        (list res foot))))))

(defun at-edit:ai-arc-3pt (p1 p2 p3 layer / ax ay bx by cx cy d ux uy r a1 a2 a3
                           span mid arc)
  "AI 入口：过三点的圆弧，返回 ARC 图元，三点共线返回 nil。
  p1/p2/p3: 圆弧上的三个点（起点、中间点、终点）。
  layer: 图层名，nil 用当前图层。
  示例: (at-edit:ai-arc-3pt '(0 0) '(10 5) '(20 0) nil)"
  "ARC 图元或 nil"
  "(at-edit:ai-arc-3pt (getpoint) (getpoint) (getpoint) nil)"
  (cond
    ((or (null p1) (null p2) (null p3))
     (princ "at-edit: 两点圆弧 - 需要三个点")
     nil)
    (t
     (if (null layer:make) (require 'layer:*))
     ;; 统一转实数：AutoLISP 整数为 32 位，大坐标下整数乘方会溢出
     (setq ax (* 1.0 (car p1)) ay (* 1.0 (cadr p1))
           bx (* 1.0 (car p2)) by (* 1.0 (cadr p2))
           cx (* 1.0 (car p3)) cy (* 1.0 (cadr p3))
           d (* 2.0 (+ (* ax (- by cy)) (* bx (- cy ay)) (* cx (- ay by)))))
     (cond
       ((< (abs d) 1e-12)
        (princ "at-edit: 两点圆弧 - 三点共线")
        nil)
       (t
        (setq ux (/ (+ (* (+ (* ax ax) (* ay ay)) (- by cy))
                       (* (+ (* bx bx) (* by by)) (- cy ay))
                       (* (+ (* cx cx) (* cy cy)) (- ay by)))
                    d)
              uy (/ (+ (* (+ (* ax ax) (* ay ay)) (- cx bx))
                       (* (+ (* bx bx) (* by by)) (- ax cx))
                       (* (+ (* cx cx) (* cy cy)) (- bx ax)))
                    d)
              r (distance (list ux uy) p1)
              a1 (angle (list ux uy) p1)
              a2 (angle (list ux uy) p2)
              a3 (angle (list ux uy) p3))
        (setq span (at-edit:ang-mod (- a3 a1))
              mid (at-edit:ang-mod (- a2 a1)))
        (if (> span mid)
            (setq arc (entity:make-arc (list ux uy 0.0) r p1 p3))
            (setq arc (entity:make-arc (list ux uy 0.0) r p3 p1)))
        (at-edit:draft-layer arc layer))))))

(defun at-edit:ang-mod (a)
  "内部：角度归一化到 0~2pi。"
  "Real"
  "(at-edit:ang-mod -1.0)"
  (while (< a 0.0) (setq a (+ a (* 2.0 pi))))
  (while (>= a (* 2.0 pi)) (setq a (- a (* 2.0 pi))))
  a)

;;; ---------------------------------------------------------------
;;; 移动 / 复制
;;; ---------------------------------------------------------------

(defun at-edit:ai-move-to-mid (ents p1 p2 base / cen vec)
  "AI 入口：把图元移动到 p1-p2 的中点，返回移动个数。
  ents: 图元或选择集；p1/p2: 两个定位点；
  base: 图元上的基点，nil 时取包围盒中心。
  示例: (at-edit:ai-move-to-mid (ssget) '(0 0) '(100 100) nil)"
  "Int 或 nil"
  "(at-edit:ai-move-to-mid (ssget) (getpoint) (getpoint) nil)"
  (setq ents (at-edit:draft-ents ents))
  (cond
    ((null ents) (princ "at-edit: 移动到2P中心 - 未选择图元") nil)
    ((or (null p1) (null p2)) (princ "at-edit: 移动到2P中心 - 缺少定位点") nil)
    ((null (setq base (if base base (at-edit:draft-box-center ents))))
     (princ "at-edit: 移动到2P中心 - 无法确定基点") nil)
    (t
     (setq cen (point:mid p1 p2)
           vec (list (- (car cen) (car base))
                     (- (cadr cen) (cadr base))
                     (- (if (caddr cen) (caddr cen) 0.0)
                        (if (caddr base) (caddr base) 0.0))))
     (at-edit:translate-ents ents vec))))

(defun at-edit:ai-copy-to-mid (ents p1 p2 base / cen vec new)
  "AI 入口：把图元复制到 p1-p2 的中点，返回新图元列表。
  ents: 图元或选择集；p1/p2: 两个定位点；
  base: 图元上的基点，nil 时取包围盒中心。
  示例: (at-edit:ai-copy-to-mid (ssget) '(0 0) '(100 100) nil)"
  "ename 列表或 nil"
  "(at-edit:ai-copy-to-mid (ssget) (getpoint) (getpoint) nil)"
  (setq ents (at-edit:draft-ents ents))
  (cond
    ((null ents) (princ "at-edit: 复制到2P中心 - 未选择图元") nil)
    ((or (null p1) (null p2)) (princ "at-edit: 复制到2P中心 - 缺少定位点") nil)
    ((null (setq base (if base base (at-edit:draft-box-center ents))))
     (princ "at-edit: 复制到2P中心 - 无法确定基点") nil)
    (t
     (setq cen (point:mid p1 p2)
           vec (list (- (car cen) (car base))
                     (- (cadr cen) (cadr base))
                     (- (if (caddr cen) (caddr cen) 0.0)
                        (if (caddr base) (caddr base) 0.0)))
           new (at-edit:clone-ents ents))
     (at-edit:translate-ents new vec)
     new)))

(defun at-edit:ai-move-by (ents ang dist / vec)
  "AI 入口：把图元沿 ang 方向定距移动，返回移动个数。
  ents: 图元或选择集；ang: 方向角（弧度）；dist: 距离（图面单位）。
  示例: (at-edit:ai-move-by (ssget) 0.0 1000)"
  "Int 或 nil"
  "(at-edit:ai-move-by (ssget) (/ pi 2) 1000)"
  (setq ents (at-edit:draft-ents ents))
  (if (and ents (numberp ang) (numberp dist))
      (progn
        (setq vec (list (* dist (cos ang)) (* dist (sin ang)) 0.0))
        (at-edit:translate-ents ents vec))
      (progn
        (princ "at-edit: 定距移 - 参数不完整")
        nil)))

(defun at-edit:ai-copy-by (ents ang dist / vec new)
  "AI 入口：把图元沿 ang 方向定距复制，返回新图元列表。
  ents: 图元或选择集；ang: 方向角（弧度）；dist: 距离（图面单位）。
  示例: (at-edit:ai-copy-by (ssget) 0.0 1000)"
  "ename 列表或 nil"
  "(at-edit:ai-copy-by (ssget) (/ pi 2) 1000)"
  (setq ents (at-edit:draft-ents ents))
  (if (and ents (numberp ang) (numberp dist))
      (progn
        (setq vec (list (* dist (cos ang)) (* dist (sin ang)) 0.0)
              new (at-edit:clone-ents ents))
        (at-edit:translate-ents new vec)
        new)
      (progn
        (princ "at-edit: 定距复制 - 参数不完整")
        nil)))

;;; ---------------------------------------------------------------
;;; 连线
;;; ---------------------------------------------------------------

(defun at-edit:seg-info (ent / typ c r a1 a2 p1 p2 span)
  "内部：把直线/圆弧转成 (起点 终点 凸度) 三元组，其它类型返回 nil。"
  "列表或 nil"
  "(at-edit:seg-info (car (entsel)))"
  (setq typ (entity:getdxf ent 0))
  (cond
    ((= typ "LINE")
     (list (entity:getdxf ent 10) (entity:getdxf ent 11) 0.0))
    ((= typ "ARC")
     (setq c (entity:getdxf ent 10)
           r (entity:getdxf ent 40)
           a1 (entity:getdxf ent 50)
           a2 (entity:getdxf ent 51)
           p1 (polar c a1 r)
           p2 (polar c a2 r)
           span (- a2 a1))
     (while (<= span 0.0) (setq span (+ span (* 2.0 pi))))
     (list p1 p2 (/ (sin (/ span 4.0)) (cos (/ span 4.0)))))
    (t nil)))

(defun at-edit:chain-build (segs fuzz / s pts bul cur start rest hit sg prev)
  "内部：从 segs 贪心串出一条首尾相接的链，返回 (点表 凸度表 是否闭合 剩余段)。"
  "列表 (点表 凸度表 closed 剩余)"
  "(at-edit:chain-build (list (list p1 p2 0.0)) 0.01)"
  (setq s (car segs)
        rest (cdr segs)
        pts (list (car s) (cadr s))
        bul (list (caddr s))
        start (car s)
        cur (cadr s))
  ;; 向后接
  (setq hit t)
  (while hit
    (setq hit nil)
    (foreach sg rest
      (if (and (null hit)
               (or (< (distance cur (car sg)) fuzz)
                   (< (distance cur (cadr sg)) fuzz)))
          (progn
            (if (< (distance cur (car sg)) fuzz)
                (progn
                  (setq pts (append pts (list (cadr sg)))
                        bul (append bul (list (caddr sg)))
                        cur (cadr sg)))
                (progn
                  (setq pts (append pts (list (car sg)))
                        bul (append bul (list (- (caddr sg))))
                        cur (car sg))))
            (setq rest (vl-remove sg rest)
                  hit t)))))
  ;; 向前接（起点方向）
  (setq hit t)
  (while hit
    (setq hit nil)
    (foreach sg rest
      (if (and (null hit)
               (or (< (distance start (cadr sg)) fuzz)
                   (< (distance start (car sg)) fuzz)))
          (progn
            (if (< (distance start (cadr sg)) fuzz)
                (progn
                  (setq pts (cons (car sg) pts)
                        bul (cons (caddr sg) bul)
                        start (car sg)))
                (progn
                  (setq pts (cons (cadr sg) pts)
                        bul (cons (- (caddr sg)) bul)
                        start (cadr sg))))
            (setq rest (vl-remove sg rest)
                  hit t)))))
  ;; 闭合判断
  (if (< (distance start cur) fuzz)
      (progn
        (setq pts (reverse (cdr (reverse pts))))
        (list pts bul 1 rest))
      (list pts bul 0 rest)))

(defun at-edit:ai-join (ents fuzz / segs res chains c e n)
  "AI 入口：把首尾相接的直线/圆弧连成多段线（原图元删除），返回多段线列表。
  ents: 图元或选择集；fuzz: 连接容差，nil 用 1e-6；
  说明: 支持 LINE / ARC（多段线请先炸开）；一条命令可生成多条链。
  示例: (at-edit:ai-join (ssget) 0.01)"
  "LWPOLYLINE 列表或 nil"
  "(at-edit:ai-join (ssget) 0.01)"
  (setq ents (at-edit:draft-ents ents))
  (setq segs nil)
  (foreach e ents
    (setq c (at-edit:seg-info e))
    (if c (setq segs (append segs (list c)))))
  (cond
    ((null ents) (princ "at-edit: 连线 - 未选择图元") nil)
    ((< (length segs) 1) (princ "at-edit: 连线 - 仅支持直线与圆弧") nil)
    (t
     (setq fuzz (if (and (numberp fuzz) (> fuzz 0.0)) fuzz 1e-6)
           res nil
           e (car ents))
     (while segs
       (setq chains (at-edit:chain-build segs fuzz))
       (setq segs (nth 3 chains))
       (if (> (length (car chains)) 1)
           (progn
             (setq n (entity:make-lwpolyline (car chains)
                                             (append (cadr chains) (list 0.0))
                                             0 (caddr chains) 0))
             (if n
                 (progn
                   (entity:putdxf n 62 256)
                   (if (entity:getdxf e 8)
                       (entity:putdxf n 8 (entity:getdxf e 8)))
                   (setq res (cons n res)))))))
     (if res
         (progn
           ;; 删除原有直线/圆弧
           (foreach en ents
             (if (member (entity:getdxf en 0) '("LINE" "ARC"))
                 (entdel en)))
           (reverse res))
         (progn (princ "at-edit: 连线失败，请检查线是否首尾相接") nil)))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-edit:parallel-line (/ p1 p2 num gap side)
  "交互入口：平行线。选基准线两点，输入条数/间距/方向。"
  "ename 列表或 nil"
  "(at-edit:parallel-line)"
  (if (and (setq p1 (getpoint "\n基准线起点: "))
           (setq p2 (getpoint p1 "\n基准线终点: "))
           (setq num (getint "\n平行线条数 <3>: "))
           (setq gap (getdist p1 "\n间距: ")))
      (progn
        (setq side (getstring "\n方向 [左侧(L)/右侧(R)] <左>: "))
        (at-edit:ai-parallel-line p1 p2 num gap
                                  (if (= (strcase side) "R") -1 1)
                                  (getvar "CLAYER")))))

(defun at-edit:divide-line (/ p1 p2 num tick)
  "交互入口：等分画线。"
  "列表或 nil"
  "(at-edit:divide-line)"
  (if (and (setq p1 (getpoint "\n起点: "))
           (setq p2 (getpoint p1 "\n终点: "))
           (setq num (getint "\n等分份数 <4>: "))
           (setq tick (getdist p1 "\n刻度长度 <0>: ")))
      (at-edit:ai-divide-line p1 p2 num tick (getvar "CLAYER"))))

(defun at-edit:perp-curve (/ ent pt)
  "交互入口：曲线垂线。"
  "列表或 nil"
  "(at-edit:perp-curve)"
  (if (and (setq ent (car (entsel "\n选择曲线: ")))
           (setq pt (getpoint "\n线外一点: ")))
      (at-edit:ai-perp-curve ent pt (getvar "CLAYER"))))

(defun at-edit:arc-2pt (/ p1 p2 p3)
  "交互入口：两点圆弧（起点->中间点->终点）。"
  "ARC 图元或 nil"
  "(at-edit:arc-2pt)"
  (if (and (setq p1 (getpoint "\n起点: "))
           (setq p2 (getpoint "\n中间点: "))
           (setq p3 (getpoint "\n终点: ")))
      (at-edit:ai-arc-3pt p1 p2 p3 (getvar "CLAYER"))))

(defun at-edit:move-to-mid (/ ents p1 p2)
  "交互入口：移动到 2P 中心。"
  "Int 或 nil"
  "(at-edit:move-to-mid)"
  (if (and (setq ents (ssget))
           (setq p1 (getpoint "\n定位点 1: "))
           (setq p2 (getpoint p1 "\n定位点 2: ")))
      (at-edit:ai-move-to-mid ents p1 p2 nil)))

(defun at-edit:copy-to-mid (/ ents p1 p2)
  "交互入口：复制到 2P 中心。"
  "ename 列表或 nil"
  "(at-edit:copy-to-mid)"
  (if (and (setq ents (ssget))
           (setq p1 (getpoint "\n定位点 1: "))
           (setq p2 (getpoint p1 "\n定位点 2: ")))
      (at-edit:ai-copy-to-mid ents p1 p2 nil)))

(defun at-edit:move-by (/ ents base ang dist)
  "交互入口：定距移。"
  "Int 或 nil"
  "(at-edit:move-by)"
  (if (and (setq ents (ssget))
           (setq base (getpoint "\n方向起点: "))
           (setq ang (getangle base "\n方向: "))
           (setq dist (getdist base "\n距离: ")))
      (at-edit:ai-move-by ents ang dist)))

(defun at-edit:copy-by (/ ents base ang dist)
  "交互入口：定距复制。"
  "ename 列表或 nil"
  "(at-edit:copy-by)"
  (if (and (setq ents (ssget))
           (setq base (getpoint "\n方向起点: "))
           (setq ang (getangle base "\n方向: "))
           (setq dist (getdist base "\n距离: ")))
      (at-edit:ai-copy-by ents ang dist)))

(defun at-edit:join-chains (/ ents)
  "交互入口：把选中的线/弧连成一条多段线。"
  "图元或 nil"
  "(at-edit:join-chains)"
  (if (setq ents (ssget '((0 . "LINE,ARC,LWPOLYLINE,POLYLINE"))))
      (at-edit:ai-join ents 0.01)))

(defun c:pxx () "命令入口：平行线。" (at-edit:parallel-line) (princ))
(defun c:divlin () "命令入口：等分画线。" (at-edit:divide-line) (princ))
(defun c:ayper () "命令入口：曲线垂线。" (at-edit:perp-curve) (princ))
(defun c:2parc () "命令入口：两点圆弧。" (at-edit:arc-2pt) (princ))
(defun c:m2p () "命令入口：移动到 2P 中心。" (at-edit:move-to-mid) (princ))
(defun c:c2p () "命令入口：复制到 2P 中心。" (at-edit:copy-to-mid) (princ))
(defun c:moveby () "命令入口：定距移。" (at-edit:move-by) (princ))
(defun c:copyby () "命令入口：定距复制。" (at-edit:copy-by) (princ))
(defun c:sljf () "命令入口：连线成多段线。" (at-edit:join-chains) (princ))

;;; ---------------------------------------------------------------
;;; Z 坐标归零 / 细线矩形
;;; ---------------------------------------------------------------

(defun at-edit:z0-put (e codes / d)
  "内部：把图元指定坐标组码的 Z 归零，成功返回 T。"
  "T 或 nil"
  "(at-edit:z0-put (car (entsel)) '(10 11))"
  (if (setq d (entget e))
      (progn
        (setq d (mapcar
                 (function
                  (lambda (x)
                    (if (and (member (car x) codes)
                             (listp (cdr x))
                             (>= (length (cdr x)) 2))
                        (list (car x) (car (cdr x)) (cadr (cdr x)) 0.0)
                        x)))
                 d))
        (if (entmod d)
            (progn (entupd e) T)))))

(defun at-edit:z0-next (e / typ v)
  "内部：跳过 POLYLINE 顶点/SEQEND 与 INSERT 属性，返回块内下一兄弟图元。"
  "ename 或 nil"
  "(at-edit:z0-next (car (entsel)))"
  (setq typ (entity:getdxf e 0)
        v (entnext e))
  (cond
    ((= typ "POLYLINE")
     (while (and v (= "VERTEX" (entity:getdxf v 0)))
       (setq v (entnext v)))
     (if (and v (= "SEQEND" (entity:getdxf v 0)))
         (setq v (entnext v)))
     v)
    ((member typ '("INSERT" "MINSERT"))
     (while (and v (= "ATTRIB" (entity:getdxf v 0)))
       (setq v (entnext v)))
     (if (and v (= "SEQEND" (entity:getdxf v 0)))
         (setq v (entnext v)))
     v)
    (t v)))

(defun at-edit:z0-one (e / n typ codes v nm blk sub r)
  "内部：处理单个图元（含 INSERT 属性与块定义递归），返回处理个数。"
  "Int"
  "(at-edit:z0-one (car (entsel)))"
  (setq n 0)
  (if (and e (entget e))
      (progn
        (setq typ (entity:getdxf e 0))
        (setq codes (cond
                      ((= typ "LINE") '(10 11))
                      ((member typ '("CIRCLE" "ARC" "POINT" "MTEXT"
                                     "INSERT" "MINSERT"))
                       '(10))
                      ((member typ '("TEXT" "ATTRIB" "ATTDEF"
                                     "ELLIPSE" "3DFACE" "SOLID"))
                       '(10 11 12 13))
                      ((= typ "SPLINE") '(10 11))
                      ((= typ "LWPOLYLINE") nil)
                      ((= typ "POLYLINE") '(10))
                      ((= typ "VERTEX") '(10))
                      ((= typ "HATCH") '(10))
                      (t nil)))
        (cond
          ((= typ "LWPOLYLINE")
           (if (not (equal 0.0 (entity:getdxf e 38)))
               (entity:putdxf e 38 0.0))
           (setq n (1+ n)))
          ((= typ "POLYLINE")
           (entity:putdxf e 10 '(0.0 0.0 0.0))
           (setq v (entnext e))
           (while (and v (= "VERTEX" (entity:getdxf v 0)))
             (entity:putdxf v 10 (list (car (entity:getdxf v 10))
                                       (cadr (entity:getdxf v 10)) 0.0))
             (setq n (1+ n))
             (setq v (entnext v)))
           (entupd e))
          (codes
           (if (at-edit:z0-put e codes)
               (setq n (1+ n)))))
        (if (member typ '("INSERT" "MINSERT"))
            (progn
              ;; 图面块参照的 ATTRIB 子实体
              (setq sub (entnext e))
              (while (and sub (= "ATTRIB" (entity:getdxf sub 0)))
                (setq r (vl-catch-all-apply 'at-edit:z0-one (list sub)))
                (if (and r (not (vl-catch-all-error-p r)) (numberp r))
                    (setq n (+ n r)))
                (setq sub (entnext sub)))
              ;; 块定义内图元（含嵌套块，每个块名只处理一次）
              (setq nm (entity:getdxf e 2))
              (if (and (stringp nm) (/= nm "")
                       (not (member (strcase nm) *at-edit:z0-blocks*))
                       (setq blk (tblobjname "BLOCK" nm)))
                  (progn
                    (setq *at-edit:z0-blocks*
                          (cons (strcase nm) *at-edit:z0-blocks*))
                    (setq v (entnext blk))
                    (while (and v (/= "ENDBLK" (entity:getdxf v 0)))
                      (setq r (vl-catch-all-apply 'at-edit:z0-one (list v)))
                      (if (and r (not (vl-catch-all-error-p r)) (numberp r))
                          (setq n (+ n r)))
                      (setq v (at-edit:z0-next v)))))))))
  n)

(defun at-edit:z0-ents (ents / n old e r)
  "内部：逐个图元把 Z 坐标归零（递归块定义/嵌套块/属性），返回处理个数。"
  "Int"
  "(at-edit:z0-ents (pickset:to-list (ssget)))"
  (setq n 0
        old *at-edit:z0-blocks*
        *at-edit:z0-blocks* nil)
  (foreach e ents
    (setq r (vl-catch-all-apply 'at-edit:z0-one (list e)))
    (if (and r (not (vl-catch-all-error-p r)) (numberp r))
        (setq n (+ n r))))
  (setq *at-edit:z0-blocks* old)
  n)

(defun at-edit:ai-z0 (ents)
  "AI 入口：把图元的 Z 坐标全部归零（含多段线标高/顶点、INSERT 块定义递归与
  嵌套块、ATTRIB/ATTDEF 属性文字），返回处理个数。
  ents: 图元名/图元列表/选择集；传字符串 \"ALL\" 处理全图。
  示例: (at-edit:ai-z0 (ssget)) / (at-edit:ai-z0 \"ALL\")"
  "Int 或 nil"
  "(at-edit:ai-z0 (ssget))"
  (cond
    ((null ents)
     (princ "at-edit: Z 归零 - 未选择图元（传 \"ALL\" 处理全图）")
     nil)
    ((and (eq 'str (type ents)) (= "ALL" (strcase ents)))
     (at-edit:z0-ents (pickset:to-list (ssget "_X"))))
    (t (at-edit:z0-ents (at-edit:draft-ents ents)))))

(defun at-edit:ai-z0-all (/)
  "AI 入口：全图 Z 坐标归零（递归块定义、嵌套块与属性文字），返回处理个数。
  示例: (at-edit:ai-z0-all)"
  "Int"
  "(at-edit:ai-z0-all)"
  (at-edit:z0-ents (pickset:to-list (ssget "_X"))))

(defun at-edit:ai-thin-rect (p1 p2 width layer / w ent)
  "AI 入口：用带宽度的多段线画矩形（细线矩形/0.45 矩形），返回图元。
  p1/p2: 对角点；width: 线宽（图面单位，nil 取 0.45mmx绘图比例）；
  layer: 图层名（nil 用当前层）。
  示例: (at-edit:ai-thin-rect '(0 0) '(1000 600) nil nil)"
  "LWPOLYLINE 图元或 nil"
  "(at-edit:ai-thin-rect (getpoint) (getpoint) nil nil)"
  (cond
    ((or (null p1) (null p2)) (princ "at-edit: 细线矩形 - 缺少角点") nil)
    (t
     (setq w (if (and (numberp width) (> width 0.0))
                 width
                 (* 0.45 (if (and (numberp (@::get-config '@::draw-scale))
                                  (> (@::get-config '@::draw-scale) 0))
                             (@::get-config '@::draw-scale)
                             1.0))))
     (setq ent (entity:make-lwpolyline
                (list (list (car p1) (cadr p1) 0.0)
                      (list (car p2) (cadr p1) 0.0)
                      (list (car p2) (cadr p2) 0.0)
                      (list (car p1) (cadr p2) 0.0))
                nil w 1 0))
     (if ent
         (progn
           (entity:putdxf ent 62 256)
           (if (and layer (/= layer ""))
               (progn
                 (if (null (tblsearch "layer" layer))
                     (layer:make layer 7 nil nil))
                 (entity:putdxf ent 8 layer)))))
     ent)))

(defun at-edit:thin-rect (/ p1 p2 w)
  "交互入口：细线矩形（带宽度的多段线矩形）。"
  "LWPOLYLINE 图元或 nil"
  "(at-edit:thin-rect)"
  (if (and (setq p1 (getpoint "\n矩形第一角点: "))
           (setq p2 (getpoint p1 "\n对角点: ")))
      (progn
        (setq w (getdist p2 "\n线宽 <0.45mmx比例>: "))
        (at-edit:ai-thin-rect p1 p2 w (getvar "CLAYER")))))

(defun c:zzz0 () "命令入口：选中图元 Z 归零。" (at-edit:ai-z0 (ssget)) (princ))
(defun c:kua00 (/ p1)
  "命令入口：细线矩形（0.45mmx比例）。"
  (setq p1 (getpoint "\n矩形第一角点: "))
  (if p1
      (at-edit:ai-thin-rect p1 (getpoint p1 "\n对角点: ") nil (getvar "CLAYER")))
  (princ))
(defun c:gjk (/)
  "命令入口：0.45 矩形（同细线矩形）。"
  (c:kua00)
  (princ))

(princ)

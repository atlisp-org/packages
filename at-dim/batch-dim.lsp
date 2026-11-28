;; batch-dim.lsp — 批量尺寸标注：框选直线/多段线/圆弧/圆，一次出尺寸
;; 依赖 dim-core.lsp 的公共工具（at-dim:dxf / make-seg-dim / undo-begin 等）
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))

;;; ---------------------------------------------------------------
;;; 数值与去重
;;; ---------------------------------------------------------------
(defun at-dim:round-int (v / x)
  "把数值按 1e-4 精度四舍五入后转整数（去重键用，避免 rtos 本地化差异）。"
  "整数"
  "(at-dim:round-int 12.34567)"
  (setq x (* (float v) 10000.0))
  (fix (if (minusp x) (- x 0.5) (+ x 0.5))))

(defun at-dim:batch-key (p1 p2 / a b tmp)
  "直线段去重键：端点四舍五入到 1e-4，端点顺序无关（正反方向同一键）。"
  "字符串"
  "(at-dim:batch-key '(0 0) '(100 0))"
  (setq a (list (at-dim:round-int (car p1)) (at-dim:round-int (cadr p1)))
        b (list (at-dim:round-int (car p2)) (at-dim:round-int (cadr p2))))
  (if (or (< (car b) (car a))
          (and (= (car b) (car a)) (< (cadr b) (cadr a))))
    (setq tmp a a b b tmp))
  (strcat (itoa (car a)) "," (itoa (cadr a)) "|"
          (itoa (car b)) "," (itoa (cadr b))))

;;; ---------------------------------------------------------------
;;; 图元与图层
;;; ---------------------------------------------------------------
(defun at-dim:to-ent-list (ents)
  "把选择集、单个图元或图元列表统一为图元列表，空输入返回 nil。"
  "图元名列表 或 nil"
  "(at-dim:to-ent-list (ssget))"
  (if ents
    (cond
      ((= (type ents) 'pickset) (pickset:to-list ents))
      ((listp ents) ents)
      (t (list ents)))))

(defun at-dim:layer-locked-p (en / rec)
  "判断图元所在图层是否锁定；无图层记录时按未锁定处理。"
  "t 或 nil"
  "(at-dim:layer-locked-p (car (entsel)))"
  (if (and en
           (setq rec (tblsearch "LAYER" (at-dim:dxf en 8)))
           (= 4 (logand 4 (if (assoc 70 rec) (cdr (assoc 70 rec)) 0))))
    t))

(defun at-dim:del-ent (en)
  "删除图元，成功返回 t；en 为空或非法时返回 nil。"
  "t 或 nil"
  "(at-dim:del-ent (car (entsel)))"
  (if (and en (not (vl-catch-all-error-p en)) (entget en))
    (progn (entdel en) t)))

;;; ---------------------------------------------------------------
;;; 多段线顶点与直线段提取
;;; ---------------------------------------------------------------
(defun at-dim:lw-vertices (en / rev it)
  "读取 LWPOLYLINE 顶点与凸度，返回原顺序的 ((二维点 bulge) ...)。"
  "((点 凸度) ...)"
  "(at-dim:lw-vertices (car (entsel)))"
  (setq rev '())
  (foreach it (entget en)
    (cond
      ((= (car it) 10)
        (setq rev (cons (list (at-dim:pt2d (cdr it)) 0.0) rev)))
      ((and (= (car it) 42) rev)
        (setq rev (cons (list (caar rev) (cdr it)) (cdr rev))))))
  (reverse rev))

(defun at-dim:poly-vertices (en / sub d rev)
  "读取旧式 POLYLINE 的 VERTEX 顶点与凸度，返回 ((二维点 bulge) ...)。"
  "((点 凸度) ...)"
  "(at-dim:poly-vertices (car (entsel)))"
  (setq sub (entnext en) rev '())
  (while (and sub (/= "SEQEND" (cdr (assoc 0 (entget sub)))))
    (setq d (entget sub))
    (if (= "VERTEX" (cdr (assoc 0 d)))
      (setq rev (cons (list (at-dim:pt2d (cdr (assoc 10 d)))
                            (float (at-dim:dxf0 sub 42)))
                      rev)))
    (setq sub (entnext sub)))
  (reverse rev))

(defun at-dim:seg-scan (en / d typ verts closed segs n i p1 p2 b nz nb)
  "扫描单个 LINE/POLYLINE/LWPOLYLINE，返回 (直线段 零长度数 弧段数)。"
  "(直线段 零长度数 弧段数)"
  "(at-dim:seg-scan (car (entsel)))"
  (setq d (entget en) typ (cdr (assoc 0 d)) segs '() nz 0 nb 0)
  (cond
    ((= typ "LINE")
      (setq p1 (at-dim:pt2d (cdr (assoc 10 d)))
            p2 (at-dim:pt2d (cdr (assoc 11 d))))
      (if (> (distance p1 p2) 0.0)
        (setq segs (list (list p1 p2)))
        (setq nz 1)))
    ((member typ '("LWPOLYLINE" "POLYLINE"))
      (setq verts (if (= typ "LWPOLYLINE")
                    (at-dim:lw-vertices en)
                    (at-dim:poly-vertices en))
            closed (= 1 (logand 1 (at-dim:dxf0 en 70)))
            n (length verts)
            i 0)
      (while (< i (1- n))
        (setq p1 (car (nth i verts))
              p2 (car (nth (1+ i) verts))
              b (cadr (nth i verts)))
        (cond
          ((/= b 0.0) (setq nb (1+ nb)))
          ((<= (distance p1 p2) 0.0) (setq nz (1+ nz)))
          (t (setq segs (cons (list p1 p2) segs))))
        (setq i (1+ i)))
      (if (and closed (> n 1))
        (progn
          (setq p1 (car (nth (1- n) verts))
                p2 (car (nth 0 verts))
                b (cadr (nth (1- n) verts)))
          (cond
            ((/= b 0.0) (setq nb (1+ nb)))
            ((<= (distance p1 p2) 0.0) (setq nz (1+ nz)))
            (t (setq segs (cons (list p1 p2) segs))))))
      (setq segs (reverse segs)))
    (t nil))
  (list segs nz nb))

(defun at-dim:lw-straight-segs (ent)
  "返回直线/多段线的直线段 ((p1 p2) ...)，跳过 bulge 非 0 弧段和零长度段。"
  "二维点对列表 或 nil"
  "(at-dim:lw-straight-segs (car (entsel)))"
  (if ent
    (car (at-dim:seg-scan ent))))

;;; ---------------------------------------------------------------
;;; 扫描与创建
;;; ---------------------------------------------------------------
(defun at-dim:norm-offset (offset / def)
  "规范标注偏移：nil 或非正数改用 6 倍字高，非数值返回默认值。"
  "数值"
  "(at-dim:norm-offset nil)"
  (setq def (* 6.0 (at-dim:txt-h)))
  (cond
    ((not (numberp offset)) def)
    ((<= offset 0.0)
      (princ "\n[批量标注] 偏移必须大于 0，已改用默认值。")
      def)
    (t offset)))

(defun at-dim:norm-mode (mode / m)
  "规范标注模式为 auto/linear/aligned，非法值按 auto。"
  "字符串"
  "(at-dim:norm-mode \"linear\")"
  (setq m (strcase (if (stringp mode) mode "auto")))
  (cond
    ((= m "LINEAR") "linear")
    ((= m "ALIGNED") "aligned")
    (t "auto")))

(defun at-dim:straight-scan (ents / lst i en typ scan segs seen k
    nz nb nl nu ndup)
  "扫描一组图元，返回 (去重直线段 零长度数 弧段数 锁定层数 不支持数 重复数)。"
  "列表"
  "(at-dim:straight-scan (pickset:to-list (ssget)))"
  (setq lst (at-dim:to-ent-list ents)
        i 0 segs '() seen '() nz 0 nb 0 nl 0 nu 0 ndup 0)
  (while (< i (length lst))
    (setq en (nth i lst) i (1+ i))
    (if (at-dim:layer-locked-p en)
      (setq nl (1+ nl))
      (progn
        (setq typ (at-dim:dxf en 0))
        (if (member typ '("LINE" "LWPOLYLINE" "POLYLINE"))
          (progn
            (setq scan (at-dim:seg-scan en)
                  nz (+ nz (cadr scan))
                  nb (+ nb (caddr scan)))
            (foreach sg (car scan)
              (setq k (at-dim:batch-key (car sg) (cadr sg)))
              (if (member k seen)
                (setq ndup (1+ ndup))
                (setq seen (cons k seen)
                      segs (cons sg segs)))))
          (setq nu (1+ nu))))))
  (list (reverse segs) nz nb nl nu ndup))

(defun at-dim:make-dim-for-seg (p1 p2 offset mode / dx dy)
  "按模式为单个直线段创建标注：auto 自动判向，linear 旋转，aligned 对齐。"
  "ename 或 nil"
  "(at-dim:make-dim-for-seg '(0 0 0) '(100 0 0) 10 \"auto\")"
  (cond
    ((= mode "aligned")
      (at-dim:make-aligned p1 p2 (at-dim:txt-pt p1 p2 offset)))
    ((= mode "linear")
      (setq dx (abs (- (car p2) (car p1)))
            dy (abs (- (cadr p2) (cadr p1))))
      (if (>= dx dy)
        (at-dim:make-rotated-dim
          p1 p2
          (list (/ (+ (car p1) (car p2)) 2.0) (+ (cadr p1) offset) 0.0)
          0)
        (at-dim:make-rotated-dim
          p1 p2
          (list (+ (car p1) offset) (/ (+ (cadr p1) (cadr p2)) 2.0) 0.0)
          (/ pi 2))))
    (t (at-dim:make-seg-dim p1 p2 offset))))

(defun at-dim:make-seg-dims (segs offset mode / res en)
  "为一组直线段批量创建标注，返回成功的 DIMENSION ename 列表。"
  "DIMENSION ename 列表"
  "(at-dim:make-seg-dims '(((0 0) (100 0))) 10 \"auto\")"
  (setq res '())
  (foreach sg segs
    (setq en (vl-catch-all-apply
               'at-dim:make-dim-for-seg
               (list (at-dim:pt3 (car sg)) (at-dim:pt3 (cadr sg))
                     offset mode)))
    (if (and en (not (vl-catch-all-error-p en)))
      (setq res (cons en res))))
  (reverse res))

;;; ---------------------------------------------------------------
;;; AI 入口：批量直线标注
;;; ---------------------------------------------------------------
(defun at-dim:ai-batch-dim (ents offset mode / lst scan segs nz nb nl nu ndup
    dims nfail)
  "AI 入口：批量标注直线/多段线直段；offset 缺省 6 倍字高，mode 为 auto/linear/aligned。"
  "DIMENSION ename 列表"
  "(at-dim:ai-batch-dim (pickset:to-list (ssget)) 10 \"auto\")"
  (setq lst (at-dim:to-ent-list ents))
  (if (null lst)
    (progn (princ "\n[批量标注] 未提供对象。") nil)
    (progn
      (setq offset (at-dim:norm-offset offset)
            mode (at-dim:norm-mode mode)
            scan (at-dim:straight-scan lst)
            segs (car scan)
            nz (nth 1 scan)
            nb (nth 2 scan)
            nl (nth 3 scan)
            nu (nth 4 scan)
            ndup (nth 5 scan)
            dims (at-dim:make-seg-dims segs offset mode)
            nfail (- (length segs) (length dims)))
      (princ
        (strcat "\n[批量标注] 直线段 " (itoa (length dims))
                "，跳过 " (itoa (+ nz nb nl nu nfail))
                "（弧段 " (itoa nb)
                "，零长度 " (itoa nz)
                "，锁定图层 " (itoa nl)
                "，不支持 " (itoa nu)
                "，创建失败 " (itoa nfail)
                "），去重 " (itoa ndup) "。"))
      dims)))

;;; ---------------------------------------------------------------
;;; AI 入口：圆弧半径 / 圆直径
;;; ---------------------------------------------------------------
(defun at-dim:dim-radius-ok-p (en kind expect / d obj meas k p10 p15 tol)
  "校验半径/直径标注：70 组码、10/15 点距和 Measurement 都正确才返回 t。"
  "t 或 nil"
  "(at-dim:dim-radius-ok-p (car (entsel)) \"RADIUS\" 50.0)"
  (if (and en (= (at-dim:dxf en 0) "DIMENSION"))
    (progn
      (setq d (entget en)
            k (logand 7 (at-dim:dxf0 en 70))
            p10 (cdr (assoc 10 d))
            p15 (cdr (assoc 15 d))
            tol (max 1.0e-4 (* 1.0e-6 (abs expect)))
            obj (vl-catch-all-apply 'vlax-ename->vla-object (list en)))
      (if (not (vl-catch-all-error-p obj))
        (progn
          (setq meas (vl-catch-all-apply 'vla-get-Measurement (list obj)))
          (and (not (vl-catch-all-error-p meas))
               (numberp meas)
               p10 p15
               (< (abs (- (distance p10 p15) expect)) tol)
               (= k (if (= kind "RADIUS") 4 3))
               (< (abs (- meas expect)) tol)))))))

(defun at-dim:vla-make-radial (cen pt-on pt-far txtpt kind offset / doc ms
    dim en)
  "用 VLA AddDimRadial/AddDimDiametric 重建标注，返回 ename 或 nil。"
  "ename 或 nil"
  "(at-dim:vla-make-radial '(0 0 0) '(50 0 0) '(-50 0 0) '(80 0 0) \"RADIUS\" 10)"
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        ms (vla-get-ModelSpace doc))
  (setq dim
    (vl-catch-all-apply
      (if (= kind "RADIUS") 'vla-AddDimRadial 'vla-AddDimDiametric)
      (if (= kind "RADIUS")
        (list ms (vlax-3d-point cen) (vlax-3d-point pt-on) offset)
        (list ms (vlax-3d-point pt-on) (vlax-3d-point pt-far) offset))))
  (if (or (vl-catch-all-error-p dim) (null dim))
    (progn
      (princ
        (strcat "\n[半径标注] VLA 创建失败: "
                (if (vl-catch-all-error-p dim)
                  (vl-catch-all-error-message dim)
                  "nil")))
      nil)
    (progn
      (setq en (vl-catch-all-apply 'vlax-vla-object->ename (list dim)))
      (if (or (vl-catch-all-error-p en) (null en))
        nil
        (progn
          (at-dim:set-dim-text-pt en txtpt)
          en)))))

(defun at-dim:ai-dim-radius (ent mode offset / d typ cen r a1 a2 da mid dir
    pt-on pt-far txt kind en expect)
  "AI 入口：给 ARC/CIRCLE 出半径或直径标注；ARC 默认 radius，CIRCLE 默认 diameter。"
  "DIMENSION ename 或 nil"
  "(at-dim:ai-dim-radius (car (entsel)) \"radius\" 10)"
  (if (or (null ent) (not (member (at-dim:dxf ent 0) '("ARC" "CIRCLE"))))
    (progn (princ "\n[半径标注] 仅支持 ARC/CIRCLE。") nil)
    (if (at-dim:layer-locked-p ent)
      (progn (princ "\n[半径标注] 图层已锁定，已跳过。") nil)
      (progn
        (setq d (entget ent)
              typ (cdr (assoc 0 d))
              cen (cdr (assoc 10 d))
              r (cdr (assoc 40 d)))
        (if (or (null r) (<= r 0.0))
          (progn (princ "\n[半径标注] 半径无效，已跳过。") nil)
          (progn
            (setq offset (at-dim:norm-offset offset)
                  kind (strcase (if (stringp mode) mode
                                  (if (= typ "ARC") "radius" "diameter"))))
            (if (not (member kind '("RADIUS" "DIAMETER")))
              (setq kind (if (= typ "ARC") "RADIUS" "DIAMETER")))
            (if (= typ "ARC")
              (progn
                (setq a1 (at-dim:dxf0 ent 50)
                      a2 (at-dim:dxf0 ent 51)
                      da (- a2 a1))
                (if (< da 0.0) (setq da (+ (* 2.0 pi) da)))
                (setq mid (+ a1 (/ da 2.0))))
              (setq mid (* 0.25 pi)))
            (setq dir (list (cos mid) (sin mid))
                  pt-on (list (+ (car cen) (* r (car dir)))
                              (+ (cadr cen) (* r (cadr dir))) 0.0)
                  pt-far (list (- (car cen) (* r (car dir)))
                               (- (cadr cen) (* r (cadr dir))) 0.0)
                  txt (list (+ (car cen) (* (+ r offset) (car dir)))
                            (+ (cadr cen) (* (+ r offset) (cadr dir))) 0.0)
                  expect (if (= kind "RADIUS") r (* 2.0 r)))
            (if (= kind "RADIUS")
              (setq en (vl-catch-all-apply
                         'entity:dimradius (list (at-dim:pt3 cen) pt-on)))
              (setq en (vl-catch-all-apply
                         'entity:dimdiameter (list pt-on pt-far txt))))
            (if (vl-catch-all-error-p en) (setq en nil))
            (if (or (null en)
                    (not (at-dim:dim-radius-ok-p en kind expect)))
              (progn
                (if en (at-dim:del-ent en))
                (setq en (at-dim:vla-make-radial
                           (at-dim:pt3 cen) pt-on pt-far txt kind offset)))
              (at-dim:set-dim-text-pt en txt))
            (cond
              ((null en)
                (princ "\n[半径标注] 标注创建失败。")
                nil)
              ((not (at-dim:dim-radius-ok-p en kind expect))
                (princ "\n[半径标注] 标注测量值异常，已跳过。")
                nil)
              (t en))))))))

;;; ---------------------------------------------------------------
;;; 混合批处理核心
;;; ---------------------------------------------------------------
(defun at-dim:batch-core (ents offset mode / lst straights arcs circles
    en typ scan segs nz nb nl nu ndup dims line-n arc-dims cir-dims
    fail en2)
  "批量处理混合图元，返回统计 alist：dims/line/arc/circle/skip 及跳过明细。"
  "alist"
  "(at-dim:batch-core (pickset:to-list (ssget)) 10 \"auto\")"
  (setq lst (at-dim:to-ent-list ents))
  (if (null lst)
    (progn (princ "\n[批量标注] 未提供对象。") nil)
    (progn
      (setq offset (at-dim:norm-offset offset)
            mode (at-dim:norm-mode mode)
            straights '() arcs '() circles '()
            nl 0 nu 0 fail 0)
      (foreach en lst
        (if (at-dim:layer-locked-p en)
          (setq nl (1+ nl))
          (progn
            (setq typ (at-dim:dxf en 0))
            (cond
              ((member typ '("LINE" "LWPOLYLINE" "POLYLINE"))
                (setq straights (cons en straights)))
              ((= typ "ARC") (setq arcs (cons en arcs)))
              ((= typ "CIRCLE") (setq circles (cons en circles)))
              (t (setq nu (1+ nu)))))))
      (setq scan (at-dim:straight-scan straights)
            segs (car scan)
            nz (nth 1 scan)
            nb (nth 2 scan)
            nl (+ nl (nth 3 scan))
            nu (+ nu (nth 4 scan))
            ndup (nth 5 scan)
            dims (at-dim:make-seg-dims segs offset mode)
            line-n (length dims)
            fail (+ fail (- (length segs) line-n)))
      (foreach en (reverse arcs)
        (setq en2 (at-dim:ai-dim-radius en nil offset))
        (if en2
          (setq arc-dims (cons en2 arc-dims))
          (setq fail (1+ fail))))
      (foreach en (reverse circles)
        (setq en2 (at-dim:ai-dim-radius en nil offset))
        (if en2
          (setq cir-dims (cons en2 cir-dims))
          (setq fail (1+ fail))))
      (list
        (cons 'dims (append (reverse arc-dims) (reverse cir-dims) dims))
        (cons 'line line-n)
        (cons 'arc (length arc-dims))
        (cons 'circle (length cir-dims))
        (cons 'skip (+ nz nb nl nu fail))
        (cons 'zero nz)
        (cons 'bulge nb)
        (cons 'locked nl)
        (cons 'unsupported nu)
        (cons 'fail fail)
        (cons 'dup ndup)))))

;;; ---------------------------------------------------------------
;;; 交互命令
;;; ---------------------------------------------------------------
(defun at-dim:batch-dim (/ ss ents off off-def kw mode res dims)
  "交互命令：框选直线/多段线/圆弧/圆，批量生成尺寸标注，一次 UNDO 可回退。"
  "DIMENSION ename 列表 或 nil"
  "(at-dim:batch-dim)"
  (if (null (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE")))))
    (progn (princ "\n[批量标注] 未选择对象，已取消。") nil)
    (progn
      (setq ents (pickset:to-list ss)
            off-def (* 6.0 (at-dim:txt-h)))
      (setq off (getdist (strcat "\n标注偏移距离 <" (rtos off-def 2 2) ">: ")))
      (if (null off) (setq off off-def))
      (if (<= off 0.0)
        (progn
          (princ "\n偏移必须大于 0，已改用默认值。")
          (setq off off-def)))
      (initget "Auto Linear Aligned")
      (setq kw (getkword
                 "\n标注模式 [自动(Auto)/线性(Linear)/对齐(Aligned)] <Auto>: "))
      (setq mode (cond
                   ((= kw "Linear") "linear")
                   ((= kw "Aligned") "aligned")
                   (t "auto")))
      (at-dim:undo-begin)
      (setq res (vl-catch-all-apply
                  'at-dim:batch-core (list ents off mode)))
      (at-dim:undo-end)
      (if (or (vl-catch-all-error-p res) (null res))
        (progn
          (princ
            (strcat "\n[批量标注] 未生成标注"
                    (if (vl-catch-all-error-p res)
                      (strcat ": " (vl-catch-all-error-message res))
                      "。")))
          nil)
        (progn
          (setq dims (cdr (assoc 'dims res)))
          (princ
            (strcat "\n[批量标注] 直线段 " (itoa (cdr (assoc 'line res)))
                    "，圆弧 " (itoa (cdr (assoc 'arc res)))
                    "，圆 " (itoa (cdr (assoc 'circle res)))
                    "，跳过 " (itoa (cdr (assoc 'skip res)))
                    "（弧段 " (itoa (cdr (assoc 'bulge res)))
                    "，零长度 " (itoa (cdr (assoc 'zero res)))
                    "，锁定图层 " (itoa (cdr (assoc 'locked res)))
                    "，不支持 " (itoa (cdr (assoc 'unsupported res)))
                    "，创建失败 " (itoa (cdr (assoc 'fail res)))
                    "），去重 " (itoa (cdr (assoc 'dup res))) "。"))
          dims)))))

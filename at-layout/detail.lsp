;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; detail.lsp — 模型空间局部放大（详图）
;; 复制源图元 → 以 base 为基点放大 scale 倍 → 平移到 dest
;; 可选边界（圆 / 矩形 / 闭合多段线）：优先块 + XCLIP，失败时画粗边界提示
;; 来源思路：bbs.mjtd.com thread-106891（Gu_xl c:ZoomMap），按 @lisp 规范重写
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(vl-load-com)
(if (null point:mid) (require 'point:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null p:picksetp) (require 'p:*))

;; 最近一次详图结果：键 copies / boundary / label / clipped / skipped
(setq *@layout-detail-last* nil)
;; 最近一次裁剪是否真正生效（XCLIP 成功）
(setq *@layout-detail-xclip-ok* nil)

;; ===================== 基础小工具 =====================

(defun @layout:detail-ename-p (x)
  "判断 x 是否为图元名（不把整数点误判为 ename）"
  "t / nil"
  "示例: (@layout:detail-ename-p (car (entsel)))"
  (= 'ENAME (type x)))

(defun @layout:detail-pt3 (pt / z)
  "把二维/三维点统一为三维点，非法输入返回 nil"
  "三维点 / nil"
  "示例: (@layout:detail-pt3 '(1 2))"
  (if (and (listp pt) (> (length pt) 1)
           (numberp (car pt)) (numberp (cadr pt)))
      (progn
        (setq z (if (and (> (length pt) 2) (numberp (caddr pt)))
                    (caddr pt)
                    0.0))
        (list (float (car pt)) (float (cadr pt)) (float z)))
      nil))

(defun @layout:detail-box2 (p1 p2 / a b)
  "两点归一化为二维盒 (minx miny maxx maxy)"
  "(minx miny maxx maxy)"
  "示例: (@layout:detail-box2 '(3 2) '(1 5))"
  (setq a (@layout:detail-pt3 p1)
        b (@layout:detail-pt3 p2))
  (if (and a b)
      (list (min (car a) (car b))
            (min (cadr a) (cadr b))
            (max (car a) (car b))
            (max (cadr a) (cadr b)))
      nil))

(defun @layout:detail-box-center (p1 p2 / b)
  "返回两点矩形区域中心（三维点）"
  "三维点 / nil"
  "示例: (@layout:detail-box-center '(0 0) '(10 10))"
  (setq b (@layout:detail-box2 p1 p2))
  (if b
      (list (/ (+ (car b) (caddr b)) 2.0)
            (/ (+ (cadr b) (cadddr b)) 2.0)
            0.0)
      nil))

(defun @layout:detail-xform-pt (pt base dest scale / p b d)
  "按 pt' = dest + (pt - base) * scale 变换点"
  "三维点 / nil"
  "示例: (@layout:detail-xform-pt '(1 1 0) '(0 0 0) '(10 0 0) 2.0)"
  (setq p (@layout:detail-pt3 pt)
        b (@layout:detail-pt3 base)
        d (@layout:detail-pt3 dest))
  (if (and p b d (numberp scale))
      (list (+ (car d) (* scale (- (car p) (car b))))
            (+ (cadr d) (* scale (- (cadr p) (cadr b))))
            (+ (caddr d) (* scale (- (caddr p) (caddr b)))))
      nil))

(defun @layout:detail-num-str (x / s)
  "数字转简洁字符串（去掉多余的 0 和小数点）"
  "字符串"
  "示例: (@layout:detail-num-str 2.0) => \"2\""
  (setq s (rtos x 2 4))
  (while (and (> (strlen s) 1)
              (= "0" (substr s (strlen s) 1))
              (vl-string-search "." s))
    (setq s (substr s 1 (1- (strlen s)))))
  (if (and (> (strlen s) 1) (= "." (substr s (strlen s) 1)))
      (setq s (substr s 1 (1- (strlen s)))))
  (if (= "" s) "0" s))

(defun @layout:detail-scale-str (s)
  "把放大系数转成比例文字，如 2 → \"2:1\"、0.5 → \"1:2\""
  "字符串"
  "示例: (@layout:detail-scale-str 2.0) => \"2:1\""
  (cond
   ((equal s 1.0 1e-6) "1:1")
   ((> s 1.0) (strcat (@layout:detail-num-str s) ":1"))
   (t (strcat "1:" (@layout:detail-num-str (/ 1.0 s))))))

(defun @layout:detail-text-height (/ h)
  "标注文字高度：沿用 @lisp 的出图比例（@::scale），失败时用 3.5"
  "字高"
  "示例: (@layout:detail-text-height)"
  (setq h (if (null @::scale) nil (@::scale 3.5)))
  (if (and (numberp h) (> h 0.0)) h 3.5))

(defun @layout:detail-label-text (label scale / l s)
  "生成详图标注文字，缺省为「详图 A  2:1」"
  "字符串"
  "示例: (@layout:detail-label-text nil 2.0) => \"详图 A  2:1\""
  (setq s (@layout:detail-scale-str scale)
        l (if (and (stringp label) (/= "" label)) label "A"))
  (cond
   ((vl-string-search "详图" l)
    (if (vl-string-search ":" l) l (strcat l "  " s)))
   ((vl-string-search ":" l) l)
   (t (strcat "详图 " l "  " s))))

;; ===================== 复制 / 变换 =====================

(defun @layout:detail-copy-one (e base dest scale / obj c err res)
  "复制单个图元并以 base 为基点放大、平移到 dest。
不修改源图元；失败返回 nil。"
  "新图元 ename / nil"
  "示例: (@layout:detail-copy-one (car (entsel)) '(0 0 0) '(10 0 0) 2.0)"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (or (null obj) (vl-catch-all-error-p obj))
      nil
      (progn
        (setq c (vl-catch-all-apply 'vla-copy (list obj)))
        (if (or (null c) (vl-catch-all-error-p c))
            nil
            (progn
              (setq err nil)
              (if (vl-catch-all-error-p
                   (vl-catch-all-apply 'vla-scaleentity
                                       (list c (vlax-3d-point base)
                                             (float scale))))
                  (setq err t))
              (if (and (not err)
                       (not (equal base dest 1e-9)))
                  (if (vl-catch-all-error-p
                       (vl-catch-all-apply 'vla-move
                                           (list c (vlax-3d-point base)
                                                 (vlax-3d-point dest))))
                      (setq err t)))
              (if err
                  (progn
                    (vl-catch-all-apply 'vla-delete (list c))
                    nil)
                  (progn
                    (setq res (vl-catch-all-apply
                               'vlax-vla-object->ename (list c)))
                    (if (vl-catch-all-error-p res)
                        (progn
                          (vl-catch-all-apply 'vla-delete (list c))
                          nil)
                        res))))))))

(defun @layout:detail-dxf-pts (e / dat typ pts v p cen rad ang1 ang2 i n a
                                maj rat mx my px py)
  "从 DXF 组码估算图元包围盒采样点（VLA 取盒不可用时的回退）"
  "点列表 / nil"
  "示例: (@layout:detail-dxf-pts (car (entsel)))"
  (setq dat (entget e)
        typ (cdr (assoc 0 dat))
        pts nil)
  (cond
   ((= typ "LINE")
    (setq pts (list (@layout:detail-pt3 (cdr (assoc 10 dat)))
                         (@layout:detail-pt3 (cdr (assoc 11 dat))))))
   ((= typ "LWPOLYLINE")
    (foreach p dat
      (if (= 10 (car p))
          (setq pts (cons (@layout:detail-pt3 (cdr p)) pts)))))
   ((= typ "POLYLINE")
    (setq v (entnext e))
    (while (and v (/= "SEQEND" (cdr (assoc 0 (entget v)))))
      (setq p (@layout:detail-pt3 (cdr (assoc 10 (entget v)))))
      (if p (setq pts (cons p pts)))
      (setq v (entnext v))))
   ((= typ "CIRCLE")
    (setq cen (cdr (assoc 10 dat))
          rad (cdr (assoc 40 dat)))
    (if (and cen (numberp rad))
        (setq pts (list (list (- (car cen) rad) (- (cadr cen) rad) (caddr cen))
                        (list (+ (car cen) rad) (+ (cadr cen) rad) (caddr cen))))))
   ((= typ "ARC")
    (setq cen (cdr (assoc 10 dat))
          rad (cdr (assoc 40 dat))
          ang1 (cdr (assoc 50 dat))
          ang2 (cdr (assoc 51 dat)))
    (if (and cen (numberp rad) (numberp ang1) (numberp ang2))
        (progn
          (if (> ang1 ang2) (setq ang2 (+ ang2 (* 2.0 pi))))
          (setq n 16 i 0)
          (while (<= i n)
            (setq a (+ ang1 (* (- ang2 ang1) (/ (float i) n))))
            (setq pts (cons (list (+ (car cen) (* rad (cos a)))
                                 (+ (cadr cen) (* rad (sin a)))
                                 (caddr cen))
                            pts))
            (setq i (1+ i))))))
   ((= typ "ELLIPSE")
    (setq cen (cdr (assoc 10 dat))
          maj (cdr (assoc 11 dat))
          rat (cdr (assoc 40 dat)))
    (if (and cen maj (numberp rat))
        (progn
          (setq mx (car maj) my (cadr maj)
                px (* (- my) rat) py (* mx rat)
                n 16 i 0)
          (while (< i n)
            (setq a (* 2.0 pi (/ (float i) n)))
            (setq pts (cons (list (+ (car cen) (* mx (cos a)) (* px (sin a)))
                                 (+ (cadr cen) (* my (cos a)) (* py (sin a)))
                                 (caddr cen))
                            pts))
            (setq i (1+ i))))))
   ((member typ '("TEXT" "MTEXT"))
    (setq p (@layout:detail-pt3 (cdr (assoc 10 dat))))
    (if p
        (setq pts (list p
                        (list (+ (car p)
                                 (if (numberp (cdr (assoc 41 dat)))
                                     (cdr (assoc 41 dat))
                                     10.0))
                              (+ (cadr p)
                                 (if (numberp (cdr (assoc 40 dat)))
                                     (cdr (assoc 40 dat))
                                     10.0))
                              (caddr p)))))
    ;; MTEXT 的 11 是方向向量，不是对齐点，不能当坐标用
    (if (= typ "TEXT")
        (foreach p dat
          (if (member (car p) '(11 12 13))
              (setq pts (cons (@layout:detail-pt3 (cdr p)) pts))))))
   ((member typ '("POINT" "SOLID" "3DFACE"))
    (foreach p dat
      (if (member (car p) '(10 11 12 13))
          (setq pts (cons (@layout:detail-pt3 (cdr p)) pts)))))
   (t
    (foreach p dat
      (if (member (car p) '(10 11 12 13))
          (setq pts (cons (@layout:detail-pt3 (cdr p)) pts))))))
  (vl-remove nil pts))

(defun @layout:detail-ent-bbox (e / obj ret p1 p3 pts)
  "返回单个图元的包围盒；VLA 取盒失败时用 DXF 采样点回退"
  "两点列表 / nil"
  "示例: (@layout:detail-ent-bbox (car (entsel)))"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (and obj (not (vl-catch-all-error-p obj)))
      (progn
        (setq p1 nil p3 nil)
        (setq ret (vl-catch-all-apply 'vla-getboundingbox
                                      (list obj 'p1 'p3)))
        (if (and (not (vl-catch-all-error-p ret)) p1 p3)
            (list (vlax-safearray->list p1)
                  (vlax-safearray->list p3))
            (progn
              (setq pts (@layout:detail-dxf-pts e))
              (if pts
                  (list (apply 'mapcar (cons 'min pts))
                        (apply 'mapcar (cons 'max pts)))
                  nil))))
      (progn
        (setq pts (@layout:detail-dxf-pts e))
        (if pts
            (list (apply 'mapcar (cons 'min pts))
                  (apply 'mapcar (cons 'max pts)))
            nil))))

(defun @layout:detail-bbox (ents / e bb pts)
  "返回一组图元的合并包围盒 ((minx miny minz) (maxx maxy maxz))"
  "两点列表 / nil"
  "示例: (@layout:detail-bbox (list (car (entsel))))"
  (setq pts nil)
  (foreach e ents
    (setq bb (@layout:detail-ent-bbox e))
    (if bb
        (setq pts (cons (car bb) (cons (cadr bb) pts)))))
  (if pts
      (list (apply 'mapcar (cons 'min pts))
            (apply 'mapcar (cons 'max pts)))
      nil))

;; ===================== 边界与标注绘制 =====================

(defun @layout:detail-make-poly (pts closed width layer / dxf p res)
  "用 entmakex 画闭合/开放多段线，width 为线宽，layer 为图层名"
  "多段线 ename / nil"
  "示例: (@layout:detail-make-poly '((0 0) (10 0) (10 10)) t 0.5 \"0\")"
  (if (and pts (> (length pts) 2))
      (progn
        (setq dxf (list '(0 . "LWPOLYLINE")
                        '(100 . "AcDbEntity")
                        '(100 . "AcDbPolyline")
                        (cons 90 (length pts))
                        (cons 70 (if closed 1 0))
                        (cons 43 (float (if (numberp width) width 0.0)))
                        (cons 370 50)
                        (cons 8 (if (and (stringp layer) (/= "" layer))
                                    layer
                                    "0"))))
        (foreach p pts
          (setq dxf (append dxf
                            (list (cons 10 (list (float (car p))
                                                 (float (cadr p))))))))
        (setq res (vl-catch-all-apply
                   'entmakex
                   (list (append dxf (list (cons 210 '(0 0 1)))))))
        (if (vl-catch-all-error-p res) nil res))
      nil))

(defun @layout:detail-make-circle (cen rad layer / res)
  "画圆边界（粗线提示）"
  "圆 ename / nil"
  "示例: (@layout:detail-make-circle '(0 0 0) 10 \"0\")"
  (if (and (@layout:detail-pt3 cen) (numberp rad) (> rad 0.0))
      (progn
        (setq res
              (vl-catch-all-apply
               'entmakex
               (list (list '(0 . "CIRCLE")
                           '(100 . "AcDbEntity")
                           '(100 . "AcDbCircle")
                           (cons 10 (@layout:detail-pt3 cen))
                           (cons 40 (float rad))
                           (cons 370 50)
                           (cons 8 (if (and (stringp layer) (/= "" layer))
                                       layer
                                       "0"))))))
        (if (vl-catch-all-error-p res) nil res))
      nil))

(defun @layout:detail-make-text (str pt h layer / p res)
  "在 pt 处写居中对齐的单行文字"
  "文字 ename / nil"
  "示例: (@layout:detail-make-text \"详图 A  2:1\" '(0 0 0) 3.5 \"0\")"
  (setq p (@layout:detail-pt3 pt))
  (if (and p (stringp str) (/= "" str) (numberp h) (> h 0.0))
      (progn
        (setq res
              (vl-catch-all-apply
               'entmakex
               (list (list '(0 . "TEXT")
                           '(100 . "AcDbEntity")
                           '(100 . "AcDbText")
                           (cons 10 p)
                           (cons 40 (float h))
                           (cons 1 str)
                           (cons 50 0.0)
                           (cons 41 0.8)
                           (cons 7 (getvar "TEXTSTYLE"))
                           (cons 72 1)
                           (cons 11 p)
                           (cons 73 2)
                           (cons 8 (if (and (stringp layer) (/= "" layer))
                                       layer
                                       "0"))))))
        (if (vl-catch-all-error-p res) nil res))
      nil))

(defun @layout:detail-circle-pts (cen rad n / i pts)
  "把圆离散为 n 个点（用于 XCLIP 多边形边界）"
  "点列表"
  "示例: (@layout:detail-circle-pts '(0 0 0) 10 72)"
  (setq i 0 pts nil)
  (while (< i n)
    (setq pts (cons (list (+ (car cen) (* rad (cos (* 2.0 pi (/ (float i) n)))))
                         (+ (cadr cen) (* rad (sin (* 2.0 pi (/ (float i) n)))))
                         (caddr cen))
                    pts))
    (setq i (1+ i)))
  (reverse pts))

(defun @layout:detail-geom-pts (geom / kind data cen rad n)
  "把边界几何转成闭合多段线点表（圆用 72 边形近似）"
  "点列表 / nil"
  "示例: (@layout:detail-geom-pts '(\"circle\" ((0 0 0) 10)))"
  (setq kind (car geom) data (cdr geom))
  (cond
   ((= kind "circle")
    (setq cen (@layout:detail-pt3 (car data))
          rad (cadr data))
    (if (and cen (numberp rad) (> rad 0.0))
        (@layout:detail-circle-pts cen rad 72)
        nil))
   ((= kind "poly") (car data))
   (t nil)))

(defun @layout:detail-boundary-geom (boundary base dest scale / dat typ obj
                                                             closed total n i p pts
                                                             cen rad b p1 p2)
  "把圆/闭合多段线/矩形/圆参数/点表规范化为目标位置的边界几何。
返回 (\"circle\" (圆心 半径)) 或 (\"poly\" (点表))，失败 nil。"
  "边界几何 / nil"
  "示例: (@layout:detail-boundary-geom (car (entsel)) '(0 0 0) '(10 0 0) 2.0)"
  (cond
   ((@layout:detail-ename-p boundary)
    (setq dat (entget boundary)
          typ (cdr (assoc 0 dat)))
    (cond
     ((= typ "CIRCLE")
      (setq cen (@layout:detail-xform-pt (cdr (assoc 10 dat)) base dest scale)
            rad (* scale (cdr (assoc 40 dat))))
      (if (and cen (numberp rad) (> rad 0.0))
          (cons "circle" (list cen rad))
          nil))
     ((member typ '("LWPOLYLINE" "POLYLINE"))
      (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list boundary)))
      (if (or (null obj) (vl-catch-all-error-p obj))
          nil
          (progn
            (setq closed (vl-catch-all-apply 'vlax-curve-isclosed (list obj)))
            (if (or (null closed) (vl-catch-all-error-p closed))
                (progn (princ "\n错误: 边界多段线未闭合") nil)
                (progn
                  (setq total
                        (vl-catch-all-apply
                         'vlax-curve-getdistatparam
                         (list obj
                               (vl-catch-all-apply
                                'vlax-curve-getendparam (list obj)))))
                  (if (or (null total) (vl-catch-all-error-p total)
                          (<= total 0.0))
                      nil
                      (progn
                        (setq n 72 i 0 pts nil)
                        (while (< i n)
                          (setq p (vl-catch-all-apply
                                   'vlax-curve-getpointatdist
                                   (list obj (* total (/ (float i) n)))))
                          (if (not (or (null p) (vl-catch-all-error-p p)))
                              (setq pts (cons (@layout:detail-xform-pt
                                               p base dest scale)
                                              pts)))
                          (setq i (1+ i)))
                        (if pts (cons "poly" (list (reverse pts))) nil))))))))
     (t
      (princ "\n错误: 边界只支持圆或闭合多段线")
      nil)))
   ((listp boundary)
    (cond
     ((and (stringp (car boundary))
           (= (strcase (car boundary)) "RECT"))
      (setq b (@layout:detail-box2 (nth 1 boundary) (nth 2 boundary)))
      (if b
          (cons "poly"
                (list (list (@layout:detail-xform-pt
                             (list (car b) (cadr b) 0.0) base dest scale)
                            (@layout:detail-xform-pt
                             (list (caddr b) (cadr b) 0.0) base dest scale)
                            (@layout:detail-xform-pt
                             (list (caddr b) (cadddr b) 0.0) base dest scale)
                            (@layout:detail-xform-pt
                             (list (car b) (cadddr b) 0.0) base dest scale))))
          nil))
     ((and (stringp (car boundary))
           (= (strcase (car boundary)) "CIRCLE"))
      (setq cen (@layout:detail-xform-pt (nth 1 boundary) base dest scale)
            rad (* scale (nth 2 boundary)))
      (if (and cen (numberp rad) (> rad 0.0))
          (cons "circle" (list cen rad))
          nil))
     ((and (stringp (car boundary))
           (= (strcase (car boundary)) "POLY"))
      (setq pts (nth 1 boundary))
      (if (listp pts)
          (cons "poly"
                (list (mapcar '(lambda (x)
                                 (@layout:detail-xform-pt
                                  x base dest scale))
                              pts)))
          nil))
     ((and (= 2 (length boundary))
           (listp (car boundary)) (listp (cadr boundary))
           (numberp (car (car boundary))))
      (setq p1 (car boundary) p2 (cadr boundary))
      (@layout:detail-boundary-geom (list "rect" p1 p2)
                                    base dest scale))
     ((and (listp (car boundary)) (listp (cadr boundary)))
      (cons "poly"
            (list (mapcar '(lambda (x)
                             (@layout:detail-xform-pt
                              x base dest scale))
                          boundary))))
     (t
      (princ "\n错误: 边界点表无效")
      nil)))
   (t
    (princ "\n错误: 边界参数无效")
    nil)))

(defun @layout:detail-draw-boundary (geom th / kind data pts width layer)
  "绘制详图边界：圆用粗线圆，折线用带宽度的闭合多段线"
  "边界 ename / nil"
  "示例: (@layout:detail-draw-boundary '(\"poly\" (((0 0 0) (1 0 0) (1 1 0)))) 3.5)"
  (if geom
      (progn
        (setq kind (car geom) data (cdr geom)
              layer (getvar "CLAYER")
              width (max 0.0 (* 0.2 th)))
        (cond
         ((= kind "circle")
          (@layout:detail-make-circle (car data) (cadr data) layer))
         ((= kind "poly")
          (setq pts (car data))
          (@layout:detail-make-poly pts t width layer))
         (t nil)))
      nil))

(defun @layout:detail-rect-pts (bbox / p1 p3)
  "把包围盒两点转成闭合矩形的 4 个角点"
  "点列表"
  "示例: (@layout:detail-rect-pts '((0 0 0) (10 10 0)))"
  (setq p1 (car bbox) p3 (cadr bbox))
  (list (list (car p1) (cadr p1) (caddr p1))
        (list (car p3) (cadr p1) (caddr p1))
        (list (car p3) (cadr p3) (caddr p3))
        (list (car p1) (cadr p3) (caddr p3))))

(defun @layout:detail-draw-label (label scale bbox th / pt str)
  "在详图包围盒下方写比例标注"
  "文字 ename / nil"
  "示例: (@layout:detail-draw-label nil 2.0 '((0 0 0) (100 100 0)) 3.5)"
  (if bbox
      (progn
        (setq pt (list (/ (+ (car (car bbox)) (car (cadr bbox))) 2.0)
                       (- (cadr (car bbox)) (* 1.5 th))
                       0.0)
              str (@layout:detail-label-text label scale))
        (@layout:detail-make-text str pt th (getvar "CLAYER")))
      nil))

;; ===================== 裁剪（块 + XCLIP） =====================

(defun @layout:detail-objarray (ents / arr i)
  "ename 列表转 VLA 对象 safearray"
  "safearray"
  "示例: (@layout:detail-objarray (list (car (entsel))))"
  (setq arr (vlax-make-safearray vlax-vbobject
                                 (cons 0 (1- (length ents))))
        i 0)
  (foreach e ents
    (vlax-safearray-put-element arr i (vlax-ename->vla-object e))
    (setq i (1+ i)))
  arr)

(defun @layout:detail-xclip-available-p (/ v)
  "判断当前 CAD 是否提供 XCLIP（用 XCLIPFRAME 系统变量探测）"
  "t / nil"
  "示例: (@layout:detail-xclip-available-p)"
  (setq v (vl-catch-all-apply 'getvar (list "XCLIPFRAME")))
  (not (vl-catch-all-error-p v)))

(defun @layout:detail-xclip-p (e / dat x found)
  "判断块参照是否已带 XCLIP（扩展字典标记）"
  "t / nil"
  "示例: (@layout:detail-xclip-p (car (entsel)))"
  (setq dat (entget e) found nil)
  (foreach x dat
    (if (and (= 102 (car x)) (= "{ACAD_XDICTIONARY" (cdr x)))
        (setq found t)))
  found)

(defun @layout:detail-xclip (blk clip / old ret)
  "对块参照 blk 按 polyline clip 执行 XCLIP，成功返回 t"
  "t / nil"
  "示例: (@layout:detail-xclip blk clip)"
  (if (@layout:detail-xclip-available-p)
      (progn
        (setq old (getvar "CMDECHO"))
        (setvar "CMDECHO" 0)
        (setq ret (vl-catch-all-apply
                   'command
                   (list "_.XCLIP" blk "" "_N" "_S" clip)))
        (setvar "CMDECHO" old)
        (if (vl-catch-all-error-p ret)
            nil
            (@layout:detail-xclip-p blk)))
      nil))

(defun @layout:detail-clip-ents (news dest geom / pts clip bname bdef arr ret
                                                 ins ent)
  "把已放大的图元收进块并按 geom 做 XCLIP。
成功返回 (块参照 ename)，失败返回 nil（原图元保持不动）。"
  "图元列表 / nil"
  "示例: (@layout:detail-clip-ents news '(10 0 0) geom)"
  (setq pts (@layout:detail-geom-pts geom))
  (if (and pts (> (length pts) 2))
      (progn
        (setq clip (@layout:detail-make-poly pts t 0.0 "0"))
        (if (null clip)
            nil
            (progn
              (setq bname (@layout:unique-block "ML_DETAIL")
                    bdef (vl-catch-all-apply
                          'vla-add
                          (list (vla-get-blocks *doc*)
                                (vlax-3d-point dest)
                                bname)))
              (if (or (null bdef) (vl-catch-all-error-p bdef))
                  (progn
                    (vl-catch-all-apply 'vla-delete (list clip))
                    nil)
                  (progn
                    (setq arr (@layout:detail-objarray news)
                          ret (vl-catch-all-apply
                               'vla-copyobjects
                               (list *doc* arr bdef)))
                    (if (or (null ret) (vl-catch-all-error-p ret))
                        (progn
                          (vl-catch-all-apply 'vla-delete (list bdef))
                          (vl-catch-all-apply 'vla-delete (list clip))
                          nil)
                        (progn
                          (setq ins
                                (vl-catch-all-apply
                                 'vla-insertblock
                                 (list (vla-get-modelspace *doc*)
                                       (vlax-3d-point dest)
                                       bname 1.0 1.0 1.0 0.0)))
                          (if (or (null ins) (vl-catch-all-error-p ins))
                              (progn
                                (vl-catch-all-apply 'vla-delete (list bdef))
                                (vl-catch-all-apply 'vla-delete (list clip))
                                nil)
                              (progn
                                (setq ent (vlax-vla-object->ename ins))
                                ;; 复制件已进块定义，删除模型空间原件
                                (foreach e news
                                  (vl-catch-all-apply
                                   'vla-delete
                                   (list (vlax-ename->vla-object e))))
                                (setq *@layout-detail-xclip-ok*
                                      (@layout:detail-xclip ent clip))
                                (vl-catch-all-apply
                                 'vla-delete
                                 (list (vlax-ename->vla-object clip)))
                                (list ent))))))))))
      nil))

;; ===================== AI 入口 =====================

(defun @layout:ai-detail (ents base scale dest label / lst b d news e bbox
                                                            th bnd lab res)
  "AI 调用入口：模型空间局部放大（详图），无交互、不弹窗。
ents 为源图元表或选择集；base 为放大基点；scale 为放大系数（2 = 2:1）；
dest 为目标插入点（放大基点将落在该点）；label 为详图编号（nil = \"A\"）。
复制源图元 → 以 base 放大 → 平移到 dest，并在下方写「详图 A  2:1」。
不修改源图元。成功返回新复制的图元表（边界/标注见 *@layout-detail-last*），
失败返回 nil 并 princ 原因。
示例: (@layout:ai-detail (list (car (entsel))) '(0 0 0) 2.0 '(100 0 0) \"A\")"
  "新图元表 / nil"
  "示例: (@layout:ai-detail (ssget) '(0 0 0) 2 '(100 0 0) nil)"
  (setq lst (@layout:entlist ents))
  (setq b (@layout:detail-pt3 base)
        d (@layout:detail-pt3 dest))
  (cond
   ((null lst)
    (princ "\n错误: 源图元为空") nil)
   ((null b)
    (princ "\n错误: 放大基点无效") nil)
   ((null d)
    (princ "\n错误: 目标点无效") nil)
   ((not (numberp scale))
    (princ "\n错误: 放大系数必须是数字") nil)
   ((<= scale 0.0)
    (princ "\n错误: 放大系数必须大于 0") nil)
   (t
    (setq news nil)
    (foreach e lst
      (setq res (@layout:detail-copy-one e b d scale))
      (if res (setq news (cons res news))))
    (setq news (reverse news))
    (if (null news)
        (progn
          (princ "\n错误: 没有可复制的图元（可能图层被锁定或类型不支持）")
          nil)
        (progn
          (setq bbox (@layout:detail-bbox news)
                th (@layout:detail-text-height))
          (setq bnd nil lab nil)
          (if bbox
              (progn
                (setq bnd (@layout:detail-draw-boundary
                           (cons "poly"
                                 (list (@layout:detail-rect-pts bbox)))
                           th))
                (setq lab (@layout:detail-draw-label label scale bbox th))))
          (setq *@layout-detail-xclip-ok* nil)
          (setq *@layout-detail-last*
                (list (cons "copies" news)
                      (cons "boundary" bnd)
                      (cons "label" lab)
                      (cons "clipped" nil)
                      (cons "skipped" (- (length lst) (length news)))))
          (princ (strcat "\n已生成局部放大详图: "
                         (itoa (length news)) " 个图元"
                         " (" (@layout:detail-scale-str scale) ")"))
          news)))))

(defun @layout:ai-detail-clip (ents base scale dest label boundary / lst b d
                                                                    news e bbox th
                                                                    geom bnd lab
                                                                    clip-res)
  "AI 调用入口：带边界的模型空间局部放大（详图），无交互、不弹窗。
ents 为源图元表或选择集；base 为放大基点；scale 为放大系数（2 = 2:1）；
dest 为目标插入点；label 为详图编号（nil = \"A\"）。
boundary 可为：圆/闭合多段线的 ename、(\"rect\" p1 p2)、
(\"circle\" 圆心 半径)、(\"poly\" 点表)。
能安全裁剪时把放大件收进块并按边界 XCLIP；不能裁剪时保留边界粗线提示。
不修改源图元。成功返回新图元表（裁剪时返回块参照），失败返回 nil 并 princ 原因。
示例: (@layout:ai-detail-clip (ssget) '(0 0 0) 2.0 '(200 0 0) nil
        (car (entsel \"\\n选择圆形边界: \")))"
  "新图元表 / nil"
  "示例: (@layout:ai-detail-clip ents base 2 dest nil (list \"circle\" base 50))"
  (setq lst (@layout:entlist ents))
  (setq b (@layout:detail-pt3 base)
        d (@layout:detail-pt3 dest))
  (cond
   ((null lst)
    (princ "\n错误: 源图元为空") nil)
   ((null b)
    (princ "\n错误: 放大基点无效") nil)
   ((null d)
    (princ "\n错误: 目标点无效") nil)
   ((not (numberp scale))
    (princ "\n错误: 放大系数必须是数字") nil)
   ((<= scale 0.0)
    (princ "\n错误: 放大系数必须大于 0") nil)
   (t
    ;; 边界实体不参与复制，避免详图内重复
    (if (and (@layout:detail-ename-p boundary) (member boundary lst))
        (setq lst (vl-remove boundary lst)))
    (setq news nil)
    (foreach e lst
      (setq e (@layout:detail-copy-one e b d scale))
      (if e (setq news (cons e news))))
    (setq news (reverse news))
    (if (null news)
        (progn
          (princ "\n错误: 没有可复制的图元（可能图层被锁定或类型不支持）")
          nil)
        (progn
          (setq bbox (@layout:detail-bbox news)
                th (@layout:detail-text-height)
                geom (@layout:detail-boundary-geom boundary b d scale))
          (if (null geom)
              (progn
                ;; 边界无效：撤销已复制的图元，保持图纸干净
                (foreach e news
                  (vl-catch-all-apply
                   'vla-delete
                   (list (vlax-ename->vla-object e))))
                (princ "\n错误: 边界无效，请用圆或闭合多段线")
                nil)
              (progn
                (setq *@layout-detail-xclip-ok* nil)
                (setq clip-res (@layout:detail-clip-ents news d geom))
                (setq bnd (@layout:detail-draw-boundary geom th)
                      lab (if bbox
                              (@layout:detail-draw-label label scale bbox th)
                              nil))
                (setq *@layout-detail-last*
                      (list (cons "copies" (if clip-res clip-res news))
                            (cons "boundary" bnd)
                            (cons "label" lab)
                            (cons "clipped"
                                  (if *@layout-detail-xclip-ok* t nil))
                            (cons "result" (if clip-res clip-res news))
                            (cons "skipped" (- (length lst) (length news)))))
                (princ (strcat "\n已生成局部放大详图: "
                               (itoa (length news)) " 个图元"
                               " (" (@layout:detail-scale-str scale) ")"
                               (if *@layout-detail-xclip-ok*
                                   "，已 XCLIP"
                                   "，边界提示")))
                (if clip-res clip-res news))))))))

;; ===================== 交互入口 =====================

(defun @layout:detail (/ p1 p2 ss lst base scale dest btype bnd res dlg)
  "交互入口：模型空间局部放大（详图）。
框选区域 → 放大基点 → 比例 → 目标点 → 边界形式（矩形/圆/多段线/无）。"
  "新图元表 / nil"
  "示例: (@layout:detail)"
  (if (not (@layout:in-model))
      (@layout:switch-space "model"))
  (setq p1 (getcorner "\n框选要放大的区域第一角点: "))
  (if p1
      (progn
        (setq p2 (getcorner p1 "\n第二角点: "))
        (if p2
            (progn
              (setq ss (ssget "_C" p1 p2 '((0 . "*"))))
              (if (null ss)
                  (princ "\n所选区域内没有图元")
                  (progn
                    (setq lst (@layout:ss-to-list ss)
                          ss nil
                          base (getpoint "\n放大基点 <区域中心>: "))
                    (if (null base)
                        (setq base (@layout:detail-box-center p1 p2)))
                    (setq dlg (@layout:dcl-form
                               "局部放大（详图）"
                               '(("edit" "scale" "放大比例" "2" 12)
                                 ("popup" "btype" "边界形式"
                                  ("矩形" "圆" "多段线" "无") 0))))
                    (if (not (eq dlg 'cancel))
                        (progn
                          (if dlg
                              (setq scale (@layout:dcl-num dlg "scale" 2.0)
                                    btype (@layout:dcl-str dlg "btype" "矩形"))
                              (progn
                                (setq scale (getreal "\n放大比例 <2>: "))
                                (if (null scale) (setq scale 2.0))
                                (if (<= scale 0.0) (setq scale 2.0))))
                          (setq dest (getpoint "\n详图插入点: "))
                          (if dest
                              (progn
                                (if (null dlg)
                                    (setq btype (getstring
                                                 "\n边界 [矩形(R)/圆(C)/多段线(P)/无(N)] <矩形>: ")))
                                (cond
                                 ((or (and (stringp btype)
                                           (= (strcase btype) "N"))
                                      (= btype "无"))
                                  (setq bnd nil))
                                 ((or (and (stringp btype)
                                           (= (strcase btype) "C"))
                                      (= btype "圆"))
                                  (setq bnd (list "circle"
                                                  (@layout:detail-box-center p1 p2)
                                                  (* 0.5 (distance p1 p2)))))
                                 ((or (and (stringp btype)
                                           (= (strcase btype) "P"))
                                      (= btype "多段线"))
                                  (setq bnd (car (entsel
                                                  "\n选择闭合边界(圆/多段线): "))))
                                 (t
                                  (setq bnd (list "rect" p1 p2))))
                                (command "_.UNDO" "Begin")
                                (setq res
                                      (if bnd
                                          (@layout:ai-detail-clip
                                           lst base scale dest nil bnd)
                                          (@layout:ai-detail
                                           lst base scale dest nil)))
                                (command "_.UNDO" "End")
                                (if res
                                    (princ "\n局部放大完成")
                                    (princ "\n局部放大失败"))))))))))))
  (princ))

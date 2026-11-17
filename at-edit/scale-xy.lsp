;;; XY 非等比缩放：X / Y 方向分别指定比例
;;; 支持块参照、直线、多段线、点、文字、实体填充；圆/弧/样条等
;;; 无法用非等比变换表示的图元会跳过并提示。
;;; 命令: C:XSCALE
(@:add-menu "迷你编辑" "XY分别缩放" "(at-edit:scale-xy)")

(defun at-edit:xy-pt (pt base sx sy)
  "内部：把点按基点做 X/Y 非等比变换。"
  "三维点"
  "(at-edit:xy-pt '(10 10) '(0 0) 2.0 0.5) => (20.0 5.0 0.0)"
  (list (+ (car base) (* (- (car pt) (car base)) sx))
        (+ (cadr base) (* (- (cadr pt) (cadr base)) sy))
        (if (caddr pt) (caddr pt) 0.0)))

(defun at-edit:xy-scale-dxf (dx base sx sy / new)
  "内部：替换 DXF 表中所有受影响的坐标组码（10/11/12/13）。"
  "新的 DXF 表"
  "(at-edit:xy-scale-dxf (entget (car (entsel))) '(0 0) 2.0 1.0)"
  (setq new nil)
  (foreach g dx
    (setq new
          (cons (if (and (listp (cdr g))
                         (member (car g) '(10 11 12 13))
                         (numberp (car (cdr g))))
                    (cons (car g) (at-edit:xy-pt (cdr g) base sx sy))
                    g)
                new)))
  (reverse new))

(defun at-edit:xy-scale-insert (ent base sx sy / o r ins)
  "内部：块参照按 X/Y 比例因子缩放并同步平移插入点，返回 T/nil。"
  "T 或 nil"
  "(at-edit:xy-scale-insert (car (entsel)) '(0 0) 2.0 0.5)"
  (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
  (if (vl-catch-all-error-p o)
      nil
      (progn
        (setq ins (entity:getdxf ent 10))
        (setq r (vl-catch-all-apply
                 '(lambda ()
                    (vla-put-XScaleFactor
                     o (* (vla-get-XScaleFactor o) sx))
                    (vla-put-YScaleFactor
                     o (* (vla-get-YScaleFactor o) sy))
                    t)
                 nil))
        (if (vl-catch-all-error-p r)
            nil
            (progn
              (if ins
                  (entity:putdxf ent 10
                                 (at-edit:xy-pt ins base sx sy)))
              r)))))

(defun at-edit:xy-scale-ent (ent base sx sy / typ dx r)
  "内部：对单个图元做 X/Y 非等比缩放，返回 T（成功）/nil（跳过）。"
  "T 或 nil"
  "(at-edit:xy-scale-ent (car (entsel)) '(0 0) 2.0 0.5)"
  (if (null (setq dx (entget ent)))
      nil
      (progn
        (setq typ (cdr (assoc 0 dx)))
        (cond
          ((= typ "INSERT")
           (at-edit:xy-scale-insert ent base sx sy))
          ((member typ '("LINE" "LWPOLYLINE" "POINT" "TEXT" "MTEXT"
                         "ATTRIB" "SOLID" "3DFACE"))
           (setq r (vl-catch-all-apply
                    'entmod
                    (list (at-edit:xy-scale-dxf dx base sx sy))))
           (if (vl-catch-all-error-p r)
               nil
               (progn (entupd ent) t)))
          (t nil)))))

(defun at-edit:ai-scale-xy (ents basept sx sy / lst modified skipped e)
  "AI 入口：对图元做 X/Y 方向不同比例的缩放，返回成功缩放的图元列表。
   ents: 选择集 / 图元名 / 图元列表。
   basept: 基点（点表）。
   sx/sy: X、Y 方向比例（非 0 实数；负值表示镜像）。
   仅处理块参照、直线、多段线、点、文字、实体填充、三维面；
   圆/弧/椭圆/样条等跳过，跳过数量用 princ 提示。
   示例: (at-edit:ai-scale-xy (ssget) '(0 0) 2.0 0.5)"
  "图元名列表或 nil"
  "(at-edit:ai-scale-xy (ssget) '(0 0) 2.0 0.5)"
  (cond
    ((or (not (listp basept)) (null basept))
     (princ "at-edit: XY缩放 - 缺少基点")
     nil)
    ((or (not (numberp sx)) (not (numberp sy))
         (equal sx 0.0 1e-12) (equal sy 0.0 1e-12))
     (princ "at-edit: XY缩放 - sx/sy 必须为非 0 实数")
     nil)
    (t
     (at-edit:ensure-libs)
     (setq lst (at-edit:norm-ents ents)
           modified nil
           skipped 0)
     (foreach e lst
       (if (at-edit:xy-scale-ent e basept sx sy)
           (setq modified (cons e modified))
           (setq skipped (1+ skipped))))
     (if (> skipped 0)
         (princ (strcat "\nat-edit: XY缩放 - 跳过 " (itoa skipped)
                        " 个不支持非等比变换的图元。")))
     (reverse modified))))

(defun at-edit:scale-xy (/ ents bp sx sy)
  "交互入口：X/Y 分别缩放。"
  "图元名列表或 nil"
  "(at-edit:scale-xy)"
  (at-edit:ensure-libs)
  (if (setq ents (at-edit:ss-ents "\n选择要缩放的图元: "))
      (if (setq bp (getpoint "\n缩放基点: "))
          (progn
            (setq sx (getreal "\nX 方向比例 <1.0>: "))
            (setq sy (getreal "\nY 方向比例 <1.0>: "))
            (at-edit:ai-scale-xy ents bp
                                 (if sx sx 1.0)
                                 (if sy sy 1.0))))
      nil))

(defun c:xscale ()
  "命令入口：X/Y 分别缩放。"
  (at-edit:scale-xy)
  (princ))

(princ)

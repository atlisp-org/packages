;; edit-ext.lsp — 图形一键转正 / 复制到当前图层（公众号插件合集需求）
(vl-load-com)

(defun at-edit:upright-angle (e / typ o vr)
  "取图元的基准方向角（弧度）；无方向图元返回 nil。"
  "角度或 nil"
  "(at-edit:upright-angle (car (entsel)))"
  (setq typ (entity:getdxf e 0))
  (cond
    ((= typ "LINE")
     (angle (entity:getdxf e 10) (entity:getdxf e 11)))
    ((member typ '("INSERT" "TEXT" "MTEXT" "ATTRIB"))
     (if (setq o (entity:getdxf e 50)) o 0.0))
    ((member typ '("LWPOLYLINE" "POLYLINE" "SPLINE" "ELLIPSE" "ARC"))
     (setq o (vlax-ename->vla-object e))
     (setq vr (vl-catch-all-apply
                'vlax-curve-getFirstDeriv
                (list o (vlax-curve-getStartParam o))))
     (if (not (vl-catch-all-error-p vr))
         (angle '(0 0 0) vr)))
    (t nil)))

(defun at-edit:upright-target (a mode / q)
  "按 mode 求最近的正交目标角（0/90/180/270）。"
  "角度(弧度)"
  "(at-edit:upright-target 0.3 \"auto\")"
  (while (< a 0.0) (setq a (+ a (* 2 pi))))
  (while (>= a (* 2 pi)) (setq a (- a (* 2 pi))))
  (cond
    ((= mode "horizontal")
     (cond ((< a (* 0.5 pi)) 0.0)
           ((< a (* 1.5 pi)) pi)
           (t (* 2 pi))))
    ((= mode "vertical")
     (cond ((< a pi) (* 0.5 pi))
           (t (* 1.5 pi))))
    (t
     (setq q (* 0.5 pi (fix (+ 0.5 (/ a (* 0.5 pi))))))
     q)))

(defun at-edit:ai-upright (ents mode base / lst e typ a target d o cen cnt)
  "AI 入口：把图元旋到最近的水平/垂直方向（一键转正）。
ents: 图元/选择集；mode: \"auto\"/\"horizontal\"/\"vertical\"；
base: 公共旋转基点（nil 时每个图元绕自身包围盒中心，文字只改旋转角）。
返回处理数。"
  "整数"
  "(at-edit:ai-upright (pickset:to-list (ssget)) \"auto\" nil)"
  (setq mode (strcase (if mode mode "auto"))
        lst (at-edit:norm-ents ents)
        cnt 0)
  (if (null lst)
      (progn (princ "\n未选择图元。") 0)
      (progn
        (at-edit:undo-start)
        (foreach e lst
          (setq a (at-edit:upright-angle e)
                typ (entity:getdxf e 0))
          (if (numberp a)
              (progn
                (setq target (at-edit:upright-target a mode)
                      d (- target a))
                (cond
                  ((member typ '("TEXT" "MTEXT" "ATTRIB"))
                   (entity:putdxf e 50 (if (>= target (* 2 pi)) 0.0 target))
                   (setq cnt (1+ cnt)))
                  (t
                   (setq o (at-edit:e2o e))
                   (if o
                       (progn
                         (if base
                             (setq cen (list (car base) (cadr base) 0.0))
                             (progn
                               (if (setq cen (entity:getbox e 0))
                                   (setq cen (point:mid (car cen) (cadr cen)))
                                   (setq cen (entity:getdxf e 10)))
                               (if cen
                                   (setq cen (list (car cen) (cadr cen) 0.0)))))
                         (if (and cen
                                  (not (vl-catch-all-error-p
                                        (vl-catch-all-apply
                                          'vla-Rotate
                                          (list o (vlax-3d-point cen) d)))))
                             (setq cnt (1+ cnt))))))))))
        (at-edit:undo-end)
        (princ (strcat "\n已转正 " (itoa cnt) " 个图元。"))
        cnt)))

(defun at-edit:ai-copy-to-clayer (ents layer / lst new res lay)
  "AI 入口：复制图元到指定图层（nil=当前层），返回新图元表。"
  "ename 表或 nil"
  "(at-edit:ai-copy-to-clayer (pickset:to-list (ssget)) \"WALL\")"
  (setq lst (at-edit:norm-ents ents)
        lay (if (and (= 'str (type layer)) (/= layer ""))
                layer
                (getvar "CLAYER")))
  (if (null lst)
      (progn (princ "\n未选择图元。") nil)
      (progn
        (setq new (at-edit:clone-ents lst))
        (foreach e new
          (entity:putdxf e 8 lay)
          (setq res (cons e res)))
        (princ (strcat "\n已复制 " (itoa (length res))
                       " 个图元到图层 " lay "。"))
        (reverse res))))

(defun at-edit:upright (/ ents mode res)
  "交互入口：选择图元，自动/水平/垂直转正。"
  "整数或 nil"
  "(at-edit:upright)"
  (@:prompt "一键转正：把图形旋到最近的水平/垂直方向。")
  (if (setq ents (ssget))
      (progn
        (initget "Auto Horizontal Vertical")
        (setq mode (getkword "\n方向 [自动(A)/水平(H)/垂直(V)] <自动>: "))
        (if (null mode) (setq mode "Auto"))
        (setq res (at-edit:ai-upright
                    (pickset:to-list ents) (strcase mode) nil))
        res)
      (progn (princ "\n未选择图元。") nil)))

(defun at-edit:copy-to-clayer (/ ents layer)
  "交互入口：复制选中图元到当前图层。"
  "ename 表或 nil"
  "(at-edit:copy-to-clayer)"
  (@:prompt "复制到当前图层：保留原图元，复制件放到当前层。")
  (if (setq ents (ssget))
      (at-edit:ai-copy-to-clayer
        (pickset:to-list ents) (getvar "CLAYER"))
      (progn (princ "\n未选择图元。") nil)))

(defun c:upright ()
  "命令入口：一键转正。"
  (at-edit:upright)
  (princ))

(defun c:copy2clayer ()
  "命令入口：复制到当前图层。"
  (at-edit:copy-to-clayer)
  (princ))

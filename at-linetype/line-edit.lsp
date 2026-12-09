;;; ============================================================
;;; at-linetype/line-edit.lsp — 线编辑器（复现 SLdesign `lin-edt`/`sl:lin-edt`）
;;; 对 LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE/ELLIPSE 批量改：
;;; 图层、颜色、线型、线型比例、线宽
;;; AI 入口：at-linetype:ai-line-edit
;;; 命令：C:LIN-EDT
;;; ============================================================
(vl-load-com)
(if (null entity:getdxf) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

(@:add-menu "线型" "线编辑器" "(at-linetype:line-edit)")

;;; ---------------------------------------------------------------
;;; 内部
;;; ---------------------------------------------------------------

(defun at-linetype:line-ents (ents)
  "内部：统一为线类图元列表。"
  "ename 列表"
  "(at-linetype:line-ents (ssget))"
  (cond
    ((null ents) nil)
    ((eq 'pickset (type ents)) (pickset:to-list ents))
    ((p:enamep ents) (list ents))
    ((listp ents) (vl-remove-if-not 'p:enamep ents))))

(defun at-linetype:ensure-ltype (name)
  "内部：检查线型是否已加载；未加载时返回 nil（不触发命令行加载，避免挂起）。"
  "字符串或 nil"
  "(at-linetype:ensure-ltype \"DASHED\")"
  (if (and name (/= name "") (tblsearch "LTYPE" name)) name nil))

(defun at-linetype:set-pline-width (ent w / v)
  "内部：设置 POLYLINE（旧式）全部顶点的起/终宽度。"
  "Int"
  "(at-linetype:set-pline-width (car (entsel)) 0.45)"
  (entity:putdxf ent 40 w)
  (entity:putdxf ent 41 w)
  (setq v (entnext ent))
  (while (and v (= "VERTEX" (entity:getdxf v 0)))
    (entity:putdxf v 40 w)
    (entity:putdxf v 41 w)
    (setq v (entnext v)))
  1)

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun at-linetype:ai-line-edit (ents ltype width color ltscale layer
                                / n e typ)
  "AI 入口：批量修改线的图层/颜色/线型/线型比例/线宽，返回处理个数。
  ents: 图元或选择集（LINE/LWPOLYLINE/POLYLINE/ARC/CIRCLE/SPLINE/ELLIPSE）；
  ltype: 线型名（nil/空串不改；不存在时尝试从 acad.lin 加载）；
  width: 线宽（图面单位，nil 不改；仅 LWPOLYLINE 全局宽度与旧式 POLYLINE 顶点宽度）；
  color: ACI 颜色号（nil 不改；256 表示随层）；
  ltscale: 线型比例（nil 不改）；
  layer: 图层名（nil 不改；不存在则创建）。
  示例: (at-linetype:ai-line-edit (ssget) \"DASHED\" 0.45 3 2.0 \"AXIS\")"
  "Int 或 nil"
  "(at-linetype:ai-line-edit (ssget) nil nil 1 nil nil)"
  (setq ents (at-linetype:line-ents ents))
  (cond
    ((null ents) (princ "at-linetype: 线编辑器 - 未选择图元") nil)
    (t
     (if (and ltype (/= ltype "")
              (null (at-linetype:ensure-ltype ltype)))
         (progn (princ (strcat "\nat-linetype: 线型未加载，已跳过: " ltype))
                (setq ltype nil)))
     (if (and layer (/= layer ""))
         (if (null (tblsearch "LAYER" layer)) (layer:make layer 7 nil nil)))
     (setq n 0)
     (foreach e ents
       (setq typ (entity:getdxf e 0))
       (if (member typ '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "CIRCLE"
                         "SPLINE" "ELLIPSE"))
           (progn
             (if (and ltype (/= ltype "")) (entity:putdxf e 6 ltype))
             (if (and (numberp color) (>= color 0)) (entity:putdxf e 62 color))
             (if (numberp ltscale) (entity:putdxf e 48 ltscale))
             (if (and layer (/= layer "")) (entity:putdxf e 8 layer))
             (if (and (numberp width) (>= width 0.0))
                 (cond
                   ((= typ "LWPOLYLINE") (entity:putdxf e 43 width))
                   ((= typ "POLYLINE") (at-linetype:set-pline-width e width))
                   (t nil)))
             (setq n (1+ n)))))
     n)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-linetype:line-edit (/ ent typ w lt col zl lay key done n)
  "交互入口：线编辑器。选对象后逐项修改线宽/线型/颜色/线比/图层。"
  "Int 或 nil"
  "(at-linetype:line-edit)"
  (setq ent (car (entsel "\n选择线/多段线/弧: ")))
  (cond
    ((null ent) (princ "\n未选择。") nil)
    ((not (member (setq typ (entity:getdxf ent 0))
                  '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "CIRCLE"
                    "SPLINE" "ELLIPSE")))
     (princ "\n该图元不支持线编辑。") nil)
    (t
     (setq done nil)
     (while (not done)
       (princ (strcat "\n当前: 层=" (entity:getdxf ent 8)
                      " 色=" (vl-princ-to-string (entity:getdxf ent 62))
                      " 型=" (vl-princ-to-string (entity:getdxf ent 6))
                      " 比=" (vl-princ-to-string (entity:getdxf ent 48))
                      " 宽=" (vl-princ-to-string (entity:getdxf ent 43))))
       (setq key (getstring "\n[线宽(W)/线型(A)/颜色(C)/线比(Z)/图层(Y)/完成(回车)]: "))
       (cond
         ((= (strcase key) "W") (setq w (getdist "\n线宽: ")))
         ((= (strcase key) "A") (setq lt (getstring "\n线型名: ")))
         ((= (strcase key) "C") (setq col (getint "\n颜色号(1-255,256随层): ")))
         ((= (strcase key) "Z") (setq zl (getreal "\n线型比例: ")))
         ((= (strcase key) "Y") (setq lay (getstring "\n图层名: "))))
       (if (and (numberp col) (> col 0)) (setq col (fix col)))
       (if (and (numberp w) (>= w 0.0))
           (setq n (at-linetype:ai-line-edit (list ent) lt w col zl lay))
           (setq n (at-linetype:ai-line-edit (list ent) lt nil col zl lay)))
       (if (= key "") (setq done t)))
     n)))

(defun c:lin-edt () "命令入口：线编辑器。" (at-linetype:line-edit) (princ))

(princ)

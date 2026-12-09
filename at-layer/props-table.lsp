;; props-table.lsp — 图层特性清单落图（TCB：按图层生成特性表）
(vl-load-com)

(@:define-config '@layer:props-table-layer "LAYER-TABLE" "图层特性表所在图层。")
(@:define-config '@layer:props-table-height 3.5 "图层特性表文字高度（图面单位）。")

(defun @layer:props-table-rows (pattern / rec res name color onp frp lkp lt lw cnt ss)
  "收集图层特性行：((名 颜色 线型 线宽 状态 实体数) ...)。"
  "列表"
  "(@layer:props-table-rows \"*\")"
  (while (setq rec (tblnext "LAYER" (null rec)))
    (setq name (cdr (assoc 2 rec))
          color (cdr (assoc 62 rec))
          lt (cdr (assoc 6 rec))
          lw (cdr (assoc 370 rec)))
    (if (or (null pattern) (= pattern "") (= pattern "*")
            (wcmatch name pattern))
        (progn
          (setq onp (if (and color (minusp color)) "关" "开")
                frp (if (= 1 (logand 1 (if (cdr (assoc 70 rec))
                                           (cdr (assoc 70 rec))
                                           0)))
                        "冻" "-")
                lkp (if (= 4 (logand 4 (if (cdr (assoc 70 rec))
                                           (cdr (assoc 70 rec))
                                           0)))
                        "锁" "-")
                ss (ssget "_X" (list (cons 8 name)))
                cnt (if ss (sslength ss) 0))
          (setq res (cons (list name
                                (itoa (abs (if (numberp color) color 7)))
                                (if lt lt "Continuous")
                                (if (numberp lw) (itoa lw) "ByLayer")
                                (strcat onp frp lkp)
                                (itoa cnt))
                          res)))))
  (reverse res))

(defun @layer:ai-props-table (pt pattern layer height
                              / rows h lay cols i y x e res)
  "AI 入口：在 pt 处绘制图层特性表，返回文字/线图元表。
pt: 表格左上角；pattern: 图层名通配符（nil/*=全部）；layer: 表格图层（nil 用配置）；
height: 字高（nil 用配置）。"
  "ename 表或 nil"
  "(@layer:ai-props-table '(0 0) \"*\" nil nil)"
  (setq rows (@layer:props-table-rows pattern))
  (if (null rows)
      (progn (princ "\n没有匹配的图层。") nil)
      (progn
        (setq h (if (numberp height) height (@:get-config '@layer:props-table-height))
              lay (if layer layer (@:get-config '@layer:props-table-layer)))
        (if (and lay (/= lay "") (not (tblsearch "LAYER" lay)))
            (layer:make lay nil nil nil))
        (setq cols '(0 170 230 330 380 430 490)
              res nil
              y (cadr pt))
        (setq e (entity:make-text
                  "图层特性表" (list (car pt) y 0.0)
                  (* h 1.6) 0 1.0 0 "LB"))
        (if e (setq res (cons e res)))
        (setq y (- y (* h 2.0)))
        (setq i 0)
        (foreach head '("图层" "颜色" "线型" "线宽" "状态" "实体数")
          (setq e (entity:make-text
                    head
                    (list (+ (car pt) (nth i cols)) y 0.0)
                    h 0 1.0 0 "LB"))
          (if e (setq res (cons e res)))
          (setq i (1+ i)))
        (setq y (- y (* h 1.3)))
        (foreach row rows
          (setq i 0)
          (foreach val row
            (setq e (entity:make-text
                      (if (= 'str (type val)) val (vl-princ-to-string val))
                      (list (+ (car pt) (nth i cols)) y 0.0)
                      h 0 1.0 0 "LB"))
            (if e (setq res (cons e res)))
            (setq i (1+ i)))
          (setq y (- y (* h 1.6))))
        (if (and lay (/= lay ""))
            (foreach en res
              (entity:putdxf en 8 lay)
              (entity:putdxf en 62 256)))
        (reverse res))))

(defun @layer:props-table (/ pt pattern height res)
  "交互入口：输入图层过滤与插入点，绘制图层特性表。"
  "ename 表或 nil"
  "(@layer:props-table)"
  (@:prompt "图层特性表：按图层输出颜色/线型/线宽/状态/实体数。")
  (setq pattern (getstring "\n图层过滤（通配符，回车=全部）: "))
  (if (= pattern "") (setq pattern "*"))
  (setq pt (getpoint "\n表格左上角: "))
  (if pt
      (progn
        (setq height (getreal "\n字高 <3.5>: "))
        (setq res (@layer:ai-props-table pt pattern nil height))
        (if res (princ "\n已生成图层特性表。"))
        res)
      (progn (princ "\n未取点。") nil)))

(defun c:laytb ()
  "命令入口：图层特性表。"
  (@layer:props-table)
  (princ))

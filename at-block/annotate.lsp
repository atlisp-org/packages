;; annotate.lsp — 一键包围框 / 块名引线自动标注（公众号插件合集需求）
(vl-load-com)

(@:define-config '@block:bbox-layer "BBOX" "一键包围框所在图层。")
(@:define-config '@block:name-leader-layer "BLOCK-NAME" "块名引线所在图层。")
(@:define-config '@block:name-leader-height 3.5 "块名引线文字高度。")
(@:define-config '@block:name-leader-offset 12.0 "块名引线长度（图面单位）。")

(defun @block:annotate-ents (ents / res e)
  "内部：把图元/选择集/图元表统一成 ename 表。"
  "ename 表或 nil"
  "(@block:annotate-ents (ssget))"
  (cond
    ((null ents) nil)
    ((= 'pickset (type ents)) (pickset:to-list ents))
    ((= 'ename (type ents)) (list ents))
    ((listp ents)
     (foreach e ents
       (if (= 'ename (type e)) (setq res (cons e res))))
     (reverse res))
    (t nil)))

(defun @block:ai-bbox (ents offset layer / lst e box p1 p3 rect res lay)
  "AI 入口：给每个选中图元画包围框，返回矩形多段线表。
ents: 图元/选择集；offset: 外扩距离（nil=0）；layer: 图层（nil 用 BBOX）。"
  "ename 表或 nil"
  "(@block:ai-bbox (pickset:to-list (ssget)) 0 nil)"
  (setq lst (@block:annotate-ents ents)
        lay (if (and (= 'str (type layer)) (/= layer ""))
                layer
                (@:get-config '@block:bbox-layer)))
  (if (null lst)
      (progn (princ "\n未选择图元。") nil)
      (progn
        (if (and lay (/= lay "") (not (tblsearch "LAYER" lay)))
            (layer:make lay nil nil nil))
        (foreach e lst
          (if (setq box (entity:getbox e (if (numberp offset) offset 0.0)))
              (progn
                (setq p1 (car box) p3 (cadr box))
                (setq rect (entity:make-lwpolyline
                             (list (list (car p1) (cadr p1))
                                   (list (car p3) (cadr p1))
                                   (list (car p3) (cadr p3))
                                   (list (car p1) (cadr p3)))
                             nil 0 1 nil))
                (if rect
                    (progn
                      (if lay (entity:putdxf rect 8 lay))
                      (entity:putdxf rect 62 256)
                      (setq res (cons rect res)))))))
        (if res (reverse res)))))

(defun @block:ai-name-leader (ents offset layer height
                              / lst e typ name base txtpt ln txt res lay h)
  "AI 入口：给块/图元标注名称引线（引线 + 文字），返回图元表。
offset: 引线长度（数值，沿 +Y）或二维向量；layer/height 可 nil。"
  "ename 表或 nil"
  "(@block:ai-name-leader (pickset:to-list (ssget '((0 . \"INSERT\")))) 12 nil nil)"
  (setq lst (@block:annotate-ents ents)
        lay (if (and (= 'str (type layer)) (/= layer ""))
                layer
                (@:get-config '@block:name-leader-layer))
        h (if (numberp height) height (@:get-config '@block:name-leader-height)))
  (if (null lst)
      (progn (princ "\n未选择图元。") nil)
      (progn
        (if (and lay (/= lay "") (not (tblsearch "LAYER" lay)))
            (layer:make lay nil nil nil))
        (foreach e lst
          (setq typ (entity:getdxf e 0)
                name (if (= typ "INSERT")
                         (block:get-effectivename e)
                         typ)
                base (entity:getdxf e 10))
          (if base
              (progn
                (setq txtpt
                      (cond
                        ((numberp offset)
                         (polar base (/ pi 2) offset))
                        ((and (listp offset) (numberp (car offset)))
                         (list (+ (car base) (car offset))
                               (+ (cadr base) (cadr offset))
                               0.0))
                        (t (polar base (/ pi 2)
                                  (@:get-config '@block:name-leader-offset)))))
                (setq ln (entity:make-line base txtpt))
                (setq txt (entity:make-text
                            name txtpt h 0 1.0 0 "LB"))
                (foreach x (list ln txt)
                  (if x
                      (progn
                        (if lay (entity:putdxf x 8 lay))
                        (entity:putdxf x 62 256)
                        (setq res (cons x res))))))))
        (if res (reverse res)))))

(defun @block:bbox (/ ents off res)
  "交互入口：框选图元，一键画包围框。"
  "ename 表或 nil"
  "(@block:bbox)"
  (@:prompt "一键包围框：给每个选中图元画外框。")
  (if (setq ents (ssget))
      (progn
        (setq off (getreal "\n外扩距离 <0>: "))
        (setq res (@block:ai-bbox (pickset:to-list ents)
                                  (if (numberp off) off 0.0) nil))
        (if res (princ (strcat "\n已生成 " (itoa (length res)) " 个包围框。")))
        res)
      (progn (princ "\n未选择图元。") nil)))

(defun @block:name-leader (/ ents off res)
  "交互入口：框选块，自动标注块名引线。"
  "ename 表或 nil"
  "(@block:name-leader)"
  (@:prompt "块名引线：给选中块标注块名。")
  (if (setq ents (ssget '((0 . "INSERT"))))
      (progn
        (setq off (getreal "\n引线长度 <12>: "))
        (setq res (@block:ai-name-leader
                    (pickset:to-list ents)
                    (if (numberp off) off 12.0) nil nil))
        (if res (princ "\n已生成块名引线。"))
        res)
      (progn (princ "\n未选择块。") nil)))

(defun c:bbox ()
  "命令入口：一键包围框。"
  (@block:bbox)
  (princ))

(defun c:blklead ()
  "命令入口：块名引线标注。"
  (@block:name-leader)
  (princ))

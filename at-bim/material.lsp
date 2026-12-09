;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / material.lsp — M4-7 材质
;; 材质名存构件 LData 的 MATERIAL；导出 IFC 时生成 IfcMaterial +
;; IfcRelAssociatesMaterial。日照（lib/src/sun 只有文档、无实现）暂未做。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "设置材质" "(at-bim:material-ui)")

(defun at-bim:material-by-layer (lay / s)
  "按源图层名猜材质：STEEL/钢→Q235，WOOD/木→木材，GLASS/玻璃→玻璃，BRICK/砖→砖，默认 C30。"
  "字符串"
  "示例: (at-bim:material-by-layer \"S-WALL\")"
  (setq s (strcase (if lay lay "")))
  (cond ((or (vl-string-search "STEEL" s) (at-bim:dxf-has-bytes s '(184 214)))
         "Q235")
        ((or (vl-string-search "WOOD" s) (at-bim:dxf-has-bytes s '(196 190)))
         "木材")
        ((or (vl-string-search "GLASS" s) (at-bim:dxf-has-bytes s '(178 163)))
         "玻璃")
        ((or (vl-string-search "BRICK" s) (at-bim:dxf-has-bytes s '(215 169)))
         "砖")
        (T "C30")))

(defun at-bim:apply-layer-material (e lay / d m)
  "给构件按源图层写默认材质；已有 MATERIAL 不覆盖。"
  "ename"
  "示例: (at-bim:apply-layer-material wall \"S-WALL\")"
  (setq d (at-bim:get-data e))
  (if (and d (null (cdr (assoc "MATERIAL" d))))
      (progn
        (setq m (at-bim:material-by-layer lay))
        (setq d (cons (cons "MATERIAL" m)
                      (vl-remove-if (function (lambda (p) (equal (car p) "MATERIAL"))) d)))
        (at-bim:set-data e d)))
  e)

(defun at-bim:ai-material (sel name / n data)
  "AI 入口：给一批构件设置材质名，返回处理数量。"
  "整数"
  "示例: (at-bim:ai-material (ssget) \"C30\")"
  (setq n 0)
  (foreach e (at-bim:ss-to-list sel)
    (setq data (at-bim:get-data e))
    (if data
        (progn
          (setq data (cons (cons "MATERIAL" name)
                           (vl-remove-if (function (lambda (p) (equal (car p) "MATERIAL")))
                                         data)))
          (at-bim:set-data e data)
          (setq n (1+ n)))))
  (princ (strcat "\n材质 " name "：" (itoa n) " 个构件。"))
  n)

(defun at-bim:ai-material-of (ent)
  "AI 入口：读构件材质名；没有返回 nil。"
  "字符串或 nil"
  "示例: (at-bim:ai-material-of (car (entsel)))"
  (cdr (assoc "MATERIAL" (at-bim:get-data ent))))

(defun at-bim:ai-material-list (/ agg data m hit)
  "AI 入口：按材质统计构件数量，返回一行式文本。"
  "string"
  "示例: (at-bim:ai-material-list)"
  (setq agg nil)
  (foreach e (at-bim:elems nil)
    (setq data (at-bim:get-data e)
          m (cdr (assoc "MATERIAL" data)))
    (if m
        (progn
          (setq hit (assoc m agg))
          (if hit
              (setq agg (cons (cons m (1+ (cdr hit))) (vl-remove hit agg)))
              (setq agg (cons (cons m 1) agg))))))
  (setq r "")
  (foreach p agg
    (setq r (strcat r (if (= r "") "" " | ") (car p) "=" (itoa (cdr p)))))
  (if (= r "") "（未设置材质）" r))

(defun at-bim:material-ui (/ sel name n)
  "交互：选构件 → 输入材质名。"
  "nil"
  "示例: (at-bim:material-ui)"
  (@:help '("设置材质：选择构件，输入材质名（如 C30 / 木材）"))
  (setq sel (ssget))
  (if (null sel)
      (princ "\n未选择构件。")
      (progn
        (setq name (getstring "\n材质名<C30>:"))
        (if (= name "") (setq name "C30"))
        (at-bim:ai-material sel name)))
  (princ))

(princ)

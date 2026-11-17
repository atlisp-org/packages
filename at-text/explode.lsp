;;; ============================================================
;;; at-text/explode.lsp — 文字转图元（复现 iMini txt2cad）
;;; 把 TEXT/MTEXT 炸成曲线（多段线/线），便于做造型、布尔、导图。
;;; AI 入口：@text:ai-text-to-geometry
;;; ============================================================

(@:add-menu "文字匹配" "文字转图元" "(at-text:text-to-geometry)")

(defun @text:ai-text-to-geometry (ents del / e typ objs lst res)
  "AI 入口：把文字炸成几何图元（TEXT/MTEXT→多段线等），返回新图元表。
  ents: 文字（图元/图元表/选择集）；del: 非 nil 时删除原文字。
  说明：依赖 CAD 的 Explode 能力；个别字体/版本可能失败并跳过。
  示例: (@text:ai-text-to-geometry (ssget) T)"
  "图元表或 nil"
  "(@text:ai-text-to-geometry (ssget) T)"
  (setq lst (cond ((null ents) nil)
                  ((= (type ents) 'pickset) (pickset:to-list ents))
                  ((p:enamep ents) (list ents))
                  ((listp ents) ents)
                  (t nil)))
  (foreach e lst
    (setq typ (entity:getdxf e 0))
    (if (member typ '("TEXT" "MTEXT" "ATTRIB" "ATTDEF" "TCH_TEXT" "TCH_MTEXT"))
        (progn
          (setq objs (vl-catch-all-apply
                      'vla-explode (list (vlax-ename->vla-object e))))
          (if (not (vl-catch-all-error-p objs))
              (progn
                (foreach o (cond ((null objs) nil)
                                 ((listp objs) objs)
                                 ((= 'SAFEARRAY (type objs)) (vlax-safearray->list objs))
                                 (t (list objs)))
                  (setq res (cons (vlax-vla-object->ename o) res)))
                (if del (vl-catch-all-apply 'entdel (list e))))))))
  (if res
      (princ (strcat "\n已转换 " (itoa (length res)) " 个图元。"))
      (princ "\n没有可转换的文字（或该 CAD 不支持文字炸开）。"))
  (reverse res))

(defun @text:text-to-geometry (/ ss)
  "交互：选择文字并炸成几何图元（询问是否删除原文字）。"
  "图元表或 nil"
  "(@text:text-to-geometry)"
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))
  (if ss
      (@text:ai-text-to-geometry ss
                                 (= "Y" (strcase (getstring "\n删除原文字? [Y/N] <N>: "))))))


(defun @text:ai-geometry-to-text (ents h layer / e typ area len pt res b)
  "AI 入口：把图元信息写成文字（闭合线→面积，线/弧→长度），返回文字图元表。
  ents: 图元/图元表/选择集；h: 字高（nil 取 2.5×比例）；layer: 图层（nil 当前层）。
  示例: (@text:ai-geometry-to-text (ssget) nil nil)"
  "图元表或 nil"
  "(@text:ai-geometry-to-text (ssget) nil nil)"
  (setq h (if (numberp h) h 2.5)
        lay (if (and layer (/= layer "")) layer (getvar "clayer")))
  (foreach e (cond ((null ents) nil)
                   ((= (type ents) 'pickset) (pickset:to-list ents))
                   ((p:enamep ents) (list ents))
                   ((listp ents) ents)
                   (t nil))
    (setq typ (entity:getdxf e 0))
    (setq b (vl-catch-all-apply 'entity:getbox (list e 0)))
    (if (or (null b) (vl-catch-all-error-p b))
        (setq pt nil)
        (setq pt (list (/ (+ (car (car b)) (car (cadr b))) 2.0)
                       (/ (+ (cadr (car b)) (cadr (cadr b))) 2.0)
                       0.0)))
    (setq area (vl-catch-all-apply 'vla-get-area (list (vlax-ename->vla-object e))))
    (setq len (vl-catch-all-apply 'vla-get-length (list (vlax-ename->vla-object e))))
    (if pt
        (cond
          ((and (numberp area) (> area 0.0))
           (setq res (cons (entity:make-text
                            (strcat "A=" (rtos area 2 0))
                            pt h 0.0 1.0 0.0 "M")
                           res)))
          ((and (numberp len) (> len 0.0))
           (setq res (cons (entity:make-text
                            (strcat "L=" (rtos len 2 0))
                            pt h 0.0 1.0 0.0 "M")
                           res))))))
  (if res (foreach x res (entity:putdxf x 8 lay)))
  (reverse res))

(defun @text:geometry-to-text (/ ss h)
  "交互：选图元，把面积/长度写在图元中心。"
  "图元表或 nil"
  "(@text:geometry-to-text)"
  (setq ss (ssget))
  (if ss
      (progn
        (setq h (getreal "\n字高 <2.5>: "))
        (@text:ai-geometry-to-text ss h nil))))


(defun c:text2geom () "文字转图元。" (@text:text-to-geometry) (princ))
(defun c:geom2txt () "图元转文字（面积/长度）。" (@text:geometry-to-text) (princ))

(princ)

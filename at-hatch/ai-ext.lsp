;; ai-ext.lsp — 动态填充比例（SLdesign P1）
(vl-load-com)

(defun at-hatch:ai-hatch-scale (ents scale / lst e n)
  "AI 入口：批量设置填充图案比例（41 组码），返回修改数。
ents: 填充图元/选择集；scale: 比例（>0）。"
  "整数"
  "(at-hatch:ai-hatch-scale (pickset:to-list (ssget)) 2.0)"
  (setq lst (cond
              ((= 'pickset (type ents)) (pickset:to-list ents))
              ((= 'ename (type ents)) (list ents))
              ((listp ents) ents)
              (t nil)))
  (if (or (null lst) (not (numberp scale)) (<= scale 0.0))
      (progn (princ "\n填充图元或比例无效。") 0)
      (progn
        (setq n 0)
        (foreach e lst
          (if (= "HATCH" (entity:getdxf e 0))
              (if (entity:putdxf e 41 scale)
                  (progn
                    (vl-catch-all-apply 'vla-evaluate
                                        (list (vlax-ename->vla-object e)))
                    (setq n (1+ n))))))
        (princ (strcat "\n填充比例设为 " (rtos scale 2 3)
                       "，" (itoa n) " 个填充。"))
        n)))

(defun at-hatch:hatch-scale (/ ents s n)
  "交互入口：批量修改填充图案比例。"
  "整数"
  "(at-hatch:hatch-scale)"
  (if (setq ents (ssget '((0 . "HATCH"))))
      (progn
        (setq s (getreal "\n填充比例 <2.0>: "))
        (setq n (at-hatch:ai-hatch-scale
                  (pickset:to-list ents)
                  (if (numberp s) s 2.0)))
        n)
      (progn (princ "\n未选择填充。") 0)))

(defun c:hscale ()
  "命令入口：动态填充比例。"
  (at-hatch:hatch-scale)
  (princ))

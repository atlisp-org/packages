;;; ============================================================
;;; at-session/seal.lsp — 图纸保护（复现 iMini 图纸加密：背景 SOLID + 图层锁）
;;; 说明：这不是文件加密，只是"防误改"：把所有图层锁定，并铺一张
;;;       位于锁定层上的 SOLID 遮罩；解锁后即可继续编辑。
;;; AI 入口：at-session:ai-seal-drawing / at-session:ai-unseal-drawing
;;; ============================================================

(@:add-menus
  '(("批处理"
     ("图纸保护(锁定)" "(at-session:seal-drawing)")
     ("解除图纸保护" "(at-session:unseal-drawing)"))))

(defun at-session:extents (/ ss i e b minx miny maxx maxy)
  "内部：计算全图范围 (minx miny maxx maxy)，无实体返回 nil。"
  "四点表或 nil"
  "(at-session:extents)"
  (setq ss (ssget "X"))
  (if (null ss)
      nil
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq e (ssname ss i)
                b (vl-catch-all-apply 'entity:getbox (list e 0)))
          (if (and b (listp b) (= (length b) 2))
              (progn
                (setq minx (if minx (min minx (car (car b))) (car (car b)))
                      miny (if miny (min miny (cadr (car b))) (cadr (car b)))
                      maxx (if maxx (max maxx (car (cadr b))) (car (cadr b)))
                      maxy (if maxy (max maxy (cadr (cadr b))) (cadr (cadr b))))))
          (setq i (1+ i)))
        (if minx (list minx miny maxx maxy) nil))))

(defun at-session:seal-layer (/ lays lay)
  "内部：取/建保护层 SEAL（锁定、颜色 8）。"
  "图层名或 nil"
  "(at-session:seal-layer)"
  (setq lays (vla-get-layers (vla-get-activedocument (vlax-get-acad-object))))
  (setq lay (vl-catch-all-apply 'vla-item (list lays "SEAL")))
  (if (vl-catch-all-error-p lay)
      (setq lay (vla-add lays "SEAL")))
  (if (not (vl-catch-all-error-p lay))
      (progn
        (vl-catch-all-apply 'vla-put-color (list lay 8))
        "SEAL")
      nil))

(defun at-session:ai-seal-drawing (pad / ext lay pl h)
  "AI 入口：图纸保护——全图铺 SOLID 遮罩并把所有图层锁定，返回图元表。
  pad: 遮罩外扩距离（mm，缺省 1000）。解除用 at-session:ai-unseal-drawing。
  示例: (at-session:ai-seal-drawing 1000)"
  "图元表或 nil"
  "(at-session:ai-seal-drawing 1000)"
  (setq ext (at-session:extents))
  (cond
    ((null ext) (princ "\n图形中没有实体，无需保护。") nil)
    (t
     (or pad (setq pad 1000.0))
     (setq lay (at-session:seal-layer))
     (if (null lay) nil
         (progn
           (setq pl (entity:make-lwpolyline
                     (list (list (- (nth 0 ext) pad) (- (nth 1 ext) pad))
                           (list (+ (nth 2 ext) pad) (- (nth 1 ext) pad))
                           (list (+ (nth 2 ext) pad) (+ (nth 3 ext) pad))
                           (list (- (nth 0 ext) pad) (+ (nth 3 ext) pad)))
                     nil 0 1 0))
           (entity:putdxf pl 70 1)
           (entity:putdxf pl 8 lay)
           (setq h (vl-catch-all-apply
                    'vla-addhatch
                    (list (std:model-space) 0 "SOLID" :vlax-false)))
           (if (vl-catch-all-error-p h)
               nil
               (progn
                 (vl-catch-all-apply 'vla-appendouterloop
                                     (list h (vla:objarray
                                              (list (vlax-ename->vla-object pl)))))
                 (vl-catch-all-apply 'vla-evaluate (list h))
                 (vl-catch-all-apply 'vla-put-layer (list h lay))
                 (at-session:lock-all-layers)
                 (princ (strcat "\n图纸已保护：所有图层已锁定，遮罩在 " lay " 层。"))
                 (list pl (vlax-vla-object->ename h)))))))))

(defun at-session:lock-all-layers (/ lays)
  "内部：锁定全部图层。"
  "T"
  "(at-session:lock-all-layers)"
  (vlax-for lays (vla-get-layers (vla-get-activedocument (vlax-get-acad-object)))
    (vl-catch-all-apply 'vla-put-lock (list lays :vlax-true)))
  T)

(defun at-session:unlock-all-layers (/ lays)
  "内部：解锁全部图层。"
  "T"
  "(at-session:unlock-all-layers)"
  (vlax-for lays (vla-get-layers (vla-get-activedocument (vlax-get-acad-object)))
    (vl-catch-all-apply 'vla-put-lock (list lays :vlax-false)))
  T)

(defun at-session:ai-unseal-drawing (/ ss i e res lays lay)
  "AI 入口：解除图纸保护（删除 SEAL 层上的遮罩并解锁全部图层），返回删除的图元表。
  示例: (at-session:ai-unseal-drawing)"
  "图元表或 nil"
  "(at-session:ai-unseal-drawing)"
  (at-session:unlock-all-layers)
  (setq ss (ssget "X" '((8 . "SEAL"))))
  (if ss
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq e (ssname ss i))
          (if (not (vl-catch-all-error-p
                    (vl-catch-all-apply 'entdel (list e))))
              (setq res (cons e res)))
          (setq i (1+ i)))
        (setq lays (vla-get-layers (vla-get-activedocument (vlax-get-acad-object))))
        (setq lay (vl-catch-all-apply 'vla-item (list lays "SEAL")))
        (if (not (vl-catch-all-error-p lay))
            (vl-catch-all-apply 'vla-delete (list lay)))
        (princ "\n图纸保护已解除。"))
      (progn
        (at-session:unlock-all-layers)
        (princ "\n没有找到保护遮罩，已解锁全部图层。")))
  (reverse res))

(defun at-session:seal-drawing (/ pad)
  "交互：图纸保护（锁定全部图层 + SOLID 遮罩）。"
  "图元表或 nil"
  "(at-session:seal-drawing)"
  (setq pad (getreal "\n遮罩外扩距离 <1000>: "))
  (at-session:ai-seal-drawing pad))

(defun at-session:unseal-drawing ()
  "交互：解除图纸保护。"
  "图元表或 nil"
  "(at-session:unseal-drawing)"
  (at-session:ai-unseal-drawing))


(defun c:seal () "图纸保护（全图层锁定 + SOLID 遮罩）。" (at-session:seal-drawing) (princ))
(defun c:unseal () "解除图纸保护。" (at-session:unseal-drawing) (princ))

(princ)

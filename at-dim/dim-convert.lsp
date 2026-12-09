;; dim-convert.lsp — 对齐标注转线性（转角）标注
;; 原位改 70/50，失败时按原 DXF 重建；保留图层/样式/颜色/线宽/文字覆盖/文字位置。
(vl-load-com)

(defun at-dim:dim-aligned-p (en / d)
  "判断图元是否为对齐标注（DIMENSION 且 70 低 3 位 = 1）。"
  "T 或 nil"
  "(at-dim:dim-aligned-p (car (entsel)))"
  (and en
       (setq d (entget en))
       (= "DIMENSION" (cdr (assoc 0 d)))
       (= 1 (logand 7 (if (cdr (assoc 70 d)) (cdr (assoc 70 d)) 0)))))

(defun at-dim:dim-convert-angle (en mode ang / d p13 p14 dx dy)
  "计算转换后的标注线角度（弧度）。ang 为数值时优先；否则按 mode 取 0/90°。"
  "角度(弧度)"
  "(at-dim:dim-convert-angle en \"auto\" nil)"
  (setq mode (if mode (strcase mode T) "auto"))
  (cond
    ((numberp ang) ang)
    ((= mode "horizontal") 0.0)
    ((= mode "vertical") (/ pi 2.0))
    (t
     (setq d (entget en)
           p13 (cdr (assoc 13 d))
           p14 (cdr (assoc 14 d))
           dx (abs (- (car p14) (car p13)))
           dy (abs (- (cadr p14) (cadr p13))))
     (if (>= dx dy) 0.0 (/ pi 2.0)))))
(defun at-dim:dim-set-rotated (d ang / old70 new70)
  "把 DXF 表 d 改成旋转标注：清 70 低 3 位、写 50、补 AcDbRotatedDimension。"
  "新的 DXF 表"
  "(at-dim:dim-set-rotated (entget en) 0.0)"
  (setq old70 (if (cdr (assoc 70 d)) (cdr (assoc 70 d)) 0)
        new70 (- old70 (logand 7 old70)))
  (setq d (if (assoc 70 d)
              (subst (cons 70 new70) (assoc 70 d) d)
              (append d (list (cons 70 new70)))))
  (setq d (if (assoc 50 d)
              (subst (cons 50 ang) (assoc 50 d) d)
              (append d (list (cons 50 ang)))))
  (if (not (member '(100 . "AcDbRotatedDimension") d))
      (setq d (append d (list '(100 . "AcDbRotatedDimension")))))
  d)

(defun at-dim:dim-rebuild (en d / nd ne)
  "按 DXF 表重建标注并删除原图元。返回新 ename 或 nil。"
  "ename 或 nil"
  "(at-dim:dim-rebuild en d)"
  (setq nd (vl-remove-if
             (function
              (lambda (x)
                (member (car x) '(-1 5 330 360 102))))
             d))
  (if (setq ne (entmakex nd))
      (progn (entdel en) ne)))

(defun at-dim:dim-convert-one (en ang / d nd ne m expect)
  "把一个对齐标注原位转换为旋转标注。返回 inplace / rebuilt / nil。"
  "符号或 nil"
  "(at-dim:dim-convert-one en 0.0)"
  (setq d (at-dim:dim-set-rotated (entget en) ang))
  (setq expect (abs (+ (* (cos ang) (- (car (cdr (assoc 14 d)))
                                       (car (cdr (assoc 13 d)))))
                       (* (sin ang) (- (cadr (cdr (assoc 14 d)))
                                       (cadr (cdr (assoc 13 d))))))))
  (if (entmod d)
      (progn
        (entupd en)
        (setq m (vl-catch-all-apply
                  (function (lambda () (vla-get-Measurement (e2o en))))))
        (if (and (not (vl-catch-all-error-p m))
                 (numberp m)
                 (equal m expect 1e-6))
            'inplace
            (if (at-dim:dim-rebuild en d) 'rebuilt nil)))
      (if (at-dim:dim-rebuild en d) 'rebuilt nil)))

(defun at-dim:ai-dim-aligned->rotated (dims mode ang / en r ok skip rebuild)
  "AI 入口：批量把对齐标注原位转换为线性/转角标注。
dims: ename 列表或选择集；mode: \"auto\"/\"horizontal\"/\"vertical\"；ang: 弧度，优先。
返回 (转换数 跳过数 重建数)。"
  "list"
  "(at-dim:ai-dim-aligned->rotated (pickset:to-list (ssget)) \"auto\" nil)"
  (setq mode (if mode (strcase mode T) "auto"))
  (if (and dims (not (listp dims)))
      (setq dims (pickset:to-list dims)))
  (setq ok 0 skip 0 rebuild 0)
  (foreach en (if (listp dims) dims nil)
    (if (at-dim:dim-aligned-p en)
        (progn
          (setq r (at-dim:dim-convert-one
                    en (at-dim:dim-convert-angle en mode ang)))
          (cond
            ((eq r 'inplace) (setq ok (1+ ok)))
            ((eq r 'rebuilt) (setq ok (1+ ok) rebuild (1+ rebuild)))
            (t (setq skip (1+ skip)))))
        (setq skip (1+ skip))))
  (princ (strcat "\n对齐标注转线性：转换 " (itoa ok)
                 " 个（重建 " (itoa rebuild) "），跳过 " (itoa skip) " 个。"))
  (list ok skip rebuild))

(defun at-dim:dim-aligned->rotated (/ ss mode)
  "交互入口：选择对齐标注，按自动/水平/垂直转换为线性标注。"
  "转换结果列表"
  "(at-dim:dim-aligned->rotated)"
  (@:prompt "把对齐标注转换为线性(转角)标注，保留图层/样式/文字。")
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (initget "Auto Horizontal Vertical")
        (setq mode (getkword "\n方向 [自动(A)/水平(H)/垂直(V)] <自动>: "))
        (if (null mode) (setq mode "Auto"))
        (at-dim:ai-dim-aligned->rotated
          (pickset:to-list ss) (strcase mode) nil))
      (progn (princ "\n未选择标注。") nil)))

(defun c:dim2rot ()
  "命令入口：对齐标注转线性标注。"
  (at-dim:dim-aligned->rotated)
  (princ))

;;; ============================================================
;;; at-color/color-mode.lsp — 颜色模式互转与出图换色
;;; 复现 SLdesign `alldwg:cotorgb` / `rgbtoco` / `ch-rgb` / `sl-saohuang`
;;; AI 入口：at-color:ai-color-mode
;;; 命令：C:CH-RGB / C:CH-ACI / C:CH-PRINT
;;; ============================================================
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null color:aci2rgb) (require 'color:*))

(@:add-menus
 '(("颜色"
    ("转真彩色" "(at-color:to-rgb)")
    ("转索引色" "(at-color:to-aci)")
    ("出图换色" "(at-color:print-colors)"))))

;;; ---------------------------------------------------------------
;;; 内部
;;; ---------------------------------------------------------------

(defun at-color:mode-ents (ents)
  "内部：统一为图元列表，nil 表示全图。"
  "ename 列表"
  "(at-color:mode-ents nil)"
  (cond
    ((null ents) (pickset:to-list (ssget "_X")))
    ((eq 'pickset (type ents)) (pickset:to-list ents))
    ((p:enamep ents) (list ents))
    ((listp ents) (vl-remove-if-not 'p:enamep ents))))

(defun at-color:del-420 (e / d)
  "内部：删除图元的真彩色组码 420（回到索引色）。"
  "T 或 nil"
  "(at-color:del-420 (car (entsel)))"
  (setq d (entget e))
  (if (assoc 420 d)
      (progn
        (setq d (vl-remove-if (function (lambda (x) (= 420 (car x)))) d))
        (if (entmod d) (progn (entupd e) t) nil))
      t))

(defun at-color:luminance (rgb)
  "内部：RGB 亮度（0~255）。"
  "Real"
  "(at-color:luminance '(255 255 0))"
  (if (and rgb (numberp (car rgb)))
      (+ (* 0.299 (car rgb)) (* 0.587 (cadr rgb)) (* 0.114 (caddr rgb)))
      0.0))

(defun at-color:to-aci-one (e / tc aci)
  "内部：单个图元真彩色 -> 索引色。"
  "T 或 nil"
  "(at-color:to-aci-one (car (entsel)))"
  (setq tc (entity:getdxf e 420))
  (cond
    ((null tc) nil)
    (t
     (setq aci (vl-catch-all-apply 'color:truecolor2aci (list tc)))
     (if (vl-catch-all-error-p aci) (setq aci nil))
     (if (and (numberp aci) (> aci 0))
         (entity:putdxf e 62 aci))
     (at-color:del-420 e))))

(defun at-color:to-rgb-one (e / aci rgb)
  "内部：单个图元索引色 -> 真彩色。"
  "T 或 nil"
  "(at-color:to-rgb-one (car (entsel)))"
  (setq aci (entity:getdxf e 62))
  (cond
    ((or (null aci) (not (numberp aci)) (>= aci 256)) nil)
    (t
     (setq rgb (vl-catch-all-apply 'color:aci2rgb (list aci)))
     (if (or (vl-catch-all-error-p rgb) (null rgb) (null (caddr rgb)))
         nil
         (progn
           (entity:putdxf e 420 (+ (* 65536 (fix (car rgb)))
                                   (* 256 (fix (cadr rgb)))
                                   (fix (caddr rgb))))
           t)))))

(defun at-color:print-one (e / aci rgb lum)
  "内部：单个图元出图换色（浅色 -> 7 号）。"
  "T 或 nil"
  "(at-color:print-one (car (entsel)))"
  (setq aci (entity:getdxf e 62))
  (cond
    ((or (null aci) (not (numberp aci)) (>= aci 256)) nil)
    ((member aci '(2 9 250 251 252 253 254 255))
     (entity:putdxf e 62 7)
     (at-color:del-420 e)
     t)
    (t
     (setq rgb (vl-catch-all-apply 'color:aci2rgb (list aci)))
     (if (or (vl-catch-all-error-p rgb) (null rgb) (null (caddr rgb)))
         nil
         (progn
           (setq lum (at-color:luminance rgb))
           (if (> lum 200.0)
               (progn (entity:putdxf e 62 7) (at-color:del-420 e) t)
               nil))))))

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun at-color:ai-color-mode (ents mode / n e tcn)
  "AI 入口：批量转换颜色模式，返回处理个数。
  ents: 图元或选择集（nil 表示全图）；
  mode: \"aci\" 真彩色->索引色 / \"rgb\" 索引色->真彩色 /
        \"print\" 出图换色（浅色与高亮色统一改为 7 号，便于白纸打印）。
  示例: (at-color:ai-color-mode nil \"print\")"
  "Int"
  "(at-color:ai-color-mode nil \"aci\")"
  (setq ents (at-color:mode-ents ents)
        mode (strcase (if (eq 'str (type mode)) mode "ACI"))
        n 0)
  (foreach e ents
    (setq tcn (cond
                ((= mode "RGB") (at-color:to-rgb-one e))
                ((= mode "PRINT") (at-color:print-one e))
                (t (at-color:to-aci-one e))))
    (if tcn (setq n (1+ n))))
  n)

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-color:to-rgb (/ n)
  "交互入口：把选中图元（或全图）的索引色转为真彩色。"
  "Int"
  "(at-color:to-rgb)"
  (setq n (at-color:ai-color-mode (ssget) "rgb"))
  (princ (strcat "\n已转换 " (itoa n) " 个图元为真彩色。"))
  n)

(defun at-color:to-aci (/ n)
  "交互入口：把选中图元（或全图）的真彩色转为索引色。"
  "Int"
  "(at-color:to-aci)"
  (setq n (at-color:ai-color-mode (ssget) "aci"))
  (princ (strcat "\n已转换 " (itoa n) " 个图元的颜色为索引色。"))
  n)

(defun at-color:print-colors (/ n)
  "交互入口：出图换色（浅色/高亮色改为 7 号）。"
  "Int"
  "(at-color:print-colors)"
  (setq n (at-color:ai-color-mode (ssget) "print"))
  (princ (strcat "\n已处理 " (itoa n) " 个图元的颜色。"))
  n)

(defun c:ch-rgb () "命令入口：转真彩色。" (at-color:to-rgb) (princ))
(defun c:ch-aci () "命令入口：转索引色。" (at-color:to-aci) (princ))
(defun c:ch-print () "命令入口：出图换色。" (at-color:print-colors) (princ))

(princ)

;; ai-ext.lsp — 标准线型名映射 / 动态线型比例（SLdesign P1）
(vl-load-com)

(defun at-linetype:ai-std-name (name / n)
  "把中文/别名映射为标准线型名；未知返回原串。"
  "线型名"
  "(at-linetype:ai-std-name \"虚线\")"
  (setq n (strcase (vl-string-trim " \t" (if name name ""))))
  (cond
    ((member n '("实线" "SOLID" "CONTINUOUS" "CONT")) "Continuous")
    ((member n '("虚线" "DASH" "DASHED" "HIDDEN" "隐藏线")) "DASHED")
    ((member n '("点划线" "DASHDOT" "CENTER" "中心线")) "DASHDOT")
    ((member n '("双点划线" "DIVIDE" "PHANTOM" "双点线")) "DIVIDE")
    ((member n '("点线" "DOT" "DOTTED")) "DOT")
    ((member n '("边界线" "BORDER")) "BORDER")
    (t (if name name "Continuous"))))

(defun at-linetype:ai-apply-ltype (ents name / lt lst n)
  "AI 入口：把图元线型设为标准/别名的线型，返回修改数。
线型未加载时尝试从 acad.lin 加载一次，失败返回 0。"
  "整数"
  "(at-linetype:ai-apply-ltype (pickset:to-list (ssget)) \"虚线\")"
  (setq lt (at-linetype:ai-std-name name))
  (if (not (entity:ltype-exists lt))
      (progn
        (at-linetype:check-ltype lt (findfile "acad.lin"))
        (at-linetype:check-ltype lt (findfile "acadiso.lin"))))
  (if (not (entity:ltype-exists lt))
      (progn (princ (strcat "\n线型不可用: " lt)) 0)
      (progn
        (setq lst (if (= 'pickset (type ents)) (pickset:to-list ents) ents))
        (setq n (at-linetype:apply-ltype lst lt))
        (princ (strcat "\n已设置线型 " lt "，" (itoa n) " 个图元。"))
        n)))

(defun at-linetype:ai-lt-scale (ents scale / lst n)
  "AI 入口：批量设置图元线型比例（48 组码），返回修改数。"
  "整数"
  "(at-linetype:ai-lt-scale (pickset:to-list (ssget)) 0.5)"
  (setq lst (if (= 'pickset (type ents)) (pickset:to-list ents) ents))
  (if (or (null lst) (not (numberp scale)) (<= scale 0.0))
      (progn (princ "\n图元或比例无效。") 0)
      (progn
        (setq n 0)
        (foreach e lst
          (if (entity:putdxf e 48 scale)
              (setq n (1+ n))))
        (princ (strcat "\n线型比例设为 " (rtos scale 2 3)
                       "，" (itoa n) " 个图元。"))
        n)))

(defun at-linetype:std-ltype (/ ents name n)
  "交互入口：把选中图元改为标准线型。"
  "整数"
  "(at-linetype:std-ltype)"
  (if (setq ents (ssget))
      (progn
        (setq name (getstring "\n线型名（实线/虚线/点划线/双点划线/中心线）: "))
        (setq n (at-linetype:ai-apply-ltype (pickset:to-list ents) name))
        n)
      (progn (princ "\n未选择图元。") 0)))

(defun at-linetype:lt-scale (/ ents s n)
  "交互入口：批量设置线型比例。"
  "整数"
  "(at-linetype:lt-scale)"
  (if (setq ents (ssget))
      (progn
        (setq s (getreal "\n线型比例 <0.5>: "))
        (setq n (at-linetype:ai-lt-scale
                  (pickset:to-list ents)
                  (if (numberp s) s 0.5)))
        n)
      (progn (princ "\n未选择图元。") 0)))

(defun c:stdlt () "命令入口：标准线型映射。" (at-linetype:std-ltype) (princ))
(defun c:ltscale () "命令入口：批量线型比例。" (at-linetype:lt-scale) (princ))

;; smart-line.lsp — 智能绘线（角度/线长/曲线切换，SLdesign P1）
(vl-load-com)

(defun at-edit:ai-smart-line (p1 ang len curved layer / p2 e)
  "AI 入口：按角度与长度画线；curved 非 nil 时画带凸度的曲线段。
p1: 起点；ang: 弧度；len: 长度；curved: 曲线开关；layer: 图层（nil 当前）。
返回 ename 或 nil。"
  "ename 或 nil"
  "(at-edit:ai-smart-line '(0 0) 0.0 1000 nil nil)"
  (if (or (null p1) (not (numberp ang)) (not (numberp len)) (<= len 0.0))
      (progn (princ "\n起点/角度/长度无效。") nil)
      (progn
        (setq p2 (polar p1 ang len))
        (if curved
            (setq e (entity:make-lwpolyline
                      (list (list (car p1) (cadr p1))
                            (list (car p2) (cadr p2)))
                      (list (at-edit:tan (/ pi 8.0)) 0.0) 0 0 nil))
            (setq e (entity:make-line
                      (list (car p1) (cadr p1) 0.0)
                      (list (car p2) (cadr p2) 0.0))))
        (if e
            (progn
              (if (and (= 'str (type layer)) (/= layer ""))
                  (entity:putdxf e 8 layer))
              e)
            nil))))

(defun at-edit:smart-line (/ p1 ang len kw layer)
  "交互入口：智能绘线（角度/线长/直线或曲线）。"
  "ename 或 nil"
  "(at-edit:smart-line)"
  (if (setq p1 (getpoint "\n起点: "))
      (progn
        (setq ang (getangle p1 "\n角度: "))
        (setq len (getdist p1 "\n长度: "))
        (initget "Line Arc")
        (setq kw (getkword "\n类型 [直线(L)/曲线(A)] <直线>: "))
        (setq layer (getstring "\n图层 <当前>: "))
        (if (= layer "") (setq layer nil))
        (at-edit:ai-smart-line p1 (if (numberp ang) ang 0.0)
                               (if (numberp len) len 1000.0)
                               (= kw "Arc") layer))
      (progn (princ "\n未取起点。") nil)))

(defun c:smartline ()
  "命令入口：智能绘线。"
  (at-edit:smart-line)
  (princ))

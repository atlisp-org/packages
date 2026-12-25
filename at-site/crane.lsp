;;; at-site/crane.lsp — 塔吊（基础/覆盖圆/臂/编号）

(defun at-site:ai-tower-crane (pt radius opts / layer ang id h base circle arm label tx ty)
  "AI 入口：绘制塔吊平面示意（基础矩形 + 覆盖圆 + 臂线 + 编号文字）。
pt: 塔吊中心点，radius: 回转覆盖半径(mm，须 >0)，opts 字符串键：arm-angle（度，默认 0）、
id（编号，默认 TC-01）、layer（默认 SITE-CRANE）、block-size（基础边长，默认 6000）。
返回 ((\"base\" . ename) (\"circle\" . ename) (\"arm\" . ename) (\"label\" . ename))；失败 nil。"
  "alist 或 nil"
  "(at-site:ai-tower-crane '(0 0 0) 50000 '((\"id\" . \"TC-01\")))"
  (cond
    ((or (null pt) (null radius) (not (numberp radius)) (<= radius 0)) nil)
    (t
     (setq layer (at-site:--opt opts "layer" *at-site:layer-crane*)
           ang (* pi (/ (at-site:--opt opts "arm-angle" 0.0) 180.0))
           id (at-site:--opt opts "id" "TC-01")
           h (at-site:--opt opts "block-size" 6000.0))
     (at-site:--ensure-layer layer 1)
     (setq base (at-site:--poly (at-site:--rect-pts pt h h) T layer)
           circle (at-site:--circle pt radius layer)
           arm (at-site:--line pt
                               (list (+ (car pt) (* radius (cos ang)))
                                     (+ (cadr pt) (* radius (sin ang))) 0.0)
                               layer)
           tx (+ (car pt) (if (> h 0) (/ h 2.0) 0.0))
           ty (+ (cadr pt) (if (> h 0) (/ h 2.0) 0.0))
           label (at-site:--text (list tx ty 0.0) 500 (vl-princ-to-string id) layer))
     (list (cons "base" base) (cons "circle" circle)
           (cons "arm" arm) (cons "label" label)))))

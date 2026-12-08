;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-dim/dim-extra.lsp — 标注附加工具（贱人工具箱缺口）
;; 选字注释 / 多点注释 / 设定原点 / 标注外形 / 用字标线 / 下料标注
;; 值改EQ / 固定值 / 缩放值 / 解除关联 / 值加填充 / 值加外框 / 改值颜色 / 改值字高
;; AI 入口统一 at-dim:ai-*，无交互、失败返回 nil，只用 princ 提示。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null entity:make-line) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null entity:getbox) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null pickset:from-list) (require 'pickset:*))
(if (null p:enamep) (require 'p:*))
(if (null string:numberp) (require 'string:*))

(@:add-menus
  '(("标注2"
     ("选字注释" "(at-dim:text-leader)")
     ("多点注释" "(at-dim:multi-note)")
     ("设定原点" "(at-dim:set-origin)")
     ("标注外形" "(at-dim:dim-outline)")
     ("用字标线" "(at-dim:line-length-text)")
     ("下料标注" "(at-dim:cut-dim)")
     ("值改EQ" "(at-dim:dim-eq)")
     ("固定值" "(at-dim:dim-fix)")
     ("缩放值" "(at-dim:dim-scale)")
     ("解除关联" "(at-dim:dim-dissociate)")
     ("值加填充" "(at-dim:dim-mask)")
     ("值加外框" "(at-dim:dim-frame)")
     ("改值颜色" "(at-dim:dim-text-color)")
     ("改值字高" "(at-dim:dim-text-height)"))))

;;; ---------------------------------------------------------------
;;; 公共辅助
;;; ---------------------------------------------------------------

(defun at-dim:extra-mktext (str pt h ang layer / tn)
  "建单行文字并设置图层，返回 ename（失败 nil）。"
  "ename 或 nil"
  "(at-dim:extra-mktext \"12.5\" '(0.0 0.0 0.0) 2.5 0.0 \"0\")"
  (setq tn (entity:make-text str (at-dim:pt3 pt) h ang 0.8 0.0 "MB"))
  (if (and tn layer) (entity:putdxf tn 8 layer))
  tn)

(defun at-dim:extra-rect (p1 p2 layer / x1 y1 x2 y2 r)
  "以两点为对角画闭合矩形（LWPOLYLINE），返回 ename（失败 nil）。"
  "ename 或 nil"
  "(at-dim:extra-rect '(0.0 0.0) '(10.0 5.0) \"0\")"
  (setq x1 (min (car p1) (car p2))
        y1 (min (cadr p1) (cadr p2))
        x2 (max (car p1) (car p2))
        y2 (max (cadr p1) (cadr p2)))
  (if layer (at-dim:ensure-layer layer))
  (setq r (entmakex (list '(0 . "LWPOLYLINE")
                          '(100 . "AcDbEntity")
                          (cons 8 (if layer layer (getvar "CLAYER")))
                          '(100 . "AcDbPolyline")
                          '(90 . 4)
                          '(70 . 1)
                          (cons 10 (list x1 y1))
                          (cons 10 (list x2 y1))
                          (cons 10 (list x2 y2))
                          (cons 10 (list x1 y2)))))
  r)

(defun at-dim:extra-wipeout (plist layer / p1 p2 p3 p4 res)
  "按 4 个角点建 WIPEOUT（entmake 失败时退回 _.WIPEOUT 命令），返回 ename。"
  "ename 或 nil"
  "(at-dim:extra-wipeout '((0 0) (10 0) (10 5) (0 5)) \"0\")"
  (setq p1 (at-dim:pt3 (car plist))
        p2 (at-dim:pt3 (cadr plist))
        p3 (at-dim:pt3 (caddr plist))
        p4 (at-dim:pt3 (cadddr plist)))
  (if layer (at-dim:ensure-layer layer))
  (setq res (entmakex (list '(0 . "WIPEOUT")
                            '(100 . "AcDbEntity")
                            (cons 8 (if layer layer (getvar "CLAYER")))
                            '(100 . "AcDbWipeout")
                            '(90 . 0)
                            (cons 10 p1)
                            (cons 11 (mapcar '- p2 p1))
                            (cons 12 (mapcar '- p4 p1))
                            '(70 . 1)
                            '(280 . 1)
                            '(281 . 50))))
  (if (null res)
      (progn
        (vl-cmdf "_.WIPEOUT" p1 p2 p3 p4 "")
        (setq res (entlast))
        (if (and res (/= "WIPEOUT" (at-dim:dxf res 0))) (setq res nil))
        (if (and res layer) (entity:putdxf res 8 layer))))
  res)

(defun at-dim:extra-text-pt (en / d t0 p)
  "取文字/多行文字的定位点（TEXT 对齐时取 11 组码），失败返回 nil。"
  "三维点 或 nil"
  "(at-dim:extra-text-pt (car (entsel)))"
  (setq d (entget en))
  (if d
      (progn
        (setq t0 (cdr (assoc 0 d)))
        (cond
          ((= t0 "MTEXT") (cdr (assoc 10 d)))
          ((= t0 "TEXT")
           (if (/= 0 (at-dim:dxf0 en 72))
               (setq p (cdr (assoc 11 d)))
               (setq p (cdr (assoc 10 d))))
           p)
          (t (cdr (assoc 10 d)))))))

(defun at-dim:extra-style (dim / st)
  "取标注使用的标注样式名（3 组码，缺省为当前样式）。"
  "字符串"
  "(at-dim:extra-style (car (entsel)))"
  (setq st (at-dim:dxf dim 3))
  (if (or (null st) (= st "")) (setq st (getvar "DIMSTYLE")))
  st)

(defun at-dim:extra-dimtxt (dim / st d h)
  "读标注样式的 DIMTXT（140 组码），失败返回 2.5。"
  "实数"
  "(at-dim:extra-dimtxt (car (entsel)))"
  (setq st (at-dim:extra-style dim)
        d (if st (tblsearch "DIMSTYLE" st)))
  (setq h (if d (cdr (assoc 140 d))))
  (if (and (numberp h) (> h 0)) h 2.5))

(defun at-dim:extra-measure (dim / o m)
  "取标注测量值（ActiveX Measurement，失败退回 at-dim:dim-measure）。"
  "数值 或 nil"
  "(at-dim:extra-measure (car (entsel)))"
  (setq o (vl-catch-all-apply 'vlax-ename->vla-object (list dim)))
  (if (vl-catch-all-error-p o)
      (at-dim:dim-measure dim)
      (progn
        (setq m (vl-catch-all-apply 'vla-get-Measurement (list o)))
        (if (or (vl-catch-all-error-p m) (null m))
            (at-dim:dim-measure dim)
            m))))

(defun at-dim:extra-dim-text (dim / s m)
  "取标注显示文字：1 组码覆盖值，为空时用测量值（2 位小数）。"
  "字符串"
  "(at-dim:extra-dim-text (car (entsel)))"
  (setq s (at-dim:dim-text dim))
  (if (= s "")
      (progn
        (setq m (at-dim:extra-measure dim))
        (if m (at-dim:coord-fmt m 2) ""))
      s))

(defun at-dim:extra-dim-p (en)
  "判断图元是否为 DIMENSION。"
  "t 或 nil"
  "(at-dim:extra-dim-p (car (entsel)))"
  (and en (= "DIMENSION" (at-dim:dxf en 0))))

(defun at-dim:extra-upright (a / r)
  "把文字角度归一到 (-pi/2, pi/2]，保证文字正向可读（弧度）。"
  "实数"
  "(at-dim:extra-upright 4.0) => 0.858"
  (setq r (rem a pi))
  (if (> r (/ pi 2)) (setq r (- r pi)))
  r)

;;; ---------------------------------------------------------------
;;; 1 选字注释
;;; ---------------------------------------------------------------

(defun at-dim:ai-text-leader (texts target-pt height layer / lst h res en p a s ln)
  "给每个选中的文字画引线到 target-pt（AI 入口，无交互）。
   texts: 文字 ename 列表/选择集；target-pt: 引线终点；
   height: 字高（用于让引线离开文字，nil=2.5）；layer: 引线图层（nil=当前层）。
   引线为 LINE，从文字定位点朝 target-pt 偏移 0.5 字高处起画。
   返回引线 ename 表，失败返回 nil。"
  "ename 列表 或 nil"
  "(at-dim:ai-text-leader (ssget '((0 . \"TEXT,MTEXT\"))) '(100.0 0.0 0.0) 2.5 \"引线\")"
  (setq lst (at-dim:to-ent-list texts)
        h (if (and (numberp height) (> height 0)) height 2.5))
  (cond
    ((null lst) (princ "at-dim:ai-text-leader: 没有选中文字") nil)
    ((or (null target-pt) (not (listp target-pt)))
     (princ "at-dim:ai-text-leader: target-pt 无效") nil)
    (t
     (setq res nil)
     (foreach en lst
       (setq p (at-dim:extra-text-pt en))
       (if (and p (not (equal (at-dim:pt2d p) (at-dim:pt2d target-pt) 0.000001)))
           (progn
             (setq a (angle p target-pt)
                   s (polar p a (* 0.5 h))
                   ln (at-dim:make-line s (at-dim:pt3 target-pt) layer))
             (if ln (setq res (cons ln res))))))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 2 多点注释
;;; ---------------------------------------------------------------

(defun at-dim:ai-multi-note (pts height layer prefix / h pf i pt tn res)
  "在每个点旁写编号文字 prefix+序号（AI 入口，无交互）。
   pts: 点表；height: 字高（nil=2.5）；layer: 图层（nil=当前层）；
   prefix: 编号前缀（nil/空串时用 \"P\"）。序号从 1 递增。
   返回文字 ename 表，失败返回 nil。"
  "ename 列表 或 nil"
  "(at-dim:ai-multi-note '((0.0 0.0) (10.0 0.0)) 2.5 \"注释\" \"P\")"
  (cond
    ((or (null pts) (not (listp pts)))
     (princ "at-dim:ai-multi-note: pts 无效") nil)
    (t
     (setq h (if (and (numberp height) (> height 0)) height 2.5)
           pf (if (and (eq 'str (type prefix)) (/= prefix "")) prefix "P")
           i 0
           res nil)
     (foreach pt pts
       (setq i (1+ i))
       (if (and (listp pt) (numberp (car pt)) (numberp (cadr pt)))
           (progn
             (setq tn (at-dim:extra-mktext (strcat pf (itoa i))
                                           (polar (at-dim:pt3 pt) (/ pi 4)
                                                  (* 1.5 h))
                                           h 0.0 layer))
             (if tn (setq res (cons tn res))))))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 3 设定原点
;;; ---------------------------------------------------------------

(defun at-dim:ai-set-origin (pt / p)
  "把 UCS 原点设到 pt（AI 入口，无交互）。
   等价于 command UCS Origin。返回 pt，参数无效返回 nil。"
  "三维点 或 nil"
  "(at-dim:ai-set-origin '(100.0 200.0 0.0))"
  (cond
    ((or (null pt) (not (listp pt)) (not (numberp (car pt))) (not (numberp (cadr pt))))
     (princ "at-dim:ai-set-origin: pt 无效") nil)
    (t
     (setq p (at-dim:pt3 pt))
     (command "_.UCS" "_O" "_non" p)
     (princ "\nUCS 原点已重新设定")
     p)))

;;; ---------------------------------------------------------------
;;; 4 标注外形
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-outline (curve offset layer / bb b1 b2 off x1 y1 x2 y2
                              rect dw dh res)
  "取曲线包围盒，向外偏移 offset 画矩形并标宽/高（AI 入口，无交互）。
   curve: 曲线 ename；offset: 外扩距离（nil/0 = 10 倍字高）；
   layer: 矩形图层（nil=当前层）。
   返回 (矩形 宽度标注 高度标注)，失败返回 nil。"
  "ename 列表 或 nil"
  "(at-dim:ai-dim-outline (car (entsel)) 5.0 \"0\")"
  (setq bb (if (and curve (p:enamep curve)) (entity:getbox curve 0.0)))
  (cond
    ((null bb) (princ "at-dim:ai-dim-outline: 无法取得包围盒") nil)
    (t
     (setq off (if (and (numberp offset) (> offset 0))
                   offset
                   (* 10.0 (at-dim:txt-h)))
           b1 (car bb)
           b2 (cadr bb)
           x1 (- (car b1) off)
           y1 (- (cadr b1) off)
           x2 (+ (car b2) off)
           y2 (+ (cadr b2) off))
     (setq rect (at-dim:extra-rect (list x1 y1) (list x2 y2) layer)
           res (if rect (list rect)))
     (setq dw (at-dim:make-rotated-dim
               (list x1 y2 0.0) (list x2 y2 0.0)
               (list (/ (+ x1 x2) 2.0) (+ y2 (* 0.5 off)) 0.0) 0))
     (if dw (setq res (append res (list dw))))
     (setq dh (at-dim:make-rotated-dim
               (list x1 y1 0.0) (list x1 y2 0.0)
               (list (- x1 (* 0.5 off)) (/ (+ y1 y2) 2.0) 0.0) (/ pi 2)))
     (if dh (setq res (append res (list dh))))
     res)))

;;; ---------------------------------------------------------------
;;; 5 用字标线
;;; ---------------------------------------------------------------

(defun at-dim:ai-line-length-text (lines height layer prefix / lst h pf res en
                                   d p1 p2 len mid a na txt tn)
  "在每条线的中点写「prefix+长度」（AI 入口，无交互）。
   lines: LINE ename 列表/选择集；height: 字高（nil=2.5）；
   layer: 文字图层（nil=当前层）；prefix: 前缀（nil=空）。
   文字沿线的方向书写（自动翻转保持可读），返回文字 ename 表。"
  "ename 列表 或 nil"
  "(at-dim:ai-line-length-text (ssget '((0 . \"LINE\"))) 2.5 \"尺寸\" \"L=\")"
  (setq lst (at-dim:to-ent-list lines)
        h (if (and (numberp height) (> height 0)) height 2.5)
        pf (if (eq 'str (type prefix)) prefix ""))
  (cond
    ((null lst) (princ "at-dim:ai-line-length-text: 没有选中直线") nil)
    (t
     (setq res nil)
     (foreach en lst
       (setq d (entget en))
       (if (and d (= "LINE" (cdr (assoc 0 d))))
           (progn
             (setq p1 (cdr (assoc 10 d))
                   p2 (cdr (assoc 11 d))
                   len (distance p1 p2)
                   mid (list (/ (+ (car p1) (car p2)) 2.0)
                             (/ (+ (cadr p1) (cadr p2)) 2.0) 0.0)
                   a (at-dim:extra-upright (angle p1 p2))
                   na (+ a (/ pi 2)))
             (setq txt (strcat pf (at-dim:fmt-num len))
                   tn (at-dim:extra-mktext txt (polar mid na (* 0.6 h))
                                           h a layer))
             (if tn (setq res (cons tn res))))))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 6 下料标注
;;; ---------------------------------------------------------------

(defun at-dim:ai-cut-dim (curves height layer prefix / lst h pf res en len
                          mid a na txt tn)
  "在曲线中点写「prefix L=长度」（AI 入口，无交互）。
   curves: 曲线 ename 列表/选择集（LINE/ARC/CIRCLE/LWPOLYLINE/SPLINE 等）；
   height: 字高（nil=2.5）；layer: 文字图层（nil=当前层）；
   prefix: 前缀（nil=空，如 \"C1 \"）。
   长度按曲线总长，返回文字 ename 表，失败返回 nil。"
  "ename 列表 或 nil"
  "(at-dim:ai-cut-dim (ssget) 2.5 \"下料\" \"\")"
  (setq lst (at-dim:to-ent-list curves)
        h (if (and (numberp height) (> height 0)) height 2.5)
        pf (if (eq 'str (type prefix)) prefix ""))
  (cond
    ((null lst) (princ "at-dim:ai-cut-dim: 没有选中曲线") nil)
    (t
     (setq res nil)
     (foreach en lst
       (setq len (at-dim:curve-length en))
       (if len
           (progn
             (setq mid (vl-catch-all-apply
                        'vlax-curve-getPointAtDist (list en (/ len 2.0))))
             (if (listp mid)
                 (progn
                   (setq a (at-dim:extra-upright
                            (at-dim:curve-dir en (/ len 2.0) len))
                         na (+ a (/ pi 2))
                         txt (strcat pf "L=" (at-dim:fmt-num len)))
                   (setq tn (at-dim:extra-mktext
                             txt (polar mid na (* 0.6 h)) h a layer))
                   (if tn (setq res (cons tn res))))))))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 7 值改EQ
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-eq (dims / lst res en)
  "把标注文字覆盖值改成 \"EQ\"（AI 入口，无交互）。
   dims: 标注 ename 列表/选择集。返回修改成功的 ename 表。"
  "ename 列表 或 nil"
  "(at-dim:ai-dim-eq (ssget '((0 . \"DIMENSION\"))))"
  (setq lst (at-dim:to-ent-list dims)
        res nil)
  (foreach en lst
    (if (at-dim:extra-dim-p en)
        (if (at-dim:set-dxf en 1 "EQ")
            (setq res (cons en res)))))
  (if (null res) (princ "at-dim:ai-dim-eq: 没有可修改的标注"))
  (if res (reverse res)))

;;; ---------------------------------------------------------------
;;; 8 固定值
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-fix (dims value / lst txt res en)
  "把标注文字覆盖值改成 value（AI 入口，无交互）。
   dims: 标注 ename 列表/选择集；value: 字符串或数字（数字去尾 0）。
   返回修改成功的 ename 表，参数无效返回 nil。"
  "ename 列表 或 nil"
  "(at-dim:ai-dim-fix (ssget '((0 . \"DIMENSION\"))) 1000)"
  (cond
    ((eq 'str (type value)) (setq txt value))
    ((numberp value) (setq txt (at-dim:fmt-num value)))
    (t (setq txt nil)))
  (cond
    ((or (null txt) (= txt ""))
     (princ "at-dim:ai-dim-fix: value 无效") nil)
    (t
     (setq lst (at-dim:to-ent-list dims)
           res nil)
     (foreach en lst
       (if (at-dim:extra-dim-p en)
           (if (at-dim:set-dxf en 1 txt)
               (setq res (cons en res)))))
     (if (null res) (princ "at-dim:ai-dim-fix: 没有可修改的标注"))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 9 缩放值
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-scale (dims factor digits / lst dg res en m)
  "按 factor 缩放标注测量值并写入文字覆盖值（AI 入口，无交互）。
   dims: 标注 ename 列表/选择集；factor: 缩放系数；
   digits: 小数位（nil=2）。返回修改成功的 ename 表。"
  "ename 列表 或 nil"
  "(at-dim:ai-dim-scale (ssget '((0 . \"DIMENSION\"))) 2.0 1)"
  (cond
    ((or (null dims) (not (numberp factor)) (= factor 0.0))
     (princ "at-dim:ai-dim-scale: factor 无效") nil)
    (t
     (setq lst (at-dim:to-ent-list dims)
           dg (if (and (numberp digits) (>= digits 0)) (fix digits) 2)
           res nil)
     (foreach en lst
       (if (at-dim:extra-dim-p en)
           (progn
             (setq m (at-dim:extra-measure en))
             (if (and m (numberp m))
                 (if (at-dim:set-dxf en 1
                                    (at-dim:coord-fmt (* m factor) dg))
                     (setq res (cons en res)))))))
     (if (null res) (princ "at-dim:ai-dim-scale: 没有可修改的标注"))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 10 解除关联
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-dissociate (dims / lst res en)
  "用 _.DIMDISASSOCIATE 解除标注关联（AI 入口，无交互）。
   dims: 标注 ename 列表/选择集。
   注意：该命令按选择集整体执行，返回仍存活的标注表（无法逐条判定成败）。"
  "ename 列表 或 nil"
  "(at-dim:ai-dim-dissociate (ssget '((0 . \"DIMENSION\"))))"
  (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims)))
  (cond
    ((null lst) (princ "at-dim:ai-dim-dissociate: 没有选中标注") nil)
    (t
     (command "_.DIMDISASSOCIATE" (pickset:from-list lst) "")
     (setq res nil)
     (foreach en lst
       (if (entget en) (setq res (cons en res))))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 11 值加填充
;;; ---------------------------------------------------------------

(defun at-dim:text-box-size (en / txt h st tmp bb)
  "按标注文字内容/字高/样式实测文字包围盒，返回 (宽 高)；失败用估算。"
  "list"
  "(at-dim:text-box-size (car (entsel)))"
  (setq txt (at-dim:extra-dim-text en)
        h (at-dim:extra-dimtxt en)
        st (at-dim:dxf en 3))
  (setq tmp (entmakex (list '(0 . "TEXT") '(10 0.0 0.0 0.0)
                            (cons 1 (if (eq 'str (type txt)) txt ""))
                            (cons 40 h)
                            (if (eq 'str (type st)) (cons 7 st) '(7 . "Standard")))))
  (if tmp
      (progn
        (setq bb (vl-catch-all-apply 'textbox (list (entget tmp))))
        (entdel tmp)
        (if (and bb (not (vl-catch-all-error-p bb)) (listp bb))
            (list (- (car (cadr bb)) (car (car bb)))
                  (- (cadr (cadr bb)) (cadr (car bb))))
            (list (* (max 2 (strlen (if (eq 'str (type txt)) txt ""))) h)
                  (* 1.4 h))))
      (list (* (max 2 (strlen (if (eq 'str (type txt)) txt ""))) h) (* 1.4 h))))

(defun at-dim:text-rotation (en / r)
  "取标注文字旋转角（弧度），失败返回 0。"
  "实数"
  "(at-dim:text-rotation (car (entsel)))"
  (setq r (vl-catch-all-apply 'vla-get-TextRotation
                              (list (vl-catch-all-apply 'e2o (list en)))))
  (if (or (vl-catch-all-error-p r) (null r) (not (numberp r))) 0.0 r))

(defun at-dim:rot-rect-pts (tp w hh ang / ca sa w2 h2)
  "以 tp 为中心的旋转矩形四角点。"
  "点表"
  "(at-dim:rot-rect-pts '(0 0) 10 4 0.5)"
  (setq ca (cos ang) sa (sin ang) w2 (/ w 2.0) h2 (/ hh 2.0))
  (mapcar '(lambda (uv)
             (list (+ (car tp) (- (* (car uv) ca) (* (cadr uv) sa)))
                   (+ (cadr tp) (+ (* (car uv) sa) (* (cadr uv) ca)))
                   0.0))
          (list (list (- w2) (- h2)) (list w2 (- h2))
                (list w2 h2) (list (- w2) h2))))

(defun at-dim:rect-pl (pts layer)
  "由四点建闭合 LWPOLYLINE。"
  "ename 或 nil"
  "(at-dim:rect-pl pts \"0\")"
  (entmakex (append (list '(0 . "LWPOLYLINE")
                          '(100 . "AcDbEntity")
                          (cons 8 (if layer layer (getvar "clayer")))
                          '(100 . "AcDbPolyline")
                          '(90 . 4) '(70 . 1))
                    (mapcar '(lambda (p) (list 10 (car p) (cadr p))) pts))))

(defun at-dim:ai-dim-mask (dims factor layer / lst f res en tp h txt n w hh sz
                           ang ca sa ex ey x1 y1 x2 y2 wo ss)
  "在标注文字位置画 WIPEOUT 遮罩（AI 入口，无交互）。
   dims: 标注 ename 列表/选择集；factor: 宽度系数（nil=1.0）；
   layer: WIPEOUT 图层（nil=当前层）。
   宽高按 textbox 实测（临时 TEXT 复刻样式/字高，失败退回字数×字高估算），
   宽度再乘 factor、高度另加 25% 余量，中心取文字位置
   （vla-get-TextPosition，失败退回 11/10 组码），字高读标注样式 DIMTXT。
   返回 WIPEOUT ename 表，失败返回 nil。"
  "ename 列表 或 nil"
  "(at-dim:ai-dim-mask (ssget '((0 . \"DIMENSION\"))) 1.0 \"0\")"
  (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
        f (if (and (numberp factor) (> factor 0)) factor 1.0)
        res nil)
  (if lst
      (progn
        (command "_.UNDO" "Begin")
        (foreach en lst
          (setq tp (at-dim:dim-text-pt en))
          (if (null tp) (setq tp (at-dim:dxf en 11)))
          (if (null tp) (setq tp (at-dim:dxf en 10)))
          (if tp
              (progn
                (setq h (at-dim:extra-dimtxt en)
                      txt (at-dim:extra-dim-text en)
                      sz (at-dim:text-box-size en)
                      n (max 2 (strlen txt))
                      w (* (car sz) f)
                      hh (* (cadr sz) 1.25)
                      ang (at-dim:text-rotation en)
                      ca (abs (cos ang))
                      sa (abs (sin ang))
                      ex (+ (* (/ w 2.0) ca) (* (/ hh 2.0) sa))
                      ey (+ (* (/ w 2.0) sa) (* (/ hh 2.0) ca))
                      x1 (- (car tp) ex)
                      y1 (- (cadr tp) ey)
                      x2 (+ (car tp) ex)
                      y2 (+ (cadr tp) ey)
                      wo (at-dim:extra-wipeout
                          (list (list x1 y1) (list x2 y1)
                                (list x2 y2) (list x1 y2))
                          layer))
                (if wo (setq res (cons wo res))))))
        (command "_.UNDO" "End")
        (if res
            (progn
              (setq ss (pickset:from-list res))
              (command "_.DRAWORDER" ss "" "_B")
              (command "_.DRAWORDER" (pickset:from-list lst) "" "_F")))
        (princ (strcat "\n已添加 " (itoa (length res)) " 个文字遮罩"))
        (if res (reverse res)))
      (princ "at-dim:ai-dim-mask: 没有选中标注")))

;;; ---------------------------------------------------------------
;;; 12 值加外框
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-frame (dims factor layer / lst f res en tp h txt n w hh sz ang fr)
  "在标注文字位置画矩形外框（AI 入口，无交互）。
   dims: 标注 ename 列表/选择集；factor: 宽度系数（nil=1.2）；
   layer: 外框图层（nil=当前层）。
   宽高按 textbox 实测（临时 TEXT 复刻样式/字高，失败退回字数×字高估算），
   宽度再乘 factor、高度另加 25% 余量，中心取文字位置。
   返回外框（LWPOLYLINE）ename 表，失败返回 nil。"
  "ename 列表 或 nil"
  "(at-dim:ai-dim-frame (ssget '((0 . \"DIMENSION\"))) 1.2 \"0\")"
  (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
        f (if (and (numberp factor) (> factor 0)) factor 1.2)
        res nil)
  (if lst
      (progn
        (command "_.UNDO" "Begin")
        (foreach en lst
          (setq tp (at-dim:dim-text-pt en))
          (if (null tp) (setq tp (at-dim:dxf en 11)))
          (if (null tp) (setq tp (at-dim:dxf en 10)))
          (if tp
              (progn
                (setq h (at-dim:extra-dimtxt en)
                      txt (at-dim:extra-dim-text en)
                      sz (at-dim:text-box-size en)
                      n (max 2 (strlen txt))
                      w (* (car sz) f)
                      hh (* (cadr sz) 1.25)
                      ang (at-dim:text-rotation en)
                      fr (at-dim:rect-pl
                          (at-dim:rot-rect-pts tp w hh ang) layer))
                (if fr (setq res (cons fr res))))))
        (command "_.UNDO" "End")
        (princ (strcat "\n已添加 " (itoa (length res)) " 个文字外框"))
        (if res (reverse res)))
      (princ "at-dim:ai-dim-frame: 没有选中标注")))

;;; ---------------------------------------------------------------
;;; 13 改值颜色
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-text-color (dims color / lst c res en)
  "把标注文字覆盖值的颜色设为 color（写 62 组码，AI 入口，无交互）。
   dims: 标注 ename 列表/选择集；color: 颜色号（1~255，0=ByBlock，256=ByLayer）。
   返回修改成功的 ename 表，失败返回 nil。"
  "ename 列表 或 nil"
  "(at-dim:ai-dim-text-color (ssget '((0 . \"DIMENSION\"))) 1)"
  (cond
    ((or (null dims) (not (numberp color)))
     (princ "at-dim:ai-dim-text-color: color 无效") nil)
    (t
     (setq lst (at-dim:to-ent-list dims)
           c (fix color)
           res nil)
     (foreach en lst
       (if (at-dim:extra-dim-p en)
           (if (at-dim:set-dxf en 62 c)
               (setq res (cons en res)))))
     (if (null res) (princ "at-dim:ai-dim-text-color: 没有可修改的标注"))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 14 改值字高
;;; ---------------------------------------------------------------

(defun at-dim:extra-set-dimtxt (style height / doc ds obj ok d rec)
  "把标注样式 style 的 DIMTXT 设为 height（优先 ActiveX，退回 entmod），成功返回 t。"
  "t 或 nil"
  "(at-dim:extra-set-dimtxt \"Standard\" 3.0)"
  (setq ok nil)
  (setq doc (vl-catch-all-apply 'vla-get-activedocument
                                (list (vlax-get-acad-object))))
  (if (not (vl-catch-all-error-p doc))
      (progn
        (setq ds (vl-catch-all-apply 'vla-get-DimStyles (list doc)))
        (if (not (vl-catch-all-error-p ds))
            (progn
              (setq obj (vl-catch-all-apply 'vla-item (list ds style)))
              (if (not (vl-catch-all-error-p obj))
                  (if (not (vl-catch-all-error-p
                            (vl-catch-all-apply 'vla-put-TextHeight
                                                (list obj height))))
                      (setq ok t)))))))
  (if (null ok)
      (progn
        (setq rec (tblobjname "DIMSTYLE" style))
        (if rec
            (progn
              (setq d (entget rec))
              (if (assoc 140 d)
                  (entmod (subst (cons 140 height) (assoc 140 d) d))
                  (entmod (append d (list (cons 140 height)))))
              (setq ok t)))))
  ok)

(defun at-dim:ai-dim-text-height (dims height / lst h res en st)
  "对标注使用的每个标注样式设置 DIMTXT（AI 入口，无交互）。
   dims: 标注 ename 列表/选择集；height: 文字高度。
   优先 vla-put-TextHeight，失败退回 DIMSTYLE 表 140 组码。
   返回修改的标注样式名表，失败返回 nil。"
  "字符串列表 或 nil"
  "(at-dim:ai-dim-text-height (ssget '((0 . \"DIMENSION\"))) 3.0)"
  (cond
    ((or (null dims) (not (numberp height)) (<= height 0))
     (princ "at-dim:ai-dim-text-height: 参数无效") nil)
    (t
     (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
           h height
           res nil)
     (foreach en lst
       (setq st (at-dim:extra-style en))
       (if (and st (not (member st res)))
           (if (at-dim:extra-set-dimtxt st h)
               (setq res (cons st res)))))
     (if res (reverse res)))))

;;; ---------------------------------------------------------------
;;; 交互命令
;;; ---------------------------------------------------------------

(defun at-dim:text-leader (/ ss tp h lay res)
  "选字注释：选择文字并指定终点，给每个文字画引线。
   返回 nil。"
  "nil"
  "(at-dim:text-leader)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT"))))
      (progn
        (setq tp (getpoint "\n引线终点: "))
        (if tp
            (progn
              (setq h (getreal "\n字高 <2.5>: ")
                    lay (getstring t "\n引线图层 (回车=当前层): "))
              (setq res (at-dim:ai-text-leader ss tp h
                                               (if (= lay "") nil lay)))
              (if res (princ (strcat "\n已画 " (itoa (length res)) " 条引线。"))))
            (princ "\n未取到终点，命令取消。")))
      (princ "\n未选择文字，命令取消。"))
  (princ))

(defun at-dim:multi-note (/ p h lay pfx pts res)
  "多点注释：连续点取位置，每个点旁写编号文字。
   返回 nil。"
  "nil"
  "(at-dim:multi-note)"
  (setq h (getreal "\n字高 <2.5>: ")
        lay (getstring t "\n图层 (回车=当前层): ")
        pfx (getstring t "\n编号前缀 <P>: "))
  (if (= pfx "") (setq pfx "P"))
  (setq pts nil)
  (while (setq p (getpoint "\n注释位置 (回车结束): "))
    (setq pts (append pts (list p))))
  (if pts
      (progn
        (setq res (at-dim:ai-multi-note pts h (if (= lay "") nil lay) pfx))
        (if res (princ (strcat "\n已注 " (itoa (length res)) " 个点。"))))
      (princ "\n未取到点，命令取消。"))
  (princ))

(defun at-dim:set-origin (/ pt res)
  "设定原点：点取位置后把 UCS 原点设到该点。
   返回 nil。"
  "nil"
  "(at-dim:set-origin)"
  (setq pt (getpoint "\n新的 UCS 原点: "))
  (if pt
      (progn
        (setq res (at-dim:ai-set-origin pt))
        (if res (princ "\nUCS 原点已设定。")))
      (princ "\n未取到点，命令取消。"))
  (princ))

(defun at-dim:dim-outline (/ e off lay res)
  "标注外形：选择曲线，输入外扩距离，画矩形并标宽/高。
   返回 nil。"
  "nil"
  "(at-dim:dim-outline)"
  (setq e (car (entsel "\n选择曲线: ")))
  (if (and e (p:enamep e))
      (progn
        (setq off (getreal "\n外扩距离 <10 倍字高>: ")
              lay (getstring t "\n矩形图层 (回车=当前层): "))
        (setq res (at-dim:ai-dim-outline e off (if (= lay "") nil lay)))
        (if res (princ "\n外形已标注。") (princ "\n标注失败。")))
      (princ "\n未选中曲线，命令取消。"))
  (princ))

(defun at-dim:line-length-text (/ ss h lay pfx res)
  "用字标线：选择直线，在每线中点写「前缀+长度」。
   返回 nil。"
  "nil"
  "(at-dim:line-length-text)"
  (if (setq ss (ssget '((0 . "LINE"))))
      (progn
        (setq h (getreal "\n字高 <2.5>: ")
              lay (getstring t "\n图层 (回车=当前层): ")
              pfx (getstring t "\n前缀: "))
        (setq res (at-dim:ai-line-length-text
                   ss h (if (= lay "") nil lay) pfx))
        (if res (princ (strcat "\n已标 " (itoa (length res)) " 条线。")))
        (princ))
      (princ "\n未选择直线，命令取消。"))
  (princ))

(defun at-dim:cut-dim (/ ss h lay pfx res)
  "下料标注：选择曲线，在曲线中点写「前缀 L=长度」。
   返回 nil。"
  "nil"
  "(at-dim:cut-dim)"
  (if (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,ELLIPSE,SPLINE"))))
      (progn
        (setq h (getreal "\n字高 <2.5>: ")
              lay (getstring t "\n图层 (回车=当前层): ")
              pfx (getstring t "\n前缀: "))
        (setq res (at-dim:ai-cut-dim ss h (if (= lay "") nil lay) pfx))
        (if res (princ (strcat "\n已标 " (itoa (length res)) " 条曲线。")))
        (princ))
      (princ "\n未选择曲线，命令取消。"))
  (princ))

(defun at-dim:dim-eq (/ ss res)
  "值改EQ：选择标注，把文字覆盖值改为 EQ。
   返回 nil。"
  "nil"
  "(at-dim:dim-eq)"
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq res (at-dim:ai-dim-eq ss))
        (if res (princ (strcat "\n已改 " (itoa (length res)) " 个标注。")))
        (princ))
      (princ "\n未选择标注，命令取消。"))
  (princ))

(defun at-dim:dim-fix (/ ss val res)
  "固定值：选择标注，输入数值或字符串作为文字覆盖值。
   返回 nil。"
  "nil"
  "(at-dim:dim-fix)"
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq val (getstring t "\n固定文字值: "))
        (setq res (at-dim:ai-dim-fix ss val))
        (if res (princ (strcat "\n已改 " (itoa (length res)) " 个标注。")))
        (princ))
      (princ "\n未选择标注，命令取消。"))
  (princ))

(defun at-dim:dim-scale (/ ss f dg res)
  "缩放值：选择标注，按系数缩放测量值并写入文字。
   返回 nil。"
  "nil"
  "(at-dim:dim-scale)"
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq f (getreal "\n缩放系数 <1.0>: "))
        (if (or (null f) (= f 0.0)) (setq f 1.0))
        (setq dg (getint "\n小数位 <2>: "))
        (setq res (at-dim:ai-dim-scale ss f dg))
        (if res (princ (strcat "\n已改 " (itoa (length res)) " 个标注。")))
        (princ))
      (princ "\n未选择标注，命令取消。"))
  (princ))

(defun at-dim:dim-dissociate (/ ss res)
  "解除关联：选择标注并执行 _.DIMDISASSOCIATE。
   返回 nil。"
  "nil"
  "(at-dim:dim-dissociate)"
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq res (at-dim:ai-dim-dissociate ss))
        (if res (princ (strcat "\n已处理 " (itoa (length res)) " 个标注。")))
        (princ))
      (princ "\n未选择标注，命令取消。"))
  (princ))

(defun at-dim:dim-mask (/ ss f lay res)
  "值加填充：选择标注，在文字位置加 WIPEOUT 遮罩。
   返回 nil。"
  "nil"
  "(at-dim:dim-mask)"
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq f (getreal "\n宽度系数 <1.0>: ")
              lay (getstring t "\nWIPEOUT 图层 (回车=当前层): "))
        (setq res (at-dim:ai-dim-mask ss f (if (= lay "") nil lay)))
        (if res (princ (strcat "\n已加 " (itoa (length res)) " 个遮罩。")))
        (princ))
      (princ "\n未选择标注，命令取消。"))
  (princ))

(defun at-dim:dim-frame (/ ss f lay res)
  "值加外框：选择标注，在文字位置加矩形外框。
   返回 nil。"
  "nil"
  "(at-dim:dim-frame)"
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq f (getreal "\n宽度系数 <1.2>: ")
              lay (getstring t "\n外框图层 (回车=当前层): "))
        (setq res (at-dim:ai-dim-frame ss f (if (= lay "") nil lay)))
        (if res (princ (strcat "\n已加 " (itoa (length res)) " 个外框。")))
        (princ))
      (princ "\n未选择标注，命令取消。"))
  (princ))

(defun at-dim:dim-text-color (/ ss c res)
  "改值颜色：选择标注，输入颜色号，写 62 组码。
   返回 nil。"
  "nil"
  "(at-dim:dim-text-color)"
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq c (getint "\n颜色号 <1>: "))
        (if (null c) (setq c 1))
        (setq res (at-dim:ai-dim-text-color ss c))
        (if res (princ (strcat "\n已改 " (itoa (length res)) " 个标注。")))
        (princ))
      (princ "\n未选择标注，命令取消。"))
  (princ))

(defun at-dim:dim-text-height (/ ss h res)
  "改值字高：选择标注，输入高度，设置其标注样式的 DIMTXT。
   返回 nil。"
  "nil"
  "(at-dim:dim-text-height)"
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq h (getreal "\n文字高度 <2.5>: "))
        (if (or (null h) (<= h 0)) (setq h 2.5))
        (setq res (at-dim:ai-dim-text-height ss h))
        (if res (princ (strcat "\n已改 " (itoa (length res)) " 个标注样式。")))
        (princ))
      (princ "\n未选择标注，命令取消。"))
  (princ))

(princ)

;;; ---------------------------------------------------------------
;;; 15 值翻转 / 值居中 / 增减值 / 还原值 / 文字对齐
;;; ---------------------------------------------------------------

(defun at-dim:dim-line-pts (en / d)
  "取标注尺寸线两端点 (13/14 组码)。"
  "点表或 nil"
  "(at-dim:dim-line-pts (car (entsel)))"
  (setq d (entget en))
  (if (and d (assoc 13 d) (assoc 14 d))
      (list (cdr (assoc 13 d)) (cdr (assoc 14 d)))
      nil))

(defun at-dim:foot-on-line (p a b / dx dy tt)
  "点 p 在直线 a-b 上的垂足。"
  "点表"
  "(at-dim:foot-on-line '(5 5) '(0 0) '(10 0))"
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a)))
  (if (and (= dx 0.0) (= dy 0.0))
      a
      (progn
        (setq tt (/ (+ (* (- (car p) (car a)) dx)
                       (* (- (cadr p) (cadr a)) dy))
                    (+ (* dx dx) (* dy dy))))
        (list (+ (car a) (* tt dx)) (+ (cadr a) (* tt dy)) 0.0))))

(defun at-dim:ai-dim-flip (dims / lst res en tp lp foot new)
  "翻转标注值：把文字位置镜像到尺寸线另一侧。返回修改表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-flip (ssget '((0 . \"DIMENSION\"))))"
  (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
        res nil)
  (foreach en lst
    (setq tp (at-dim:dim-text-pt en)
          lp (at-dim:dim-line-pts en))
    (if (and tp lp)
        (progn
          (setq foot (at-dim:foot-on-line tp (car lp) (cadr lp)))
          (setq new (list (- (* 2.0 (car foot)) (car tp))
                          (- (* 2.0 (cadr foot)) (cadr tp))
                          0.0))
          (if (not (vl-catch-all-error-p
                    (vl-catch-all-apply 'vla-put-TextPosition
                                        (list (e2o en) (vlax-3d-point new)))))
              (setq res (cons en res))))))
  (if res (reverse res) nil))

(defun at-dim:ai-dim-center (dims / lst res en lp mid)
  "值居中：把标注文字移到尺寸线中点。返回修改表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-center (ssget '((0 . \"DIMENSION\"))))"
  (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
        res nil)
  (foreach en lst
    (setq lp (at-dim:dim-line-pts en))
    (if lp
        (progn
          (setq mid (list (/ (+ (car (car lp)) (car (cadr lp))) 2.0)
                          (/ (+ (cadr (car lp)) (cadr (cadr lp))) 2.0)
                          0.0))
          (if (not (vl-catch-all-error-p
                    (vl-catch-all-apply 'vla-put-TextPosition
                                        (list (e2o en) (vlax-3d-point mid)))))
              (setq res (cons en res))))))
  (if res (reverse res) nil))

(defun at-dim:ai-dim-addsub (dims delta digits / lst dg res en m v txt)
  "增减值：标注测量值加 delta 并写入文字覆盖值。返回修改表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-addsub (ssget '((0 . \"DIMENSION\"))) 5.0 1)"
  (if (or (null delta) (not (numberp delta)))
      (progn (princ "at-dim:ai-dim-addsub: delta 无效") nil)
      (progn
        (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
              dg (if (and (numberp digits) (>= digits 0)) (fix digits) 2)
              res nil)
        (foreach en lst
          (setq m (vl-catch-all-apply 'vla-get-Measurement (list (e2o en))))
          (if (or (vl-catch-all-error-p m) (null m))
              (setq m (at-dim:dxf en 42)))
          (if (numberp m)
              (progn
                (setq v (+ m delta)
                      txt (rtos v 2 dg))
                (if (at-dim:set-dxf en 1 txt)
                    (setq res (cons en res))))))
        (if res (reverse res) nil))))

(defun at-dim:ai-dim-restore (dims / lst res en)
  "还原值：清除文字覆盖，恢复按测量值显示（写 \"<>\"）。返回修改表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-restore (ssget '((0 . \"DIMENSION\"))))"
  (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
        res nil)
  (foreach en lst
    (if (at-dim:set-dxf en 1 "<>")
        (setq res (cons en res))))
  (if res (reverse res) nil))

(defun at-dim:ai-dim-text-align (dims axis / lst res en tp ref)
  "标注文字对齐：把所有标注文字位置对齐到第一个标注的 X 或 Y。
   axis: \"x\" 对齐 X（同一竖线）/ \"y\" 对齐 Y（同一水平线）。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-text-align (ssget '((0 . \"DIMENSION\"))) \"y\")"
  (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
        axis (strcase (if (eq 'str (type axis)) axis "Y"))
        res nil)
  (if lst
      (progn
        (setq ref (at-dim:dim-text-pt (car lst)))
        (foreach en lst
          (setq tp (at-dim:dim-text-pt en))
          (if (and ref tp)
              (progn
                (if (= axis "X")
                    (setq tp (list (car ref) (cadr tp) 0.0))
                    (setq tp (list (car tp) (cadr ref) 0.0)))
                (if (not (vl-catch-all-error-p
                          (vl-catch-all-apply 'vla-put-TextPosition
                                              (list (e2o en) (vlax-3d-point tp)))))
                    (setq res (cons en res))))))
        (if res (reverse res) nil))
      nil))

(@:add-menus
 '(("标注3"
    ("翻转值" "(at-dim:dim-flip)")
    ("值居中" "(at-dim:dim-center)")
    ("增减值" "(at-dim:dim-addsub)")
    ("还原值" "(at-dim:dim-restore)")
    ("值对齐" "(at-dim:dim-text-align)"))))

(defun at-dim:dim-flip (/ ss)
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (@dim:report (@dim:ai-dim-flip (pickset:to-list ss)) "翻转"))
  (princ))

(defun at-dim:dim-center (/ ss)
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (@dim:report (@dim:ai-dim-center (pickset:to-list ss)) "居中"))
  (princ))

(defun at-dim:dim-addsub (/ ss d dg)
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (setq d (getreal "\n增减值: "))
        (setq dg (getint "\n小数位 <2>: "))
        (@dim:report (@dim:ai-dim-addsub (pickset:to-list ss) (if d d 0.0) (if dg dg 2))
                     "增减")))
  (princ))

(defun at-dim:dim-restore (/ ss)
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (@dim:report (@dim:ai-dim-restore (pickset:to-list ss)) "还原"))
  (princ))

(defun at-dim:dim-text-align (/ ss a)
  (if (setq ss (ssget '((0 . "DIMENSION"))))
      (progn
        (initget "X Y")
        (setq a (getkword "\n对齐 [X/Y] <Y>: "))
        (@dim:report (@dim:ai-dim-text-align (pickset:to-list ss) (if a a "Y"))
                     "对齐")))
  (princ))

(defun @dim:report (r label)
  (princ (strcat "\n" label "处理 " (itoa (if r (length r) 0)) " 个标注"))
  (princ))

;;; ---------------------------------------------------------------
;;; 16 半径/直径/弧长标注（VLA，无命令提示） + 坡度文字
;;; ---------------------------------------------------------------

(defun at-dim:ms ()
  "当前文档模型空间对象。"
  "VLA 对象"
  "(at-dim:ms)"
  (vla-get-modelspace (vla-get-activedocument (vlax-get-acad-object))))

(defun at-dim:ai-dim-radius-multi (circles offset layer / ms res e d c r cp dim)
  "标注半径：给圆/圆弧加 DIMRADIUS。offset 为文字引出长度（nil=r/2）。
   返回标注表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-radius-multi (ssget '((0 . \"CIRCLE\"))) 20 nil)"
  (setq ms (at-dim:ms)
        res nil)
  (foreach e (at-dim:to-ent-list circles)
    (setq d (entget e))
    (if (and d (member (cdr (assoc 0 d)) '("CIRCLE" "ARC")))
        (progn
          (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d))
                cp (list (+ (car c) r) (+ (cadr c) (* 0.35 r)) (caddr c)))
          (setq dim (vl-catch-all-apply
                     'vla-AddDimRadial
                     (list ms (vlax-3d-point c) (vlax-3d-point cp)
                           (if (numberp offset) offset (/ r 2.0)))))
          (if (not (vl-catch-all-error-p dim))
              (progn
                (if layer (vl-catch-all-apply 'vla-put-layer (list dim layer)))
                (setq res (cons (vlax-vla-object->ename dim) res)))))))
  (if res (reverse res) nil))

(defun at-dim:ai-dim-diameter (circles offset layer / ms res e d c r cp dim)
  "标注直径：给圆加 DIMDIAMETRIC。返回标注表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-diameter (ssget '((0 . \"CIRCLE\"))) 20 nil)"
  (setq ms (at-dim:ms)
        res nil)
  (foreach e (at-dim:to-ent-list circles)
    (setq d (entget e))
    (if (and d (= "CIRCLE" (cdr (assoc 0 d))))
        (progn
          (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d)))
          (setq cp (list (+ (car c) r) (+ (cadr c) (* 0.35 r)) (caddr c)))
          (setq dim (vl-catch-all-apply
                     'vla-AddDimDiametric
                     (list ms (vlax-3d-point c) (vlax-3d-point cp)
                           (if (numberp offset) offset (/ r 2.0)))))
          (if (not (vl-catch-all-error-p dim))
              (progn
                (if layer (vl-catch-all-apply 'vla-put-layer (list dim layer)))
                (setq res (cons (vlax-vla-object->ename dim) res)))))))
  (if res (reverse res) nil))

(defun at-dim:ai-dim-arc (arcs offset layer / ms res e d c r a1 a2 sp ep mid loc dim)
  "标注弧长：给圆弧加 DIMARC。offset 为弧长标注偏移（nil=r*0.3）。
   返回标注表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-arc (ssget '((0 . \"ARC\"))) 10 nil)"
  (setq ms (at-dim:ms)
        res nil)
  (foreach e (at-dim:to-ent-list arcs)
    (setq d (entget e))
    (if (and d (= "ARC" (cdr (assoc 0 d))))
        (progn
          (setq c (cdr (assoc 10 d)) r (cdr (assoc 40 d))
                a1 (cdr (assoc 50 d)) a2 (cdr (assoc 51 d)))
          (setq sp (polar c a1 r) ep (polar c a2 r)
                mid (+ a1 (/ (- (if (< a2 a1) (+ a2 (* 2.0 pi)) a2) a1) 2.0))
                loc (polar c mid (+ r (if (numberp offset) offset (* 0.3 r)))))
          (setq dim (vl-catch-all-apply
                     'vla-AddDimArc
                     (list ms (vlax-3d-point c) (vlax-3d-point sp)
                           (vlax-3d-point ep) (vlax-3d-point loc))))
          (if (not (vl-catch-all-error-p dim))
              (progn
                (if layer (vl-catch-all-apply 'vla-put-layer (list dim layer)))
                (setq res (cons (vlax-vla-object->ename dim) res)))))))
  (if res (reverse res) nil))

(defun at-dim:ai-slope-text (lines height layer / res e d p1 p2 ang run dx dy txt m)
  "标坡度：在每条线中点写 i=百分比%（文字随线角度）。返回文字表。"
  "ename 列表或 nil"
  "(at-dim:ai-slope-text (ssget '((0 . \"LINE\"))) 2.5 nil)"
  (setq res nil)
  (foreach e (at-dim:to-ent-list lines)
    (setq d (entget e))
    (if (and d (= "LINE" (cdr (assoc 0 d))))
        (progn
          (setq p1 (cdr (assoc 10 d)) p2 (cdr (assoc 11 d)))
          (setq dx (- (car p2) (car p1))
                dy (- (cadr p2) (cadr p1))
                ang (angle p1 p2))
          (if (> (abs dx) 0.000001)
              (progn
                (setq txt (strcat "i=" (rtos (* 100.0 (/ (abs dy) (abs dx))) 2 1) "%")
                      m (at-dim:mid2 p1 p2))
                (setq e (entity:make-text txt
                                          (polar m (+ ang (/ pi 2.0)) (* 1.2 height))
                                          height ang 0.8 0.0 "LB"))
                (if e
                    (progn
                      (if layer (entity:putdxf e 8 layer))
                      (setq res (cons e res)))))))))
  (if res (reverse res) nil))

(defun at-dim:mid2 (p1 p2)
  "两点中点（3D）。"
  "点表"
  "(at-dim:mid2 '(0 0 0) '(10 0 0))"
  (list (/ (+ (car p1) (car p2)) 2.0)
        (/ (+ (cadr p1) (cadr p2)) 2.0)
        (/ (+ (if (numberp (caddr p1)) (caddr p1) 0.0)
              (if (numberp (caddr p2)) (caddr p2) 0.0)) 2.0)))

;;; ---------------------------------------------------------------
;;; 17 微调标注 / 指定标样 / 拉线标注 / 偏距高程 / 修订框
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-nudge (dims dx dy / lst res en tp)
  "微调标注：把标注文字位置平移 dx/dy。返回修改表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-nudge (ssget '((0 . \"DIMENSION\"))) 5 0)"
  (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
        res nil)
  (foreach en lst
    (setq tp (at-dim:dim-text-pt en))
    (if tp
        (progn
          (setq tp (list (+ (car tp) dx) (+ (cadr tp) dy) (caddr tp)))
          (if (not (vl-catch-all-error-p
                    (vl-catch-all-apply 'vla-put-TextPosition
                                        (list (e2o en) (vlax-3d-point tp)))))
              (setq res (cons en res))))))
  (if res (reverse res) nil))

(defun at-dim:ai-dim-set-style (dims style / lst res en)
  "指定标样：把标注改为指定标注样式（不存在则不建，直接失败）。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-set-style (ssget '((0 . \"DIMENSION\"))) \"ISO-25\")"
  (if (or (null style) (not (tblsearch "dimstyle" style)))
      (progn (princ "at-dim:ai-dim-set-style: 标注样式不存在") nil)
      (progn
        (setq lst (vl-remove-if-not 'at-dim:extra-dim-p (at-dim:to-ent-list dims))
              res nil)
        (foreach en lst
          (if (at-dim:set-dxf en 3 style)
              (setq res (cons en res))))
        (if res (reverse res) nil))))

(defun at-dim:ai-leader-note (pt1 pt2 text height layer / res l tx mid)
  "拉线标注：从 pt1 拉线到 pt2，并在 pt2 旁写文字。返回图元表。"
  "ename 列表或 nil"
  "(at-dim:ai-leader-note '(0 0 0) '(100 50 0) \"说明\" 2.5 nil)"
  (if (or (null pt1) (null pt2) (null text))
      (progn (princ "at-dim:ai-leader-note: 参数无效") nil)
      (progn
        (setq res nil
              l (entmakex (list '(0 . "LINE") (cons 10 pt1) (cons 11 pt2))))
        (if l
            (progn (if layer (entity:putdxf l 8 layer))
                   (setq res (cons l res))))
        (setq mid (list (+ (car pt2) (* 0.02 (distance pt1 pt2)))
                        (+ (cadr pt2) (* 0.02 (distance pt1 pt2)))
                        0.0))
        (setq tx (at-dim:extra-mktext text mid height 0.0 layer))
        (if tx (setq res (cons tx res)))
        (if res (reverse res) nil))))

(defun at-dim:ai-offset-level (pt1 pt2 height layer / dx dy mid txt res)
  "偏距高程：在两点中点写「偏距=dx 高差=dy」。返回文字表。"
  "ename 列表或 nil"
  "(at-dim:ai-offset-level '(0 0 0) '(100 30 0) 2.5 nil)"
  (if (or (null pt1) (null pt2))
      (progn (princ "at-dim:ai-offset-level: 参数无效") nil)
      (progn
        (setq dx (- (car pt2) (car pt1))
              dy (- (cadr pt2) (cadr pt1))
              mid (at-dim:mid2 pt1 pt2)
              txt (strcat "偏距=" (rtos (abs dx) 2 2)
                          "  高差=" (rtos dy 2 2)))
        (setq res (list (at-dim:extra-mktext txt mid height 0.0 layer)))
        (if (car res) res nil))))

(defun at-dim:ai-revcloud-rect (pt1 pt2 size layer / x1 y1 x2 y2 pts n i len b)
  "修订框：按两点矩形生成云线（闭合多段线，圆弧凸度模拟云线）。
   size 为云线弧段长度（nil=短边/8）。返回多段线表。"
  "ename 列表或 nil"
  "(at-dim:ai-revcloud-rect '(0 0 0) '(100 50 0) 15 nil)"
  (setq x1 (min (car pt1) (car pt2)) y1 (min (cadr pt1) (cadr pt2))
        x2 (max (car pt1) (car pt2)) y2 (max (cadr pt1) (cadr pt2))
        b 0.6)
  (if (or (<= (- x2 x1) 0.0) (<= (- y2 y1) 0.0))
      (progn (princ "at-dim:ai-revcloud-rect: 矩形无效") nil)
      (progn
        (setq size (if (and (numberp size) (> size 0)) size
                       (/ (min (- x2 x1) (- y2 y1)) 8.0))
              pts nil)
        ;; 四条边按 size 分段，逐点入表
        (setq len (- x2 x1) n (max 1 (fix (/ len size))) i 0)
        (while (< i n)
          (setq pts (append pts (list (list (+ x1 (* len (/ (float i) n))) y1))))
          (setq i (1+ i)))
        (setq len (- y2 y1) n (max 1 (fix (/ len size))) i 0)
        (while (< i n)
          (setq pts (append pts (list (list x2 (+ y1 (* len (/ (float i) n)))))))
          (setq i (1+ i)))
        (setq len (- x2 x1) n (max 1 (fix (/ len size))) i 0)
        (while (< i n)
          (setq pts (append pts (list (list (- x2 (* len (/ (float i) n))) y2))))
          (setq i (1+ i)))
        (setq len (- y2 y1) n (max 1 (fix (/ len size))) i 0)
        (while (< i n)
          (setq pts (append pts (list (list x1 (- y2 (* len (/ (float i) n)))))))
          (setq i (1+ i)))
        (setq res (at-dim:extra-revpoly pts b layer))
        (if res (list res) nil))))

(defun at-dim:extra-revpoly (pts b layer / dxf i)
  "按点表建闭合多段线，每段设凸度 b（云线用）。"
  "ename 或 nil"
  "(at-dim:extra-revpoly pts 0.6 nil)"
  (setq dxf (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity")
                  (cons 8 (if layer layer (getvar "clayer")))
                  '(100 . "AcDbPolyline")
                  (cons 90 (length pts)) '(70 . 1))
        i 0)
  (while (< i (length pts))
    (setq dxf (append dxf (list (list 10 (car (nth i pts))
                                       (cadr (nth i pts)))
                                (cons 42 b))))
    (setq i (1+ i)))
  (entmakex dxf))

;;; ---------------------------------------------------------------
;;; 18 标注Z值 / 标多段线 / 范围标注
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-z (pts height layer / res p txt e)
  "标注Z值：在每个点旁写 Z=… 文字。返回文字表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-z (list '(0 0 12.5)) 2.5 nil)"
  (setq res nil
        height (if (and (numberp height) (> height 0)) height 2.5))
  (foreach p pts
    (setq txt (strcat "Z=" (rtos (if (numberp (caddr p)) (caddr p) 0.0) 2 3)))
    (setq e (at-dim:extra-mktext txt
                                 (list (+ (car p) (* 2.0 height))
                                       (+ (cadr p) height) 0.0)
                                 height 0.0 layer))
    (if e (setq res (cons e res))))
  (if res (reverse res) nil))

(defun at-dim:ai-dim-polyline (pl offset layer / ms pts i p1 p2 nrm tp dim res)
  "标多段线：给多段线每一段加对齐标注（VLA AddDimAligned）。
   offset 为标注文字偏移距离（nil=20）。返回标注表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-polyline (car (entsel)) 20 nil)"
  (setq pts (at-dim:to-ent-list pl))
  (setq pts (if pts (at-dim:pl-pts (car pts)) nil))
  (if (or (null pts) (< (length pts) 2))
      (progn (princ "at-dim:ai-dim-polyline: 需要多段线") nil)
      (progn
        (setq ms (at-dim:ms)
              offset (if (and (numberp offset) (/= offset 0)) offset 20.0)
              i 0 res nil)
        (while (< i (1- (length pts)))
          (setq p1 (nth i pts) p2 (nth (1+ i) pts)
                nrm (+ (angle p1 p2) (/ pi 2.0))
                tp (polar (at-dim:mid2 p1 p2) nrm offset))
          (setq dim (vl-catch-all-apply
                     'vla-AddDimAligned
                     (list ms (vlax-3d-point p1) (vlax-3d-point p2)
                           (vlax-3d-point tp))))
          (if (not (vl-catch-all-error-p dim))
              (progn
                (if layer (vl-catch-all-apply 'vla-put-layer (list dim layer)))
                (setq res (cons (vlax-vla-object->ename dim) res))))
          (setq i (1+ i)))
        (if res (reverse res) nil))))

(defun at-dim:pl-pts (ent / d res)
  "取多段线/直线顶点表。"
  "点表或 nil"
  "(at-dim:pl-pts (car (entsel)))"
  (setq d (entget ent))
  (if (null d)
      nil
      (if (= "LINE" (cdr (assoc 0 d)))
          (list (cdr (assoc 10 d)) (cdr (assoc 11 d)))
          (progn
            (foreach x d
              (if (= 10 (car x)) (setq res (cons (cdr x) res))))
            (reverse res)))))

(defun at-dim:ai-dim-range (pt1 pt2 offset layer / ms nrm tp dim)
  "范围标注：给两点加对齐标注（文字偏移 offset）。返回标注表。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-range '(0 0) '(100 0) 20 nil)"
  (if (or (null pt1) (null pt2))
      (progn (princ "at-dim:ai-dim-range: 参数无效") nil)
      (progn
        (setq ms (at-dim:ms)
              nrm (+ (angle pt1 pt2) (/ pi 2.0))
              tp (polar (at-dim:mid2 pt1 pt2) nrm
                        (if (and (numberp offset) (/= offset 0)) offset 20.0)))
        (setq dim (vl-catch-all-apply
                   'vla-AddDimAligned
                   (list ms (vlax-3d-point pt1) (vlax-3d-point pt2)
                         (vlax-3d-point tp))))
        (if (vl-catch-all-error-p dim)
            nil
            (progn
              (if layer (vl-catch-all-apply 'vla-put-layer (list dim layer)))
              (list (vlax-vla-object->ename dim)))))))

;; ============ 标注打断（补充） ============

(defun at-dim:ai-dim-break (dims obstacles / dl ol res d o r)
  "标注打断：用 DIMBREAK 在标注线与障碍物交点处打断（Auto 模式）。
   dims 标注表，obstacles 障碍物表。返回处理的标注表，失败 nil。"
  "ename 列表或 nil"
  "(at-dim:ai-dim-break (ssget '((0 . \"DIMENSION\"))) (ssget))"
  (setq dl (at-dim:to-ent-list dims)
        ol (at-dim:to-ent-list obstacles))
  (if (or (null dl) (null ol))
      (progn (princ "at-dim:ai-dim-break: 需要标注和障碍物") nil)
      (progn
        (command "_.UNDO" "Begin")
        (setq res nil)
        (foreach d dl
          (setq r nil)
          (foreach o ol
            (if (not (vl-catch-all-error-p
                      (vl-catch-all-apply
                       'command-s
                       (list "_.DIMBREAK" d "_A" o ""))))
                (setq r T)))
          (if r (setq res (cons d res))))
        (command "_.UNDO" "End")
        (if res (reverse res) nil))))

(@:add-menus
 '(("标注6"
    ("标注打断" "(at-dim:dim-break)"))))

(defun at-dim:dim-break (/ s1 s2 r)
  (if (setq s1 (ssget '((0 . "DIMENSION"))))
      (progn
        (setq s2 (ssget "\n选择障碍物: "))
        (if s2
            (progn
              (setq r (at-dim:ai-dim-break (pickset:to-list s1)
                                           (pickset:to-list s2)))
              (princ (strcat "\n已打断 " (itoa (if r (length r) 0)) " 个标注"))))))
  (princ))

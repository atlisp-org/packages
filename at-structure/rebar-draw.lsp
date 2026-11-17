;;; ============================================================
;;; at-structure/rebar-draw.lsp — 钢筋点与成排布置（复现 `gangjind` / `gjth` / `gxgj`）
;;; AI 入口：at-structure:ai-rebar-dot / ai-rebar-row / ai-rebar-row-spacing / ai-rebar-label
;;; 命令：C:GANGJIND / C:GJTH
;;; ============================================================
(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))
(if (null string:to-list) (require 'string:*))

(@:add-menus
 '(("结构工具"
    ("钢筋点" "(at-structure:rebar-dot)")
    ("钢筋成排布置" "(at-structure:rebar-row)")
    ("钢筋标注" "(at-structure:rebar-label)"))))

(defun at-structure:rebar-layer* (layer / lay)
  "内部：钢筋图层（layer 为空时用配置 REBAR，自动创建）。"
  "图层名"
  "(at-structure:rebar-layer* nil)"
  (setq lay (if (and layer (/= layer "")) layer
                (@::get-config '@structure:rebar-layer)))
  (if (and lay (= 'str (type lay)) (/= lay ""))
      (progn
        (if (null (tblsearch "layer" lay)) (layer:make lay 1 nil nil))
        lay)
      (getvar "CLAYER")))

(defun at-structure:rebar-dot-ent (pt r lay / p1 p2 p3 p4 e)
  "内部：在 pt 画一个实心菱形钢筋点（半对角 r）。"
  "ename 或 nil"
  "(at-structure:rebar-dot-ent '(0 0) 100 \"REBAR\")"
  (setq p1 (list (- (car pt) r) (cadr pt) 0.0)
        p2 (list (car pt) (+ (cadr pt) r) 0.0)
        p3 (list (+ (car pt) r) (cadr pt) 0.0)
        p4 (list (car pt) (- (cadr pt) r) 0.0))
  (setq e (entmakex (list '(0 . "SOLID")
                          '(100 . "AcDbEntity")
                          (cons 8 lay)
                          (cons 10 p1) (cons 11 p2) (cons 12 p3) (cons 13 p4))))
  (if e e (entlast)))

(defun at-structure:ai-rebar-dot (pt grade dia size layer / r lay e)
  "AI 入口：在 pt 画钢筋点（实心菱形），返回图元。
  pt: 位置；grade: 级别 1~4（nil 不写级别文字）；dia: 直径(mm，nil 不写)；
  size: 点半径（图面单位，nil 取 1.5mmx比例）；layer: 图层（nil 用 REBAR 层）。
  说明: grade/dia 给全时在点右上写 \"nΦdia\" 形式的级别文字（仅作对照，不参与统计）。
  示例: (at-structure:ai-rebar-dot '(0 0) 3 20 nil nil)"
  "ename 或列表"
  "(at-structure:ai-rebar-dot '(0 0) 3 20 nil nil)"
  (cond
    ((null pt) (princ "at-structure: 钢筋点 - 缺少位置") nil)
    (t
     (setq r (if (and (numberp size) (> size 0.0)) size
                 (* 1.5 (at-structure:num-scale)))
           lay (at-structure:rebar-layer* layer)
           e (at-structure:rebar-dot-ent pt r lay))
     (if (and e (numberp grade) (numberp dia))
         (list e (entity:make-text
                  (strcat (at-structure:grade-sym grade)
                          (at-structure:fmt dia 0))
                  (list (+ (car pt) (* 1.6 r))
                        (+ (cadr pt) (* 1.6 r)) 0.0)
                  (* 2.5 (at-structure:num-scale)) 0 1.0 0 "LM"))
         e))))

(defun at-structure:ai-rebar-row (p1 p2 n grade dia size layer
                                  / lay len u i pt res)
  "AI 入口：在 p1->p2 之间等距布置 n 个钢筋点（含两端），返回图元列表。
  p1/p2: 起终点；n: 个数（>=2）；grade/dia/size/layer 同 ai-rebar-dot。
  示例: (at-structure:ai-rebar-row '(0 0) '(3000 0) 4 3 20 nil nil)"
  "ename 列表或 nil"
  "(at-structure:ai-rebar-row '(0 0) '(3000 0) 4 3 20 nil nil)"
  (cond
    ((or (null p1) (null p2) (not (numberp n)) (< n 2))
     (princ "at-structure: 钢筋成排 - 需要两点与 >=2 的个数") nil)
    ((< (setq len (distance p1 p2)) 1e-9)
     (princ "at-structure: 钢筋成排 - 两点重合") nil)
    (t
     (setq u (list (/ (- (car p2) (car p1)) len)
                   (/ (- (cadr p2) (cadr p1)) len)
                   0.0)
           lay (at-structure:rebar-layer* layer)
           res nil
           i 0)
     (while (< i (fix n))
       (setq pt (list (+ (car p1) (* len (car u) (/ i (float (1- (fix n))))))
                      (+ (cadr p1) (* len (cadr u) (/ i (float (1- (fix n))))))
                      0.0))
       (setq res (cons (at-structure:rebar-dot-ent
                        pt (if (and (numberp size) (> size 0.0)) size
                               (* 1.5 (at-structure:num-scale)))
                        lay)
                       res))
       (setq i (1+ i)))
     (if (and (numberp grade) (numberp dia))
         (setq res (cons (at-structure:ai-rebar-label
                          p1 p2 (fix n) grade dia nil nil layer)
                         res)))
     (vl-remove nil (reverse res)))))

(defun at-structure:ai-rebar-row-spacing (p1 p2 spacing grade dia size layer
                                          / lay len u i pt res)
  "AI 入口：沿 p1->p2 按 spacing 间距布置钢筋点（从 p1 起，末端不足一个间距也补点），
  返回图元列表。
  p1/p2: 起终点；spacing: 间距（图面单位，>0）；grade/dia/size/layer 同 ai-rebar-dot。
  示例: (at-structure:ai-rebar-row-spacing '(0 0) '(3000 0) 200 3 20 nil nil)"
  "ename 列表或 nil"
  "(at-structure:ai-rebar-row-spacing '(0 0) '(3000 0) 200 3 20 nil nil)"
  (cond
    ((or (null p1) (null p2) (not (numberp spacing)) (<= spacing 0.0))
     (princ "at-structure: 钢筋成排 - 需要两点与正间距") nil)
    ((< (setq len (distance p1 p2)) 1e-9)
     (princ "at-structure: 钢筋成排 - 两点重合") nil)
    (t
     (setq u (list (/ (- (car p2) (car p1)) len)
                   (/ (- (cadr p2) (cadr p1)) len)
                   0.0)
           lay (at-structure:rebar-layer* layer)
           res nil
           i 0)
     (while (<= (* i spacing) len)
       (setq pt (list (+ (car p1) (* i spacing (car u)))
                      (+ (cadr p1) (* i spacing (cadr u)))
                      0.0))
       (setq res (cons (at-structure:rebar-dot-ent
                        pt (if (and (numberp size) (> size 0.0)) size
                               (* 1.5 (at-structure:num-scale)))
                        lay)
                       res))
       (setq i (1+ i)))
     (if (and (numberp grade) (numberp dia))
         (setq res (cons (at-structure:ai-rebar-label
                          p1 p2 (fix i) grade dia spacing nil layer)
                         res)))
     (vl-remove nil (reverse res)))))

(defun at-structure:ai-rebar-label (p1 p2 n grade dia spacing h layer
                                    / mid txt e lay)
  "AI 入口：在 p1-p2 中点写钢筋标注 \"n<级别符号>dia@spacing\"，返回文字图元。
  p1/p2: 标注位置两点；n: 根数；grade: 级别 1~4；dia: 直径(mm)；
  spacing: 间距（nil 不写 @间距）；h: 字高（nil 取 2.5mmx比例）；layer: 图层。
  示例: (at-structure:ai-rebar-label '(0 0) '(3000 0) 4 3 20 200 nil nil)"
  "TEXT 图元或 nil"
  "(at-structure:ai-rebar-label '(0 0) '(3000 0) 4 3 20 200 nil nil)"
  (cond
    ((or (null p1) (null p2) (not (numberp n)) (not (numberp dia)))
     (princ "at-structure: 钢筋标注 - 需要两点、根数、直径") nil)
    (t
     (setq mid (point:mid p1 p2)
           txt (strcat (at-structure:fmt n 0)
                       (at-structure:grade-sym (if (numberp grade) grade 3))
                       (at-structure:fmt dia 0)
                       (if (and (numberp spacing) (> spacing 0.0))
                           (strcat "@" (at-structure:fmt spacing 0))
                           ""))
           h (if (numberp h) h (* 2.5 (at-structure:num-scale)))
           lay (at-structure:rebar-layer* layer)
           e (entity:make-text txt
                               (list (car mid) (+ (cadr mid) (* 1.2 h)) 0.0)
                               h 0 1.0 0 "MB"))
     (if e (entity:putdxf e 8 lay))
     e)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-structure:rebar-dot (/ pt g d)
  "交互入口：点取位置画钢筋点（可选级别/直径文字）。"
  "ename 或列表"
  "(at-structure:rebar-dot)"
  (if (setq pt (getpoint "\n钢筋点位置: "))
      (progn
        (setq g (getint "\n级别 1~4 <3>: "))
        (setq d (getdist "\n直径(mm) <20>: "))
        (at-structure:ai-rebar-dot pt (if g g 3) (if d d 20.0) nil nil))))

(defun at-structure:rebar-row (/ p1 p2 n sp)
  "交互入口：两点之间等距或按间距布置钢筋点。"
  "ename 列表或 nil"
  "(at-structure:rebar-row)"
  (if (and (setq p1 (getpoint "\n起点: "))
           (setq p2 (getpoint p1 "\n终点: ")))
      (progn
        (setq sp (getdist p1 "\n间距 <0 表示按个数>: "))
        (if (and sp (> sp 0.0))
            (at-structure:ai-rebar-row-spacing p1 p2 sp 3 20.0 nil nil)
            (progn
              (setq n (getint "\n个数 <4>: "))
              (at-structure:ai-rebar-row p1 p2 (if n n 4) 3 20.0 nil nil))))))

(defun at-structure:rebar-label (/ p1 p2 n g d sp)
  "交互入口：写钢筋标注。"
  "TEXT 图元或 nil"
  "(at-structure:rebar-label)"
  (if (and (setq p1 (getpoint "\n标注起点: "))
           (setq p2 (getpoint p1 "\n标注终点: "))
           (setq n (getint "\n根数: "))
           (setq d (getdist "\n直径(mm): ")))
      (progn
        (setq g (getint "\n级别 1~4 <3>: "))
        (setq sp (getdist "\n间距 <回车不写>: "))
        (at-structure:ai-rebar-label p1 p2 n (if g g 3) d sp nil nil))))

(defun c:gangjind () "命令入口：钢筋点。" (at-structure:rebar-dot) (princ))
(defun c:gjth () "命令入口：钢筋成排布置。" (at-structure:rebar-row) (princ))

(princ)

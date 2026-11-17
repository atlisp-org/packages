;;; ============================================================
;;; at-structure/stirrup.lsp — 箍筋绘制与改写（复现 SLdesign `hguj` / `gujin`）
;;; AI 入口：at-structure:ai-stirrup / ai-stirrup-label / ai-stirrup-edit
;;; 命令：C:HGUJ / C:GUJIN
;;; ============================================================
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))
(if (null string:to-list) (require 'string:*))

(@:add-menus
 '(("结构工具"
    ("绘制箍筋" "(at-structure:stirrup)")
    ("改写箍筋" "(at-structure:stirrup-edit)"))))

;;; ---------------------------------------------------------------
;;; 内部
;;; ---------------------------------------------------------------

(defun at-structure:stirrup-sym (grade)
  "内部：箍筋级别符号（1~4 级，缺省 3 级）。"
  "字符串"
  "(at-structure:stirrup-sym 3) => \"%%132\""
  (at-structure:grade-sym (if (and (numberp grade) (>= grade 1) (<= grade 4))
                              grade
                              3)))

(defun at-structure:stirrup-text-str (grade dia sp1 sp2 legs / s)
  "内部：拼箍筋标注文字，如 %%1328@100/200(2)。"
  "字符串"
  "(at-structure:stirrup-text-str 3 8 100 200 2)"
  (setq s (strcat (at-structure:stirrup-sym grade)
                  (at-structure:fmt dia 0)
                  "@" (at-structure:fmt sp1 0)))
  (if (and (numberp sp2) (> sp2 0.0))
      (setq s (strcat s "/" (at-structure:fmt sp2 0))))
  (if (and (numberp legs) (> legs 0.0))
      (setq s (strcat s "(" (at-structure:fmt legs 0) ")")))
  s)

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun at-structure:ai-stirrup (p1 p2 dia grade hook size layer
                                / x0 x1 y0 y1 b h d hk lay pl e res ang)
  "AI 入口：按矩形对角点画封闭箍筋（矩形 + 一个角的 135 度弯钩），返回图元列表。
  p1/p2: 矩形对角点；dia: 箍筋直径(mm)，用于自动弯钩长度（10d）；
  grade: 级别 1~4（nil 取 3）；hook: 弯钩长度（nil 取 10d，最小 50 图面单位）；
  size: 钢筋线宽（图面单位，nil 取 0.35mmx比例）；layer: 图层（nil 用 REBAR 层）。
  示例: (at-structure:ai-stirrup '(0 0) '(400 600) 8 3 nil nil nil)"
  "ename 列表或 nil"
  "(at-structure:ai-stirrup '(0 0) '(400 600) 8 3 nil nil nil)"
  (cond
    ((or (null p1) (null p2)) (princ "at-structure: 箍筋 - 缺少角点") nil)
    (t
     (setq x0 (min (car p1) (car p2)) x1 (max (car p1) (car p2))
           y0 (min (cadr p1) (cadr p2)) y1 (max (cadr p1) (cadr p2))
           b (- x1 x0) h (- y1 y0)
           lay (at-structure:rebar-layer* layer)
           d (if (and (numberp dia) (> dia 0.0)) dia 8.0)
           ;; 弯钩 10d（d 为实际直径 mm，绘图单位即 mm，不再乘比例）
           hk (if (and (numberp hook) (> hook 0.0)) hook
                  (max (* 10.0 d) 50.0))
           size (if (and (numberp size) (> size 0.0)) size
                    (* 0.35 (at-structure:num-scale))))
     (cond
       ((or (< b 1e-6) (< h 1e-6))
        (princ "at-structure: 箍筋 - 矩形尺寸为 0") nil)
       (t
        ;; 封闭矩形
        (setq pl (entity:make-lwpolyline
                  (list (list x0 y0 0.0) (list x1 y0 0.0)
                        (list x1 y1 0.0) (list x0 y1 0.0))
                  nil size 1 0))
        (if pl
            (progn
              (entity:putdxf pl 8 lay)
              (entity:putdxf pl 62 256)))
        (setq res (list pl))
        ;; 左下角 135 度弯钩（两根：角上 + 底边偏移）
        (setq ang (/ pi 4.0))
        (setq e (entity:make-line (list x0 y0 0.0)
                                  (list (+ x0 (* hk (cos ang)))
                                        (+ y0 (* hk (sin ang))) 0.0)))
        (if e (progn (entity:putdxf e 8 lay) (setq res (cons e res))))
        (setq e (entity:make-line (list (+ x0 (* hk 0.55)) y0 0.0)
                                  (list (+ x0 (* hk 0.55) (* hk (cos ang)))
                                        (+ y0 (* hk (sin ang))) 0.0)))
        (if e (progn (entity:putdxf e 8 lay) (setq res (cons e res))))
        ;; 标注文字
        (setq e (entity:make-text
                 (at-structure:stirrup-text-str grade d
                                                (max 100.0 (* 12.0 d))
                                                nil 2)
                 (list x0 (+ y1 (* 2.0 (at-structure:num-scale))) 0.0)
                 (* 2.5 (at-structure:num-scale)) 0 1.0 0 "LB"))
        (if e (progn (entity:putdxf e 8 lay) (setq res (cons e res))))
        (vl-remove nil res))))))

(defun at-structure:ai-stirrup-label (pt grade dia sp1 sp2 legs h layer
                                      / e lay txt)
  "AI 入口：写箍筋标注文字（如 %%1328@100/200(2)），返回 TEXT 图元。
  pt: 插入点；grade: 级别 1~4；dia: 直径(mm)；sp1/sp2: 加密区/非加密区间距(mm)；
  legs: 肢数（nil 不写）；h: 字高（nil 取 2.5mmx比例）；layer: 图层（nil 用 REBAR 层）。
  示例: (at-structure:ai-stirrup-label '(0 0) 3 8 100 200 2 nil nil)"
  "TEXT 图元或 nil"
  "(at-structure:ai-stirrup-label '(0 0) 3 8 100 200 2 nil nil)"
  (cond
    ((or (null pt) (not (numberp dia)) (not (numberp sp1)))
     (princ "at-structure: 箍筋标注 - 需要位置、直径、间距") nil)
    (t
     (setq lay (at-structure:rebar-layer* layer)
           txt (at-structure:stirrup-text-str grade dia sp1 sp2 legs)
           h (if (numberp h) h (* 2.5 (at-structure:num-scale)))
           e (entity:make-text txt (list (car pt) (cadr pt) 0.0)
                               h 0 1.0 0 "LB"))
     (if e (progn (entity:putdxf e 8 lay) e) nil))))

(defun at-structure:ai-stirrup-edit (ents grade dia sp1 sp2 legs
                                     / n e txt new parts)
  "AI 入口：把选中的箍筋标注改成新的级别/直径/间距/肢数，返回修改个数。
  ents: 文字或选择集；grade: 1~4（nil 保留原级别）；dia: 直径(mm，nil 保留)；
  sp1/sp2: 间距(mm，nil 保留)；legs: 肢数（nil 保留原肢数）。
  说明: 只处理含 \"@\" 的文字；原文字中的肢数 \"(n)\" 在 legs 为 nil 时保留。
  示例: (at-structure:ai-stirrup-edit (ssget) 3 10 100 200 4)"
  "Int"
  "(at-structure:ai-stirrup-edit (ssget) 3 8 100 200 2)"
  (setq n 0)
  (foreach e (cond ((null ents) nil)
                   ((eq 'pickset (type ents)) (pickset:to-list ents))
                   ((p:enamep ents) (list ents))
                   ((listp ents) (vl-remove-if-not 'p:enamep ents)))
    (setq txt (entity:getdxf e 1))
    (if (and txt (stringp txt) (vl-string-search "@" txt))
        (progn
          ;; 解析原文字，未提供的参数保留原值
          (setq parts (at-structure:stirrup-parts txt))
          (if parts
              (setq new (at-structure:stirrup-text-str
                         (if (numberp grade) grade (nth 0 parts))
                         (if (numberp dia) dia (nth 1 parts))
                         (if (numberp sp1) sp1 (nth 2 parts))
                         (if (numberp sp2) sp2 (nth 3 parts))
                         (if (numberp legs) legs (nth 4 parts))))
              (setq new nil))
          (if new
              (progn
                (entity:putdxf e 1 new)
                (setq n (1+ n)))))))
  n)

;;; ---------------------------------------------------------------
;;; 文字解析（供改写用）
;;; ---------------------------------------------------------------

(defun at-structure:strip-sym (txt / s p)
  "内部：去掉文字中的钢筋级别符号（%%130~%%133），返回剩余串。"
  "字符串"
  "(at-structure:strip-sym \"%%1328@100\") => \"8@100\""
  (setq s (if (eq 'str (type txt)) txt ""))
  (foreach p '("%%130" "%%131" "%%132" "%%133")
    (while (vl-string-search p s)
      (setq s (string:subst-all "" p s))))
  s)

(defun at-structure:last-number (s / i c cur res)
  "内部：取字符串中最后一段连续数字（可含小数点）。"
  "字符串"
  "(at-structure:last-number \"A8x100\") => \"100\""
  (setq i 1 cur "" res "")
  (while (<= i (strlen s))
    (setq c (substr s i 1))
    (if (vl-string-search c "0123456789.")
        (setq cur (strcat cur c))
        (progn
          (if (/= cur "") (setq res cur))
          (setq cur "")))
    (setq i (1+ i)))
  (if (/= cur "") (setq res cur))
  res)

(defun at-structure:stirrup-parts (txt / s p at sp dia sp1 sp2 legs)
  "内部：拆解箍筋文字，返回 (级别 直径 间距1 间距2 肢数)；无法解析返回 nil。
  级别按 %%130~%%133 判定，缺省 3；直径取 @ 前最后一段数字；肢数取括号内数字。"
  "列表或 nil"
  "(at-structure:stirrup-parts \"%%1328@100/200(2)\") => (3 8.0 100.0 200.0 2.0)"
  (setq s (at-structure:strip-sym txt))
  (setq legs nil)
  (setq p (vl-string-search "(" s))
  (if p
      (progn
        (setq legs (atof (substr s (+ p 2))))
        (setq s (substr s 1 p))))
  (setq at (vl-string-search "@" s))
  (if (null at)
      nil
      (progn
        (setq dia (atof (at-structure:last-number (substr s 1 at)))
              sp (substr s (+ at 2))
              p (vl-string-search "/" sp))
        (if p
            (progn
              (setq sp1 (atof (substr sp 1 p))
                    sp2 (atof (substr sp (+ p 2)))))
            (setq sp1 (atof sp)))
        (if (<= dia 0.0) (setq dia 8.0))
        (list (at-structure:stirrup-grade txt) dia sp1
              (if (and sp2 (> sp2 0.0)) sp2 nil)
              (if (and legs (> legs 0.0)) legs nil)))))

(defun at-structure:stirrup-grade (txt)
  "内部：从文字判定钢筋级别（1~4），找不到返回 3。"
  "Int"
  "(at-structure:stirrup-grade \"%%1328@100\") => 3"
  (cond
    ((vl-string-search "%%133" txt) 4)
    ((vl-string-search "%%132" txt) 3)
    ((vl-string-search "%%131" txt) 2)
    ((vl-string-search "%%130" txt) 1)
    (t 3)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-structure:stirrup (/ p1 p2 d g)
  "交互入口：对角点画矩形箍筋，并写标注。"
  "ename 列表或 nil"
  "(at-structure:stirrup)"
  (if (and (setq p1 (getpoint "\n箍筋第一角点: "))
           (setq p2 (getpoint p1 "\n对角点: ")))
      (progn
        (setq d (getdist p1 "\n箍筋直径(mm) <8>: "))
        (setq g (getint "\n级别 1~4 <3>: "))
        (at-structure:ai-stirrup p1 p2 (if d d 8.0) (if g g 3) nil nil nil))))

(defun at-structure:stirrup-edit (/ ss d g s1 s2 lg)
  "交互入口：选箍筋标注后输入新的级别/直径/间距/肢数。"
  "Int 或 nil"
  "(at-structure:stirrup-edit)"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT"))))
      (progn
        (setq g (getint "\n级别 1~4 <保留>: "))
        (setq d (getdist "\n直径(mm) <保留>: "))
        (setq s1 (getdist "\n加密区间距 <保留>: "))
        (setq s2 (getdist "\n非加密区间距 <保留>: "))
        (setq lg (getint "\n肢数 <保留>: "))
        (at-structure:ai-stirrup-edit ss g d s1 s2 lg))))

(defun c:hguj () "命令入口：绘制箍筋。" (at-structure:stirrup) (princ))
(defun c:gujin () "命令入口：改写箍筋标注。" (at-structure:stirrup-edit) (princ))

(princ)

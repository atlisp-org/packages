;;; ============================================================
;;; at-structure/slab-rebar.lsp — 板筋绘制（复现 SLdesign `ban-zj` 板正筋 / `ban-fj` 板负筋）
;;; AI 入口：at-structure:ai-slab-rebar / ai-slab-rebar-text
;;; 命令：C:BAN-ZJ / C:BAN-FJ
;;; ============================================================
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))
(if (null point:mid) (require 'point:*))

(@:add-menus
 '(("结构工具"
    ("板正筋" "(at-structure:slab-rebar-bottom)")
    ("板负筋" "(at-structure:slab-rebar-top)"))))

;;; ---------------------------------------------------------------
;;; 内部
;;; ---------------------------------------------------------------

(defun at-structure:slab-hook (pt ang len lay / e)
  "内部：在 pt 沿 ang 方向画弯钩线。"
  "ename 或 nil"
  "(at-structure:slab-hook '(0 0) 1.5708 100 \"REBAR\")"
  (setq e (entity:make-line (list (car pt) (cadr pt) 0.0)
                            (list (+ (car pt) (* len (cos ang)))
                                  (+ (cadr pt) (* len (sin ang)))
                                  0.0)))
  (if e (entity:putdxf e 8 lay))
  e)

(defun at-structure:slab-text-str (grade dia spacing)
  "内部：拼板筋标注文字，如 %%1328@200。"
  "字符串"
  "(at-structure:slab-text-str 3 8 200)"
  (strcat (at-structure:stirrup-sym grade)
          (at-structure:fmt dia 0)
          (if (and (numberp spacing) (> spacing 0.0))
              (strcat "@" (at-structure:fmt spacing 0))
              "")))

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun at-structure:ai-slab-rebar (p1 p2 kind grade dia hook spacing h layer
                                   / ang nang lay d hk size res e mid txt)
  "AI 入口：画一根板筋（主筋 + 两端弯钩 + 可选标注），返回图元列表。
  p1/p2: 主筋两端点；kind: \"bottom\" 板正筋（弯钩朝上）/ \"top\" 板负筋（弯钩朝下）；
  grade: 级别 1~4（nil 取 3）；dia: 直径(mm，nil 取 8)；
  hook: 弯钩长度（nil 取 15d，0 表示不画弯钩）；
  spacing: 标注间距(mm，nil 不写标注)；h: 标注字高（nil 取 2.5mmx比例）；
  layer: 图层（nil 用 REBAR 层）。
  示例: (at-structure:ai-slab-rebar '(0 0) '(3000 0) \"bottom\" 3 8 nil 200 nil nil)"
  "ename 列表或 nil"
  "(at-structure:ai-slab-rebar '(0 0) '(3000 0) \"bottom\" 3 8 nil 200 nil nil)"
  (cond
    ((or (null p1) (null p2)) (princ "at-structure: 板筋 - 缺少端点") nil)
    ((< (distance p1 p2) 1e-9) (princ "at-structure: 板筋 - 两点重合") nil)
    (t
     (setq ang (angle p1 p2)
           nang (if (= "top" (at-structure:slab-kind* kind))
                    (- ang (/ pi 2.0))
                    (+ ang (/ pi 2.0)))
           lay (at-structure:rebar-layer* layer)
           d (if (and (numberp dia) (> dia 0.0)) dia 8.0)
           hk (cond ((and (numberp hook) (> hook 0.0)) hook)
                    ((and (numberp hook) (= hook 0.0)) 0.0)
                    (t (* 15.0 d)))
           size (* 0.35 (at-structure:num-scale))
           res nil)
     (setq e (entity:make-line (list (car p1) (cadr p1) 0.0)
                               (list (car p2) (cadr p2) 0.0)))
     (if e
         (progn
           (entity:putdxf e 8 lay)
           (if (numberp size) (entity:putdxf e 370 25))
           (setq res (cons e res))))
     (if (> hk 0.0)
         (progn
           (setq e (at-structure:slab-hook p1 nang hk lay))
           (if e (setq res (cons e res)))
           (setq e (at-structure:slab-hook p2 nang hk lay))
           (if e (setq res (cons e res)))))
     (if (and (numberp spacing) (> spacing 0.0))
         (progn
           (setq mid (point:mid p1 p2)
                 txt (at-structure:slab-text-str grade d spacing)
                 h (if (numberp h) h (* 2.5 (at-structure:num-scale)))
                 ang (angle p1 p2))
           (setq e (entity:make-text
                    txt
                    (list (+ (car mid) (* 2.0 h (cos nang)))
                          (+ (cadr mid) (* 2.0 h (sin nang)))
                          0.0)
                    h 0 1.0 0 "LM"))
           (if e
               (progn
                 (entity:putdxf e 8 lay)
                 (setq res (cons e res))))))
     (vl-remove nil res))))

(defun at-structure:ai-slab-rebar-text (pt grade dia spacing h layer
                                        / e lay)
  "AI 入口：写板筋标注文字（如 %%1328@200），返回 TEXT 图元。
  pt: 插入点；grade: 级别 1~4；dia: 直径(mm)；spacing: 间距(mm，nil 不写)；
  h: 字高（nil 取 2.5mmx比例）；layer: 图层（nil 用 REBAR 层）。
  示例: (at-structure:ai-slab-rebar-text '(0 0) 3 8 200 nil nil)"
  "TEXT 图元或 nil"
  "(at-structure:ai-slab-rebar-text '(0 0) 3 8 200 nil nil)"
  (cond
    ((or (null pt) (not (numberp dia))) (princ "at-structure: 板筋标注 - 需要位置与直径") nil)
    (t
     (setq lay (at-structure:rebar-layer* layer)
           e (entity:make-text (at-structure:slab-text-str grade dia spacing)
                               (list (car pt) (cadr pt) 0.0)
                               (if (numberp h) h (* 2.5 (at-structure:num-scale)))
                               0 1.0 0 "LB"))
     (if e (progn (entity:putdxf e 8 lay) e) nil))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-structure:slab-rebar-draw (kind / p1 p2 d g sp)
  "内部：板筋交互绘制（kind 为 bottom/top）。"
  "ename 列表或 nil"
  "(at-structure:slab-rebar-draw \"bottom\")"
  (if (and (setq p1 (getpoint "\n板筋起点: "))
           (setq p2 (getpoint p1 "\n终点: ")))
      (progn
        (setq d (getdist p1 "\n直径(mm) <8>: "))
        (setq g (getint "\n级别 1~4 <3>: "))
        (setq sp (getdist p1 "\n标注间距 <200>: "))
        (at-structure:ai-slab-rebar p1 p2 kind (if g g 3) (if d d 8.0)
                                    nil (if sp sp 200.0) nil nil))))

(defun at-structure:slab-rebar-bottom (/)
  "交互入口：画板正筋（弯钩朝上）。"
  "ename 列表或 nil"
  "(at-structure:slab-rebar-bottom)"
  (at-structure:slab-rebar-draw "bottom"))

(defun at-structure:slab-rebar-top (/)
  "交互入口：画板负筋（弯钩朝下）。"
  "ename 列表或 nil"
  "(at-structure:slab-rebar-top)"
  (at-structure:slab-rebar-draw "top"))

(defun c:ban-zj () "命令入口：板正筋。" (at-structure:slab-rebar-bottom) (princ))
(defun c:ban-fj () "命令入口：板负筋。" (at-structure:slab-rebar-top) (princ))

(defun at-structure:slab-kind* (kind / k)
  "内部：归一块筋类型，兼容正/负筋及 SLdesign 命令名，返回 \"bottom\" 或 \"top\"。"
  "字符串"
  "(at-structure:slab-kind* \"ban-fj\") => \"top\""
  (setq k (strcase (if (stringp kind) kind "")))
  (cond
    ((or (= k "TOP") (= k "负筋") (= k "BAN-FJ")) "top")
    (t "bottom")))

(princ)

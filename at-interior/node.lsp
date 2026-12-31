;;; ============================================================
;;; at-interior/node.lsp — 剖面节点构造生成器（MUCAD-P1-2）
;;;   统一节点生成入口 at-interior:ai-node：
;;;     glass 玻璃 / stone 石材 / wood 木作 / hard-pack 硬包 /
;;;     keel 龙骨 / steel 型钢 / angle 角钢 / weld 焊缝 /
;;;     drawer 抽屉 / linear-light 线性灯 / embed-plate 预埋板 /
;;;     layers 构造层
;;;   参数化（厚度/层级/间距/材质），自动材料标注与图例，
;;;   生成后几何/图层/标注校验，参数越界拒绝，
;;;   字高/图例随出图比例（scale=比例分母，1:scale）。
;;;   标准节点检索/插入复用 std-details 与 at-library 图库能力；
;;;   平面剖切联动绘制剖切符+剖面号并生成节点。
;;; ============================================================

;; ==================== 内部工具 ====================

(defun at-interior:--node-str (v)
  "内部：任意值转字符串（nil -> 空串）。"
  "字符串"
  "(at-interior:--node-str nil)"
  (if (null v) "" (if (stringp v) v (vl-princ-to-string v))))

(defun at-interior:--node-opt (opts key default / pair hit)
  "内部：取字符串键 opts 字段（键名大小写不敏感），缺省返回 default。"
  "值或 default"
  "(at-interior:--node-opt '((\"thk\" . 18.0)) \"thk\" 12.0)"
  (setq hit nil pair nil)
  (if (listp opts)
      (foreach item opts
        (if (and (null hit) (consp item)
                 (= (strcase (at-interior:--node-str (car item)))
                    (strcase key)))
            (setq hit T pair item))))
  (if hit (cdr pair) default))

(defun at-interior:--node-attach (alist key val / out hit k)
  "内部：在字符串键 alist 上设置 key=val（存在则替换）。"
  "alist"
  "(at-interior:--node-attach nil \"ok\" T)"
  (setq out nil hit nil k (strcase key))
  (foreach pair alist
    (if (and (null hit) (consp pair)
             (= (strcase (at-interior:--node-str (car pair))) k))
        (progn (setq out (cons (cons key val) out) hit T))
        (setq out (cons pair out))))
  (if hit (reverse out) (reverse (cons (cons key val) out))))

(defun at-interior:--node-pt-p (p)
  "内部：二维/三维点表校验（数值有限）。"
  "T 或 nil"
  "(at-interior:--node-pt-p '(0 0))"
  (if (and (listp p) (>= (length p) 2)
           (numberp (car p)) (numberp (cadr p)))
      (and (<= (abs (car p)) 1.0e12) (<= (abs (cadr p)) 1.0e12))
      nil))

(defun at-interior:--node-num (opts key default lo hi / v)
  "内部：取数值参数并做范围校验，越界打印原因并返回 nil。"
  "数值或 nil"
  "(at-interior:--node-num '((\"thk\" . 18.0)) \"thk\" 18.0 1.0 300.0)"
  (setq v (at-interior:--node-opt opts key default))
  (if (and (numberp v) (>= v lo) (<= v hi))
      (float v)
      (progn
        (princ (strcat "\n参数越界拒绝: " key " 需为 " (rtos lo 2 2)
                       "~" (rtos hi 2 2) " 之间的数值"))
        nil)))

(defun at-interior:--node-mat (mat / k)
  "内部：材料关键字 -> (键 显示名 填充图案)。"
  "list"
  "(at-interior:--node-mat \"stone\")"
  (setq k (strcase (at-interior:--node-str mat)))
  (cond
    ((or (= k "GLASS") (= k "玻璃")) (list "glass" "玻璃" "glass"))
    ((or (= k "STONE") (= k "石材")) (list "stone" "石材" "stone"))
    ((or (= k "WOOD") (= k "实木")) (list "wood" "实木" "wood"))
    ((or (= k "PLY") (= k "多层板") (= k "基层板")) (list "ply" "多层板" "ply"))
    ((or (= k "SOLID") (= k "实心") (= k "实心板")) (list "solid" "实心板" "solid"))
    ((or (= k "CONC") (= k "CONCRETE") (= k "混凝土")) (list "conc" "混凝土" "conc"))
    ((or (= k "INSU") (= k "岩棉") (= k "隔音棉")) (list "insu" "隔音棉" "conc"))
    ((or (= k "HARD") (= k "硬包")) (list "hard" "硬包" "ply"))
    ((or (= k "STEEL") (= k "型钢") (= k "钢板") (= k "角钢")) (list "steel" "型钢" "solid"))
    ((or (= k "WELD") (= k "焊缝")) (list "weld" "焊缝" "solid"))
    ((= k "") (list "solid" "构造" "solid"))
    (t (list (strcase k) (at-interior:--node-str mat) "solid"))))

(defun at-interior:--node-fill (key / info)
  "内部：材料键 -> 填充图案名（复用 mi-fill-spec 与既有图案）。"
  "字符串"
  "(at-interior:--node-fill \"glass\")"
  (setq info (mi-fill-spec key))
  (if info (car info) "SOLID"))

(defun at-interior:--node-uniq-mats (mats / out m hit)
  "内部：材料三元组去重（按材料键）。"
  "list"
  "(at-interior:--node-uniq-mats nil)"
  (setq out nil)
  (foreach m mats
    (setq hit nil)
    (foreach x out
      (if (equal (car x) (car m)) (setq hit T)))
    (if (not hit) (setq out (append out (list m)))))
  out)

(defun at-interior:--node-ents-since (last0 / e out)
  "内部：收集 last0 之后新建的图元（last0=nil 时从首图元起）。"
  "ename 表"
  "(at-interior:--node-ents-since (entlast))"
  (setq e (if last0 (entnext last0) (entnext)))
  (while e
    (setq out (cons e out)
          e (entnext e)))
  (reverse out))

;; ==================== 自动标注 / 图例 ====================

(defun at-interior:--node-annotate (p1 p2 labels h / v w base u pt ents i)
  "内部：在节点右侧自动生成材料标注文本，返回文本图元表。"
  "ename 表或 nil"
  "(at-interior:--node-annotate '(0 0) '(1000 0) '(\"石材 20厚\") 2.5)"
  (setq ents '())
  (if (and labels (> (length labels) 0) (numberp h) (> h 0.0))
      (progn
        (mi-ensure-layer "mi-annot" 7 nil)
        (setvar "CLAYER" "mi-annot")
        (setq w (mi-len (mi-vec p1 p2))
              v (mi-norm (mi-vec p1 p2))
              u (mi-perp (mi-vec p1 p2) 0))
        (if (< w 0.001) (setq v '(1.0 0.0) u '(0.0 1.0)))
        (setq base (mi-off p2 (mi-scale v (* 2.0 h)))
              i 0)
        (foreach s labels
          (setq pt (mi-off base (mi-scale u (* i 1.7 h))))
          (setq ents (append ents (list (mi-text-l s pt h 0.0))))
          (setq i (1+ i)))))
  (vl-remove nil ents))

(defun at-interior:--node-legend (mats pt scale text-h / ents x y sw tx i h step w)
  "内部：在 pt 处生成材料图例（色块+名称），返回图元表。"
  "ename 表或 nil"
  "(at-interior:--node-legend nil '(0 0) 1.0 2.5)"
  (setq ents '())
  (if (and mats pt (numberp scale) (> scale 0.0) (numberp text-h) (> text-h 0.0))
      (progn
        (mi-ensure-layer "mi-sec" 8 nil)
        (mi-ensure-layer "mi-annot" 7 nil)
        (setq h text-h
              step (* h 1.8)
              w  (* 30.0 scale)
              x  (car pt)
              y  (cadr pt)
              i  0)
        (setvar "CLAYER" "mi-annot")
        (setq ents (append ents (list (mi-text-l "图例" (list x (+ y h)) (* h 1.1) 0.0))))
        (setq y (- y (* h 1.2)))
        (foreach m mats
          (setq sw (mi-axis-rect (list x (- y (* 6.0 scale)))
                                 (list (+ x w) (+ y (* 6.0 scale)))))
          (setvar "CLAYER" "mi-sec")
          (setq ents (append ents
                             (list sw (mi-hatch sw (at-interior:--node-fill (car m)) 1.0))))
          (setvar "CLAYER" "mi-annot")
          (setq tx (list (+ x w (* 5.0 scale)) (- y (* h 0.5))))
          (setq ents (append ents (list (mi-text-l (cadr m) tx h 0.0))))
          (setq y (- y step))
          (setq i (1+ i)))))
  (vl-remove nil ents))

;; ==================== 几何/图层/标注校验 ====================

(defun at-interior:ai-node-audit (ents opts / lst e data typ lay layers missing badlay
                                  texts n vals xmin xmax ymin ymax pt p coords
                                  allow errs geo-ok lay-ok ann-ok min-ann ok)
  "AI 入口：校验节点生成后的几何/图层/标注，返回校验结果 alist。
  ents: 图元名或图元名表；opts 字符串键可选：layers（允许图层名表）、
  min-annotations（最少文本标注数，缺省 0）。
  返回 schema/ok/entity_count/missing/layers/bbox/text_count/annotations/
  geometry_ok/layer_ok/annotation_ok/errors。"
  "alist"
  "(at-interior:ai-node-audit (at-interior:ai-sec-wood '(0 0) '(1000 0) 18 \"ply\") nil)"
  ;; 兼容传入 ai-node 的结果 alist
  (if (and (listp ents) (> (length ents) 0)
           (listp (car ents)) (consp (car (car ents))))
      (setq ents (cdr (assoc "entities" ents))))
  (setq lst nil)
  (cond
    ((null ents) (setq lst nil))
    ((= 'ename (type ents)) (setq lst (list ents)))
    ((listp ents)
     (foreach e ents
       (if (and e (= 'ename (type e))) (setq lst (append lst (list e)))))))
  (setq layers nil missing 0 badlay nil texts nil n 0
        xmin nil xmax nil ymin nil ymax nil errs nil)
  (setq allow (at-interior:--node-opt opts "layers" nil)
        min-ann (at-interior:--node-opt opts "min-annotations" 0))
  (if (not (numberp min-ann)) (setq min-ann 0))
  (foreach e lst
    (setq data (vl-catch-all-apply 'entget (list e)))
    (if (or (vl-catch-all-error-p data) (null data))
        (progn
          (setq missing (1+ missing))
          (setq errs (append errs (list "entity-missing"))))
        (progn
          (setq n (1+ n)
                typ (cdr (assoc 0 data))
                lay (cdr (assoc 8 data)))
          (if (or (null lay) (= lay "") (= lay "0"))
              (setq badlay (append badlay (list (if lay lay "<nil>"))))
              (if (not (member lay layers)) (setq layers (append layers (list lay)))))
          (if (and allow (not (member lay allow)))
              (setq badlay (append badlay (list lay))))
          ;; 文本图元收集
          (if (member typ '("TEXT" "MTEXT"))
              (progn
                (setq vals (at-interior:--node-str (cdr (assoc 1 data))))
                (if (/= vals "")
                    (progn (setq texts (append texts (list vals)))
                           (setq n n)))
                (if (= vals "") (setq errs (append errs (list "empty-text"))))))
          ;; 取 10/11 组码点计算包围盒
          (foreach pair data
            (if (member (car pair) '(10 11))
                (progn
                  (setq pt (cdr pair))
                  (if (at-interior:--node-pt-p pt)
                      (progn
                        (setq p (list (car pt) (cadr pt)))
                        (if (or (null xmin) (< (car p) xmin)) (setq xmin (car p)))
                        (if (or (null xmax) (> (car p) xmax)) (setq xmax (car p)))
                        (if (or (null ymin) (< (cadr p) ymin)) (setq ymin (cadr p)))
                        (if (or (null ymax) (> (cadr p) ymax)) (setq ymax (cadr p)))))))))))
  (setq geo-ok (and (> n 0) (= missing 0)
                    (numberp xmin) (numberp xmax) (numberp ymin) (numberp ymax)
                    (or (> (- xmax xmin) 0.0001) (> (- ymax ymin) 0.0001)))
        lay-ok (and (= missing 0) (null badlay) (> (length layers) 0))
        ann-ok (and (>= (length texts) min-ann) (null errs))
        ok (and geo-ok lay-ok ann-ok))
  (if (not geo-ok) (setq errs (append errs (list "geometry-invalid"))))
  (if (not lay-ok) (setq errs (append errs (list "layer-invalid"))))
  (if (not ann-ok) (setq errs (append errs (list "annotation-invalid"))))
  (list (cons "schema" "atlisp.node-audit.v1")
        (cons "ok" (if ok T nil))
        (cons "entity_count" n)
        (cons "missing" missing)
        (cons "layers" layers)
        (cons "bad_layers" badlay)
        (cons "bbox" (if (numberp xmin)
                         (list xmin ymin xmax ymax)
                         nil))
        (cons "text_count" (length texts))
        (cons "annotations" texts)
        (cons "geometry_ok" (if geo-ok T nil))
        (cons "layer_ok" (if lay-ok T nil))
        (cons "annotation_ok" (if ann-ok T nil))
        (cons "errors" errs)))

;; ==================== 新增节点几何（硬包/龙骨/角钢/线性灯/预埋板/构造层） ====================

(defun at-interior:--node-hard-pack (p1 p2 opts / thk bthk sp gap w v u ents
                                     labels base fin i a b)
  "内部：硬包节点（基层板+硬包饰面+分格缝），返回 (图元表 材料表 标注表)。"
  "list 或 nil"
  "(at-interior:--node-hard-pack '(0 0) '(2000 0) nil)"
  (setq thk (at-interior:--node-num opts "thk" 12.0 1.0 200.0)
        bthk (at-interior:--node-num opts "base-thk" 18.0 1.0 500.0)
        sp (at-interior:--node-num opts "spacing" 600.0 20.0 10000.0)
        gap (at-interior:--node-num opts "gap" 5.0 0.0 50.0))
  (if (and thk bthk sp gap
           (or (= gap 0.0) (<= gap thk))
           (>= sp (* 2.0 gap)))
      (progn
        (mi-ensure-layer "mi-sec" 8 nil)
        (setvar "CLAYER" "mi-sec")
        (setq w (mi-len (mi-vec p1 p2))
              v (mi-norm (mi-vec p1 p2))
              u (mi-perp (mi-vec p1 p2) 0)
              base (mi-rect p1 p2 bthk 0)
              fin (mi-rect (mi-off p1 (mi-scale u bthk))
                           (mi-off p2 (mi-scale u bthk)) thk 0)
              ents (list base (mi-hatch base (at-interior:--node-fill "ply") 1.0)
                         fin (mi-hatch fin (at-interior:--node-fill "hard") 1.0))
              labels (list (strcat "硬包饰面 " (rtos thk 2 0) "厚")
                           (strcat "基层板 " (rtos bthk 2 0) "厚")
                           (strcat "分格间距 " (rtos sp 2 0)))
              i sp)
        (while (< i (- w 1.0))
          (setq a (mi-off p1 (mi-scale v (- i (/ gap 2.0)))))
          (setq b (mi-off p1 (mi-scale v (+ i (/ gap 2.0)))))
          (setq ents (append ents
                             (list (mi-line (mi-off a (mi-scale u bthk))
                                            (mi-off a (mi-scale u (+ bthk thk))))
                                   (mi-line (mi-off b (mi-scale u bthk))
                                            (mi-off b (mi-scale u (+ bthk thk)))))))
          (setq i (+ i sp)))
        (list ents
              (list (list "ply" "基层板" "ply")
                    (list "hard" "硬包" "ply"))
              labels))
      nil))

(defun at-interior:--node-keel (p1 p2 opts / h thk bthk sp sw w v u ents
                                labels i y0 y1 cav a b t1 t2)
  "内部：轻钢龙骨板墙节点（上下横龙骨+竖龙骨@间距+双面石膏板+隔音棉）。"
  "list 或 nil"
  "(at-interior:--node-keel '(0 0) '(3000 0) nil)"
  (setq h (at-interior:--node-num opts "height" 3000.0 10.0 20000.0)
        thk (at-interior:--node-num opts "thk" 100.0 30.0 1000.0)
        bthk (at-interior:--node-num opts "board-thk" 12.0 1.0 50.0)
        sp (at-interior:--node-num opts "spacing" 600.0 50.0 5000.0)
        sw (at-interior:--node-num opts "stud-w" 50.0 5.0 200.0))
  (if (and h thk bthk sp sw
           (> thk (+ (* 2.0 bthk) sw))
           (> h 100.0))
      (progn
        (mi-ensure-layer "mi-sec" 8 nil)
        (setvar "CLAYER" "mi-sec")
        (setq w (mi-len (mi-vec p1 p2))
              v (mi-norm (mi-vec p1 p2))
              u (mi-perp (mi-vec p1 p2) 0)
              y0 (+ bthk 40.0)
              y1 (- h bthk 40.0))
        (if (<= y1 y0)
            nil
            (progn
              (setq ents (list (mi-rect p1 p2 h 0)
                               (mi-rect p1 p2 bthk 0)
                               (mi-rect (mi-off p1 (mi-scale u (- h bthk)))
                                        (mi-off p2 (mi-scale u (- h bthk))) bthk 0)
                               (mi-rect p1 p2 40.0 0)
                               (mi-rect (mi-off p1 (mi-scale u (- h 40.0)))
                                        (mi-off p2 (mi-scale u (- h 40.0))) 40.0 0)))
              (setq ents (append ents
                                 (list (mi-rect (mi-off p1 (mi-scale u bthk))
                                                (mi-off p1 (mi-scale u (- h bthk))) bthk 0)
                                       (mi-rect (mi-off p2 (mi-scale u bthk))
                                                (mi-off p2 (mi-scale u (- h bthk))) bthk 0))))
              (setq cav (mi-rect (mi-off p1 (mi-scale u 40.0))
                                 (mi-off p2 (mi-scale u 40.0))
                                 (- h 80.0) 0))
              (if cav (setq ents (append ents (list (mi-hatch cav "CONCRETE" 1.0)))))
              (setq i 0.0)
              (while (<= (+ i sw) w)
                (setq t1 (mi-off (mi-off p1 (mi-scale v i)) (mi-scale u y0))
                      t2 (mi-off (mi-off p1 (mi-scale v i)) (mi-scale u y1)))
                (setq ents (append ents (list (mi-line t1 t2))))
                (setq t1 (mi-off (mi-off p1 (mi-scale v (+ i sw))) (mi-scale u y0))
                      t2 (mi-off (mi-off p1 (mi-scale v (+ i sw))) (mi-scale u y1)))
                (setq ents (append ents (list (mi-line t1 t2))))
                (setq i (+ i sp)))
              (list ents
                    (list (list "steel" "轻钢龙骨" "solid")
                          (list "conc" "双面石膏板" "conc")
                          (list "insu" "隔音棉" "conc"))
                    (list (strcat "轻钢龙骨 @" (rtos sp 2 0))
                          "双面石膏板"
                          (strcat "墙厚 " (rtos thk 2 0) " 高 " (rtos h 2 0)))))))
      nil))

(defun at-interior:--node-angle (p1 p2 opts / a b thk u v ents pts poly)
  "内部：角钢截面节点（L 形轮廓+SOLID 填充），返回 (图元表 材料表 标注表)。"
  "list 或 nil"
  "(at-interior:--node-angle '(0 0) '(50 0) nil)"
  (setq a (at-interior:--node-num opts "leg-a" 50.0 5.0 1000.0)
        b (at-interior:--node-num opts "leg-b" 50.0 5.0 1000.0)
        thk (at-interior:--node-num opts "thk" 5.0 1.0 100.0))
  (if (and a b thk (< thk (min a b)))
      (progn
        (mi-ensure-layer "mi-sec" 8 nil)
        (setvar "CLAYER" "mi-sec")
        (setq v (mi-norm (mi-vec p1 p2))
              u (mi-perp (mi-vec p1 p2) 0)
              pts (list p1
                        (mi-off p1 (mi-scale v a))
                        (mi-off (mi-off p1 (mi-scale v a)) (mi-scale u thk))
                        (mi-off (mi-off p1 (mi-scale v thk)) (mi-scale u thk))
                        (mi-off (mi-off p1 (mi-scale v thk)) (mi-scale u b))
                        (mi-off p1 (mi-scale u b)))
              poly (mi-pline pts 1)
              ents (list poly (mi-hatch poly "SOLID" 1.0)))
        (list ents
              (list (list "steel" "角钢" "solid"))
              (list (strcat "角钢 L" (rtos a 2 0) "x" (rtos b 2 0)
                            "x" (rtos thk 2 0)))))
      nil))

(defun at-interior:--node-linear-light (p1 p2 opts / w h thk lw v u outer inner led
                                        ents)
  "内部：线性灯槽剖面节点（铝槽+灯带），返回 (图元表 材料表 标注表)。"
  "list 或 nil"
  "(at-interior:--node-linear-light '(0 0) '(50 0) nil)"
  (setq w (at-interior:--node-num opts "w" 50.0 10.0 500.0)
        h (at-interior:--node-num opts "h" 40.0 10.0 500.0)
        thk (at-interior:--node-num opts "thk" 3.0 0.5 30.0)
        lw (at-interior:--node-num opts "led-w" 10.0 1.0 200.0))
  (if (and w h thk lw
           (> w (* 4.0 thk))
           (> h (* 3.0 thk))
           (< lw (- w (* 2.0 thk))))
      (progn
        (mi-ensure-layer "mi-sec" 8 nil)
        (setvar "CLAYER" "mi-sec")
        (setq v (mi-norm (mi-vec p1 p2))
              u (mi-perp (mi-vec p1 p2) 0)
              outer (mi-rect p1 p2 h 0)
              inner (mi-rect (mi-off (mi-off p1 (mi-scale v thk)) (mi-scale u thk))
                             (mi-off (mi-off p2 (mi-scale v (- thk))) (mi-scale u thk))
                             (- h (* 2.0 thk)) 0)
              led (mi-rect (mi-off (mi-off p1 (mi-scale v (/ (- w lw) 2.0)))
                                   (mi-scale u thk))
                           (mi-off (mi-off p2 (mi-scale v (- (/ (- w lw) 2.0))))
                                   (mi-scale u thk))
                           2.0 0)
              ents (list outer inner (mi-hatch-ring outer inner "SOLID" 1.0)))
        (if led (setq ents (append ents (list led (mi-hatch led "SOLID" 1.0)))))
        (list ents
              (list (list "steel" "铝槽" "solid")
                    (list "solid" "LED灯带" "solid"))
              (list (strcat "线性灯 " (rtos w 2 0) "x" (rtos h 2 0))
                    "LED灯带")))
      nil))

(defun at-interior:--node-embed-plate (p1 p2 opts / thk sp len bd w v u ents
                                       i a b)
  "内部：预埋板节点（钢板+锚筋@间距），返回 (图元表 材料表 标注表)。"
  "list 或 nil"
  "(at-interior:--node-embed-plate '(0 0) '(400 0) nil)"
  (setq thk (at-interior:--node-num opts "thk" 10.0 1.0 100.0)
        sp (at-interior:--node-num opts "spacing" 300.0 20.0 5000.0)
        len (at-interior:--node-num opts "anchor-len" 150.0 10.0 2000.0)
        bd (at-interior:--node-num opts "bolt-d" 12.0 1.0 100.0))
  (if (and thk sp len bd (< bd sp))
      (progn
        (mi-ensure-layer "mi-sec" 8 nil)
        (setvar "CLAYER" "mi-sec")
        (setq w (mi-len (mi-vec p1 p2))
              v (mi-norm (mi-vec p1 p2))
              u (mi-perp (mi-vec p1 p2) 0)
              ents (list (mi-rect p1 p2 thk 0)))
        (setq ents (append ents (list (mi-hatch (car ents) "SOLID" 1.0))))
        (setq i (/ sp 2.0))
        (while (< i w)
          (setq a (mi-off (mi-off p1 (mi-scale v i)) (mi-scale u (- len)))
                b (mi-off p1 (mi-scale v i)))
          (setq ents (append ents
                             (list (mi-line a b)
                                   (mi-circle a (/ bd 2.0)))))
          (setq i (+ i sp)))
        (if (< w sp)
            (progn
              (setq a (mi-off (mi-off p1 (mi-scale v (/ w 2.0))) (mi-scale u (- len)))
                    b (mi-off p1 (mi-scale v (/ w 2.0))))
              (setq ents (append ents (list (mi-line a b) (mi-circle a (/ bd 2.0)))))))
        (list ents
              (list (list "steel" "预埋板" "solid")
                    (list "steel" "锚筋" "solid"))
              (list (strcat "预埋板 " (rtos thk 2 0) "厚")
                    (strcat "锚筋 @" (rtos sp 2 0)))))
      nil))

(defun at-interior:--node-construct (p1 p2 opts / mats raw n i tk ok raw-mat
                                     u v off a b info r ents labels mlist)
  "内部：构造层节点（多层材料水平构造），返回 (图元表 材料表 标注表)。"
  "list 或 nil"
  "(at-interior:--node-construct '(0 0) '(3000 0) '((\"layers\" . (20 30 50))))"
  (setq raw (at-interior:--node-opt opts "layers" nil)
        mats (at-interior:--node-opt opts "materials" nil))
  (if (numberp raw) (setq raw (list raw)))
  (if (and (stringp mats) (/= mats "")) (setq mats (list mats)))
  (if (not (and (listp raw) (> (length raw) 0) (<= (length raw) 20)))
      (progn
        (princ "\n参数越界拒绝: layers 需为 1~20 层厚度表")
        nil)
      (progn
        (setq ok T n 0)
        (foreach tk raw
          (if (or (not (numberp tk)) (<= tk 0.0) (> tk 2000.0))
              (setq ok nil)))
        (if (not ok)
            (progn
              (princ "\n参数越界拒绝: layers 每层厚度需为 0~2000 之间的正数")
              nil)
            (progn
              (setq u (mi-perp (mi-vec p1 p2) 0)
                    v (mi-norm (mi-vec p1 p2))
                    off 0.0
                    ents nil labels nil mlist nil
                    i 0)
              (while (< i (length raw))
                (setq tk (nth i raw))
                (setq raw-mat (if (and (listp mats) (> (length mats) i))
                                  (nth i mats) "conc"))
                (setq info (at-interior:--node-mat raw-mat)
                      a (mi-off p1 (mi-scale u off))
                      b (mi-off p2 (mi-scale u off))
                      r (mi-rect a b tk 0))
                (setq ents (append ents
                                   (list r (mi-hatch r (at-interior:--node-fill (car info)) 1.0))))
                (setq labels (append labels
                                     (list (strcat (itoa (1+ i)) " "
                                                   (cadr info) " "
                                                   (rtos tk 2 0) "厚"))))
                (setq mlist (append mlist (list info)))
                (setq off (+ off tk) i (1+ i)))
              (list ents mlist labels))))))

;; ==================== 统一节点生成入口 ====================

(defun at-interior:ai-node (kind p1 p2 opts / k scale text-h annotate legend
                            legend-pt ents mats labels res info typ thk h
                            hanger kind-s b a c d leg n mlist allents
                            ann-ents leg-ents lpt v w allowed audit min-ann
                            result)
  "AI 调用入口：统一剖面节点构造生成器（12 类节点，参数化+自动标注+图例+校验）。
  kind: glass/stone/wood/hard-pack/keel/steel/angle/weld/drawer/
        linear-light/embed-plate/layers（亦支持中文别名）。
  p1 p2: 节点基线两端点；opts: 字符串键 alist：
    thk/base-thk/spacing/gap/height/layers/materials/typ/leg/leg-a/leg-b/
    anchor-len/bolt-d/w/h/led-w/stud-w/board-thk/n/depth/a/b/c/d 等
    参数按节点类型取用；scale 出图比例分母（1:scale，缺省 1，字高=text-h*scale）；
    text-h 基准字高（缺省 2.5）；annotate/legend 缺省 T；legend-pt 图例插入点。
  参数越界/未知类型返回 nil 且不生成图元；成功返回结果 alist：
    schema/kind/ok/entities/geometry/annotations/legend/materials/labels/
    scale/text_height/layers/validation。
  示例: (at-interior:ai-node \"stone\" '(0 0) '(800 0) '((\"thk\" . 20) (\"scale\" . 10)))"
  "结果 alist 或 nil"
  "(at-interior:ai-node \"wood\" '(0 0) '(1200 0) '((\"thk\" . 18) (\"kind\" . \"ply\")))"
  (setq k (strcase (at-interior:--node-str kind))
        scale (at-interior:--node-opt opts "scale" 1.0)
        text-h (at-interior:--node-opt opts "text-h" 2.5)
        annotate (at-interior:--node-opt opts "annotate" T)
        legend (at-interior:--node-opt opts "legend" T)
        legend-pt (at-interior:--node-opt opts "legend-pt" nil))
  ;; 统一参数门禁（越界直接拒绝，不创建任何图元）
  (cond
    ((or (null p1) (null p2))
     (princ "\n缺少起点或终点") nil)
    ((not (at-interior:--node-pt-p p1))
     (princ "\n起点坐标无效") nil)
    ((not (at-interior:--node-pt-p p2))
     (princ "\n终点坐标无效") nil)
    ((< (mi-len (mi-vec p1 p2)) 0.5)
     (princ "\n两点距离过小，无法生成节点") nil)
    ((or (not (numberp scale)) (<= scale 0.0) (> scale 10000.0))
     (princ "\n参数越界拒绝: scale 需为 0~10000 之间的正数") nil)
    ((or (not (numberp text-h)) (<= text-h 0.0) (> text-h 1000.0))
     (princ "\n参数越界拒绝: text-h 需为 0~1000 之间的正数") nil)
    (t
     (setq res nil)
     ;; 中文别名归一
     (cond ((= k "玻璃") (setq k "GLASS"))
           ((= k "石材") (setq k "STONE"))
           ((= k "木作") (setq k "WOOD"))
           ((= k "硬包") (setq k "HARD-PACK"))
           ((= k "龙骨") (setq k "KEEL"))
           ((= k "型钢") (setq k "STEEL"))
           ((= k "角钢") (setq k "ANGLE"))
           ((= k "焊缝") (setq k "WELD"))
           ((= k "抽屉") (setq k "DRAWER"))
           ((= k "线性灯") (setq k "LINEAR-LIGHT"))
           ((= k "预埋板") (setq k "EMBED-PLATE"))
           ((= k "构造层") (setq k "LAYERS")))
     (cond
       ((= k "GLASS")
        (setq typ (at-interior:--node-opt opts "typ" 1))
        (if (and (numberp typ) (member (fix typ) '(1 2)))
            (progn
              (setq typ (fix typ)
                    ents (at-interior:ai-sec-glass p1 p2 typ)
                    labels (list (strcat "玻璃 " (if (= typ 2) "6+6 双片" "6 单片")))
                    mats (list (list "glass" "玻璃" "glass"))
                    res T))
            (progn (princ "\n参数越界拒绝: glass typ 仅支持 1 或 2") nil)))
       ((= k "STONE")
        (setq thk (at-interior:--node-num opts "thk" 20.0 1.0 200.0)
              hanger (at-interior:--node-num opts "hanger-gap" 600.0 20.0 10000.0))
        (if (and thk hanger)
            (progn
              (setq ents (at-interior:ai-sec-stone p1 p2 thk hanger)
                    labels (list (strcat "石材 " (rtos thk 2 0) "厚"))
                    mats (list (list "stone" "石材" "stone"))
                    res T))))
       ((= k "WOOD")
        (setq thk (at-interior:--node-num opts "thk" 18.0 1.0 300.0)
              kind-s (at-interior:--node-str (at-interior:--node-opt opts "kind" "ply")))
        (if (and thk (member (strcase kind-s) '("WOOD" "PLY" "SOLID")))
            (progn
              (setq kind-s (strcase kind-s)
                    ents (at-interior:ai-sec-wood
                          p1 p2 thk
                          (cond ((= kind-s "WOOD") "wood")
                                ((= kind-s "PLY") "ply")
                                (T "solid")))
                    info (at-interior:--node-mat kind-s)
                    labels (list (strcat (cadr info) " " (rtos thk 2 0) "厚"))
                    mats (list info)
                    res T))
            (if thk (princ "\n参数越界拒绝: wood kind 仅支持 wood/ply/solid"))))
       ((= k "STEEL")
        (setq typ (strcase (at-interior:--node-str (at-interior:--node-opt opts "typ" "h")))
              a (at-interior:--node-num opts "a" (if (= typ "PLATE") 10.0 200.0) 1.0 3000.0)
              b (at-interior:--node-num opts "b" 100.0 1.0 2000.0)
              c (at-interior:--node-num opts "c" 10.0 1.0 500.0)
              d (at-interior:--node-num opts "d" 6.0 1.0 500.0))
        (if (and (member typ '("PLATE" "I" "H")) a b c d
                 (or (= typ "PLATE") (and (< (* 2.0 c) a) (< d b) (< (* 2.0 c) b))))
            (progn
              (setq typ (strcase typ)
                    ents (at-interior:ai-sec-steel
                          p1 p2
                          (cond ((= typ "PLATE") "plate")
                                ((= typ "I") "i")
                                (T "h"))
                          a b c d)
                    labels (list (strcat (if (= typ "PLATE") "钢板" (if (= typ "I") "工字钢" "型钢"))
                                         " " (rtos a 2 0) "x" (rtos b 2 0)))
                    mats (list (list "steel" (if (= typ "PLATE") "钢板" "型钢") "solid"))
                    res T))
            (if (and a b c d (not (member typ '("PLATE" "I" "H"))))
                (princ "\n参数越界拒绝: steel typ 仅支持 plate/i/h"))))
       ((= k "WELD")
        (setq typ (strcase (at-interior:--node-str (at-interior:--node-opt opts "typ" "fillet")))
              leg (at-interior:--node-num opts "leg" 6.0 1.0 100.0))
        (if (and (member typ '("FILLET" "BUTT")) leg)
            (progn
              (setq typ (strcase typ)
                    ents (at-interior:ai-weld
                          p1 p2
                          (if (= typ "FILLET") "fillet" "butt")
                          leg)
                    labels (list (strcat (if (= typ "FILLET") "角焊缝 " "对接焊缝 ")
                                         (rtos leg 2 0) "厚"))
                    mats (list (list "weld" "焊缝" "solid"))
                    res T))
            (if leg (princ "\n参数越界拒绝: weld typ 仅支持 fillet/butt"))))
       ((= k "DRAWER")
        (setq h (at-interior:--node-num opts "height" 800.0 1.0 10000.0)
              n (at-interior:--node-opt opts "n" 3)
              thk (at-interior:--node-num opts "depth" 500.0 1.0 10000.0))
        (if (not (and (numberp n) (= n (fix n)) (>= n 1) (<= n 50)))
            (progn (princ "\n参数越界拒绝: drawer n 需为 1~50 的整数") (setq n nil)))
        (if (and h n thk)
            (progn
              (setq ents (at-interior:ai-drawer-sec p1 p2 h (fix n) thk)
                    labels (list (strcat "抽屉 " (itoa (fix n)) "层"))
                    mats (list (list "ply" "抽屉/层板" "ply"))
                    res T))))
       ((= k "HARD-PACK")
        (setq res (at-interior:--node-hard-pack p1 p2 opts)))
       ((= k "KEEL")
        (setq res (at-interior:--node-keel p1 p2 opts)))
       ((= k "ANGLE")
        (setq res (at-interior:--node-angle p1 p2 opts)))
       ((= k "LINEAR-LIGHT")
        (setq res (at-interior:--node-linear-light p1 p2 opts)))
       ((= k "EMBED-PLATE")
        (setq res (at-interior:--node-embed-plate p1 p2 opts)))
       ((= k "LAYERS")
        (setq res (at-interior:--node-construct p1 p2 opts)))
       (t
        (princ (strcat "\n未知节点类型: " (at-interior:--node-str kind)
                       "（glass/stone/wood/hard-pack/keel/steel/angle/weld/drawer/linear-light/embed-plate/layers）"))
        nil))
     ;; 非委托类型：res 为 (ents mats labels)；委托类型 res 为 T
     (if (and res (listp res))
         (setq ents (car res) mats (cadr res) labels (caddr res)))
     (if (and res ents)
         (progn
           (setq ents (vl-remove nil ents)
                 mlist (at-interior:--node-uniq-mats mats)
                 allents (append ents nil)
                 ann-ents nil leg-ents nil)
           ;; 自动材料标注
           (if annotate
               (progn
                 (setq ann-ents (at-interior:--node-annotate p1 p2 labels (* text-h scale)))
                 (setq allents (append allents ann-ents))))
           ;; 自动图例
           (if legend
               (progn
                 (if (not (at-interior:--node-pt-p legend-pt))
                     (progn
                       (setq w (mi-len (mi-vec p1 p2))
                             v (mi-norm (mi-vec p1 p2))
                             lpt (mi-off p2 (mi-scale v (* 300.0 scale))))))
                 (if (at-interior:--node-pt-p legend-pt) (setq lpt legend-pt))
                 (setq leg-ents (at-interior:--node-legend mlist lpt scale (* text-h scale)))
                 (setq allents (append allents leg-ents))))
           (setq allowed '("mi-sec" "mi-gj" "mi-annot" "mi-weld")
                 min-ann (if (or annotate legend) 1 0)
                 audit (at-interior:ai-node-audit
                        allents
                        (list (cons "layers" allowed)
                              (cons "min-annotations" min-ann))))
           (setq result
                 (list (cons "schema" "atlisp.detail-node.v1")
                       (cons "kind" k)
                       (cons "ok" (cdr (assoc "ok" audit)))
                       (cons "entities" allents)
                       (cons "geometry" ents)
                       (cons "annotations" ann-ents)
                       (cons "legend" leg-ents)
                       (cons "materials" (mapcar 'cadr mlist))
                       (cons "labels" labels)
                       (cons "scale" scale)
                       (cons "text_height" (* text-h scale))
                       (cons "layers" (cdr (assoc "layers" audit)))
                       (cons "validation" audit)))
           result)
         nil))))

;; ==================== 标准节点库/图库检索与插入 ====================

(defun at-interior:--node-ensure-std (/ f files ok)
  "内部：按需加载 std-details 标准节点库（不联网、不弹窗）。"
  "T 或 nil"
  "(at-interior:--node-ensure-std)"
  (if (or (null std:insert) (not (boundp '*std-catalog*)))
      (progn
        (setq files '("std-details.lsp" "std-catalog.lsp"
                      "std-geometry.lsp" "std-meta.lsp"))
        (foreach nm files
          (setq f (cond
                    ((and @:package-path
                          (setq f (vl-catch-all-apply
                                   '@:package-path (list "std-details")))
                          (not (vl-catch-all-error-p f))
                          (setq f (findfile (strcat f nm)))))
                    ((setq f (findfile (strcat "packages/std-details/" nm))))
                    ((and (boundp '@::*prefix*)
                          (setq f (findfile
                                   (strcat @::*prefix*
                                           "packages/std-details/" nm)))))))
          (if f
              (progn
                (setq ok (vl-catch-all-apply 'load (list f)))
                (if (vl-catch-all-error-p ok) (setq ok nil)))))))
  (if (and std:insert (boundp '*std-catalog*)) T nil))

(defun at-interior:--node-ensure-lib ()
  "内部：按需加载 at-library 图库能力（失败返回 nil，不中断）。"
  "T 或 nil"
  "(at-interior:--node-ensure-lib)"
  (if (or (null at-library:ai-search-all) (null at-library:ai-standard-node))
      (vl-catch-all-apply 'require (list 'at-library:*)))
  (if (or at-library:ai-search-all at-library:ai-standard-node)
      T nil))

(defun at-interior:ai-node-search (kw opts / k lim items out n meta
                                   hits item)
  "AI 入口：节点类型（内置/标准节点库 std-details/图库）统一检索。
  kw: 关键字（空串=全部）；opts 字符串键 alist：limit（缺省 20）、
  source=meta/local/online/all（图库来源，缺省 meta；online 需在线图库可用）。
  返回合并条目 alist 列表（含 source/id/name/...），无匹配返回 nil。
  示例: (at-interior:ai-node-search \"石材\" '((\"limit\" . 10)))"
  "alist 列表或 nil"
  "(at-interior:ai-node-search \"铺装\" '((\"limit\" . 10)))"
  (setq k (strcase (at-interior:--node-str kw))
        lim (at-interior:--node-opt opts "limit" 20)
        items nil out nil)
  (if (or (not (numberp lim)) (<= lim 0)) (setq lim 20))
  ;; 1) 内置节点类型
  (foreach row
           '(("glass" "玻璃节点" "玻璃 剖面 构造")
             ("stone" "石材节点" "石材 剖面 构造 挂件")
             ("wood" "木作节点" "木作 木板 多层板 实木")
             ("hard-pack" "硬包节点" "硬包 软包 饰面 基层板")
             ("keel" "轻钢龙骨板墙节点" "龙骨 石膏板 隔音棉 墙体")
             ("steel" "型钢节点" "型钢 工字钢 钢板 截面")
             ("angle" "角钢节点" "角钢 L形 截面")
             ("weld" "焊缝节点" "焊缝 角焊缝 对接焊缝")
             ("drawer" "抽屉剖面节点" "抽屉 层板 剖面 柜体")
             ("linear-light" "线性灯节点" "线性灯 灯槽 LED 灯带")
             ("embed-plate" "预埋板节点" "预埋板 锚筋 预埋件")
             ("layers" "构造层节点" "构造层 多层 做法 材料层"))
    (if (or (= k "")
            (vl-string-search k (strcase (strcat (car row) " " (cadr row) " " (caddr row)))))
        (setq items (append items
                            (list (list (cons "source" "builtin")
                                        (cons "id" (car row))
                                        (cons "name" (cadr row))
                                        (cons "tags" (caddr row))
                                        (cons "category" "indoor")))))))
  ;; 2) std-details 标准节点库（复用 std:ai-search）
  (if (at-interior:--node-ensure-std)
      (progn
        (setq meta (vl-catch-all-apply 'std:ai-search
                                       (list kw (list (cons "limit" lim)))))
        (if (and meta (not (vl-catch-all-error-p meta)) (listp meta))
            (progn
              (foreach m meta
                (setq item (at-interior:--node-attach m "source" "std-details"))
                (if (not (assoc "id" item))
                    (setq item (at-interior:--node-attach
                                item "id"
                                (at-interior:--node-str (cdr (assoc "name" item))))))
                (setq items (append items (list item))))))))
  ;; 3) at-library 图库（复用 at-library:ai-search-all）
  (if (at-interior:--node-ensure-lib)
      (progn
        (if (at-interior:--node-opt opts "source" nil)
            (setq hits (vl-catch-all-apply
                        'at-library:ai-search-all
                        (list kw lim nil opts)))
            (setq hits (vl-catch-all-apply
                        'at-library:ai-search-all
                        (list kw lim nil (list (cons "source" "meta"))))))
        (if (and hits (not (vl-catch-all-error-p hits)) (listp hits))
            (foreach h hits
              (setq item (at-interior:--node-attach h "source" "library"))
              (setq items (append items (list item)))))))
  ;; 去重合并并按 limit 截取
  (setq n 0)
  (foreach it items
    (if (< n lim)
        (progn
          (setq out (append out (list it))
                n (1+ n)))))
  out)

(defun at-interior:ai-node-insert (ref pt scale opts / std-ok row res last0 ents
                                   alib hit id out info)
  "AI 入口：插入标准节点库（std-details）或图库符号（24,699 符号），返回溯源结果。
  ref: 标准节点编号（如 \"PAV-TPZ-PED-001\"）或图库关键字（如 \"双开门\"）；
  pt: 插入点（缺省 (0 0 0)）；scale: 比例（缺省 1.0）；
  opts: 字符串键 alist（保留，传给图库检索过滤）。
  优先复用 at-library:ai-standard-node / std:insert / library:search+insert；
  缺失或来源不可用时返回 degraded=T 与 reason，不伪造几何。
  返回 schema/kind/ok/degraded/reason/source/id/name/version/entities/validation。
  示例: (at-interior:ai-node-insert \"PAV-TPZ-PED-001\" '(0 0 0) 1.0 nil)"
  "alist"
  "(at-interior:ai-node-insert \"PAV-TPZ-PED-001\" '(0 0 0) 1.0 nil)"
  (if (not (at-interior:--node-pt-p pt)) (setq pt '(0 0 0)))
  (if (or (null ref) (not (stringp ref)) (= (vl-string-trim " \t\r\n" ref) ""))
      (progn (princ "\n缺少标准节点编号/图库关键字") nil)
      (progn
        (if (or (null scale) (not (numberp scale)) (<= scale 0.0) (> scale 10000.0))
            (setq scale 1.0))
        (setq out nil)
        ;; 1) std-details
        (if (at-interior:--node-ensure-std)
            (progn
              (setq row (vl-catch-all-apply 'std:find (list ref)))
              (if (vl-catch-all-error-p row) (setq row nil))
              (if row
                  (progn
                    (setq last0 (entlast))
                    (if (at-interior:--node-ensure-lib)
                        (progn
                          (setq alib (vl-catch-all-apply
                                      'at-library:ai-standard-node
                                      (list (car row) pt scale opts)))
                          (if (vl-catch-all-error-p alib) (setq alib nil)))
                        (setq alib nil))
                    (if (and alib (not (cdr (assoc "degraded" alib)))
                             (cdr (assoc "entities" alib)))
                        (progn
                          (setq ents (cdr (assoc "entities" alib))
                                out (list (cons "schema" "atlisp.detail-node-insert.v1")
                                          (cons "kind" "std-details")
                                          (cons "ok" T)
                                          (cons "degraded" nil)
                                          (cons "reason" "")
                                          (cons "source" (or (cdr (assoc "template_source" alib)) "std-details"))
                                          (cons "id" (car row))
                                          (cons "name" (cadr row))
                                          (cons "version" (if (boundp '*std-version*) *std-version* "0.1.0"))
                                          (cons "entities" ents)
                                          (cons "validation" (at-interior:ai-node-audit ents nil)))))
                        (progn
                          ;; 回退：直接复用 std:insert
                          (setq res (vl-catch-all-apply 'std:insert (list (car row) pt scale)))
                          (if (vl-catch-all-error-p res) (setq res nil))
                          (setq ents (at-interior:--node-ents-since last0))
                          (if res
                              (setq out (list (cons "schema" "atlisp.detail-node-insert.v1")
                                              (cons "kind" "std-details")
                                              (cons "ok" T)
                                              (cons "degraded" nil)
                                              (cons "reason" "")
                                              (cons "source" "std-details")
                                              (cons "id" (car row))
                                              (cons "name" (cadr row))
                                              (cons "version" (if (boundp '*std-version*) *std-version* "0.1.0"))
                                              (cons "entities" ents)
                                              (cons "validation" (at-interior:ai-node-audit ents nil)))))))))))
        ;; 2) 图库符号（在线/本地/元数据，复用 library:search + library:insert）
        (if (null out)
            (progn
              (if (at-interior:--node-ensure-lib)
                  (progn
                    (if (null library:search)
                        (vl-catch-all-apply 'require (list 'library:*)))
                    (setq hit (vl-catch-all-apply 'library:search (list ref 1 nil)))
                    (if (vl-catch-all-error-p hit) (setq hit nil))
                    (if (and hit (listp hit) (car hit))
                        (progn
                          (setq id (cdr (assoc "id" (car hit))))
                          (setq last0 (entlast))
                          (setq res (vl-catch-all-apply
                                     'library:insert
                                     (list id pt scale 0.0 nil)))
                          (if (vl-catch-all-error-p res) (setq res nil))
                          (setq ents (at-interior:--node-ents-since last0))
                          (if (and res ents)
                              (setq out (list (cons "schema" "atlisp.detail-node-insert.v1")
                                              (cons "kind" "library")
                                              (cons "ok" T)
                                              (cons "degraded" nil)
                                              (cons "reason" "")
                                              (cons "source" "library")
                                              (cons "id" id)
                                              (cons "name" (at-interior:--node-str (cdr (assoc "name" (car hit)))))
                                              (cons "version" "online-index")
                                              (cons "entities" ents)
                                              (cons "validation" (at-interior:ai-node-audit ents nil)))))))))))
        ;; 3) 本地图库元数据按名称插入（复用 at-library:ai-insert-with-attrs）
        (if (null out)
            (if (at-interior:--node-ensure-lib)
                (if at-library:ai-insert-with-attrs
                    (progn
                      (setq last0 (entlast))
                      (setq res (vl-catch-all-apply
                                 'at-library:ai-insert-with-attrs
                                 (list ref pt nil nil)))
                      (if (vl-catch-all-error-p res) (setq res nil))
                      (setq ents (at-interior:--node-ents-since last0))
                      (if (and res ents)
                          (setq out (list (cons "schema" "atlisp.detail-node-insert.v1")
                                          (cons "kind" "local-library")
                                          (cons "ok" T)
                                          (cons "degraded" nil)
                                          (cons "reason" "")
                                          (cons "source" "local-library")
                                          (cons "id" ref)
                                          (cons "name" ref)
                                          (cons "version" "meta")
                                          (cons "entities" ents)
                                          (cons "validation" (at-interior:ai-node-audit ents nil)))))))))
        (if (null out)
            (setq out (list (cons "schema" "atlisp.detail-node-insert.v1")
                            (cons "kind" "standard-or-library")
                            (cons "ok" nil)
                            (cons "degraded" T)
                            (cons "reason" "template-missing")
                            (cons "source" "none")
                            (cons "id" ref)
                            (cons "name" "")
                            (cons "version" "")
                            (cons "entities" nil)
                            (cons "validation" nil))))
        out)))

;; ==================== 与平面/剖面剖切联动 ====================

(defun at-interior:--node-section-fallback (p1 p2 side tick / u n a b ents e1 e2)
  "内部：剖切符号降级绘制（at-arch 不可用时）。"
  "ename 表或 nil"
  "(at-interior:--node-section-fallback '(0 0) '(1000 0) 1 20)"
  (setq u (mi-norm (mi-vec p1 p2))
        n (mi-scale (mi-perp (mi-vec p1 p2) 0) (if (= side -1) -1.0 1.0))
        ents (list (mi-line p1 p2)))
  (foreach pt (list p1 p2)
    (setq a (mi-off pt (mi-scale n (/ tick 2.0)))
          b (mi-off pt (mi-scale n (- (/ tick 2.0)))))
    (setq ents (append ents (list (mi-line a b)
                                  (mi-line a (mi-off a (mi-scale n tick)))))))
  (vl-remove nil ents))

(defun at-interior:--node-link-build (kind cut-p1 cut-p2 detail-pt node-res
                                      opts scale side sid / det-w p1d p2d
                                      cut-ents mark-ents thick tick radius
                                      u n mark-pt sect-ents all-ents validation)
  "内部：平面剖切联动绘制（剖切符+剖面号+结果汇总），复用 at-arch 已有符号。"
  "alist 或 nil"
  "(at-interior:--node-link-build \"stone\" '(0 0) '(3000 0) '(0 5000) nil nil 1.0 1 \"1-1\")"
  (setq thick (* 0.7 scale)
        tick (* 3.0 scale)
        radius (* 3.5 scale)
        cut-ents nil mark-ents nil)
  (if (null at-arch:ai-section-cut)
      (vl-catch-all-apply 'require (list 'at-arch:*)))
  (if at-arch:ai-section-cut
      (setq cut-ents (vl-catch-all-apply
                      'at-arch:ai-section-cut
                      (list cut-p1 cut-p2 side thick tick "mi-annot"))))
  (if (vl-catch-all-error-p cut-ents) (setq cut-ents nil))
  (if (null cut-ents)
      (setq cut-ents (at-interior:--node-section-fallback cut-p1 cut-p2 side tick)))
  (setq u (mi-norm (mi-vec cut-p1 cut-p2))
        n (mi-perp (mi-vec cut-p1 cut-p2) 0))
  (if (= side -1) (setq n (mi-scale n -1.0)))
  (setq mark-pt (mi-off cut-p1 (mi-scale n (* 4.0 radius))))
  (if at-arch:ai-section-mark
      (setq mark-ents (vl-catch-all-apply
                       'at-arch:ai-section-mark
                       (list cut-p1 mark-pt sid radius "mi-annot"))))
  (if (vl-catch-all-error-p mark-ents) (setq mark-ents nil))
  (if (null mark-ents)
      (progn
        (mi-ensure-layer "mi-annot" 7 nil)
        (setvar "CLAYER" "mi-annot")
        (setq mark-ents
              (list (mi-line cut-p1 mark-pt)
                    (mi-circle mark-pt radius)
                    (mi-text sid mark-pt (* 0.8 radius) 0.0)))))
  (setq sect-ents (vl-remove nil (append cut-ents mark-ents))
        all-ents (append (cdr (assoc "entities" node-res)) sect-ents)
        validation (at-interior:ai-node-audit
                    all-ents
                    (list (cons "layers" '("mi-sec" "mi-gj" "mi-annot" "mi-weld" "SYMBOL"))
                          (cons "min-annotations" 2))))
  (list (cons "schema" "atlisp.detail-node-link.v1")
        (cons "kind" kind)
        (cons "ok" (and (cdr (assoc "ok" node-res))
                        (> (length sect-ents) 0)
                        (cdr (assoc "ok" validation))))
        (cons "section_id" sid)
        (cons "section_entities" sect-ents)
        (cons "cut_entities" cut-ents)
        (cons "mark_entities" mark-ents)
        (cons "node" node-res)
        (cons "entities" all-ents)
        (cons "validation" validation)))

(defun at-interior:ai-node-section-link (kind cut-p1 cut-p2 detail-pt opts
                                         / scale side det-w p1d p2d node-res sid)
  "AI 入口：平面剖切与剖面节点联动：画剖切符/剖面号并在 detail-pt 生成节点。
  kind: 节点类型（同 at-interior:ai-node）；
  cut-p1/cut-p2: 平面剖切位置线两端点；detail-pt: 剖面节点生成点；
  opts: 节点参数 alist，另支持 detail-w（节点基线宽，缺省 1000）、
  section-id（剖面号，缺省 \"1-1\"）、side（1 左/-1 右，缺省 1）。
  复用 at-arch:ai-section-cut/ai-section-mark（不可用时降级画剖切线）；
  返回 schema/kind/ok/section_id/section_entities/node/entities/validation。
  示例: (at-interior:ai-node-section-link \"stone\" '(0 0) '(3000 0) '(0 5000) '((\"thk\" . 20)))"
  "alist 或 nil"
  "(at-interior:ai-node-section-link \"stone\" '(0 0) '(3000 0) '(0 5000) nil)"
  (if (or (not (at-interior:--node-pt-p cut-p1))
          (not (at-interior:--node-pt-p cut-p2))
          (not (at-interior:--node-pt-p detail-pt)))
      (progn (princ "\n剖切线或节点插入点无效") nil)
      (if (< (mi-len (mi-vec cut-p1 cut-p2)) 1.0)
          (progn (princ "\n剖切线长度过小") nil)
          (progn
            (setq scale (at-interior:--node-opt opts "scale" 1.0)
                  side (at-interior:--node-opt opts "side" 1)
                  det-w (at-interior:--node-num opts "detail-w" 1000.0 1.0 100000.0)
                  sid (at-interior:--node-str (at-interior:--node-opt opts "section-id" "1-1")))
            (cond
              ((or (not (numberp scale)) (<= scale 0.0) (> scale 10000.0))
               (princ "\n参数越界拒绝: scale 无效") nil)
              ((or (null det-w) (not (member side '(1 -1))))
               nil)
              (t
               (setq p1d detail-pt
                     p2d (list (+ (car detail-pt) det-w) (cadr detail-pt)))
               (setq node-res (at-interior:ai-node kind p1d p2d opts))
               (if node-res
                   (at-interior:--node-link-build kind cut-p1 cut-p2 detail-pt
                                                  node-res opts scale side sid)
                   nil)))))))

(princ)

;; dim-audit.lsp — 漏标尺寸检查、批量补标、属性块长度文字标注
;; 复用 batch-dim.lsp 的 at-dim:straight-scan / at-dim:batch-key /
;; at-dim:make-dim-for-seg 与 dim-core.lsp 的 at-dim:dim-dir / at-dim:pt2d 等。
;; AI 入口统一 at-dim:ai-*，无交互、失败返回 nil，提示只用 princ。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null entity:getbox) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null p:enamep) (require 'p:*))

(@:define-config '@dim:audit-tol 1.0e-3 "漏标检查端点匹配容差")
(@:define-config '@dim:label-layer "" "属性块长度文字标注图层（空=当前层）")

(@:add-menus
 '(("标注检查"
    ("漏标尺寸检查" "(at-dim:missing-dims)")
    ("漏标批量补标" "(at-dim:missing-dims-fix)")
    ("块长度文字标注" "(at-dim:label-block-lengths)"))))

;;; ---------------------------------------------------------------
;;; 配置与基础工具
;;; ---------------------------------------------------------------

(defun at-dim:audit-tol (/ tol)
  "读取漏标检查容差配置 @dim:audit-tol，非法或缺省返回 1e-3。"
  "实数"
  "(at-dim:audit-tol) => 0.001"
  (setq tol (@:get-config '@dim:audit-tol))
  (if (and (numberp tol) (> tol 0.0)) tol 1.0e-3))

(defun at-dim:audit-norm-tol (tol)
  "规范化容差参数：正数原样返回，其它取 @dim:audit-tol。"
  "实数"
  "(at-dim:audit-norm-tol nil) => 0.001"
  (if (and (numberp tol) (> tol 0.0)) tol (at-dim:audit-tol)))

(defun at-dim:audit-pt-str (pt)
  "二维点格式化为字符串 \"(x,y)\"（保留 2 位小数）。"
  "字符串"
  "(at-dim:audit-pt-str '(10.0 20.0)) => \"(10.00,20.00)\""
  (strcat "(" (rtos (car pt) 2 2) "," (rtos (cadr pt) 2 2) ")"))

(defun at-dim:audit-pt-close-p (a b tol)
  "两点距离是否不超过容差 tol（二维比较）。"
  "T 或 nil"
  "(at-dim:audit-pt-close-p '(0 0) '(0 0.0001) 0.001) => T"
  (and a b (<= (distance (at-dim:pt2d a) (at-dim:pt2d b)) tol)))

(defun at-dim:audit-pt-on-seg (pt a b tol / ab l tt d)
  "点 pt 是否落在线段 a-b 上（垂距 <= tol 且投影在线段范围内）。"
  "T 或 nil"
  "(at-dim:audit-pt-on-seg '(5 0) '(0 0) '(10 0) 0.001) => T"
  (setq ab (at-dim:sub2 (at-dim:pt2d b) (at-dim:pt2d a))
        l (distance (at-dim:pt2d a) (at-dim:pt2d b)))
  (if (<= l tol)
      (<= (distance (at-dim:pt2d pt) (at-dim:pt2d a)) tol)
    (progn
      (setq tt (/ (at-dim:dot2 (at-dim:sub2 (at-dim:pt2d pt) (at-dim:pt2d a)) ab)
                  (* l l)))
      (setq d (/ (abs (at-dim:cross2
                       ab (at-dim:sub2 (at-dim:pt2d pt) (at-dim:pt2d a)))) l))
      (and (>= tt (- (/ tol l)))
           (<= tt (+ 1.0 (/ tol l)))
           (<= d tol)))))

;;; ---------------------------------------------------------------
;;; 标注覆盖判定
;;; ---------------------------------------------------------------

(defun at-dim:audit-dims (/ ss i n en d p13 p14 res)
  "读取全图 DIMENSION 的 13/14 测量点表 ((p13 p14) ...)。"
  "二维点对列表"
  "(at-dim:audit-dims)"
  (setq res nil i 0 ss (ssget "_X" '((0 . "DIMENSION"))))
  (if ss
      (progn
        (setq n (sslength ss))
        (while (< i n)
          (setq en (ssname ss i)
                i (1+ i)
                d (entget en)
                p13 (cdr (assoc 13 d))
                p14 (cdr (assoc 14 d)))
          (if (and p13 p14)
              (setq res (cons (list (at-dim:pt2d p13) (at-dim:pt2d p14)) res))))))
  (reverse res))

(defun at-dim:audit-seg-covered-p (p1 p2 dims tol / hit)
  "判断线段是否被 dims 中任一标注覆盖：端点与 13/14 重合（含反向）或整段落在 13/14 内。"
  "T 或 nil"
  "(at-dim:audit-seg-covered-p '(0 0) '(100 0) (list (list '(0 0) '(100 0))) 0.001)"
  (setq hit nil)
  (foreach dm dims
    (if (null hit)
        (if (or (and (at-dim:audit-pt-close-p p1 (car dm) tol)
                     (at-dim:audit-pt-close-p p2 (cadr dm) tol))
                (and (at-dim:audit-pt-close-p p1 (cadr dm) tol)
                     (at-dim:audit-pt-close-p p2 (car dm) tol))
                (and (at-dim:audit-pt-on-seg p1 (car dm) (cadr dm) tol)
                     (at-dim:audit-pt-on-seg p2 (car dm) (cadr dm) tol)))
            (setq hit T))))
  (if hit T nil))

(defun at-dim:dim-coverage (ents tol / lst tol1 scan segs dims missing total
                            covered res seg)
  "扫描 LINE/POLYLINE/LWPOLYLINE 直线段，与全图 DIMENSION 13/14 比对覆盖情况。
   ents 可为选择集/图元列表/nil=全图；tol 缺省取 @dim:audit-tol（1e-3）。
   跳过锁定图层线段、零长度段与弧段（复用 at-dim:straight-scan），1e-4 去重。
   返回结构化 alist：
     ((\"missing\" . ((p1 p2 length) ...)) (\"total\" . n) (\"covered\" . n))
   p1/p2 为二维点，length 为数值。"
  "alist"
  "(at-dim:dim-coverage (pickset:to-list (ssget)) nil)"
  (setq tol1 (at-dim:audit-norm-tol tol)
        lst (at-dim:to-ent-list ents))
  (if (null lst)
      (setq lst (pickset:to-list
                 (ssget "_X" '((0 . "LINE,LWPOLYLINE,POLYLINE"))))))
  (setq scan (at-dim:straight-scan lst)
        segs (car scan)
        dims (at-dim:audit-dims)
        missing nil
        total (length segs))
  (foreach seg segs
    (if (not (at-dim:audit-seg-covered-p (car seg) (cadr seg) dims tol1))
        (setq missing (cons (list (car seg) (cadr seg)
                                  (distance (car seg) (cadr seg)))
                            missing))))
  (setq missing (reverse missing)
        covered (- total (length missing)))
  (setq res (list (cons "missing" missing)
                  (cons "total" total)
                  (cons "covered" covered)))
  res)

;;; ---------------------------------------------------------------
;;; AI 入口：缺失尺寸列表
;;; ---------------------------------------------------------------

(defun at-dim:ai-missing-dims (ents tol / cov missing rows i seg)
  "AI 入口：无交互检查漏标尺寸，返回 ((\"missing\" . rows) (\"count\" . n))。
   ents 可为选择集/图元列表/nil=全图 LINE/POLYLINE/LWPOLYLINE；
   tol 为端点匹配容差，nil 时取 @dim:audit-tol。
   rows 每项为 (序号 起点 终点 长度)：序号/起点/终点/长度均为字符串，
   起点/终点形如 \"(x,y)\"，长度保留 2 位小数。无缺失返回 ((\"missing\") (\"count\" . 0))。"
  "alist"
  "(at-dim:ai-missing-dims nil nil)"
  (setq cov (at-dim:dim-coverage ents tol)
        missing (cdr (assoc "missing" cov))
        rows nil
        i 0)
  (foreach seg missing
    (setq i (1+ i))
    (setq rows (cons (list (itoa i)
                           (at-dim:audit-pt-str (car seg))
                           (at-dim:audit-pt-str (cadr seg))
                           (rtos (caddr seg) 2 2))
                     rows)))
  (list (cons "missing" (reverse rows))
        (cons "count" i)))

(defun at-dim:missing-dims (/ ss ents tol res rows cnt n row)
  "交互入口：检查漏标尺寸，打印前 30 条缺失线段，返回检查结果 alist。
   选择线段（LINE/LWPOLYLINE/POLYLINE），空选=全图；容差取 @dim:audit-tol。"
  "结果 alist 或 nil"
  "(at-dim:missing-dims)"
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE")))
        ents (if ss (pickset:to-list ss) nil)
        tol (at-dim:audit-tol)
        res (at-dim:ai-missing-dims ents tol)
        rows (cdr (assoc "missing" res))
        cnt (cdr (assoc "count" res)))
  (if (or (null rows) (= cnt 0))
      (progn (princ "\n漏标检查：未发现漏标线段。") nil)
    (progn
      (princ (strcat "\n漏标检查：共 " (itoa cnt) " 条未标注线段（容差 "
                     (rtos tol 2 4) "）"
                     (if (> cnt 30) "，仅显示前 30 条" "")))
      (setq n 0)
      (foreach row rows
        (if (< n 30)
            (progn
              (princ (strcat "\n  " (car row) ". " (cadr row)
                             " -> " (caddr row) "  长 " (cadddr row)))
              (setq n (1+ n)))))
      res)))

;;; ---------------------------------------------------------------
;;; AI 入口：漏标批量补标
;;; ---------------------------------------------------------------

(defun at-dim:ai-dim-missing-fix (ents tol offset / lst tol1 scan segs dims
                                  missing off res en)
  "AI 入口：为漏标线段批量创建标注，返回新标注 ename 列表（无缺失返回 nil）。
   ents 可为选择集/图元列表/nil=全图；tol 缺省取 @dim:audit-tol（1e-3）；
   offset 为标注偏移，nil/<=0 改用 6 倍字高。
   复用 at-dim:straight-scan（跳过锁定图层/重复段/弧段/零长度）与
   at-dim:make-dim-for-seg（auto 模式），整体置于 UNDO Begin/End 中。"
  "DIMENSION ename 列表 或 nil"
  "(at-dim:ai-dim-missing-fix nil nil 10)"
  (setq tol1 (at-dim:audit-norm-tol tol)
        lst (at-dim:to-ent-list ents))
  (if (null lst)
      (setq lst (pickset:to-list
                 (ssget "_X" '((0 . "LINE,LWPOLYLINE,POLYLINE"))))))
  (if (null lst)
      (progn (princ "\nat-dim:ai-dim-missing-fix: 没有可检查的线段。") nil)
    (progn
      (setq scan (at-dim:straight-scan lst)
            segs (car scan)
            dims (at-dim:audit-dims)
            missing nil
            off (at-dim:norm-offset offset)
            res nil)
      (foreach sg segs
        (if (not (at-dim:audit-seg-covered-p (car sg) (cadr sg) dims tol1))
            (setq missing (cons sg missing))))
      (setq missing (reverse missing))
      (if (null missing)
          (progn (princ "\nat-dim:ai-dim-missing-fix: 没有漏标线段。") nil)
        (progn
          (at-dim:undo-begin)
          (foreach sg missing
            (setq en (vl-catch-all-apply
                      'at-dim:make-dim-for-seg
                      (list (at-dim:pt3 (car sg)) (at-dim:pt3 (cadr sg))
                            off "auto")))
            (if (and en (not (vl-catch-all-error-p en)))
                (setq res (cons en res))))
          (at-dim:undo-end)
          (setq res (reverse res))
          (princ (strcat "\n漏标补标：新建 " (itoa (length res))
                         " 个标注（漏标 " (itoa (length missing)) " 段）。"))
          (if res res nil))))))

(defun at-dim:missing-dims-fix (/ ss ents off res)
  "交互入口：选线段（空选=全图）为漏标线段批量补标，返回新标注 ename 列表。"
  "DIMENSION ename 列表 或 nil"
  "(at-dim:missing-dims-fix)"
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE")))
        ents (if ss (pickset:to-list ss) nil)
        off (getreal "\n标注偏移 <默认6倍字高>: ")
        res (at-dim:ai-dim-missing-fix ents nil off))
  res)

;;; ---------------------------------------------------------------
;;; 属性块长度文字标注
;;; ---------------------------------------------------------------

(defun at-dim:audit-attribs (en / sub d res)
  "读取块参照属性表 ((标签 . 值) ...)，无属性返回 nil。"
  "alist 或 nil"
  "(at-dim:audit-attribs (car (entsel)))"
  (setq sub (entnext en) res nil)
  (while (and sub (/= "SEQEND" (cdr (assoc 0 (entget sub)))))
    (setq d (entget sub))
    (if (= "ATTRIB" (cdr (assoc 0 d)))
        (setq res (cons (cons (cdr (assoc 2 d))
                              (if (stringp (cdr (assoc 1 d)))
                                  (vl-string-trim " " (cdr (assoc 1 d)))
                                ""))
                        res)))
    (setq sub (entnext sub)))
  (reverse res))

(defun at-dim:audit-att-val (atts tag / hit a)
  "按标签大小写不敏感读取属性值，缺失返回 nil。"
  "字符串 或 nil"
  "(at-dim:audit-att-val '(("L" . \"100\")) \"l\") => \"100\""
  (setq hit nil)
  (foreach a atts
    (if (and (null hit) (= (strcase (car a)) (strcase tag)))
        (setq hit (cdr a))))
  hit)

(defun at-dim:audit-block-length (en / atts want tag v)
  "读取块属性中的长度，依次尝试 长度/L/LENGTH/节点长度/E1/E2，取首个含数值的非空值。"
  "字符串 或 nil"
  "(at-dim:audit-block-length (car (entsel)))"
  (setq atts (at-dim:audit-attribs en)
        want '("长度" "L" "LENGTH" "节点长度" "E1" "E2")
        v nil)
  (foreach tag want
    (if (null v)
        (progn
          (setq v (at-dim:audit-att-val atts tag))
          (if (and v (or (= v "") (null (at-dim:extract-num v))))
              (setq v nil)))))
  v)

(defun at-dim:audit-block-center (en / box p)
  "取块参照包围盒中心；失败退回插入点（DXF 10）。"
  "三维点 或 nil"
  "(at-dim:audit-block-center (car (entsel)))"
  (setq box (vl-catch-all-apply 'entity:getbox (list en 0.0)))
  (if (and box (not (vl-catch-all-error-p box))
           (listp box) (car box) (cadr box))
      (list (/ (+ (car (car box)) (car (cadr box))) 2.0)
            (/ (+ (cadr (car box)) (cadr (cadr box))) 2.0)
            0.0)
    (progn
      (setq p (at-dim:dxf en 10))
      (if p (at-dim:pt3 p) nil))))

(defun at-dim:ai-label-block-lengths (ents layer / lst lay res en val pt tn)
  "AI 入口：对含长度属性的块，在块包围盒中心创建一个 TEXT 长度文字。
   ents 可为选择集/图元列表/nil=全图 INSERT；
   layer 为文字图层（nil=取配置 @dim:label-layer，空串=当前层）；
   属性标签依次查 长度/L/LENGTH/节点长度/E1/E2（取首个含数值的值）。
   返回创建的 TEXT ename 列表，无匹配块返回 nil。"
  "TEXT ename 列表 或 nil"
  "(at-dim:ai-label-block-lengths nil nil)"
  (setq lst (at-dim:to-ent-list ents))
  (if (null lst)
      (setq lst (pickset:to-list (ssget "_X" '((0 . "INSERT"))))))
  (if (null layer)
      (setq lay (@:get-config '@dim:label-layer))
    (setq lay layer))
  (if (and (stringp lay) (/= lay ""))
      (at-dim:ensure-layer lay))
  (setq res nil)
  (foreach en lst
    (if (and en (p:enamep en) (= "INSERT" (at-dim:dxf en 0)))
        (progn
          (setq val (at-dim:audit-block-length en)
                pt (at-dim:audit-block-center en))
          (if (and val pt)
              (progn
                (setq tn (entity:make-text val (at-dim:pt3 pt)
                                           (at-dim:txt-h) 0.0 0.8 0.0 "M"))
                (if (and tn (stringp lay) (/= lay ""))
                    (entity:putdxf tn 8 lay))
                (if tn (setq res (cons tn res))))))))
  (if res (reverse res) nil))

(defun at-dim:ai-block-length-dims (ents)
  "AI 入口别名：等同 (at-dim:ai-label-block-lengths ents nil)。"
  "TEXT ename 列表 或 nil"
  "(at-dim:ai-block-length-dims nil)"
  (at-dim:ai-label-block-lengths ents nil))

(defun at-dim:label-block-lengths (/ ss ents lay res)
  "交互入口：选块参照（空选=全图）在包围盒中心写长度文字，返回 TEXT ename 列表。"
  "TEXT ename 列表 或 nil"
  "(at-dim:label-block-lengths)"
  (setq ss (ssget '((0 . "INSERT")))
        ents (if ss (pickset:to-list ss) nil)
        lay (getstring T "\n文字图层 <配置/当前层>: ")
        res (at-dim:ai-label-block-lengths ents lay))
  (if res
      (princ (strcat "\n块长度标注：已创建 " (itoa (length res)) " 个文字。"))
    (princ "\n块长度标注：未找到含长度属性的块。"))
  res)

(princ)

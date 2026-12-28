;; ============================================================
;; at-elec/elec-table.lsp — 回路清单 / 配电箱关联 / BOM 汇总 / 表格落图 / 导入校验
;; 数据行统一为字符串键 alist：
;;   (("回路号" . "") ("设备" . "") ("型号" . "") ("数量" . 0)
;;    ("功率" . 0.0) ("计算负荷" . 0.0) ("电缆" . "")
;;    ("长度" . 0.0) ("备注" . ""))
;; AI 入口：@elec:ai-*（无交互、失败返回 nil 或空表，提示只用 princ）
;; ============================================================
(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null entity:getbox) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null curve:length) (require 'curve:*))
(if (null string:numberp) (require 'string:*))
(if (null string:from-list) (require 'string:*))
(if (null p:enamep) (require 'p:*))

(@:define-config '@elec:circuit-text-radius 1000.0 "回路/电缆文字与图元的关联半径")

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun @elec:table-fields ()
  "回路表字段顺序列表（字符串）。"
  "字符串列表"
  "(@elec:table-fields)"
  '("回路号" "设备" "型号" "数量" "功率" "计算负荷" "电缆" "长度" "备注"))

(defun @elec:table-required-fields ()
  "导入校验必需字段。"
  "字符串列表"
  "(@elec:table-required-fields)"
  '("回路号" "设备" "功率"))

(defun @elec:et-radius (/ r)
  "关联半径配置，非法或缺省返回 1000.0。"
  "实数"
  "(@elec:et-radius)"
  (setq r (@:get-config '@elec:circuit-text-radius))
  (if (and (numberp r) (> r 0.0)) r 1000.0))

(defun @elec:pat-match (str pat / s p)
  "简单通配匹配（支持 * 与 ?，不区分大小写，规避 wcmatch 跨 CAD 差异）。"
  "T 或 nil"
  "(@elec:pat-match \"配电箱\" \"配*\")"
  (setq s (strcase (if (stringp str) str "")))
  (setq p (strcase (if (stringp pat) pat "")))
  (cond
    ((= p "") (= s ""))
    ((= (substr p 1 1) "*")
     (if (= (strlen p) 1)
         T
       (if (@elec:pat-match s (substr p 2))
           T
         (if (= s "") nil (@elec:pat-match (substr s 2) p)))))
    ((= s "") nil)
    ((or (= (substr p 1 1) "?")
         (= (substr p 1 1) (substr s 1 1)))
     (@elec:pat-match (substr s 2) (substr p 2)))
    (t nil)))

(defun @elec:et-attr (blk tags / hit tag att val)
  "按标签候选表依次读取普通块属性值（大小写不敏感），返回首个非空字符串或 nil。"
  "字符串 或 nil"
  "(@elec:et-attr (car (entsel)) '(\"回路号\" \"回路\"))"
  (setq hit nil)
  (foreach tag tags
    (if (null hit)
        (progn
          (setq att (entnext blk))
          (while (and att (= "ATTRIB" (entity:getdxf att 0)))
            (if (and (null hit)
                     (= (strcase (entity:getdxf att 2)) (strcase tag)))
                (progn
                  (setq val (entity:getdxf att 1))
                  (if (and (stringp val)
                           (/= (vl-string-trim " \t" val) ""))
                      (setq hit (vl-string-trim " \t" val)))))
            (setq att (entnext att))))))
  hit)

(defun @elec:et-num (val / s)
  "数值或数字字符串转实数，无法解析返回 nil。"
  "实数 或 nil"
  "(@elec:et-num \"12.5\") => 12.5"
  (cond
    ((numberp val) (float val))
    ((and (stringp val) (> (strlen val) 0)
          (setq s (vl-string-trim " \t" val))
          (> (strlen s) 0)
          (string:numberp s))
     (atof s))
    (t nil)))

(defun @elec:et-watt (blk / w)
  "读取设备块功率：优先 @elec:block-watt，其次普通属性 功率/POWER。"
  "实数 或 nil"
  "(@elec:et-watt (car (entsel)))"
  (setq w nil)
  (if (and @elec:block-watt (p:enamep blk))
      (setq w (vl-catch-all-apply '@elec:block-watt (list blk))))
  (if (or (null w) (vl-catch-all-error-p w))
      (setq w (@elec:et-num (@elec:et-attr blk '("功率" "POWER")))))
  (if (numberp w) w nil))

(defun @elec:et-block-name (en / nm)
  "块参照名：优先 block:get-effectivename，失败取 DXF 2。"
  "字符串"
  "(@elec:et-block-name (car (entsel)))"
  (setq nm (if block:get-effectivename
               (vl-catch-all-apply 'block:get-effectivename (list en))
             (entity:getdxf en 2)))
  (if (and nm (not (vl-catch-all-error-p nm)) (stringp nm) (/= nm ""))
      nm
    (entity:getdxf en 2)))

(defun @elec:et-length (en / r)
  "取曲线长度，失败返回 0.0。"
  "实数"
  "(@elec:et-length (car (entsel)))"
  (setq r (vl-catch-all-apply
           'vlax-curve-getDistAtParam
           (list en (vl-catch-all-apply 'vlax-curve-getEndParam (list en)))))
  (if (and (numberp r) (>= r 0.0)) r 0.0))

(defun @elec:et-curve-p (en / typ)
  "是否是可测长曲线图元（按类型判断，不调用 vlax-curve-isCurve）。"
  "T 或 nil"
  "(@elec:et-curve-p (car (entsel)))"
  (setq typ (entity:getdxf en 0))
  (if (member typ '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "CIRCLE"
                    "SPLINE" "ELLIPSE"))
      T nil))

(defun @elec:et-text-p (en / typ)
  "是否 TEXT/MTEXT。"
  "T 或 nil"
  "(@elec:et-text-p (car (entsel)))"
  (setq typ (entity:getdxf en 0))
  (if (member typ '("TEXT" "MTEXT")) T nil))

(defun @elec:et-text-pt (en / d t0 p)
  "取文字定位点（TEXT 对齐时取 11 组码）。"
  "三维点 或 nil"
  "(@elec:et-text-pt (car (entsel)))"
  (setq d (entget en) t0 (cdr (assoc 0 d)))
  (cond
    ((= t0 "MTEXT") (cdr (assoc 10 d)))
    ((= t0 "TEXT")
     (if (/= 0 (if (assoc 72 d) (cdr (assoc 72 d)) 0))
         (progn
           (setq p (cdr (assoc 11 d)))
           (if p p (cdr (assoc 10 d))))
       (cdr (assoc 10 d))))
    (t (cdr (assoc 10 d)))))

(defun @elec:et-circuit-string-p (s / up pfx rest pfx1)
  "文字内容是否像回路编号（配置前缀-数字，或含「回路」）。"
  "T 或 nil"
  "(@elec:et-circuit-string-p \"WL-01\")"
  (if (not (stringp s))
      nil
    (progn
      (setq up (strcase (vl-string-trim " \t" s))
            pfx (@:get-config '@elec:circut-prefix))
      (if (or (null pfx) (not (stringp pfx)) (= pfx "")) (setq pfx "WL"))
      (setq pfx (strcase (vl-string-trim " \t" pfx)))
      (cond
        ((and (>= (strlen up) (1+ (strlen pfx)))
              (= pfx (substr up 1 (strlen pfx))))
         (setq rest (substr up (1+ (strlen pfx))))
         (if (= (substr rest 1 1) "-") (setq rest (substr rest 2)))
         (setq pfx1 (substr rest 1 1))
         (if (and (> (strlen rest) 0) (vl-string-search pfx1 "0123456789"))
             T nil))
        ((vl-string-search "回路" s) T)
        (t nil)))))

(defun @elec:et-cable-string-p (s / up toks tok hit)
  "文字内容是否像电缆型号文字（YJV/BV/VV/KVV/NH-/WDZ/电缆 等）。"
  "T 或 nil"
  "(@elec:et-cable-string-p \"YJV-3x2.5\")"
  (if (not (stringp s))
      nil
    (progn
      (setq up (strcase (vl-string-trim " \t" s))
            toks '("YJV" "BV" "VV" "KVV" "NH-" "WDZ" "电缆")
            hit nil)
      (foreach tok toks
        (if (and (null hit) (vl-string-search tok up))
            (setq hit T)))
      (if hit T nil))))

(defun @elec:et-cable-text-p (en / lay s)
  "TEXT/MTEXT 是否为电缆文字（图层为电缆层或内容含电缆型号）。"
  "T 或 nil"
  "(@elec:et-cable-text-p (car (entsel)))"
  (if (@elec:et-text-p en)
      (progn
        (setq lay (entity:getdxf en 8)
              s (entity:getdxf en 1)
              lay (if (stringp lay) lay ""))
        (if (and (stringp s) (@elec:et-cable-string-p s)) T
          (progn
            (setq lay (@:get-config '@elec:cable-layer))
            (if (and (stringp lay) (/= lay "")
                     (= (strcase lay) (strcase (entity:getdxf en 8))))
                T nil))))
    nil))

(defun @elec:et-pt2 (p)
  "点转二维点 (x y)。"
  "二维点"
  "(@elec:et-pt2 '(1 2 3)) => (1 2)"
  (list (car p) (cadr p)))

(defun @elec:et-dist-to-curve (pt en / cp mid)
  "点 pt 到曲线 en 的最小距离；曲线测量失败退回中点距离。"
  "实数"
  "(@elec:et-dist-to-curve '(0 0 0) (car (entsel)))"
  (setq cp (vl-catch-all-apply 'vlax-curve-getClosestPointTo (list en pt)))
  (if (and cp (not (vl-catch-all-error-p cp)) (listp cp))
      (distance (@elec:et-pt2 pt) (@elec:et-pt2 cp))
    (progn
      (setq mid (vl-catch-all-apply 'curve:midpoint (list en)))
      (if (and mid (not (vl-catch-all-error-p mid)) (listp mid))
          (distance (@elec:et-pt2 pt) (@elec:et-pt2 mid))
        1.0e30))))

(defun @elec:et-attribs (en / sub d res)
  "读取块参照属性表 ((标签 . 值) ...)，无属性返回 nil。"
  "alist 或 nil"
  "(@elec:et-attribs (car (entsel)))"
  (setq sub (entnext en) res nil)
  (while (and sub (/= "SEQEND" (cdr (assoc 0 (entget sub)))))
    (setq d (entget sub))
    (if (= "ATTRIB" (cdr (assoc 0 d)))
        (setq res (cons (cons (cdr (assoc 2 d))
                              (if (stringp (cdr (assoc 1 d)))
                                  (cdr (assoc 1 d))
                                ""))
                        res)))
    (setq sub (entnext sub)))
  (reverse res))

(defun @elec:et-circuit-text-p (en / s)
  "TEXT/MTEXT 是否为回路编号文字。"
  "T 或 nil"
  "(@elec:et-circuit-text-p (car (entsel)))"
  (if (@elec:et-text-p en)
      (progn
        (setq s (entity:getdxf en 1))
        (if (and (stringp s) (@elec:et-circuit-string-p s)) T nil))
    nil))

(defun @elec:row-set (row key val / old)
  "alist 行设置字段 key 为 val，返回新行。"
  "alist"
  "(@elec:row-set row \"数量\" 2)"
  (setq old (assoc key row))
  (if old
      (subst (cons key val) old row)
    (append row (list (cons key val)))))

(defun @elec:make-row (circuit dev model qty upow cable len remark / q pw k)
  "构造回路清单行 alist（字段顺序见 @elec:table-fields）。
   数量缺省 1；功率 = 单台功率(upow) × 数量；计算负荷 = 功率 × @elec:demand-factor。"
  "alist"
  "(@elec:make-row \"WL-01\" \"灯\" \"LED-18W\" 2 18.0 \"BV-3x2.5\" 0.0 \"\")"
  (setq q (if (and (numberp qty) (> qty 0.0)) qty 1)
        pw (* (if (numberp upow) upow 0.0) q)
        k (@:get-config '@elec:demand-factor))
  (if (or (null k) (not (numberp k))) (setq k 0.7))
  (list (cons "回路号" (if (stringp circuit) circuit ""))
        (cons "设备" (if (stringp dev) dev ""))
        (cons "型号" (if (stringp model) model ""))
        (cons "数量" q)
        (cons "功率" pw)
        (cons "计算负荷" (* pw k))
        (cons "电缆" (if (stringp cable) cable ""))
        (cons "长度" (if (numberp len) len 0.0))
        (cons "备注" (if (stringp remark) remark ""))))

(defun @elec:et-insert-row (en / circuit dev model qty upow cable len remark)
  "由单个设备块参照构造回路清单行。"
  "alist"
  "(@elec:et-insert-row (car (entsel)))"
  (setq circuit (@elec:et-attr en
                     (if @elec:attr-tag
                         (list (@elec:attr-tag "circuit")
                               "回路号" "回路" "回路编号" "CIRCUIT")
                       '("回路号" "回路" "回路编号" "CIRCUIT")))
        dev (@elec:et-attr en '("设备" "名称" "NAME"))
        model (@elec:et-attr en '("型号" "MODEL" "规格"))
        qty (@elec:et-num (@elec:et-attr en '("数量" "QTY")))
        upow (@elec:et-watt en)
        cable (@elec:et-attr en '("电缆" "电缆型号" "CABLE"))
        len (@elec:et-num (@elec:et-attr en '("长度" "LENGTH")))
        remark (@elec:et-attr en '("备注" "REMARK")))
  (if (null dev) (setq dev (@elec:et-block-name en)))
  (@elec:make-row circuit dev model qty upow cable len remark))

;;; ---------------------------------------------------------------
;;; 回路清单
;;; ---------------------------------------------------------------

(defun @elec:ai-circuit-list (sel / ents explicit rows inserts curves circ-texts
                             cable-texts used en typ atts circuit dev model
                             qty upow cable len remark ct best bestd d ctext
                             cbook mid pt box lbl used-cbl)
  "AI 入口：扫描回路清单，返回行 alist 表（字段见 @elec:table-fields）。
   sel 为选择集/ename/列表，nil=全图。
   来源：设备块属性（回路号/回路/回路编号/CIRCUIT、设备/名称、型号、
   数量、功率/POWER、电缆/电缆型号、长度、备注）、附近回路编号文字、
   电缆文字与回路线（按曲线长度）。未标注的图元在显式选择时也生成行（备注「回路线」）。
   缺省字段为空串/0；功率为上表属性值×数量，计算负荷=功率×@elec:demand-factor。"
  "行 alist 列表（每行 alist）"
  "(@elec:ai-circuit-list nil)"
  (setq explicit (if sel T nil)
        ents (if sel
                 (@elec:sel-list sel)
               (if (setq box (ssget "_X")) (pickset:to-list box) nil))
        inserts nil curves nil circ-texts nil cable-texts nil)
  (foreach en ents
    (cond
      ((= "INSERT" (entity:getdxf en 0)) (setq inserts (cons en inserts)))
      ((@elec:et-curve-p en) (setq curves (cons en curves)))
      ((@elec:et-text-p en)
       (setq typ (entity:getdxf en 1)
             pt (@elec:et-text-pt en))
       (if (and (stringp typ) pt)
           (cond
             ((@elec:et-circuit-string-p typ)
              (setq circ-texts (cons (list en (vl-string-trim " \t" typ) pt)
                                     circ-texts)))
             ((or (@elec:et-cable-string-p typ)
                  (@elec:et-cable-text-p en))
              (setq cable-texts (cons (list en (vl-string-trim " \t" typ) pt)
                                      cable-texts))))))))
  (setq inserts (reverse inserts)
        curves (reverse curves)
        circ-texts (reverse circ-texts)
        cable-texts (reverse cable-texts)
        rows nil
        used nil
        used-cbl nil)
  ;; 1) 设备块行
  (foreach en inserts
    (setq rows (cons (@elec:et-insert-row en) rows)))
  ;; 2) 回路线行（附近有回路文字或电缆文字才生成；显式选择时全部生成）
  (foreach en curves
    (setq mid (vl-catch-all-apply 'curve:midpoint (list en)))
    (if (or (null mid) (vl-catch-all-error-p mid)) (setq mid nil))
    (setq best nil bestd 1.0e30)
    (foreach ct circ-texts
      (setq d (@elec:et-dist-to-curve (caddr ct) en))
      (if (< d bestd) (setq bestd d best ct)))
    (if (and best (> bestd (@elec:et-radius))) (setq best nil))
    (setq lbl (if best (cadr best) "")
          cbook nil
          bestd 1.0e30)
    (foreach ct cable-texts
      (setq d (@elec:et-dist-to-curve (caddr ct) en))
      (if (< d bestd) (setq bestd d cbook ct)))
    (if (and cbook (> bestd (@elec:et-radius))) (setq cbook nil))
    (if (or best cbook explicit)
        (progn
          (if best (setq used (cons (car best) used)))
          (if cbook (setq used-cbl (cons (car cbook) used-cbl)))
          (setq rows (cons (@elec:make-row
                            lbl "" "" 1 nil
                            (if cbook (cadr cbook) "")
                            (@elec:et-length en)
                            "回路线")
                           rows)))))
  ;; 3) 未关联到曲线的电缆文字行
  (foreach ct cable-texts
    (if (null (member (car ct) used-cbl))
        (setq rows (cons (@elec:make-row
                          "" "" "" 1 nil (cadr ct) 0.0 "电缆文字")
                         rows))))
  (if rows (reverse rows) nil))

;;; ---------------------------------------------------------------
;;; 配电箱关联
;;; ---------------------------------------------------------------

(defun @elec:et-pt-in-box (pt box / x y x1 y1 x2 y2)
  "点是否在包围盒 box=(minpt maxpt) 内（含边界）。"
  "T 或 nil"
  "(@elec:et-pt-in-box '(5 5) (list '(0 0) '(10 10)))"
  (if (and pt box (car box) (cadr box))
      (progn
        (setq x (car pt) y (cadr pt)
              x1 (min (car (car box)) (car (cadr box)))
              y1 (min (cadr (car box)) (cadr (cadr box)))
              x2 (max (car (car box)) (car (cadr box)))
              y2 (max (cadr (car box)) (cadr (cadr box))))
        (if (and (>= x x1) (<= x x2) (>= y y1) (<= y y2)) T nil))
    nil))

(defun @elec:et-seg-box-p (p1 p2 box / c1 c2 x1 y1 x2 y2 corners e1 e2 hit q1 q2)
  "线段 p1-p2 是否与包围盒相交（端点在盒内或与四边相交）。"
  "T 或 nil"
  "(@elec:et-seg-box-p '(0 5) '(20 5) (list '(0 0) '(10 10)))"
  (setq c1 (car box)
        c2 (cadr box)
        x1 (min (car c1) (car c2))
        y1 (min (cadr c1) (cadr c2))
        x2 (max (car c1) (car c2))
        y2 (max (cadr c1) (cadr c2)))
  (cond
    ((or (@elec:et-pt-in-box p1 box) (@elec:et-pt-in-box p2 box)) T)
    (t
     (setq q1 (@elec:et-pt2 p1)
           q2 (@elec:et-pt2 p2)
           corners (list (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2))
           hit nil)
     (setq corners (append corners (list (car corners))))
     (while (and (null hit) (cadr corners))
       (setq e1 (car corners) e2 (cadr corners) corners (cdr corners))
       (if (inters q1 q2 e1 e2 T) (setq hit T)))
     (if hit T nil))))

(defun @elec:et-curve-pts (en / typ res len fr p)
  "取曲线二维折线采样点：LINE 取 10/11，多段线取顶点，其它按长度 5 等分采样。"
  "二维点列表"
  "(@elec:et-curve-pts (car (entsel)))"
  (setq typ (entity:getdxf en 0) res nil)
  (cond
    ((= typ "LINE")
     (setq res (list (@elec:et-pt2 (entity:getdxf en 10))
                     (@elec:et-pt2 (entity:getdxf en 11)))))
    ((member typ '("LWPOLYLINE" "POLYLINE"))
     (setq res (vl-catch-all-apply 'curve:pline-2dpoints (list en)))
     (if (or (null res) (vl-catch-all-error-p res))
         (setq res nil)
       (setq res (mapcar '@elec:et-pt2 res))))
    (t
     (setq len (@elec:et-length en))
     (if (> len 0.0)
         (progn
           (setq fr 0.0)
           (while (<= fr 1.0)
             (setq p (vl-catch-all-apply 'vlax-curve-getPointAtDist
                                         (list en (* len fr))))
             (if (and p (not (vl-catch-all-error-p p)) (listp p))
                 (setq res (cons (@elec:et-pt2 p) res)))
             (setq fr (+ fr 0.25)))))))
  (reverse res))

(defun @elec:et-curve-in-box-p (en box / pts hit)
  "曲线是否与包围盒相交（点在盒内或相邻采样点线段与盒相交）。"
  "T 或 nil"
  "(@elec:et-curve-in-box-p (car (entsel)) (list '(0 0) '(10 10)))"
  (setq pts (@elec:et-curve-pts en) hit nil)
  (if pts
      (progn
        (if (@elec:et-pt-in-box (car pts) box) (setq hit T))
        (while (and (null hit) (cadr pts))
          (if (@elec:et-seg-box-p (car pts) (cadr pts) box) (setq hit T))
          (setq pts (cdr pts)))))
  (if hit T nil))

(defun @elec:ai-panel-circuits (panel sel / pname pats pbox ents ins ss nm
                                pt atts ent circuit ct ctexts lines circuits
                                dev-rows en lbl d)
  "AI 入口：配电箱关联回路收集，返回 alist：
   ((\"面板\" . 面板名) (\"属性\" . 属性alist) (\"bbox\" . (minpt maxpt))
    (\"回路\" . (回路号...)) (\"回路线\" . (ename...)) (\"设备\" . (行alist...)))
   panel 为配电箱 ename，nil 时自动按 @elec:panel-blkname 找第一个匹配块；
   sel 为选择集/列表/nil=全图。回路线按「端点在面板包围盒内或线段与包围盒相交」
   收集（曲线按顶点/5 等分采样折线与包围盒求交）；回路号取回路线附近
   半径 @elec:circuit-text-radius 内的回路编号文字及盒内设备块属性。"
  "alist 或 nil"
  "(@elec:ai-panel-circuits nil nil)"
  (setq pats (@:get-config '@elec:panel-blkname)
        ins nil)
  (cond
    ((and panel (p:enamep panel)) (setq ins panel))
    ((null panel)
     (setq ss (ssget "_X" '((0 . "INSERT"))) nm 0)
     (if ss
         (while (and (null ins) (< nm (sslength ss)))
           (setq ent (ssname ss nm)
                 nm (1+ nm)
                 circuit (@elec:et-block-name ent))
           (if (or (null pats) (not (stringp pats)) (= pats "")
                   (@elec:pat-match circuit pats))
               (setq ins ent)))))
    (t nil))
  (if (null ins)
      (progn (princ "\n@elec:ai-panel-circuits: 未找到配电箱块。") nil)
    (progn
      (setq pname (@elec:et-block-name ins)
            atts (@elec:et-attribs ins)
            pbox (vl-catch-all-apply 'entity:getbox (list ins 0.0)))
      (if (or (null pbox) (vl-catch-all-error-p pbox) (null (car pbox)))
          (setq pbox (list (entity:getdxf ins 10) (entity:getdxf ins 10))))
      (setq ents (if sel
                     (@elec:sel-list sel)
                   (if (setq ss (ssget "_X")) (pickset:to-list ss) nil)))
      (setq ctexts nil lines nil dev-rows nil)
      (foreach en ents
        (cond
          ((@elec:et-circuit-text-p en)
           (setq ctexts (cons en ctexts)))
          ((@elec:et-curve-p en)
           (if (@elec:et-curve-in-box-p en pbox)
               (setq lines (cons en lines))))
          ((= "INSERT" (entity:getdxf en 0))
           (setq pt (entity:getdxf en 10))
           (if (and pt (not (equal en ins))
                    (@elec:et-pt-in-box pt pbox))
               (setq dev-rows (cons (@elec:et-insert-row en) dev-rows))))))
      (setq lines (reverse lines)
            dev-rows (reverse dev-rows)
            ctexts (reverse ctexts)
            circuits nil)
      (foreach en lines
        (foreach ct ctexts
          (setq pt (@elec:et-text-pt ct))
          (if pt
              (progn
                (setq d (@elec:et-dist-to-curve pt en))
                (if (<= d (@elec:et-radius))
                    (progn
                      (setq lbl (vl-string-trim " \t" (entity:getdxf ct 1)))
                      (if (and (stringp lbl) (/= lbl "")
                               (null (member lbl circuits)))
                          (setq circuits (cons lbl circuits)))))))))
      (setq circuits (reverse circuits))
      (foreach ct dev-rows
        (setq lbl (cdr (assoc "回路号" ct)))
        (if (and (stringp lbl) (/= lbl "")
                 (null (member lbl circuits)))
            (setq circuits (append circuits (list lbl)))))
      (list (cons "面板" pname)
            (cons "属性" atts)
            (cons "bbox" pbox)
            (cons "回路" circuits)
            (cons "回路线" lines)
            (cons "设备" dev-rows)))))

;;; ---------------------------------------------------------------
;;; BOM 汇总与表格落图
;;; ---------------------------------------------------------------

(defun @elec:ai-bom-rows (sel / rows groups r key g nr circuit dev model cable
                          qty pw len rm kd new)
  "AI 入口：按 回路号/设备/型号/电缆 汇总 BOM 行表（行 alist 同 @elec:table-fields）。
   汇总 数量/功率/长度；计算负荷按汇总后功率 × @elec:demand-factor 重算。
   sel 为选择集/图元列表/nil=全图；无数据返回 nil。"
  "行 alist 列表 或 nil"
  "(@elec:ai-bom-rows nil)"
  (setq rows (@elec:ai-circuit-list sel)
        groups nil)
  (foreach r rows
    (setq circuit (cdr (assoc "回路号" r))
          dev (cdr (assoc "设备" r))
          model (cdr (assoc "型号" r))
          cable (cdr (assoc "电缆" r))
          qty (cdr (assoc "数量" r))
          pw (cdr (assoc "功率" r))
          len (cdr (assoc "长度" r))
          rm (cdr (assoc "备注" r))
          key (strcat (if (stringp circuit) circuit "")
                      "|" (if (stringp dev) dev "")
                      "|" (if (stringp model) model "")
                      "|" (if (stringp cable) cable "")))
    (setq g (assoc key groups))
    (if g
        (progn
          (setq nr (cdr g)
                nr (@elec:row-set nr "数量"
                                  (+ (if (numberp (cdr (assoc "数量" nr)))
                                         (cdr (assoc "数量" nr)) 0)
                                     (if (numberp qty) qty 0)))
                nr (@elec:row-set nr "功率"
                                  (+ (if (numberp (cdr (assoc "功率" nr)))
                                         (cdr (assoc "功率" nr)) 0.0)
                                     (if (numberp pw) pw 0.0)))
                nr (@elec:row-set nr "长度"
                                  (+ (if (numberp (cdr (assoc "长度" nr)))
                                         (cdr (assoc "长度" nr)) 0.0)
                                     (if (numberp len) len 0.0)))
                nr (@elec:row-set nr "备注"
                                  (if (and (stringp rm) (/= rm ""))
                                      rm (cdr (assoc "备注" nr)))))
          (setq groups (subst (cons key nr) g groups)))
      (setq groups (cons (cons key r) groups))))
  (setq kd (@:get-config '@elec:demand-factor))
  (if (or (null kd) (not (numberp kd))) (setq kd 0.7))
  (setq rows nil)
  (foreach g groups
    (setq nr (cdr g))
    (setq nr (@elec:row-set nr "计算负荷"
                            (* (if (numberp (cdr (assoc "功率" nr)))
                                   (cdr (assoc "功率" nr)) 0.0)
                               kd)))
    (setq rows (cons nr rows)))
  rows)

(defun @elec:et-fmt-cell (v)
  "表格单元转字符串（整数 itoa，实数保留 2 位）。"
  "字符串"
  "(@elec:et-fmt-cell 12.345)"
  (cond ((null v) "")
        ((stringp v) v)
        ((= (type v) 'INT) (itoa v))
        ((numberp v) (rtos v 2 2))
        (t (vl-princ-to-string v))))

(defun @elec:et-rows-matrix (rows / data)
  "行 alist 转二维字符串表（按 @elec:table-fields 顺序）。"
  "二维表"
  "(@elec:et-rows-matrix rows)"
  (setq data nil)
  (foreach r rows
    (setq data (cons (mapcar (function (lambda (f)
                                         (@elec:et-fmt-cell (cdr (assoc f r)))))
                             (@elec:table-fields))
                     data)))
  (reverse data))

(defun @elec:et-make-table (title headers data pt / r1 r2)
  "落 CAD 表格：优先 at-stat:make-table，其次 table:make（lazy require）；失败返回 nil。"
  "表格 ename 或 nil"
  "(@elec:et-make-table \"回路表\" headers data '(0 0 0))"
  (if (and data pt)
      (progn
        (if (null at-stat:make-table)
            (vl-catch-all-apply 'require (list 'at-stat:*)))
        (setq r1 (if at-stat:make-table
                     (vl-catch-all-apply 'at-stat:make-table
                                         (list title headers data pt))
                   nil))
        (if (and r1 (not (vl-catch-all-error-p r1)) r1)
            r1
          (progn
            (if (null table:make)
                (vl-catch-all-apply 'require (list 'table:*)))
            (if table:make
                (progn
                  (setq r2 (vl-catch-all-apply 'table:make
                                               (list pt title headers data)))
                  (if (and r2 (not (vl-catch-all-error-p r2)) r2) r2 nil))
              nil))))
    nil))

(defun @elec:ai-circuit-table (sel pt / rows)
  "AI 入口：生成回路表 CAD 表格，返回表格 ename；无数据或失败返回 nil。
   sel 为选择集/列表/nil=全图；pt 为表格插入点。"
  "表格 ename 或 nil"
  "(@elec:ai-circuit-table nil '(0 0 0))"
  (setq rows (@elec:ai-circuit-list sel))
  (if (or (null rows) (null pt))
      (progn (princ "\n@elec:ai-circuit-table: 无回路数据或插入点为空。") nil)
    (@elec:et-make-table "回路表" (@elec:table-fields)
                         (@elec:et-rows-matrix rows) pt)))

(defun @elec:ai-bom-table (sel pt / rows)
  "AI 入口：生成 BOM 汇总 CAD 表格，返回表格 ename；无数据或失败返回 nil。
   sel 为选择集/列表/nil=全图；pt 为表格插入点。"
  "表格 ename 或 nil"
  "(@elec:ai-bom-table nil '(0 0 0))"
  (setq rows (@elec:ai-bom-rows sel))
  (if (or (null rows) (null pt))
      (progn (princ "\n@elec:ai-bom-table: 无 BOM 数据或插入点为空。") nil)
    (@elec:et-make-table "BOM 表" (@elec:table-fields)
                         (@elec:et-rows-matrix rows) pt)))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun @elec:circuit-table (/ ss sel pt res n)
  "交互入口：选择设备/回路（回车=全图）生成回路表，返回表格 ename 或 nil。"
  "表格 ename 或 nil"
  "(@elec:circuit-table)"
  (@:prompt "请选择设备块与回路线（回车=全图）:")
  (setq ss (ssget)
        sel (if ss (pickset:to-list ss) nil)
        pt (getpoint "\n表格插入点: "))
  (if pt
      (progn
        (setq res (@elec:ai-circuit-table sel pt)
              n (length (@elec:ai-circuit-list sel)))
        (if res
            (princ (strcat "\n回路表：已生成 " (itoa n) " 行。"))
          (princ "\n回路表：未生成。"))))
  res)

(defun @elec:bom-table (/ ss sel pt res n)
  "交互入口：选择设备/回路（回车=全图）生成 BOM 汇总表，返回表格 ename 或 nil。"
  "表格 ename 或 nil"
  "(@elec:bom-table)"
  (@:prompt "请选择设备块与回路线（回车=全图）:")
  (setq ss (ssget)
        sel (if ss (pickset:to-list ss) nil)
        pt (getpoint "\n表格插入点: "))
  (if pt
      (progn
        (setq res (@elec:ai-bom-table sel pt)
              n (length (@elec:ai-bom-rows sel)))
        (if res
            (princ (strcat "\nBOM 表：已生成 " (itoa n) " 行。"))
          (princ "\nBOM 表：未生成。"))))
  res)

;;; ---------------------------------------------------------------
;;; 回路表导入校验
;;; ---------------------------------------------------------------

(defun @elec:et-norm-row (r / out f v)
  "把单行 alist 规范化为完整字段（缺省字符串空/数值 0）。"
  "alist"
  "(@elec:et-norm-row '((\"回路号\" . \"WL-01\")))"
  (setq out nil)
  (foreach f (@elec:table-fields)
    (setq v (if (assoc f r) (cdr (assoc f r))
              (if (member f '("数量" "功率" "计算负荷" "长度")) 0 "")))
    (setq out (cons (cons f (if (null v) "" v)) out)))
  (reverse out))

(defun @elec:et-num-ok-p (v / s)
  "值是否为数值或可解析数字字符串。"
  "T 或 nil"
  "(@elec:et-num-ok-p \"12.5\") => T"
  (cond ((numberp v) T)
        ((stringp v)
         (setq s (vl-string-trim " \t" v))
         (if (and (> (strlen s) 0) (string:numberp s)) T nil))
        (t nil)))

(defun @elec:et-header-to-row (vals header / r i f)
  "二维表数据行 + 表头 → alist 行。"
  "alist"
  "(@elec:et-header-to-row '(\"WL-01\" \"灯\" 10) '(\"回路号\" \"设备\" \"功率\"))"
  (setq r nil i 0)
  (foreach f header
    (setq r (cons (cons f (if (nth i vals) (nth i vals) "")) r)
          i (1+ i)))
  (reverse r))

(defun @elec:ai-import-rows (rows / header data items errs ok i r bad row-err
                             seen circuit pw missing f rv out)
  "AI 入口：校验回路表行数据（行 alist 列表或二维表，二维表首行为表头）。
   必需列：@elec:table-required-fields（回路号/设备/功率）。
   检查：缺列（必需列）、重复回路号、功率非数字。
   返回 ((\"ok\" . 通过行数) (\"errors\" . (\"第 n 行: ...\"...)) (\"rows\" . 规范化行表))。
   说明：错误行仍保留在 rows 中便于修正；重复回路号报在第 2 条及之后的行。"
  "alist"
  "(@elec:ai-import-rows '(((\"回路号\" . \"WL-01\") (\"设备\" . \"灯\") (\"功率\" . 10))))"
  (setq errs nil ok 0 seen nil i 0 items nil out nil)
  (cond
    ((or (null rows) (not (listp rows)))
     (setq items nil))
    ((and (listp (car rows)) (consp (car (car rows))))
     (setq items rows))                      ;; 行 alist 列表
    (t
     (setq header (car rows)
           data (cdr rows)
           missing nil)
     (foreach f (@elec:table-required-fields)
       (if (null (member f header)) (setq missing (cons f missing))))
     (if missing
         (setq errs (cons (strcat "缺少列: "
                                  (string:from-list (reverse missing) ","))
                          errs)))
     (foreach rv data
       (setq items (cons (@elec:et-header-to-row rv header) items)))
     (setq items (reverse items))))
  (foreach r items
    (setq i (1+ i)
          row-err nil)
    (foreach f (@elec:table-required-fields)
      (if (null (assoc f r))
          (setq row-err (strcat "缺少列: " f))))
    (setq r (@elec:et-norm-row r)
          circuit (cdr (assoc "回路号" r))
          bad nil)
    (if (and (stringp circuit) (/= (vl-string-trim " \t" circuit) ""))
        (progn
          (setq circuit (vl-string-trim " \t" circuit))
          (if (member circuit seen)
              (setq row-err (strcat "回路号重复: " circuit))
            (setq seen (cons circuit seen))))
      (if (null row-err)
          (setq row-err "回路号为空")))
    (setq pw (cdr (assoc "功率" r)))
    (if (or (null row-err) (= row-err ""))
        (if (not (@elec:et-num-ok-p pw))
            (setq row-err (strcat "功率非数字: "
                                  (if (stringp pw) pw
                                    (vl-princ-to-string pw))))))
    (if row-err
        (setq errs (cons (strcat "第 " (itoa i) " 行: " row-err) errs)
              bad T))
    (if (null bad) (setq ok (1+ ok)))
    (setq out (cons r out)))
  (list (cons "ok" ok)
        (cons "errors" (reverse errs))
        (cons "rows" (reverse out))))

(defun @elec:et-split (s sep / res cur i n c)
  "按分隔符 sep（单字符）拆分字符串。"
  "字符串列表"
  "(@elec:et-split \"a,b\" \",\") => (\"a\" \"b\")"
  (if (not (stringp s))
      nil
    (progn
      (setq res nil cur "" i 1 n (strlen s))
      (while (<= i n)
        (setq c (substr s i 1))
        (if (= c sep)
            (progn (setq res (cons cur res) cur ""))
          (setq cur (strcat cur c)))
        (setq i (1+ i)))
      (reverse (cons cur res)))))

(defun @elec:ai-clipboard-import (/ txt lines line cells rows)
  "AI 入口：读取剪贴板表格文本（制表符或逗号分隔，首行表头）并调用 ai-import-rows 校验；
   剪贴板不可用或无内容返回 nil。"
  "alist 或 nil"
  "(@elec:ai-clipboard-import)"
  (if (null clipboard:getdata)
      (vl-catch-all-apply 'require (list 'clipboard:*)))
  (setq txt (if clipboard:getdata
                (vl-catch-all-apply 'clipboard:getdata nil)
              nil))
  (cond
    ((or (null txt) (vl-catch-all-error-p txt) (not (stringp txt))
         (= (vl-string-trim " \r\n\t" txt) ""))
     (princ "\n@elec:ai-clipboard-import: 剪贴板无表格文本。") nil)
    (t
     (setq lines (@elec:et-split txt "\n"))
     (setq rows nil)
     (foreach line lines
       (setq line (vl-string-trim " \r" line))
       (if (/= (vl-string-trim " \t" line) "")
           (progn
             (setq cells (if (vl-string-search "\t" line)
                             (@elec:et-split line "\t")
                           (@elec:et-split line ",")))
             (setq rows (cons cells rows)))))
     (setq rows (reverse rows))
     (if rows (@elec:ai-import-rows rows) nil))))

(princ)

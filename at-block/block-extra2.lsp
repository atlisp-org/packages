;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-block/block-extra2.lsp — 块工具补充（批量/布块/属性/定义编辑）
;; 16 个 @block:ai-* 无交互入口 + 对应交互命令，参数全走形参、失败返回 nil、
;; 提示只用 princ。复用 blk-manage.lsp 的 @block:blk-refs / blk-names /
;; blk-inputs / shift-codes / shift-pt，以及 lib 的 block:get-attrib-ents、
;; pickset:to-list、entity:getdxf / putdxf。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 本文件大量“一个 prompt 一个 setq”的连续赋值，便于对照交互提示阅读，
;; 故关闭 setq_multiple 风格规则（仅风格，不影响语义）。
; atlisp-lint: disable-file=setq_multiple
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(if (null block:get-attrib-ents) (require 'block:*))
(if (null block:ent-list) (require 'block:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null entity:getdxf) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null p:enamep) (require 'p:*))
(if (null layer:make) (require 'layer:*))
(if (null vla:objarray) (require 'vla:*))

(@:add-menus
 '((_ "Block Tools 2")
    ((_ "Base point circle") "(@block:base-circle)")
    ((_ "Xref visible toggle") "(@block:xref-visible)")
    ((_ "Clear attribute value") "(@block:attrib-clear)")
    ((_ "Find attribute") "(@block:find-attrib)")
    ((_ "Attribute color") "(@block:attrib-color)")
    ((_ "Attribute layer") "(@block:attrib-layer)")
    ((_ "Random blocks") "(@block:random-blocks)")
    ((_ "Step blocks") "(@block:step-blocks)")
    ((_ "Region blocks") "(@block:region-blocks)")
    ((_ "Find blocks") "(@block:find-blocks)")
    ((_ "Connect multiple blocks") "(@block:blocks-connect)")
    ((_ "Connect same blocks") "(@block:block-connect-one)")
    ((_ "Delete block content") "(@block:def-delete)")
    ((_ "Add block content") "(@block:def-add)")
    ((_ "Block color") "(@block:block-color)")
    ((_ "Block layer") "(@block:block-layer)")))

;; ============================================================
;; 内部辅助
;; ============================================================

(defun @block:x2-doc ()
  "内部：当前图形文档对象（优先内核全局 *DOC*）。"
  "vla-object"
  "(@block:x2-doc)"
  (if (and *DOC* (= 'vla-object (type *DOC*)))
      *DOC*
      (vla-get-activedocument (vlax-get-acad-object))))

(defun @block:x2-undo (flag / d r)
  "内部：开启(T)/结束(nil)撤销标记，失败忽略。"
  "始终返回 T"
  "(@block:x2-undo T)"
  (setq d (@block:x2-doc))
  (setq r (vl-catch-all-apply
           (if flag 'vla-startundomark 'vla-endundomark)
           (list d)))
  (if (vl-catch-all-error-p r) nil T))

(defun @block:x2-regen ()
  "内部：刷新视图（失败忽略）。"
  "始终返回 T"
  "(@block:x2-regen)"
  (vl-catch-all-apply 'vla-regen (list (@block:x2-doc) acallviewports))
  T)

(defun @block:x2-layer (layer / lay)
  "内部：校验图层名，不存在则创建；nil/空串返回 nil。"
  "图层名或 nil"
  "(@block:x2-layer \"BLK-EXTRA\")"
  (setq lay (if (and (= 'str (type layer)) (/= "" layer)) layer))
  (if (and lay (not (tblsearch "LAYER" lay)))
      (vl-catch-all-apply 'layer:make (list lay nil nil nil)))
  lay)

(defun @block:x2-set (e code val / d pair ok)
  "内部：设置图元组码（entmod，组码缺失时追加），成功返回图元名。"
  "ename 或 nil"
  "(@block:x2-set (car (entsel)) 62 1)"
  (if (null (setq d (entget e)))
      nil
      (progn
        (setq pair (assoc code d))
        (setq d (if pair
                    (subst (cons code val) pair d)
                    (append d (list (cons code val)))))
        (setq ok (vl-catch-all-apply 'entmod (list d)))
        (if (vl-catch-all-error-p ok)
            nil
            (progn (entupd e) e)))))

(defun @block:x2-split (s sep / res pos seg)
  "内部：按分隔符拆字符串，去掉首尾空白并丢弃空段。"
  "字符串表"
  "(@block:x2-split \"TEXT, LINE\" \",\")"
  (setq res nil)
  (while (and (= 'str (type s)) (setq pos (vl-string-search sep s)))
    (setq seg (vl-string-trim " \t" (substr s 1 pos)))
    (if (/= "" seg) (setq res (cons seg res)))
    (setq s (substr s (+ pos 1 (strlen sep)))))
  (setq seg (if (= 'str (type s)) (vl-string-trim " \t" s) ""))
  (if (/= "" seg) (setq res (cons seg res)))
  (reverse res))

(defun @block:x2-ent-list (ents / res x)
  "内部：把 ename/选择集/ename 表 规范化为 ename 表。"
  "ename 表或 nil"
  "(@block:x2-ent-list (ssget))"
  (if (null ents)
      nil
      (cond
        ((= 'pickset (type ents)) (pickset:to-list ents))
        ((= 'ename (type ents)) (list ents))
        ((listp ents)
         (foreach x ents
           (if (= 'ename (type x)) (setq res (cons x res))))
         (reverse res))
        (t nil))))

(defun @block:x2-pts (pts / res p)
  "内部：点表规范化（支持 LWPOLYLINE ename），统一成二维点表。"
  "二维点表或 nil"
  "(@block:x2-pts '((0 0) (10 0) (10 5)))"
  (if (null pts)
      nil
      (cond
        ((= 'ename (type pts)) (@block:x2-pl-verts pts))
        ((listp pts)
         (foreach p pts
           (if (and (listp p) (numberp (car p)) (numberp (cadr p)))
               (setq res (cons (list (float (car p)) (float (cadr p))) res))))
         (reverse res))
        (t nil))))

(defun @block:x2-pl-verts (e / d res pair)
  "内部：取多段线顶点（LWPOLYLINE 组码 10）。"
  "二维点表或 nil"
  "(@block:x2-pl-verts (car (entsel)))"
  (setq d (entget e))
  (foreach pair d
    (if (= 10 (car pair)) (setq res (cons (cdr pair) res))))
  (if res (reverse res)))

(defun @block:x2-bbox (pts / xs ys)
  "内部：点表包围盒（左下/右上两点）。"
  "((xmin ymin) (xmax ymax)) 或 nil"
  "(@block:x2-bbox '((0 0) (10 0) (10 5)))"
  (if (< (length pts) 2)
      nil
      (progn
        (setq xs (mapcar 'car pts) ys (mapcar 'cadr pts))
        (list (list (apply 'min xs) (apply 'min ys))
              (list (apply 'max xs) (apply 'max ys))))))

(defun @block:x2-len (pts / s p1 p2 i)
  "内部：折线（点表）总长。"
  "实数"
  "(@block:x2-len '((0 0) (10 0) (10 5)))"
  (setq s 0.0 i 0)
  (while (< i (1- (length pts)))
    (setq p1 (nth i pts) p2 (nth (1+ i) pts))
    (setq s (+ s (distance p1 p2)))
    (setq i (1+ i)))
  s)

(defun @block:x2-pt-at (pts dst / i n p1 p2 seg acc ratio res)
  "内部：折线上距起点 dst 处的点；超出总长返回末点。"
  "二维点"
  "(@block:x2-pt-at '((0 0) (10 0)) 4.0)"
  (setq i 0 n (length pts) acc 0.0 res nil)
  (while (and (null res) (< i (1- n)))
    (setq p1 (nth i pts) p2 (nth (1+ i) pts))
    (setq seg (distance p1 p2))
    (if (<= (+ acc seg) (+ dst 1e-9))
        (setq acc (+ acc seg) i (1+ i))
        (progn
          (setq ratio (if (< seg 1e-12) 0.0 (/ (- dst acc) seg)))
          (setq res (list (+ (car p1) (* ratio (- (car p2) (car p1))))
                          (+ (cadr p1) (* ratio (- (cadr p2) (cadr p1)))))))))
  (if res
      res
      (if pts (car (reverse pts)))))

(defun @block:x2-in-poly (pts pt / n i j p1 p2 x y inside)
  "内部：射线法判断点是否在多边形内（pts 自动闭合，边界点结果不定）。
   CAD 的 (ssget \"_WP\" (list pt)) 单点窗口会退化成点选，只命中边界图元，
   不能判定区域，因此区域布块用本函数按几何判内。"
  "T 在内 / nil 不在"
  "(@block:x2-in-poly '((0 0) (10 0) (10 10)) '(5 5))"
  (setq n (length pts) x (float (car pt)) y (float (cadr pt)))
  (if (< n 3)
      nil
      (progn
        (setq i 0 j (1- n) inside nil)
        (while (< i n)
          (setq p1 (nth i pts) p2 (nth j pts))
          (if (and (or (and (> y (cadr p1)) (<= y (cadr p2)))
                       (and (> y (cadr p2)) (<= y (cadr p1))))
                   (< x (+ (car p1)
                           (/ (* (- y (cadr p1)) 1.0 (- (car p2) (car p1)))
                              (- (cadr p2) (cadr p1))))))
              (setq inside (not inside)))
          (setq j i i (1+ i)))
        inside)))

(defun @block:x2-glob-run (s pat / rest)
  "内部：通配符匹配主循环（s/pat 均已转大写，支持 * ?）。"
  "T/nil"
  "(@block:x2-glob-run \"DOOR-01\" \"DOOR*\")"
  (if (= pat "")
      (= s "")
      (if (= "*" (substr pat 1 1))
          (progn
            (setq rest (substr pat 2))
            (if (= rest "")
                T
                (if (@block:x2-glob-run s rest)
                    T
                    (if (= s "")
                        nil
                        (@block:x2-glob-run (substr s 2) pat)))))
          (if (= s "")
              nil
              (if (or (= "?" (substr pat 1 1))
                      (= (substr s 1 1) (substr pat 1 1)))
                  (@block:x2-glob-run (substr s 2) (substr pat 2)))))))

(defun @block:x2-glob (s pat)
  "内部：块名通配匹配（* ?，大小写不敏感），规避各 CAD 的 wcmatch 参数差异。"
  "T/nil"
  "(@block:x2-glob \"门-01\" \"门*\")"
  (if (and (= 'str (type s)) (= 'str (type pat)))
      (@block:x2-glob-run (strcase s) (strcase pat))))

(defun @block:x2-rnd ()
  "内部：0.0-1.0 伪随机数（LCG，种子按图形时间初始化）。"
  "实数"
  "(@block:x2-rnd)"
  (if (or (null *block-extra2-seed*)
          (not (numberp *block-extra2-seed*)))
      (setq *block-extra2-seed*
            (rem (fix (* 100000.0 (getvar "DATE"))) 65536)))
  (setq *block-extra2-seed*
        (rem (+ (* 25173 *block-extra2-seed*) 13849) 65536))
  (/ *block-extra2-seed* 65536.0))

(defun @block:x2-attribs (ref / lst e n)
  "内部：单个块参照的属性表；block:get-attrib-ents 取不到时按 entnext 兜底。"
  "ename 表或 nil"
  "(@block:x2-attribs (car (entsel)))"
  (setq lst (block:get-attrib-ents ref))
  (if lst
      lst
      (progn
        (setq lst nil n 0 e (entnext ref))
        (while (and e (= "ATTRIB" (entity:getdxf e 0)) (< n 10000))
          (setq lst (cons e lst) e (entnext e) n (1+ n)))
        (if lst (reverse lst)))))

(defun @block:x2-attribs-of (blks / res a)
  "内部：批量取块参照属性（块名展开为全部同名参照）。"
  "ename 表或 nil"
  "(@block:x2-attribs-of (ssget '((0 . \"INSERT\"))))"
  (foreach e (@block:blk-refs blks)
    (foreach a (@block:x2-attribs e)
      (if (not (member a res)) (setq res (cons a res)))))
  (if res (reverse res)))

(defun @block:x2-all-attribs (/ res e a)
  "内部：全图所有块参照上的属性表。"
  "ename 表或 nil"
  "(@block:x2-all-attribs)"
  (foreach e (pickset:to-list (ssget "_X" '((0 . "INSERT"))))
    (foreach a (@block:x2-attribs e)
      (if (not (member a res)) (setq res (cons a res)))))
  (if res (reverse res)))

(defun @block:x2-def-ents (name / rec res e typ own)
  "内部：块定义内图元表（不含 ENDBLK/SEQEND，按 330 属主过滤）。"
  "ename 表或 nil"
  "(@block:x2-def-ents \"图框\")"
  (setq rec (tblobjname "block" name))
  (if (null rec)
      nil
      (progn
        (foreach e (block:ent-list name)
          (setq typ (strcase (entity:getdxf e 0)))
          (setq own (cdr (assoc 330 (entget e))))
          (if (and (/= "ENDBLK" typ) (/= "SEQEND" typ)
                   (or (null own) (equal own rec)))
              (setq res (cons e res))))
        (if res (reverse res)))))

(defun @block:x2-insert (name pt ang sc layer / e)
  "内部：插入块参照（优先 @block:insert-ref，失败用 entmakex 兜底），可指定图层。"
  "INSERT ename 或 nil"
  "(@block:x2-insert \"门\" '(0 0 0) 0.0 1.0 nil)"
  (setq e (if (null @block:insert-ref)
              nil
              (@block:insert-ref name pt (if (numberp ang) ang 0.0)
                                 sc sc sc)))
  (if (null e)
      (progn
        (setq e (vl-catch-all-apply
                 'entmakex
                 (list (vl-remove nil
                                  (list '(0 . "INSERT")
                                        '(100 . "AcDbEntity")
                                        '(100 . "AcDbBlockReference")
                                        (cons 2 name)
                                        (cons 10 pt)
                                        (cons 41 sc) (cons 42 sc) (cons 43 sc)
                                        (cons 50 (if (numberp ang) ang 0.0)))))))
        (if (vl-catch-all-error-p e) (setq e nil))))
  (if (and e layer) (@block:x2-set e 8 layer))
  (if (and e (not (vl-catch-all-error-p e))) e))

(defun @block:x2-lines (pts lay / res i ln p1 p2)
  "内部：按点表顺序画 LINE 序列。"
  "线 ename 表或 nil"
  "(@block:x2-lines '((0 0) (10 0)) \"LINES\")"
  (setq i 0)
  (while (< i (1- (length pts)))
    (setq p1 (nth i pts) p2 (nth (1+ i) pts))
    (setq ln (vl-catch-all-apply
              'entmakex
              (list (vl-remove nil
                               (list '(0 . "LINE")
                                     '(100 . "AcDbEntity")
                                     (if lay (cons 8 lay))
                                     '(100 . "AcDbLine")
                                     (cons 10 p1) (cons 11 p2))))))
    (if (and (not (vl-catch-all-error-p ln)) ln)
        (setq res (cons ln res)))
    (setq i (1+ i)))
  (if res (reverse res)))

(defun @block:x2-copy-ent (e delta layer / d typ codes res pair)
  "内部：按 DXF 复制图元（去宿主组码、按 delta 反向平移），成功返回新 ename。
   坐标按块基点相对由调用方传入 delta = -基点。"
  "ename 或 nil"
  "(@block:x2-copy-ent (car (entsel)) '(0 0 0) nil)"
  (setq d (entget e))
  (if (null d)
      nil
      (progn
        (setq typ (strcase (entity:getdxf e 0)))
        (setq codes (if (null @block:shift-codes) nil (@block:shift-codes typ)))
        (foreach pair d
          (if (not (member (car pair) '(-1 5 66 330 360 67 410 102)))
              (cond
                ((and codes (member (car pair) codes) (listp (cdr pair)))
                 (setq res (cons (cons (car pair)
                                       (@block:shift-pt (cdr pair) delta)) res)))
                ((and codes (member (car pair) '(30 38)) (numberp (cdr pair)))
                 (setq res (cons (cons (car pair)
                                       (+ (cdr pair) (caddr delta))) res)))
                (t (setq res (cons pair res))))))
        (setq res (reverse res))
        (if layer
            (if (assoc 8 res)
                (setq res (subst (cons 8 layer) (assoc 8 res) res))
                (setq res (append res (list (cons 8 layer))))))
        (setq res (vl-catch-all-apply 'entmakex (list res)))
        (if (or (vl-catch-all-error-p res) (null res)) nil res))))

;; ============================================================
;; 1. 基点加圆
;; ============================================================

(defun @block:ai-base-circle (blks radius layer / refs lay res e pt c)
  "AI 入口：在每个块参照插入点画圆。"
  "圆 ename 表，参数无效/无块返回 nil"
  "(@block:ai-base-circle (ssget '((0 . \"INSERT\"))) 50 \"BLK-BASE\")"
  (setq refs (@block:blk-refs blks))
  (cond
    ((null refs)
     (princ "\n@block:ai-base-circle: 没有块参照") nil)
    ((or (null radius) (not (numberp radius)) (<= radius 0))
     (princ "\n@block:ai-base-circle: 半径无效") nil)
    (t
     (setq lay (@block:x2-layer layer) res nil)
     (@block:x2-undo T)
     (foreach e refs
       (setq pt (entity:getdxf e 10))
       (setq c (vl-catch-all-apply
                'entmakex
                (list (vl-remove nil
                                 (list '(0 . "CIRCLE")
                                       '(100 . "AcDbEntity")
                                       (if lay (cons 8 lay))
                                       '(100 . "AcDbCircle")
                                       (cons 10 pt)
                                       (cons 40 (float radius)))))))
       (if (and (not (vl-catch-all-error-p c)) c)
           (setq res (cons c res))))
     (@block:x2-undo nil)
     (princ (strcat "\n已画 " (itoa (length res)) " 个基点圆"))
     (if res (reverse res)))))

;; ============================================================
;; 2. 外部参照显示/隐藏
;; ============================================================

(defun @block:ai-xref-visible (on / res e obj v blk path)
  "AI 入口：显示(on 非 nil)/隐藏(nil)图中全部外部参照。"
  "处理成功的 xref 块参照 ename 表，无 xref 返回 nil"
  "(@block:ai-xref-visible nil)"
  (@block:x2-undo T)
  (foreach e (pickset:to-list (ssget "_X" '((0 . "INSERT"))))
    (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
    (setq v (if (vl-catch-all-error-p obj)
                nil
                (vl-catch-all-apply 'vla-get-isxref (list obj))))
    (setq blk (tblobjname "block" (entity:getdxf e 2)))
    (setq path (if blk (entity:getdxf blk 1)))
    (if (and (not (vl-catch-all-error-p obj))
             (or (and (not (vl-catch-all-error-p v))
                      (or (= v :vlax-true) (= v -1) (= v 1)))
                 (and (= 'str (type path)) (/= "" path))))
        (progn
          (setq v (vl-catch-all-apply
                   'vla-put-visible
                   (list obj (if on :vlax-true :vlax-false))))
          (if (not (vl-catch-all-error-p v))
              (setq res (cons e res))))))
  (@block:x2-undo nil)
  (princ (strcat "\n外部参照可见性已更新: " (itoa (length res))))
  (if res (reverse res)))

;; ============================================================
;; 3-6. 属性：清空值 / 查找 / 颜色 / 图层
;; ============================================================

(defun @block:ai-attrib-clear (blks / atts res a)
  "AI 入口：把块参照属性值（组码 1）清成空串。"
  "被清空的属性 ename 表，失败返回 nil"
  "(@block:ai-attrib-clear (ssget '((0 . \"INSERT\"))))"
  (setq atts (@block:x2-attribs-of blks))
  (if (null atts)
      (progn (princ "\n@block:ai-attrib-clear: 没有属性") nil)
      (progn
        (@block:x2-undo T)
        (foreach a atts
          (if (@block:x2-set a 1 "") (setq res (cons a res))))
        (@block:x2-undo nil)
        (princ (strcat "\n已清空 " (itoa (length res)) " 个属性值"))
        (if res (reverse res)))))

(defun @block:ai-find-attrib (tag value blks / atts res a tg tv)
  "AI 入口：查找属性，标记等于 tag、值包含 value（value 为 nil 不限）。
   blks 为 nil 时扫全图 INSERT。"
  "匹配的属性 ename 表或 nil"
  "(@block:ai-find-attrib \"NUMBER\" \"1\" nil)"
  (if (or (null tag) (= "" tag))
      (progn (princ "\n@block:ai-find-attrib: 标记为空") nil)
      (progn
        (setq atts (if blks (@block:x2-attribs-of blks) (@block:x2-all-attribs)))
        (foreach a atts
          (setq tg (entity:getdxf a 2) tv (entity:getdxf a 1))
          (if (and (= 'str (type tg))
                   (= (strcase tg) (strcase tag))
                   (if (null value)
                       T
                       (and (= 'str (type tv))
                            (vl-string-search (strcase value) (strcase tv)))))
              (setq res (cons a res))))
        (if res (reverse res)))))

(defun @block:ai-attrib-color (blks color / atts c res a)
  "AI 入口：设置属性颜色（组码 62，0=随块，256=随层）。"
  "被修改的属性 ename 表，参数无效返回 nil"
  "(@block:ai-attrib-color (ssget '((0 . \"INSERT\"))) 1)"
  (setq atts (@block:x2-attribs-of blks))
  (setq c (if (numberp color) (fix color)))
  (if (or (null atts) (null c) (< c 0) (> c 256))
      (progn (princ "\n@block:ai-attrib-color: 参数无效") nil)
      (progn
        (foreach a atts
          (if (@block:x2-set a 62 c) (setq res (cons a res))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个属性颜色"))
        (if res (reverse res)))))

(defun @block:ai-attrib-layer (blks layer / atts lay res a)
  "AI 入口：设置属性图层（组码 8）。"
  "被修改的属性 ename 表，参数无效返回 nil"
  "(@block:ai-attrib-layer (ssget '((0 . \"INSERT\"))) \"ATTR\")"
  (setq atts (@block:x2-attribs-of blks))
  (setq lay (@block:x2-layer layer))
  (if (or (null atts) (null lay))
      (progn (princ "\n@block:ai-attrib-layer: 参数无效") nil)
      (progn
        (foreach a atts
          (if (@block:x2-set a 8 lay) (setq res (cons a res))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个属性图层"))
        (if res (reverse res)))))

;; ============================================================
;; 7. 随机布块
;; ============================================================

(defun @block:x2-swap (lst i j / a b res k)
  "交换列表第 i、j 个元素。"
  "list"
  "(@block:x2-swap '(1 2 3) 0 2)"
  (if (= i j)
      lst
      (progn
        (setq a (nth i lst) b (nth j lst) res nil k 0)
        (foreach x lst
          (cond ((= k i) (setq res (cons b res)))
                ((= k j) (setq res (cons a res)))
                (t (setq res (cons x res))))
          (setq k (1+ k)))
        (reverse res))))

(defun @block:x2-shuffle (lst / n i j arr)
  "用内部随机数洗牌（Fisher-Yates，纯表操作）。"
  "list"
  "(@block:x2-shuffle '(1 2 3))"
  (setq n (length lst) arr lst i (1- n))
  (while (> i 0)
    (setq j (fix (* (@block:x2-rnd) (1+ i))))
    (setq arr (@block:x2-swap arr i j))
    (setq i (1- i)))
  arr)

(defun @block:ai-random-blocks (name pts count min-dist layer
                                / pl box x0 y0 x1 y1 lay i p ok tries q e
                                res placed cands gx gy step left)
  "AI 入口：在多边形内随机插入 count 个块。
   min-dist>0 时按 min-dist 为网格单元生成候选点（单元内抖动），
   用洗牌保证间距（候选不足或随机补齐时宁可不放，间距优先，数量可能少于 count）。
   返回 INSERT ename 表，参数无效返回 nil。"
  "INSERT ename 表，参数无效返回 nil"
  "(@block:ai-random-blocks \"树\" pts 20 2000 nil)"
  (setq pl (@block:x2-pts pts) box (@block:x2-bbox pl))
  (cond
    ((or (null name) (/= 'str (type name)) (not (tblsearch "block" name)))
     (princ "\n@block:ai-random-blocks: 块名无效") nil)
    ((or (null pl) (null box))
     (princ "\n@block:ai-random-blocks: 边界点无效") nil)
    ((or (null count) (not (numberp count)) (< count 1))
     (princ "\n@block:ai-random-blocks: 数量无效") nil)
    (t
     (setq x0 (car (car box)) y0 (cadr (car box)))
     (setq x1 (car (cadr box)) y1 (cadr (cadr box)))
     (setq lay (@block:x2-layer layer) i 0 res nil placed nil)
     (if (not (numberp min-dist)) (setq min-dist 0))
     (@block:x2-undo T)
     (if (> min-dist 0)
         (progn
           (setq step (* 1.4 min-dist) cands nil gy y0)
           (while (< gy y1)
             (setq gx x0)
             (while (< gx x1)
               (setq p (list (+ gx (* step (+ 0.36 (* 0.28 (@block:x2-rnd)))))
                             (+ gy (* step (+ 0.36 (* 0.28 (@block:x2-rnd)))))))
               (if (@block:x2-in-poly pl p)
                   (setq cands (cons p cands)))
               (setq gx (+ gx step)))
             (setq gy (+ gy step)))
           (setq cands (@block:x2-shuffle cands)))
         (setq cands nil))
     (while (and cands (< i count))
       (setq p (car cands) cands (cdr cands))
       (setq e (@block:x2-insert name p 0.0 1.0 lay))
       (if e (setq res (cons e res) placed (cons p placed)))
       (setq i (1+ i)))
     ;; 候选不足：随机补齐（仍做间距检查，最多 200 次/个）
     (setq left (- count i) i 0)
     (while (< i left)
       (setq tries 0 ok nil p nil)
       (while (and (null ok) (< tries 200))
         (setq p (list (+ x0 (* (@block:x2-rnd) (- x1 x0)))
                       (+ y0 (* (@block:x2-rnd) (- y1 y0)))))
         (setq ok T)
         (if (not (@block:x2-in-poly pl p))
             (setq ok nil))
         (if (and ok (> min-dist 0))
             (foreach q placed
               (if (< (distance p q) min-dist) (setq ok nil))))
         (setq tries (1+ tries)))
       (if ok
           (progn
             (setq e (@block:x2-insert name p 0.0 1.0 lay))
             (if e (setq res (cons e res) placed (cons p placed)))))
       (setq i (1+ i)))
     (@block:x2-undo nil)
     (princ (strcat "\n已随机布置 " (itoa (length res)) " 个块"))
     (if res (reverse res)))))

(defun @block:ai-step-blocks (name pts step scale-step layer
                              / pl total lay dst k sc p e res)
  "AI 入口：沿 pts 折线按 step 等距插入块；scale-step 非 nil 时第 k 块
   比例为 1+k*scale-step（逐块递增）。"
  "INSERT ename 表，参数无效返回 nil"
  "(@block:ai-step-blocks \"路灯\" pts 3000 0.05 \"LIGHT\")"
  (setq pl (@block:x2-pts pts) total (@block:x2-len pl))
  (cond
    ((or (null name) (/= 'str (type name)) (not (tblsearch "block" name)))
     (princ "\n@block:ai-step-blocks: 块名无效") nil)
    ((or (null pl) (not (numberp step)) (<= step 0))
     (princ "\n@block:ai-step-blocks: 点表或间距无效") nil)
    (t
     (setq lay (@block:x2-layer layer) dst 0.0 k 0)
     (@block:x2-undo T)
     (while (<= dst (+ total 1e-9))
       (setq sc (if (and (numberp scale-step) (> scale-step 0))
                    (max 0.01 (+ 1.0 (* k scale-step)))
                    1.0))
       (setq p (@block:x2-pt-at pl dst))
       (setq e (@block:x2-insert name p 0.0 sc lay))
       (if e (setq res (cons e res)))
       (setq k (1+ k) dst (+ dst step)))
     (@block:x2-undo nil)
     (princ (strcat "\n已沿路径布置 " (itoa (length res)) " 个块"))
     (if res (reverse res)))))

;; ============================================================
;; 9. 区域布块
;; ============================================================

(defun @block:ai-region-blocks (name pts spacing layer
                                / pl box x0 y0 x1 y1 lay x y e res)
  "AI 入口：在 pts 多边形内按 spacing 网格插入块（射线法判内）。"
  "INSERT ename 表，参数无效返回 nil"
  "(@block:ai-region-blocks \"地砖\" pts 600 \"TILE\")"
  (setq pl (@block:x2-pts pts) box (@block:x2-bbox pl))
  (cond
    ((or (null name) (/= 'str (type name)) (not (tblsearch "block" name)))
     (princ "\n@block:ai-region-blocks: 块名无效") nil)
    ((or (null pl) (< (length pl) 3))
     (princ "\n@block:ai-region-blocks: 边界点不足 3 个") nil)
    ((or (null spacing) (not (numberp spacing)) (<= spacing 0))
     (princ "\n@block:ai-region-blocks: 间距无效") nil)
    (t
     (setq x0 (car (car box)) y0 (cadr (car box)))
     (setq x1 (car (cadr box)) y1 (cadr (cadr box)))
     (setq lay (@block:x2-layer layer))
     (@block:x2-undo T)
     (setq y (+ y0 (/ spacing 2.0)))
     (while (<= y y1)
       (setq x (+ x0 (/ spacing 2.0)))
       (while (<= x x1)
         ;; 内缩 spacing/2：四个方向邻点都在边界内才放
         (if (and (@block:x2-in-poly pl (list x y))
                  (@block:x2-in-poly pl (list (+ x (/ spacing 2.0)) y))
                  (@block:x2-in-poly pl (list (- x (/ spacing 2.0)) y))
                  (@block:x2-in-poly pl (list x (+ y (/ spacing 2.0))))
                  (@block:x2-in-poly pl (list x (- y (/ spacing 2.0)))))
             (if (setq e (@block:x2-insert name (list x y) 0.0 1.0 lay))
                 (setq res (cons e res))))
         (setq x (+ x spacing)))
       (setq y (+ y spacing)))
     (@block:x2-undo nil)
     (princ (strcat "\n已按区域布置 " (itoa (length res)) " 个块"))
     (if res (reverse res)))))

;; ============================================================
;; 10. 查找块
;; ============================================================

(defun @block:ai-find-blocks (pattern / res e n)
  "AI 入口：按块名通配（* ?，大小写不敏感）查找块参照。"
  "INSERT ename 表或 nil"
  "(@block:ai-find-blocks \"门*\")"
  (if (or (null pattern) (/= 'str (type pattern)) (= "" pattern))
      (progn (princ "\n@block:ai-find-blocks: 模式为空") nil)
      (progn
        (foreach e (pickset:to-list (ssget "_X" '((0 . "INSERT"))))
          (setq n (@block:blk-name-of e))
          (if (or (and n (@block:x2-glob n pattern))
                  (@block:x2-glob (entity:getdxf e 2) pattern))
              (setq res (cons e res))))
        (if res (reverse res)))))

;; ============================================================
;; 11-12. 连线
;; ============================================================

(defun @block:ai-blocks-connect (blks layer / refs lay pts e res)
  "AI 入口：按传入顺序连接各块参照插入点（LINE）。"
  "线 ename 表，块数不足 2 返回 nil"
  "(@block:ai-blocks-connect (pickset:to-list (ssget)) \"CONNECT\")"
  (setq refs (@block:blk-refs blks))
  (if (< (length refs) 2)
      (progn (princ "\n@block:ai-blocks-connect: 块参照不足 2 个") nil)
      (progn
        (setq lay (@block:x2-layer layer))
        (foreach e refs
          (setq pts (cons (entity:getdxf e 10) pts)))
        (@block:x2-undo T)
        (setq res (@block:x2-lines (reverse pts) lay))
        (@block:x2-undo nil)
        (princ (strcat "\n已连线 " (itoa (length res)) " 段"))
        res)))

(defun @block:ai-block-connect-one (blks layer / refs names lay res nm grp e
                                    pa)
  "AI 入口：同名块参照按插入点（先 X 后 Y）排序后依次连线。"
  "线 ename 表，参数无效返回 nil"
  "(@block:ai-block-connect-one (ssget '((0 . \"INSERT\"))) \"CONNECT\")"
  (setq refs (@block:blk-refs blks))
  (if (< (length refs) 2)
      (progn (princ "\n@block:ai-block-connect-one: 块参照不足 2 个") nil)
      (progn
        (setq lay (@block:x2-layer layer))
        (foreach e refs
          (setq nm (@block:blk-name-of e))
          (if (and nm (not (member nm names)))
              (setq names (cons nm names))))
        (@block:x2-undo T)
        (foreach nm (reverse names)
          (setq grp nil)
          (foreach e refs
            (if (equal nm (@block:blk-name-of e))
                (setq grp (cons e grp))))
          (setq grp (vl-sort
                     grp
                     (function
                      (lambda (a b / p1 p2)
                        (setq p1 (entity:getdxf a 10)
                              p2 (entity:getdxf b 10))
                        (if (equal (car p1) (car p2) 1e-6)
                            (< (cadr p1) (cadr p2))
                            (< (car p1) (car p2)))))))
          (setq grp (mapcar (function (lambda (x) (entity:getdxf x 10)))
                            grp))
          (foreach pa (@block:x2-lines grp lay)
            (setq res (cons pa res))))
        (@block:x2-undo nil)
        (princ (strcat "\n已连线 " (itoa (length res)) " 段"))
        (if res (reverse res)))))

;; ============================================================
;; 13. 块内删除
;; ============================================================

(defun @block:ai-def-delete (names types / ns typs cnt nm e typ obj r)
  "AI 入口：删除块定义内指定类型（如 (\"TEXT\" \"LINE\")）的图元。"
  "删除的实体数，参数无效返回 nil"
  "(@block:ai-def-delete \"图框\" '(\"TEXT\" \"LINE\"))"
  (setq ns (@block:blk-names names))
  (setq typs (if (listp types)
                 types
                 (if (= 'str (type types)) (list types))))
  (setq typs (vl-remove-if-not (function (lambda (x) (= 'str (type x)))) typs))
  (setq typs (mapcar 'strcase typs))
  (if (or (null ns) (null typs))
      (progn (princ "\n@block:ai-def-delete: 参数无效") nil)
      (progn
        (setq cnt 0)
        (@block:x2-undo T)
        (foreach nm ns
          (foreach e (@block:x2-def-ents nm)
            (setq typ (strcase (entity:getdxf e 0)))
            (if (member typ typs)
                (progn
                  (setq obj (vl-catch-all-apply
                             'vlax-ename->vla-object (list e)))
                  (setq r (if (vl-catch-all-error-p obj)
                              obj
                              (vl-catch-all-apply 'vla-delete (list obj))))
                  (if (not (vl-catch-all-error-p r))
                      (setq cnt (1+ cnt)))))))
        (@block:x2-undo nil)
        (@block:x2-regen)
        (princ (strcat "\n已删除 " (itoa cnt) " 个块定义内图元"))
        cnt)))

;; ============================================================
;; 14. 块内添加
;; ============================================================

(defun @block:ai-def-add (names ents layer / ns lst lay doc cnt nm rec base
                          delta blkobj e temp r)
  "AI 入口：把 ents 复制进每个块定义（坐标按块基点相对，原图元保留）。"
  "新增实体数，参数无效返回 nil"
  "(@block:ai-def-add \"图框\" (ssget) \"0\")"
  (setq ns (@block:blk-names names))
  (setq lst (@block:x2-ent-list ents))
  (cond
    ((or (null ns) (null lst))
     (princ "\n@block:ai-def-add: 参数无效（缺块名或源图元）") nil)
    (t
     (setq lay (@block:x2-layer layer))
     (setq doc (@block:x2-doc) cnt 0)
     (@block:x2-undo T)
     (foreach nm ns
       (setq rec (tblobjname "block" nm))
       (setq blkobj (if rec
                        (vl-catch-all-apply
                         'vla-item (list (vla-get-blocks doc) nm))))
       (if (and rec blkobj (not (vl-catch-all-error-p blkobj)))
           (progn
             (setq base (entity:getdxf rec 10))
             (setq delta (list (- (car base)) (- (cadr base))
                               (- (if (caddr base) (caddr base) 0.0))))
             (foreach e lst
               (setq temp (@block:x2-copy-ent e delta lay))
               (if temp
                   (progn
                     (setq r (vl-catch-all-apply
                              'vla-copyobjects
                              (list doc
                                    (vla:objarray
                                     (list (vlax-ename->vla-object temp)))
                                    blkobj)))
                     (if (not (vl-catch-all-error-p r)) (setq cnt (1+ cnt)))
                     (entdel temp)))))))
     (@block:x2-undo nil)
     (@block:x2-regen)
     (princ (strcat "\n已复制 " (itoa cnt) " 个实体进块定义"))
     cnt)))

;; ============================================================
;; 15-16. 块颜色 / 图层
;; ============================================================

(defun @block:ai-block-color (blks color / refs c res e)
  "AI 入口：设置块参照颜色（组码 62，0=随块，256=随层）。"
  "被修改的块参照 ename 表，参数无效返回 nil"
  "(@block:ai-block-color (ssget '((0 . \"INSERT\"))) 1)"
  (setq refs (@block:blk-refs blks))
  (setq c (if (numberp color) (fix color)))
  (if (or (null refs) (null c) (< c 0) (> c 256))
      (progn (princ "\n@block:ai-block-color: 参数无效") nil)
      (progn
        (foreach e refs
          (if (@block:x2-set e 62 c) (setq res (cons e res))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个块参照颜色"))
        (if res (reverse res)))))

(defun @block:ai-block-layer (blks layer / refs lay res e)
  "AI 入口：设置块参照图层（组码 8）。"
  "被修改的块参照 ename 表，参数无效返回 nil"
  "(@block:ai-block-layer (ssget '((0 . \"INSERT\"))) \"BLK\")"
  (setq refs (@block:blk-refs blks))
  (setq lay (@block:x2-layer layer))
  (if (or (null refs) (null lay))
      (progn (princ "\n@block:ai-block-layer: 参数无效") nil)
      (progn
        (foreach e refs
          (if (@block:x2-set e 8 lay) (setq res (cons e res))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个块参照图层"))
        (if res (reverse res)))))

;; ============================================================
;; 交互命令入口
;; ============================================================

(defun @block:base-circle (/ ss r lay res)
  "基点加圆：选择块参照，按输入半径在每个插入点画圆。"
  "圆 ename 表或 nil"
  "(@block:base-circle)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq r (getreal "\n圆半径: "))
        (setq lay (getstring T "\n圆所在图层 <当前层>: "))
        (setq res (@block:ai-base-circle (pickset:to-list ss) r lay)))
      (princ "\n未选择块参照。"))
  (princ))

(defun @block:xref-visible (/ ans on res)
  "参照开关：显示/隐藏图中全部外部参照。"
  "nil"
  "(@block:xref-visible)"
  (setq ans (getstring "\n显示(S)/隐藏(H) 外部参照 <H>: "))
  (setq on (if (= "S" (strcase ans)) T))
  (setq res (@block:ai-xref-visible on))
  (princ (strcat "\n" (if on "显示" "隐藏")
                 " " (itoa (length res)) " 个外部参照"))
  (princ))

(defun @block:attrib-clear (/ ss res)
  "清空属性值：选择块参照，把属性值全部清成空串。"
  "属性 ename 表或 nil"
  "(@block:attrib-clear)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (setq res (@block:ai-attrib-clear (pickset:to-list ss)))
      (princ "\n未选择块参照。"))
  (princ))

(defun @block:find-attrib (/ tag val ss res a d tg tv lay)
  "查找属性：按标记 + 值包含匹配，打印并返回属性表。"
  "属性 ename 表或 nil"
  "(@block:find-attrib)"
  (setq tag (getstring T "\n属性标记: "))
  (setq val (getstring T "\n值包含 <不限>: "))
  (if (= "" val) (setq val nil))
  (setq ss (ssget '((0 . "INSERT"))))
  (setq res (@block:ai-find-attrib tag val
                                   (if ss (pickset:to-list ss))))
  (if res
      (progn
        (princ (strcat "\n找到 " (itoa (length res)) " 个属性:"))
        (foreach a res
          (setq d (entget a))
          (setq tg (cdr (assoc 2 d))
                tv (cdr (assoc 1 d))
                lay (cdr (assoc 8 d)))
          (princ (strcat "\n  " (if tg tg "?")
                         " = " (if tv tv "")
                         "  (" (if lay lay "") ")"))))
      (princ "\n未找到匹配的属性。"))
  (princ))

(defun @block:attrib-color (/ ss c res)
  "属性颜色：选择块参照，统一属性颜色号。"
  "属性 ename 表或 nil"
  "(@block:attrib-color)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq c (getint "\n颜色号(0=随块,256=随层): "))
        (setq res (@block:ai-attrib-color (pickset:to-list ss) c)))
      (princ "\n未选择块参照。"))
  (princ))

(defun @block:attrib-layer (/ ss lay res)
  "属性图层：选择块参照，统一属性图层。"
  "属性 ename 表或 nil"
  "(@block:attrib-layer)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq lay (getstring T "\n属性图层: "))
        (setq res (@block:ai-attrib-layer (pickset:to-list ss) lay)))
      (princ "\n未选择块参照。"))
  (princ))

(defun @block:random-blocks (/ ss pts nm cnt dst lay res)
  "随机布块：选闭合多段线作边界，在其包围盒内随机插入块。"
  "INSERT ename 表或 nil"
  "(@block:random-blocks)"
  (if (setq ss (ssget ":E:S" '((0 . "LWPOLYLINE"))))
      (progn
        (setq pts (@block:x2-pl-verts (ssname ss 0)))
        (setq nm (getstring T "\n块名: "))
        (setq cnt (getint "\n数量: "))
        (setq dst (getreal "\n最小间距 <0>: "))
        (setq lay (getstring T "\n图层 <当前层>: "))
        (setq res (@block:ai-random-blocks nm pts cnt dst lay)))
      (princ "\n请选择一条闭合多段线。"))
  (princ))

(defun @block:step-blocks (/ ss pts nm dst sc lay res)
  "递进布块：沿多段线按间距插入块，可选逐块放大。"
  "INSERT ename 表或 nil"
  "(@block:step-blocks)"
  (if (setq ss (ssget ":E:S" '((0 . "LWPOLYLINE"))))
      (progn
        (setq pts (@block:x2-pl-verts (ssname ss 0)))
        (setq nm (getstring T "\n块名: "))
        (setq dst (getreal "\n间距: "))
        (setq sc (getreal "\n每块比例增量 <0=不缩放>: "))
        (setq lay (getstring T "\n图层 <当前层>: "))
        (setq res (@block:ai-step-blocks nm pts dst sc lay)))
      (princ "\n请选择一条多段线。"))
  (princ))

(defun @block:region-blocks (/ ss pts nm dst lay res)
  "区域布块：在闭合多段线内按网格插入块。"
  "INSERT ename 表或 nil"
  "(@block:region-blocks)"
  (if (setq ss (ssget ":E:S" '((0 . "LWPOLYLINE"))))
      (progn
        (setq pts (@block:x2-pl-verts (ssname ss 0)))
        (setq nm (getstring T "\n块名: "))
        (setq dst (getreal "\n网格间距: "))
        (setq lay (getstring T "\n图层 <当前层>: "))
        (setq res (@block:ai-region-blocks nm pts dst lay)))
      (princ "\n请选择一条闭合多段线。"))
  (princ))

(defun @block:find-blocks (/ pat res e nm)
  "查找块：按块名通配符查找并打印块参照。"
  "INSERT ename 表或 nil"
  "(@block:find-blocks)"
  (setq pat (getstring T "\n块名模式(如 门*): "))
  (setq res (@block:ai-find-blocks pat))
  (if res
      (progn
        (princ (strcat "\n找到 " (itoa (length res)) " 个块参照:"))
        (foreach e res
          (setq nm (@block:blk-name-of e))
          (princ (strcat "\n  " (if nm nm "?")
                         " @ " (vl-princ-to-string (entity:getdxf e 10))))))
      (princ "\n未找到匹配的块参照。"))
  (princ))

(defun @block:blocks-connect (/ ss lay res)
  "多块连线：按选择顺序连接块插入点。"
  "线 ename 表或 nil"
  "(@block:blocks-connect)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq lay (getstring T "\n连线图层 <当前层>: "))
        (setq res (@block:ai-blocks-connect (pickset:to-list ss) lay)))
      (princ "\n未选择块参照。"))
  (princ))

(defun @block:block-connect-one (/ ss lay res)
  "同名块连线：同名块按插入点排序后依次连线。"
  "线 ename 表或 nil"
  "(@block:block-connect-one)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq lay (getstring T "\n连线图层 <当前层>: "))
        (setq res (@block:ai-block-connect-one (pickset:to-list ss) lay)))
      (princ "\n未选择块参照。"))
  (princ))

(defun @block:def-delete (/ ns typs res)
  "块内删除：删除指定块定义内指定类型的图元。"
  "删除数或 nil"
  "(@block:def-delete)"
  (setq ns (@block:x2-split (getstring T "\n块名(逗号分隔): ") ","))
  (setq typs (@block:x2-split
              (strcase (getstring T "\n实体类型(逗号分隔,如 TEXT,LINE): "))
              ","))
  (setq res (@block:ai-def-delete ns typs))
  (if (numberp res) (princ (strcat "\n删除 " (itoa res) " 个图元")))
  (princ))

(defun @block:def-add (/ es ss lay res)
  "块内添加：把选中图形复制进指定块定义。"
  "新增数或 nil"
  "(@block:def-add)"
  (if (setq es (ssget))
      (if (setq ss (ssget '((0 . "INSERT"))))
          (progn
            (setq lay (getstring T "\n目标图层 <保持原图层>: "))
            (setq res (@block:ai-def-add (pickset:to-list ss)
                                         (pickset:to-list es) lay))
            (if (numberp res)
                (princ (strcat "\n新增 " (itoa res) " 个图元"))))
          (princ "\n未选择目标块。"))
      (princ "\n未选择源图形。"))
  (princ))

(defun @block:block-color (/ ss c res)
  "块颜色：设置块参照颜色号（0=随块,256=随层）。"
  "块参照 ename 表或 nil"
  "(@block:block-color)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq c (getint "\n颜色号(0=随块,256=随层): "))
        (setq res (@block:ai-block-color (pickset:to-list ss) c)))
      (princ "\n未选择块参照。"))
  (princ))

(defun @block:block-layer (/ ss lay res)
  "块图层：设置块参照图层。"
  "块参照 ename 表或 nil"
  "(@block:block-layer)"
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn
        (setq lay (getstring T "\n图层: "))
        (setq res (@block:ai-block-layer (pickset:to-list ss) lay)))
      (princ "\n未选择块参照。"))
  (princ))

;; ============================================================
;; 命令名（可直接在命令行输入）
;; ============================================================

(defun c:blk-base-circle () (@block:base-circle) (princ))
(defun c:blk-xref-vis () (@block:xref-visible) (princ))
(defun c:blk-att-clear () (@block:attrib-clear) (princ))
(defun c:blk-att-find () (@block:find-attrib) (princ))
(defun c:blk-att-color () (@block:attrib-color) (princ))
(defun c:blk-att-layer () (@block:attrib-layer) (princ))
(defun c:blk-random () (@block:random-blocks) (princ))
(defun c:blk-step () (@block:step-blocks) (princ))
(defun c:blk-region () (@block:region-blocks) (princ))
(defun c:blk-find () (@block:find-blocks) (princ))
(defun c:blk-connect () (@block:blocks-connect) (princ))
(defun c:blk-connect1 () (@block:block-connect-one) (princ))
(defun c:blk-defdel () (@block:def-delete) (princ))
(defun c:blk-defadd () (@block:def-add) (princ))
(defun c:blk-color () (@block:block-color) (princ))
(defun c:blk-layer () (@block:block-layer) (princ))

(princ)

;; ============ 块对齐线 / 刷角度 / 点转块（补充） ============

(defun @block:x2-foot (p a b / dx dy tt)
  "点 p 到直线 a-b 的垂足。"
  "点表"
  "(@block:x2-foot '(5 5) '(0 0) '(10 0))"
  (setq dx (- (car b) (car a))
        dy (- (cadr b) (cadr a)))
  (if (and (= dx 0.0) (= dy 0.0))
      a
      (progn
        (setq tt (/ (+ (* (- (car p) (car a)) dx)
                       (* (- (cadr p) (cadr a)) dy))
                    (+ (* dx dx) (* dy dy))))
        (list (+ (car a) (* tt dx)) (+ (cadr a) (* tt dy)) 0.0))))

(defun @block:ai-blocks-align-line (blks line / refs p1 p2 res e ins foot)
  "块对齐线：把块参照插入点移到一条线的最近点上。返回移动表。"
  "ename 列表或 nil"
  "(@block:ai-blocks-align-line (ssget '((0 . \"INSERT\"))) (car (entsel)))"
  (setq p1 (vl-catch-all-apply 'vlax-curve-getStartPoint (list line))
        p2 (vl-catch-all-apply 'vlax-curve-getEndPoint (list line)))
  (if (or (null p1) (null p2) (vl-catch-all-error-p p1) (vl-catch-all-error-p p2))
      (progn (princ "@block:ai-blocks-align-line: 基线无效") nil)
      (progn
        (setq refs (@block:blk-refs blks) res nil)
        (foreach e refs
          (setq ins (entity:getdxf e 10))
          (if ins
              (progn
                (setq foot (@block:x2-foot ins p1 p2))
                (if (not (vl-catch-all-error-p
                          (vl-catch-all-apply 'vla-move
                                              (list (e2o e)
                                                    (vlax-3d-point '(0.0 0.0 0.0))
                                                    (vlax-3d-point (list (- (car foot) (car ins))
                                                                         (- (cadr foot) (cadr ins))
                                                                         0.0))))))
                    (setq res (cons e res))))))
        (if res (reverse res) nil))))

(defun @block:ai-block-angle-brush (src refs / ang res e)
  "刷块角度：把源块的旋转角刷给目标块。返回修改表。"
  "ename 列表或 nil"
  "(@block:ai-block-angle-brush (car (entsel)) (ssget '((0 . \"INSERT\"))))"
  (setq ang (entity:getdxf src 50))
  (if (null ang)
      (progn (princ "@block:ai-block-angle-brush: 源块无效") nil)
      (progn
        (foreach e (@block:blk-refs refs)
          (if (entity:putdxf e 50 ang)
              (setq res (cons e res))))
        (if res (reverse res) nil))))

(defun @block:ai-points-to-blocks (name pts layer / lay res p e)
  "点转块：在每个点位置插入块。返回 INSERT 表。"
  "ename 列表或 nil"
  "(@block:ai-points-to-blocks \"树\" (list '(0 0) '(100 0)) nil)"
  (if (or (null name) (not (tblsearch "block" name)) (null pts))
      (progn (princ "@block:ai-points-to-blocks: 块名/点表无效") nil)
      (progn
        (setq lay (@block:x2-layer layer))
        (foreach p pts
          (setq e (@block:x2-insert name p 0.0 1.0 lay))
          (if e (setq res (cons e res))))
        (if res (reverse res) nil))))

(@:add-menus
 '((_ "Block Tools 3")
    ((_ "Align blocks to line") "(at-block:blocks-align-line)")
    ((_ "Brush block angle") "(at-block:angle-brush)")
    ((_ "Points to blocks") "(at-block:points-to-blocks)")))

(defun at-block:blocks-align-line (/ ss ln)
  (if (setq ss (ssget '((0 . "INSERT"))))
      (progn (setq ln (car (entsel "\n对齐基线: ")))
             (if ln (@block:ai-blocks-align-line (pickset:to-list ss) ln))))
  (princ))

(defun at-block:angle-brush (/ src ss)
  (setq src (car (entsel "\n源块: ")))
  (if (and src (setq ss (ssget '((0 . "INSERT")))))
      (@block:ai-block-angle-brush src (pickset:to-list ss)))
  (princ))

(defun at-block:points-to-blocks (/ name ss pts i)
  (setq name (getstring t "\n块名: "))
  (if (and (/= name "") (setq ss (ssget '((0 . "POINT")))))
      (progn
        (setq pts nil i 0)
        (repeat (sslength ss)
          (setq pts (cons (cdr (assoc 10 (entget (ssname ss i)))) pts) i (1+ i)))
        (@block:ai-points-to-blocks name (reverse pts) nil)))
  (princ))

;; ============ 查重叠块 / 允许分解（补充） ============

(defun @block:ai-overlap-blocks (blks / refs res i j b1 b2 e1 e2)
  "查重叠块：返回包围盒相交的块参照对表 ((e1 e2) ...)。"
  "list 或 nil"
  "(@block:ai-overlap-blocks (ssget '((0 . \"INSERT\"))))"
  (setq refs (@block:blk-refs blks)
        res nil
        i 0)
  (while (< i (length refs))
    (setq e1 (nth i refs)
          b1 (vl-catch-all-apply 'entity:getbox (list e1 0))
          j (1+ i))
    (while (< j (length refs))
      (setq e2 (nth j refs)
            b2 (vl-catch-all-apply 'entity:getbox (list e2 0)))
      (if (and b1 b2 (not (vl-catch-all-error-p b1)) (not (vl-catch-all-error-p b2))
               (<= (car (car b1)) (car (cadr b2)))
               (>= (car (cadr b1)) (car (car b2)))
               (<= (cadr (car b1)) (cadr (cadr b2)))
               (>= (cadr (cadr b1)) (cadr (car b2))))
          (setq res (cons (list e1 e2) res)))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (if res (reverse res) nil))

(defun @block:ai-block-explodable (names on / res n blks obj)
  "允许分解：设置块定义是否允许分解（VLA Explodable）。
   返回成功设置的块名表。"
  "字符串表或 nil"
  "(@block:ai-block-explodable (list \"图框\") t)"
  (setq blks (vla-get-blocks (vla-get-activedocument (vlax-get-acad-object)))
        res nil)
  (foreach n (@block:blk-names names)
    (setq obj (vl-catch-all-apply 'vla-item (list blks n)))
    (if (not (vl-catch-all-error-p obj))
        (if (not (vl-catch-all-error-p
                  (vl-catch-all-apply
                   'vla-put-explodable
                   (list obj (if on :vlax-true :vlax-false)))))
            (setq res (cons n res)))))
  (if res (reverse res) nil))

;; ============ 编辑块（炸开）/ 属性定义 / 导出块（补充） ============

(defun @block:ai-explode-blocks (blks / res e arr i en)
  "还原块：炸开块参照（vla-explode），返回新生成图元表。"
  "ename 列表或 nil"
  "(@block:ai-explode-blocks (ssget '((0 . \"INSERT\"))))"
  (setq res nil)
  (foreach e (@block:blk-refs blks)
    (setq arr (vl-catch-all-apply 'vla-explode (list (e2o e))))
    (if (not (vl-catch-all-error-p arr))
        (progn
          (setq arr (vl-catch-all-apply 'vlax-safearray->list
                                        (list (vlax-variant-value arr))))
          (if (not (vl-catch-all-error-p arr))
              (foreach en arr
                (setq res (cons (vlax-vla-object->ename en) res)))))))
  (if res (reverse res) nil))

(defun @block:ai-attdef-add (name tag prompt pt height / blks obj res)
  "属性定义：给块定义添加一个 ATTDEF（普通模式）。返回 ATTDEF ename。"
  "ename 或 nil"
  "(@block:ai-attdef-add \"图框\" \"图号\" \"图号\" '(0 0 0) 3.0)"
  (if (or (null name) (null tag) (not (tblsearch "block" name)))
      (progn (princ "@block:ai-attdef-add: 块名/标记无效") nil)
      (progn
        (setq blks (vla-get-blocks (vla-get-activedocument (vlax-get-acad-object))))
        (setq obj (vl-catch-all-apply 'vla-item (list blks name)))
        (if (vl-catch-all-error-p obj)
            nil
            (progn
              (setq res (vl-catch-all-apply
                         'vla-addattribute
                         (list obj (float (if (numberp height) height 2.5))
                               0 (if (eq 'str (type prompt)) prompt tag)
                               (vlax-3d-point pt) tag "")))
              (if (vl-catch-all-error-p res)
                  nil
                  (vlax-vla-object->ename res)))))))

(defun @block:ai-export-block (names dir / res n file doc space ins sets sset arr err)
  "导出块：临时插入块参照后用 VLA WBlock 导出为独立 DWG（不弹窗）。
   names 块名表，dir 输出目录（需存在）。返回成功导出的块名表，失败 nil。"
  "字符串表或 nil"
  "(@block:ai-export-block (list \"图框\") \"C:/blocks\")"
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        space (vla-get-block (vla-get-activelayout doc))
        sets (vla-get-selectionsets doc)
        res nil)
  (foreach n (@block:blk-names names)
    (if (tblsearch "block" n)
        (progn
          (setq file (strcat dir "/" (@block:x2-sanitize n) ".dwg"))
          (if (findfile file) (vl-file-delete file))
          (setq ins (vl-catch-all-apply
                     'vla-InsertBlock
                     (list space (vlax-3d-point '(0.0 0.0 0.0))
                           n 1.0 1.0 1.0 0.0)))
          (if (not (vl-catch-all-error-p ins))
              (progn
                (setq sset (vl-catch-all-apply 'vla-item (list sets "ATEXPORT")))
                (if (vl-catch-all-error-p sset)
                    (setq sset (vla-add sets "ATEXPORT"))
                    (vla-clear sset))
                (setq arr (vlax-make-safearray vlax-vbObject (cons 0 0)))
                (vlax-safearray-put-element arr 0 ins)
                (vla-additems sset arr)
                (setq err (vl-catch-all-apply
                           'vla-wblock (list doc file sset)))
                (entdel (vlax-vla-object->ename ins))
                (if (and (not (vl-catch-all-error-p err))
                         (findfile file))
                    (setq res (cons n res)))))))
  (if res (reverse res) nil)))

(defun @block:x2-sanitize (s / r i c)
  "文件名非法字符替换为下划线。"
  "字符串"
  "(@block:x2-sanitize \"门/窗\")"
  (setq r "")
  (setq i 1)
  (while (<= i (strlen s))
    (setq c (substr s i 1))
    (setq r (strcat r (if (vl-string-search c "\\/:*?\"<>|") "_" c)))
    (setq i (1+ i)))
  r)

;; ============ 属性递增 / 批量改属性值 / 沿路径编号（补充） ============

(defun @block:ai-attrib-set-value (blks tag value / atts res a tg sv)
  "批量改属性值：把匹配 tag 的属性值设为 value（tag 为 nil/空串则全部）。
   返回被修改的属性表，失败 nil。"
  "ename 列表或 nil"
  "(@block:ai-attrib-set-value (ssget '((0 . \\"INSERT\\"))) \\"图号\\" \\"JS-01\\")"
  (setq atts (@block:x2-attribs-of blks))
  (setq sv (if (eq 'str (type value)) value (vl-princ-to-string value)))
  (if (null atts)
      (progn (princ "\\n@block:ai-attrib-set-value: 没有属性") nil)
      (progn
        (foreach a atts
          (setq tg (entity:getdxf a 2))
          (if (and (eq 'str (type tg))
                   (or (null tag) (= "" tag)
                       (= (strcase tg) (strcase tag))))
              (if (@block:x2-set a 1 sv)
                  (setq res (cons a res)))))
        (if res (reverse res) nil))))

(defun @block:ai-attrib-increment (blks tag start step / atts res a tg n)
  "属性递增：按块顺序把匹配 tag 的属性值写成 start、start+step…
   返回被修改的属性表，失败 nil。"
  "ename 列表或 nil"
  "(@block:ai-attrib-increment (ssget '((0 . \\"INSERT\\"))) \\"NO\\" 1 1)"
  (if (or (null tag) (= "" tag))
      (progn (princ "\\n@block:ai-attrib-increment: 标记为空") nil)
      (progn
        (setq atts (@block:x2-attribs-of blks)
              n (if (numberp start) start 1.0)
              step (if (and (numberp step) (/= step 0)) step 1.0)
              res nil)
        (foreach a atts
          (setq tg (entity:getdxf a 2))
          (if (and (eq 'str (type tg)) (= (strcase tg) (strcase tag)))
              (progn
                (if (@block:x2-set a 1 (itoa (fix n)))
                    (setq res (cons a res)))
                (setq n (+ n step)))))
        (if res (reverse res) nil))))

(defun @block:ai-number-along-path (curve name spacing start tag layer
                                    / doc space obj end len d p ins e atts a n res)
  "沿路径编号：沿曲线每 spacing 插入一个块，可选把 tag 属性写成序号。
   curve 曲线，name 块名，spacing 间距，start 起始号，tag 属性标记，layer 图层。
   返回插入的块参照表，失败 nil。"
  "ename 列表或 nil"
  "(@block:ai-number-along-path (car (entsel)) \\"编号块\\" 1000 1 \\"NO\\" nil)"
  (cond
    ((or (null curve) (null name) (not (tblsearch "block" name)))
     (princ "\\n@block:ai-number-along-path: 曲线或块名无效") nil)
    ((or (not (numberp spacing)) (<= spacing 0))
     (princ "\\n@block:ai-number-along-path: 间距需大于 0") nil)
    (t
     (setq doc (vla-get-activedocument (vlax-get-acad-object))
           space (vla-get-block (vla-get-activelayout doc))
           obj (vlax-ename->vla-object curve)
           end (vl-catch-all-apply 'vlax-curve-getEndParam (list obj)))
     (if (vl-catch-all-error-p end)
         (progn (princ "\\n@block:ai-number-along-path: 不是曲线") nil)
         (progn
           (setq len (vlax-curve-getDistAtParam obj end)
                 d 0.0
                 n (if (numberp start) start 1.0)
                 res nil)
           (while (<= d (+ len 0.0001))
             (setq p (vlax-curve-getPointAtDist obj d))
             (setq ins (vl-catch-all-apply
                        'vla-InsertBlock
                        (list space (vlax-3d-point p) name
                              1.0 1.0 1.0 0.0)))
             (if (not (vl-catch-all-error-p ins))
                 (progn
                   (setq e (vlax-vla-object->ename ins))
                   (if layer (entity:putdxf e 8 layer))
                   (if (and tag (/= "" tag))
                       (progn
                         (setq atts (vl-catch-all-apply
                                     'vlax-invoke (list ins 'GetAttributes)))
                         (if (not (vl-catch-all-error-p atts))
                             (foreach a atts
                               (if (= (strcase (vla-get-TagString a))
                                      (strcase tag))
                                   (vla-put-TextString a (itoa (fix n))))))))
                   (setq res (cons e res))
                   (setq n (+ n 1.0))))
             (setq d (+ d spacing)))
           (if res (reverse res) nil))))))

(@:add-menus
 '((_ "Block Tools 5")
    ((_ "Attribute increment") "(@block:attrib-increment)")
    ((_ "Set attribute value") "(@block:attrib-set)")
    ((_ "Number along path") "(@block:number-path)")))

(defun @block:attrib-increment (/ ss tag st step)
  (if (setq ss (ssget '((0 . "INSERT") (66 . 1))))
      (progn
        (setq tag (getstring t "\\n属性标记: "))
        (setq st (getint "\\n起始号 <1>: "))
        (setq step (getint "\\n步长 <1>: "))
        (@block:ai-attrib-increment (pickset:to-list ss) tag
                                    (if st st 1) (if step step 1))))
  (princ))

(defun @block:attrib-set (/ ss tag val)
  (if (setq ss (ssget '((0 . "INSERT") (66 . 1))))
      (progn
        (setq tag (getstring t "\\n属性标记(空=全部): "))
        (setq val (getstring t "\\n新值: "))
        (@block:ai-attrib-set-value (pickset:to-list ss) tag val)))
  (princ))

(defun @block:number-path (/ e name sp st tag)
  (setq e (car (entsel "\\n路径曲线: ")))
  (if e
      (progn
        (setq name (getstring t "\\n块名: "))
        (setq sp (getdist "\\n间距: "))
        (setq st (getint "\\n起始号 <1>: "))
        (setq tag (getstring t "\\n属性标记(空=不写): "))
        (@block:ai-number-along-path e name sp (if st st 1) tag nil)))
  (princ))

;; ============ 编辑块（重定义块） ============

(defun @block:ai-redefine (name ents clear / doc blks blk obj old e nx arr cp res)
  "编辑块：用选择集重定义块（默认清空旧定义），保持块名与所有参照不变。
   name 块名，ents 图元表，clear 为 nil 时保留旧定义（追加）。
   源图元坐标按块坐标系处理（块基点通常为 0,0）。
   返回块名，失败 nil。"
  "字符串或 nil"
  "(@block:ai-redefine \\"图框\\" (pickset:to-list (ssget)) T)"
  (setq doc (vla-get-activedocument (vlax-get-acad-object))
        blks (vla-get-blocks doc))
  (if (or (null name) (not (tblsearch "block" name))
          (null ents) (not (listp ents)))
      (progn (princ "@block:ai-redefine: 块名或图元无效") nil)
      (progn
        (setq blk (vl-catch-all-apply 'vla-item (list blks name)))
        (if (vl-catch-all-error-p blk)
            nil
            (progn
              ;; 记录旧定义图元
              (setq old nil)
              (if clear
                  (progn
                    (setq e (entnext (tblobjname "block" name)))
                    (while (and e (/= "ENDBLK" (cdr (assoc 0 (entget e)))))
                      (setq old (cons e old))
                      (setq e (entnext e)))))
              ;; 复制新图元到块定义
              (setq obj (mapcar 'vlax-ename->vla-object ents))
              (setq arr (vlax-make-safearray
                         vlax-vbObject (cons 0 (1- (length obj)))))
              (vlax-safearray-fill arr obj)
              (setq cp (vl-catch-all-apply
                        'vla-CopyObjects (list doc arr blk)))
              (if (vl-catch-all-error-p cp)
                  (progn (princ "@block:ai-redefine: 复制失败") nil)
                  (progn
                    ;; 删除旧定义图元
                    (foreach e old
                      (vl-catch-all-apply 'vla-delete
                                          (list (vlax-ename->vla-object e))))
                    (vl-catch-all-apply 'entupd (list (tblobjname "block" name)))
                    (setq res name)
                    res)))))))

(@:add-menus
 '((_ "Block Tools 6")
    ((_ "Export block DWG") "(@block:export-dwg)")
    ((_ "Redefine block") "(@block:redefine)")))

(defun @block:export-dwg (/ ss dir r)
  "导出块（交互）：选择块参照，输入输出目录后导出 DWG。"
  (setq ss (ssget '((0 . "INSERT"))))
  (if ss
      (progn
        (setq dir (getstring t "\n输出目录(回车=图纸目录): "))
        (if (= dir "") (setq dir (getvar "DWGPREFIX")))
        (setq r (@block:ai-export-block (pickset:to-list ss) dir))
        (princ (strcat "\n已导出 " (itoa (if r (length r) 0)) " 个块到 " dir))))
  (princ))

(defun @block:redefine (/ name ss r)
  "重定义块（交互）：输入块名，选择新图元，替换块定义。"
  (setq name (getstring t "\n要重定义的块名: "))
  (if (/= name "")
      (progn
        (setq ss (ssget "\n选择新的块内容: "))
        (if ss
            (progn
              (setq r (@block:ai-redefine name (pickset:to-list ss) T))
              (if r
                  (princ (strcat "\n块 " r " 已重定义"))
                  (princ "\n重定义失败"))))))
  (princ))

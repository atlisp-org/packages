;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-hvac/hvac-extra.lsp — 暖通管网连通检查 + 设备/材料 BOM 行流水线
;;
;; 1) 管网连通检查：LINE / LWPOLYLINE / POLYLINE 端点量化建图，
;;    复用 networkx 包图算法 API（懒加载，缺失时返回 nil 并 princ 提示），
;;    返回连通分量数、悬空端点/孤立线段问题表。
;; 2) 设备/材料 BOM：从风机统计、分集水器 BOM、块统计派生标准行表
;;    (类型/名称/型号/数量/单位/备注)，可绘制 CAD 表格（优先 at-stat 流水线，
;;    其次 table:make，最后自绘文字表）或按 at-stat:group-sum 汇总。
;;
;; 无交互 AI 入口：@hvac:ai-*；交互入口：@hvac:pipe-network-check。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null @hvac:*pipe-layer*) (setq @hvac:*pipe-layer* nil))

;; ============ 管网：基础辅助 ============

(defun @hvac:pipe-pt2 (pt)
  "点归一化为二维实数点 (x y)。"
  "二维点"
  "(@hvac:pipe-pt2 '(1 2 3))"
  (list (float (car pt)) (float (cadr pt))))

(defun @hvac:pipe-round (v tol / q)
  "实数 v 按容差 tol 取整到网格（支持负数）。"
  "实数"
  "(@hvac:pipe-round 12.3 1.0)"
  (setq q (/ (float v) tol))
  (if (< q 0.0)
      (setq q (fix (- q 0.5)))
      (setq q (fix (+ q 0.5))))
  (* tol (float q)))

(defun @hvac:pipe-quant (pt tol)
  "按容差 tol 把点量化成节点坐标。"
  "二维点"
  "(@hvac:pipe-quant '(12 8) 1.0)"
  (list (@hvac:pipe-round (car pt) tol)
        (@hvac:pipe-round (cadr pt) tol)))

(defun @hvac:pipe-poly-segs (pts closed / n i res)
  "折线点表转线段表；closed 为真且点数>2 时补首尾闭合段。"
  "线段表 ((p1 p2) ...)"
  "(@hvac:pipe-poly-segs '((0 0) (10 0)) nil)"
  (setq n (length pts))
  (if (< n 2)
      nil
      (progn
        (setq i 0 res nil)
        (while (< i (1- n))
          (setq res (cons (list (nth i pts) (nth (1+ i) pts)) res))
          (setq i (1+ i)))
        (if (and closed (> n 2)
                 (not (equal (car pts) (car (reverse pts)) 1e-9)))
            (setq res (cons (list (car (reverse pts)) (car pts)) res)))
        (reverse res))))

(defun @hvac:pipe-ent-segs (ent / typ ed p10 p11 pts next)
  "从 LINE / LWPOLYLINE / POLYLINE 图元提取线段表（二维点）。"
  "线段表 / nil"
  "(@hvac:pipe-ent-segs (car (entsel)))"
  (if (not (eq 'ename (type ent)))
      nil
      (progn
        (setq ed (entget ent)
              typ (cdr (assoc 0 ed)))
        (cond
         ((= typ "LINE")
          (setq p10 (@hvac:pipe-pt2 (cdr (assoc 10 ed)))
                p11 (@hvac:pipe-pt2 (cdr (assoc 11 ed))))
          (if (equal p10 p11 1e-9) nil (list (list p10 p11))))
         ((= typ "LWPOLYLINE")
          (setq pts (mapcar '@hvac:pipe-pt2
                            (mapcar 'cdr
                                    (vl-remove-if-not
                                     '(lambda (x) (= 10 (car x)))
                                     ed))))
          (@hvac:pipe-poly-segs pts (= 1 (logand 1 (cdr (assoc 70 ed))))))
         ((= typ "POLYLINE")
          (setq next (entnext ent) pts nil)
          (while (and next (= "VERTEX" (cdr (assoc 0 (entget next)))))
            (setq pts (append pts
                              (list (@hvac:pipe-pt2 (cdr (assoc 10 (entget next)))))))
            (setq next (entnext next)))
          (@hvac:pipe-poly-segs pts (= 1 (logand 1 (cdr (assoc 70 ed))))))
         (T nil)))))

(defun @hvac:pipe-entities (sel / ents res typ)
  "把 sel（nil=全图 / 选择集 / ename / ename 表）过滤成 LINE/LWPOLYLINE/POLYLINE 图元表。"
  "ename 表 / nil"
  "(@hvac:pipe-entities nil)"
  (setq ents
        (if (null sel)
            (pickset:to-list (ssget "_X" '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
            (if @hvac:sel-list (@hvac:sel-list sel) nil)))
  (setq res nil)
  (foreach e ents
    (if (eq 'ename (type e))
        (progn
          (setq typ (cdr (assoc 0 (entget e))))
          (if (member typ '("LINE" "LWPOLYLINE" "POLYLINE"))
              (setq res (cons e res))))))
  (reverse res))

(defun @hvac:pipe-filter (ents layer / res)
  "按图层名 layer 过滤图元（nil 不过滤，名称比较忽略大小写）。"
  "ename 表 / nil"
  "(@hvac:pipe-filter ents \"地暖\")"
  (if (null layer)
      ents
      (progn
        (setq res nil)
        (foreach e ents
          (if (and (eq 'ename (type e))
                   (= (strcase (if (cdr (assoc 8 (entget e)))
                                   (cdr (assoc 8 (entget e)))
                                   ""))
                      (strcase layer)))
              (setq res (cons e res))))
        (reverse res))))

(defun @hvac:pipe-deg-add (deg node / pair)
  "内部：节点度数 alist 累加 1。"
  "度数 alist"
  "(@hvac:pipe-deg-add nil '(0 0))"
  (if (setq pair (assoc node deg))
      (subst (cons node (1+ (cdr pair))) pair deg)
      (append deg (list (cons node 1)))))

(defun @hvac:pipe-collect (ents tol / segs nodes edges deg issues a b
                           e seg isolated skip)
  "内部：提取端点量化节点、带权边，并统计悬空端点/孤立线段/零长度线段问题。
返回 (nodes edges issues)。"
  "(节点表 边表 问题表)"
  "(@hvac:pipe-collect ents 1.0)"
  (setq segs nil
        nodes nil
        edges nil
        deg nil
        issues nil
        isolated nil
        skip nil)
  (foreach ent ents
    (setq segs (append segs (@hvac:pipe-ent-segs ent))))
  (foreach seg segs
    (setq a (@hvac:pipe-quant (car seg) tol)
          b (@hvac:pipe-quant (cadr seg) tol))
    (if (equal a b 1e-9)
        (setq issues (cons (list "ZERO"
                                 (list (float (car (car seg)))
                                       (float (cadr (car seg)))
                                       0.0)
                                 "零长度线段")
                           issues))
        (progn
          (if (null (member a nodes)) (setq nodes (append nodes (list a))))
          (if (null (member b nodes)) (setq nodes (append nodes (list b))))
          (setq edges (append edges
                              (list (list a b
                                          (distance (car seg) (cadr seg)))))))))
  (foreach e edges
    (setq deg (@hvac:pipe-deg-add deg (car e)))
    (setq deg (@hvac:pipe-deg-add deg (cadr e))))
  (foreach e edges
    (setq a (car e) b (cadr e))
    (if (and (= 1 (cdr (assoc a deg))) (= 1 (cdr (assoc b deg))))
        (progn
          (setq isolated (cons (list "ISOLATED"
                                     (list (/ (+ (car a) (car b)) 2.0)
                                           (/ (+ (cadr a) (cadr b)) 2.0)
                                           0.0)
                                     "孤立线段")
                               isolated))
          (if (null (member a skip)) (setq skip (append skip (list a))))
          (if (null (member b skip)) (setq skip (append skip (list b)))))))
  (foreach pair deg
    (if (and (= 1 (cdr pair))
             (null (member (car pair) skip)))
        (setq issues (cons (list "DANGLING"
                                 (list (float (car (car pair)))
                                       (float (cadr (car pair)))
                                       0.0)
                                 "悬空端点")
                           issues))))
  (list nodes edges (append (reverse issues) (reverse isolated))))

(defun @hvac:pipe-net-ensure (/ r)
  "确保 networkx 图算法 API 可用；缺失时打印提示并返回 nil。"
  "T / nil"
  "(@hvac:pipe-net-ensure)"
  (if (null networkx:graph-build)
      (setq r (vl-catch-all-apply 'require (list 'networkx:*))))
  (if networkx:graph-build
      T
      (progn
        (princ "\n[hvac] 管网连通检查需要 networkx 包图算法 API (networkx:graph-build)。")
        nil)))

;; ============ 1. 管网连通检查 ============

(defun @hvac:ai-pipe-network-check (sel tol / tval layer ents data nodes edges
                                    issues graph r comps)
  "AI 调用入口：暖通/地暖管线连通检查。
sel: 选择集 / ename / ename 表 / nil（全图）；仅统计 LINE/LWPOLYLINE/POLYLINE。
tol: 端点量化容差（nil 用 1.0）；也可传 (容差 图层名) 同时按图层过滤，
     或预先设置全局 @hvac:*pipe-layer* 过滤图层。
返回 alist ((\"count\" . 问题数) (\"issues\" . 问题表) (\"components\" . 连通分量数))；
问题表每项 (code pt msg)，code 为 \"DANGLING\"/\"ISOLATED\"/\"ZERO\"。
无线段或未安装 networkx 返回 nil。
示例: (@hvac:ai-pipe-network-check nil 1.0)
示例: (@hvac:ai-pipe-network-check sel '(5.0 \"地暖\"))"
  "alist / nil"
  "(@hvac:ai-pipe-network-check nil 1.0)"
  (if (listp tol)
      (setq tval (if (and (numberp (car tol)) (> (car tol) 0.0))
                     (float (car tol)) 1.0)
            layer (cadr tol))
      (setq tval (if (and (numberp tol) (> tol 0.0)) (float tol) 1.0)
            layer (if (stringp @hvac:*pipe-layer*) @hvac:*pipe-layer* nil)))
  (setq ents (@hvac:pipe-filter (@hvac:pipe-entities sel) layer))
  (if (null ents)
      (progn
        (princ "\n[hvac] 未找到管线图元(LINE/LWPOLYLINE/POLYLINE)。")
        nil)
      (progn
        (setq data (@hvac:pipe-collect ents tval)
              nodes (car data)
              edges (cadr data)
              issues (caddr data))
        (if (null nodes)
            (progn
              (princ "\n[hvac] 未找到有效管线段。")
              nil)
            (if (null (@hvac:pipe-net-ensure))
                nil
                (progn
                  (setq r (vl-catch-all-apply 'networkx:graph-build
                                              (list nodes edges)))
                  (if (vl-catch-all-error-p r)
                      (progn
                        (princ (strcat "\n[hvac] networkx:graph-build 失败: "
                                       (vl-catch-all-error-message r)))
                        nil)
                      (progn
                        (setq graph r)
                        (setq r (vl-catch-all-apply 'networkx:components
                                                    (list graph)))
                        (if (vl-catch-all-error-p r)
                            (progn
                              (princ (strcat "\n[hvac] networkx:components 失败: "
                                             (vl-catch-all-error-message r)))
                              nil)
                            (progn
                              (setq comps (if (listp r) r nil))
                              (list (cons "count" (length issues))
                                    (cons "issues" issues)
                                    (cons "components" (length comps)))))))))))))

(defun @hvac:pipe-network-check (/ ss sel res issues)
  "管网连通检查（交互）：选择管线（回车/右键=全图）后检查连通分量/悬空端点/孤立段。"
  "结果 alist / nil"
  "(@hvac:pipe-network-check)"
  (@:help '("检查暖通/地暖管线(LINE/LWPOLYLINE/POLYLINE)的连通分量、悬空端点与孤立线段。"))
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
  (setq sel (if ss (pickset:to-list ss) nil))
  (setq res (@hvac:ai-pipe-network-check sel 1.0))
  (if res
      (progn
        (setq issues (cdr (assoc "issues" res)))
        (princ (strcat "\n管网检查：连通分量 "
                       (itoa (cdr (assoc "components" res)))
                       " 个，问题 " (itoa (cdr (assoc "count" res))) " 处。"))
        (foreach row issues
          (princ (strcat "\n  " (car row) " @ "
                         (vl-princ-to-string (cadr row))
                         " " (caddr row))))
        res)
      (progn
        (princ "\n管网检查未完成（无线段或未安装 networkx）。")
        nil)))

;; ============ 2. 设备/材料 BOM 行 ============

(defun @hvac:bom-str (row key / v)
  "读取行 alist 的字段并统一成字符串（nil -> \"\"）。"
  "字符串"
  "(@hvac:bom-str row \"name\")"
  (setq v (cdr (assoc key row)))
  (cond
   ((null v) "")
   ((stringp v) v)
   (T (vl-princ-to-string v))))

(defun @hvac:bom-numstr (n)
  "数值转字符串（整数不带小数位）。"
  "字符串"
  "(@hvac:bom-numstr 59)"
  (if (numberp n)
      (if (= n (fix n)) (itoa (fix n)) (rtos n 2 2))
      (if n (vl-princ-to-string n) "")))

(defun @hvac:bom-row (typ name model qty unit remark)
  "构造标准设备/材料行 alist（键为字符串）：
  ((\"type\" . 类型) (\"name\" . 名称) (\"model\" . 型号)
   (\"qty\" . 数量) (\"unit\" . 单位) (\"remark\" . 备注))"
  "行 alist"
  "(@hvac:bom-row \"风机\" \"卧式暗装风机盘管\" \"FP85\" 2 \"台\" \"\")"
  (list (cons "type" typ)
        (cons "name" name)
        (cons "model" model)
        (cons "qty" qty)
        (cons "unit" unit)
        (cons "remark" remark)))

(defun @hvac:bom-add (rows row / res hit cur q1 q2)
  "把行 row 合并进 rows（同类型/名称/型号/单位累加数量）；返回新行表。"
  "行表"
  "(@hvac:bom-add nil (@hvac:bom-row \"风机\" \"FP85\" \"FP85\" 1 \"台\" \"\"))"
  (setq res nil hit nil)
  (foreach r rows
    (if (and (null hit)
             (= (@hvac:bom-str r "type") (@hvac:bom-str row "type"))
             (= (@hvac:bom-str r "name") (@hvac:bom-str row "name"))
             (= (@hvac:bom-str r "model") (@hvac:bom-str row "model"))
             (= (@hvac:bom-str r "unit") (@hvac:bom-str row "unit")))
        (progn
          (setq q1 (cdr (assoc "qty" r))
                q2 (cdr (assoc "qty" row)))
          (if (not (numberp q1)) (setq q1 0))
          (if (not (numberp q2)) (setq q2 0))
          (setq cur (@hvac:bom-row (@hvac:bom-str r "type")
                                   (@hvac:bom-str r "name")
                                   (@hvac:bom-str r "model")
                                   (+ q1 q2)
                                   (@hvac:bom-str r "unit")
                                   (if (= "" (@hvac:bom-str r "remark"))
                                       (@hvac:bom-str row "remark")
                                       (@hvac:bom-str r "remark"))))
          (setq res (cons cur res)
                hit T))
        (setq res (cons r res))))
  (if hit (reverse res) (append rows (list row))))

(defun @hvac:bom-group-rows (rows / res)
  "按类型/名称/型号/单位合并汇总行表（累加数量）。"
  "行表 / nil"
  "(@hvac:bom-group-rows rows)"
  (setq res nil)
  (foreach r rows
    (setq res (@hvac:bom-add res r)))
  res)

(defun @hvac:bom-rows-p (x)
  "判断 x 是否为标准行表（空表也算）。"
  "T / nil"
  "(@hvac:bom-rows-p nil)"
  (if (null x)
      T
      (and (listp x)
           (listp (car x))
           (assoc "qty" (car x))
           T)))

(defun @hvac:bom-effname (e / r)
  "读取 INSERT 的有效块名（失败回退组码 2）。"
  "字符串 / nil"
  "(@hvac:bom-effname (car (entsel)))"
  (setq r (vl-catch-all-apply 'block:get-effectivename (list e)))
  (if (vl-catch-all-error-p r)
      (cdr (assoc 2 (entget e)))
      (if r r (cdr (assoc 2 (entget e))))))

(defun @hvac:bom-block-counts (ents / res name pair)
  "统计 INSERT 块数量（排除 方壁式轴流风机 与匿名块），返回 ((块名 . 数量) ...)。"
  "点对表 / nil"
  "(@hvac:bom-block-counts ents)"
  (if (null block:get-effectivename)
      (vl-catch-all-apply 'require (list 'block:*)))
  (setq res nil)
  (foreach e ents
    (if (and (eq 'ename (type e))
             (= "INSERT" (cdr (assoc 0 (entget e)))))
        (progn
          (setq name (@hvac:bom-effname e))
          (if (and name (/= "" name)
                   (/= "*" (substr name 1 1))
                   (/= name "方壁式轴流风机"))
              (if (setq pair (assoc name res))
                  (setq res (subst (cons name (1+ (cdr pair))) pair res))
                  (setq res (append res (list (cons name 1)))))))))
  res)

(defun @hvac:ai-bom-rows (sel / ents-sel fan-ents fstat edata ents counts
                          rows x data name remark)
  "AI 调用入口：整理设备/材料标准行表（风机/分集水器/块统计）。
sel: 选择集 / ename / ename 表 / nil（全图）。
返回行表，每行 alist 字段：type/name/model/qty/unit/remark（键字符串）；
无数据返回 nil。
示例: (@hvac:ai-bom-rows nil)"
  "行表 / nil"
  "(@hvac:ai-bom-rows nil)"
  (setq rows nil)
  ;; 1) 风机（方壁式轴流风机）
  (if (null sel)
      (setq fstat (vl-catch-all-apply '@hvac:ai-fengji-stat (list nil)))
      (progn
        (setq ents-sel (if @hvac:sel-list (@hvac:sel-list sel) nil)
              fan-ents nil)
        (foreach e ents-sel
          (if (and (eq 'ename (type e))
                   (= "INSERT" (cdr (assoc 0 (entget e))))
                   (equal (@hvac:bom-effname e) "方壁式轴流风机")
                   (@hvac:block-model e))
              (setq fan-ents (append fan-ents (list e)))))
        (setq fstat (if fan-ents
                        (vl-catch-all-apply '@hvac:ai-fengji-stat (list fan-ents))
                        nil))))
  (if (vl-catch-all-error-p fstat) (setq fstat nil))
  (foreach x fstat
    (setq data (assoc (car x) @hvac:*fengji*))
    (if data
        (progn
          (setq name (nth 1 data)
                remark (strcat "冷量=" (@hvac:bom-numstr (nth 2 data))
                               "W 热量=" (@hvac:bom-numstr (nth 3 data))
                               "W 功率=" (@hvac:bom-numstr (nth 4 data))
                               "W 风量=" (@hvac:bom-numstr (nth 5 data))
                               "m3/h"))
          (setq rows (@hvac:bom-add
                      rows
                      (@hvac:bom-row "风机" name (car x) (cdr x) "台" remark))))
        (setq rows (@hvac:bom-add
                    rows
                    (@hvac:bom-row "风机" (car x) (car x) (cdr x) "台" "未知型号")))))
  ;; 2) 采暖分集水器
  (setq edata (vl-catch-all-apply '@hvac:ai-equip-bom (list sel)))
  (if (vl-catch-all-error-p edata) (setq edata nil))
  (foreach x edata
    (setq rows (@hvac:bom-add
                rows
                (@hvac:bom-row "设备" "分、集水器" (car x) (cdr x) "个" "铜制"))))
  ;; 3) 其它设备块统计（新风机组/风机盘管等）
  (setq ents (if (null sel)
                 (pickset:to-list (ssget "_X" '((0 . "INSERT"))))
                 (if @hvac:sel-list (@hvac:sel-list sel) nil)))
  (setq counts (@hvac:bom-block-counts ents))
  (foreach x counts
    (setq rows (@hvac:bom-add
                rows
                (@hvac:bom-row "设备" (car x) "-" (cdr x) "台" "图块统计"))))
  (if rows rows nil))

(defun @hvac:bom-draw-text (header data pt / rowh xs i y x cell e res)
  "兜底：用 TEXT 在 pt 处自绘简单文本表格；返回文字图元表。"
  "文字 ename 表 / nil"
  "(@hvac:bom-draw-text header data '(0 0 0))"
  (if (null entity:make-text)
      (vl-catch-all-apply 'require (list 'entity:*)))
  (setq rowh 350.0
        xs '(0.0 700.0 1900.0 3600.0 4800.0 5600.0 6600.0)
        y (cadr pt)
        res nil
        i 0)
  (foreach cell header
    (setq x (nth i xs))
    (if (null x) (setq x (* i 1500.0)))
    (setq e (entity:make-text (if cell (vl-princ-to-string cell) "")
                              (list (+ (car pt) x) y 0.0)
                              250 0 0.8 0 "LT"))
    (setq res (cons e res))
    (setq i (1+ i)))
  (setq y (- y rowh))
  (foreach row data
    (setq i 0)
    (foreach cell row
      (setq x (nth i xs))
      (if (null x) (setq x (* i 1500.0)))
      (setq e (entity:make-text (if cell (vl-princ-to-string cell) "")
                                (list (+ (car pt) x) y 0.0)
                                250 0 0.8 0 "LT"))
      (setq res (cons e res))
      (setq i (1+ i)))
    (setq y (- y rowh)))
  (reverse res))

(defun @hvac:bom-table-draw (title header data pt / r)
  "内部：绘制 BOM 表格：优先 at-stat:make-table，其次 table:make，最后自绘文本表。"
  "表格 ename / 文字 ename 表 / nil"
  "(@hvac:bom-table-draw title header data '(0 0 0))"
  (if (null at-stat:make-table)
      (vl-catch-all-apply 'require (list 'at-stat:*)))
  (cond
   ((and at-stat:make-table
         (setq r (vl-catch-all-apply
                  'at-stat:make-table (list title header data pt)))
         (not (vl-catch-all-error-p r))
         r)
    r)
   (T
    (if (null table:make)
        (vl-catch-all-apply 'require (list 'table:*)))
    (if table:make
        (progn
          (setq r (vl-catch-all-apply
                   'table:make (list pt title header data)))
          (if (or (vl-catch-all-error-p r) (null r))
              (@hvac:bom-draw-text header data pt)
              r))
        (@hvac:bom-draw-text header data pt)))))

(defun @hvac:ai-bom-table (sel pt / rows header data i r row)
  "AI 调用入口：整理设备/材料行并绘制主要设备材料表。
sel: 同 @hvac:ai-bom-rows；pt: 插入点（nil 用 (0 0 0)）。
优先调用 at-stat:make-table（懒加载 at-stat:*），否则 table:make，最后自绘文本表。
返回表格 ename（文本兜底时为文字 ename 表），无数据或失败返回 nil。
示例: (@hvac:ai-bom-table nil '(0 0 0))"
  "表格 ename / ename 表 / nil"
  "(@hvac:ai-bom-table nil '(0 0 0))"
  (setq rows (@hvac:ai-bom-rows sel))
  (if (null rows)
      (progn
        (princ "\n[hvac] 无可统计的设备/材料行。")
        nil)
      (progn
        (if (null pt) (setq pt '(0 0 0)))
        (setq header '("序号" "类型" "名称" "型号" "数量" "单位" "备注"))
        (setq i 0 data nil)
        (foreach row rows
          (setq i (1+ i))
          (setq data (append data
                             (list (list (itoa i)
                                         (@hvac:bom-str row "type")
                                         (@hvac:bom-str row "name")
                                         (@hvac:bom-str row "model")
                                         (@hvac:bom-numstr (cdr (assoc "qty" row)))
                                         (@hvac:bom-str row "unit")
                                         (@hvac:bom-str row "remark"))))))
        (setq r (@hvac:bom-table-draw "主要设备材料表" header data pt))
        r)))

(defun @hvac:ai-bom-pipeline (sel / rows r grouped)
  "AI 调用入口：设备/材料 BOM 流水线：抽取行 → 汇总（优先 at-stat:group-sum，
否则内部按类型/名称/型号/单位合并累加）。返回汇总后的标准行表；无数据返回 nil。
示例: (@hvac:ai-bom-pipeline nil)"
  "行表 / nil"
  "(@hvac:ai-bom-pipeline nil)"
  (setq rows (@hvac:ai-bom-rows sel))
  (if (null rows)
      nil
      (progn
        (if (null at-stat:group-sum)
            (vl-catch-all-apply 'require (list 'at-stat:*)))
        (if at-stat:group-sum
            (progn
              (setq r (vl-catch-all-apply
                       'at-stat:group-sum
                       (list rows '("type" "name" "model" "unit")
                             '(("qty" . "sum:qty")))))
              (if (and (not (vl-catch-all-error-p r))
                       (@hvac:bom-rows-p r))
                  (setq rows r))))
        (setq grouped (@hvac:bom-group-rows rows))
        (if grouped grouped nil))))

(princ)

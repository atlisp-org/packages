;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-elec AI 入口：无交互的负荷统计、设备统计、回路编号、电缆标注
;; 供 MCP eval_lisp / Agent 直接调用，不依赖 ssget/getstring/entsel。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null p:enamep) (require 'p:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null entity:make-text) (require 'entity:*))
(if (null curve:midpoint) (require 'curve:*))
(if (null layer:make) (require 'layer:*))

;;; 选择集/图元统一转成 ename 列表
(defun @elec:sel-list (sel)
  "把选择集、单个 ename 或 ename 列表统一为 ename 列表。"
  "ename 列表或 nil"
  "(at-elec:sel-list (ssget))"
  (cond
    ((null sel) nil)
    ((p:picksetp sel) (pickset:to-list sel))
    ((p:enamep sel) (list sel))
    ((p:ename-listp sel) sel)
    (t nil)))

(defun @elec:draw-scale (/ s)
  "取当前出图比例，缺失时返回 1.0。"
  "Real"
  "(@elec:draw-scale)"
  (setq s (@:get-config '@::draw-scale))
  (if (and (numberp s) (> s 0.0)) s 1.0))

(defun @elec:block-attrib (blk tag / att val)
  "按标记读取普通块属性值，找不到返回 nil。"
  "字符串或 nil"
  "(@elec:block-attrib (car (entsel)) \"功率\")"
  (setq att (entnext blk))
  (while (and att (= "ATTRIB" (entity:getdxf att 0)))
    (if (= tag (entity:getdxf att 2))
        (setq val (entity:getdxf att 1)))
    (setq att (entnext att)))
  val)

(defun @elec:block-watt (blk / v)
  "读取设备块的功率：优先动态属性“功率”，其次普通块属性“功率”。"
  "Real 或 nil"
  "(at-elec:block-watt (car (entsel)))"
  (if (p:enamep blk)
      (progn
        (setq v (vl-catch-all-apply 'block:get-dynprop (list blk "功率")))
        (if (vl-catch-all-error-p v) (setq v nil))
        (if (null v) (setq v (@elec:block-attrib blk "功率")))
        (if (null v) (setq v (@elec:block-attrib blk "POWER")))
        (cond
          ((null v) nil)
          ((numberp v) v)
          ((and (stringp v) (> (strlen v) 0)) (atof v))
          (t nil)))
      nil))

(defun @elec:load-num (v default lo hi / n)
  "内部：校验负荷系数配置值，非法返回 default，并按 lo/hi 夹取范围。"
  "实数"
  "(@elec:load-num 0.8 0.7 0.0 1.0)"
  (setq n (if (numberp v) (float v) default))
  (if (and (numberp lo) (< n lo)) (setq n lo))
  (if (and (numberp hi) (> n hi)) (setq n hi))
  n)

(defun @elec:load-tan (cosphi / c)
  "内部：由功率因数 cosφ 计算 tanφ，非法值按 0.85 处理。"
  "实数"
  "(@elec:load-tan 0.85)"
  (setq c (@elec:load-num cosphi 0.85 0.01 1.0))
  (if (>= c 1.0)
      0.0
    (/ (sqrt (- 1.0 (* c c))) c)))

(defun @elec:load-attr (blk tags / att hit tag val)
  "内部：按标签候选表读取块属性（大小写不敏感），返回首个非空字符串或 nil。"
  "字符串或 nil"
  "(@elec:load-attr (car (entsel)) '(\"类型\" \"TYPE\"))"
  (setq att (entnext blk))
  (while (and att (= "ATTRIB" (entity:getdxf att 0)))
    (setq tag (strcase (entity:getdxf att 2)))
    (if (and (null hit) (member tag (mapcar 'strcase tags)))
        (progn
          (setq val (entity:getdxf att 1))
          (if (and (stringp val) (/= (vl-string-trim " \t" val) ""))
              (setq hit (vl-string-trim " \t" val)))))
    (setq att (entnext att)))
  hit)

(defun @elec:load-group (blk / parts v bn txt)
  "内部：按属性/块名把设备归入 照明/插座/动力/其他 负荷分组。"
  "字符串"
  "(@elec:load-group (car (entsel)))"
  (setq parts nil)
  (foreach tag '("设备类型" "类型" "类别" "系统" "LOADTYPE" "TYPE")
    (if (setq v (@elec:load-attr blk (list tag)))
        (setq parts (cons v parts))))
  (foreach tag '("设备" "名称" "NAME" "型号" "MODEL")
    (if (setq v (@elec:load-attr blk (list tag)))
        (setq parts (cons v parts))))
  (setq bn (vl-catch-all-apply 'block:get-effectivename (list blk)))
  (if (or (vl-catch-all-error-p bn) (null bn) (not (stringp bn)))
      (setq bn (entity:getdxf blk 2)))
  (if (and (stringp bn) (/= bn ""))
      (setq parts (cons bn parts)))
  (setq txt (strcase
             (vl-string-trim
              " |"
              (if parts
                  (apply 'strcat
                         (mapcar '(lambda (s)
                                    (if (stringp s) (strcat "|" s) ""))
                                 parts))
                ""))))
  (cond
    ((or (vl-string-search "插座" txt)
         (vl-string-search "SOCKET" txt)
         (vl-string-search "PLUG" txt)) "插座")
    ((or (vl-string-search "照明" txt)
         (vl-string-search "灯具" txt)
         (vl-string-search "灯" txt)
         (vl-string-search "LAMP" txt)
         (vl-string-search "LIGHT" txt)) "照明")
    ((or (vl-string-search "动力" txt)
         (vl-string-search "风机" txt)
         (vl-string-search "水泵" txt)
         (vl-string-search "泵" txt)
         (vl-string-search "电机" txt)
         (vl-string-search "空调" txt)
         (vl-string-search "电梯" txt)
         (vl-string-search "MOTOR" txt)
         (vl-string-search "PUMP" txt)
         (vl-string-search "FAN" txt)
         (vl-string-search "HVAC" txt)
         (vl-string-search "POWER" txt)) "动力")
    (t "其他")))

(defun @elec:load-coeff (group / kd pj pf)
  "内部：返回负荷分组的系数 alist ((\"Kd\" . k) (\"Pj\" . p) (\"cos\" . c))。"
  "点对表"
  "(@elec:load-coeff \"照明\")"
  (cond
    ((= group "照明")
     (setq kd (@elec:load-num (@:get-config '@elec:kd-lighting) 0.9 0.0 1.0)
           pj (@elec:load-num (@:get-config '@elec:pj-lighting) 1.0 0.0 100.0)
           pf (@elec:load-num (@:get-config '@elec:cos-lighting) 0.9 0.01 1.0)))
    ((= group "插座")
     (setq kd (@elec:load-num (@:get-config '@elec:kd-socket) 0.8 0.0 1.0)
           pj (@elec:load-num (@:get-config '@elec:pj-socket) 1.0 0.0 100.0)
           pf (@elec:load-num (@:get-config '@elec:cos-socket) 0.85 0.01 1.0)))
    ((= group "动力")
     (setq kd (@elec:load-num (@:get-config '@elec:kd-power) 0.7 0.0 1.0)
           pj (@elec:load-num (@:get-config '@elec:pj-power) 1.0 0.0 100.0)
           pf (@elec:load-num (@:get-config '@elec:cos-power) 0.8 0.01 1.0)))
    (t
     (setq kd (@elec:load-num (@:get-config '@elec:demand-factor) 0.7 0.0 1.0)
           pj (@elec:load-num (@:get-config '@elec:calc-factor) 1.0 0.0 100.0)
           pf (@elec:load-num (@:get-config '@elec:power-factor) 0.85 0.01 1.0))))
  (list (cons "Kd" kd) (cons "Pj" pj) (cons "cos" pf)))

(defun @elec:load-group-stats (group count pe u / coeff kd pj pf tang pjs qjs sjs ijs)
  "内部：计算单个负荷分组的 Pjs/Qjs/Sjs/Ijs 明细 alist。"
  "alist"
  "(@elec:load-group-stats \"照明\" 2 200.0 380.0)"
  (setq coeff (@elec:load-coeff group)
        kd (cdr (assoc "Kd" coeff))
        pj (cdr (assoc "Pj" coeff))
        pf (cdr (assoc "cos" coeff))
        tang (@elec:load-tan pf)
        pjs (* pe kd pj)
        qjs (* pjs tang)
        sjs (if (> pf 0.0) (/ pjs pf) 0.0)
        ijs (if (> u 0.0) (/ sjs (* (sqrt 3.0) u)) 0.0))
  (list (cons "group" group)
        (cons "count" count)
        (cons "total" pe)
        (cons "Kd" kd)
        (cons "Pj" pj)
        (cons "cos" pf)
        (cons "Pjs" pjs)
        (cons "Qjs" qjs)
        (cons "Sjs" sjs)
        (cons "Ijs" ijs)))

(defun @elec:stat-load (ents / total count watt blk grp groups gv rows u pjs qjs
                        sjs ijs pf k)
  "统计设备块负荷，按设备类型（照明/插座/动力/其他）分组系数计算。
  返回点对表：保留 count/total/demand/factor，并新增 Pjs（有功计算负荷）、
  Qjs（无功计算负荷）、Sjs（视在计算负荷）、Ijs（计算电流）、cos（综合功率因数）、
  U（计算电压）与 groups（各分组明细列表）。系数取 @elec:kd-* / pj-* / cos-* 配置。"
  "点对表"
  "(at-elec:stat-load (pickset:to-list (ssget '((0 . \"INSERT\")))))"
  (setq u (@elec:load-num (@:get-config '@elec:load-voltage) 380.0 1.0 1000000.0))
  (setq total 0.0 count 0 groups nil)
  (foreach blk (if (p:ename-listp ents) ents nil)
    (if (setq watt (@elec:block-watt blk))
        (progn
          (setq total (+ total watt)
                count (1+ count)
                grp (@elec:load-group blk)
                gv (cdr (assoc grp groups)))
          (if gv
              (setq groups (subst (cons grp (cons (1+ (car gv)) (+ (cdr gv) watt)))
                                  (assoc grp groups)
                                  groups))
            (setq groups (cons (cons grp (cons 1 watt)) groups))))))
  (setq rows nil)
  (foreach g (vl-sort groups '(lambda (a b) (< (car a) (car b))))
    (setq gv (cdr g)
          rows (cons (@elec:load-group-stats (car g) (car gv) (cdr gv) u) rows)))
  (setq rows (reverse rows)
        pjs 0.0
        qjs 0.0)
  (foreach r rows
    (setq pjs (+ pjs (cdr (assoc "Pjs" r)))
          qjs (+ qjs (cdr (assoc "Qjs" r)))))
  (setq sjs (sqrt (+ (* pjs pjs) (* qjs qjs)))
        ijs (if (> u 0.0) (/ sjs (* (sqrt 3.0) u)) 0.0)
        pf (if (> sjs 0.0)
               (/ pjs sjs)
             (@elec:load-num (@:get-config '@elec:power-factor) 0.85 0.01 1.0))
        k (if (> total 0.0)
              (/ pjs total)
            (@elec:load-num (@:get-config '@elec:demand-factor) 0.7 0.0 1.0)))
  (list (cons "count" count)
        (cons "total" total)
        (cons "demand" pjs)
        (cons "factor" k)
        (cons "Pjs" pjs)
        (cons "Qjs" qjs)
        (cons "Sjs" sjs)
        (cons "Ijs" ijs)
        (cons "cos" pf)
        (cons "U" u)
        (cons "groups" rows)))

(defun @elec:stat-equip (ents / names)
  "按块真实名称统计设备数量，返回 ((名称 . 数量) ...)，按名称排序。"
  "点对表"
  "(at-elec:stat-equip (pickset:to-list (ssget '((0 . \"INSERT\")))))"
  (setq names (vl-remove nil
                         (mapcar 'block:get-effectivename
                                 (if (p:ename-listp ents) ents nil))))
  (if names
      (vl-sort (stat:stat names) '(lambda (a b) (< (car a) (car b))))
      nil))

(defun @elec:ai-load-stat (sel / ents)
  "AI 入口：统计设备块负荷，sel 为选择集/ename/ename 列表；nil 表示全图 INSERT。
  返回 ((\"count\" . n) (\"total\" . w) (\"demand\" . w) (\"factor\" . k))。
  示例: (@elec:ai-load-stat (ssget '((0 . \"INSERT\"))))"
  "点对表"
  "(@elec:ai-load-stat nil)"
  (setq ents
        (if (null sel)
            (pickset:to-list (ssget "_X" '((0 . "INSERT"))))
            (@elec:sel-list sel)))
  (@elec:stat-load ents))

(defun @elec:ai-equip-stat (sel / ents)
  "AI 入口：按块名统计设备数量；sel 为 nil 时统计全图 INSERT。
  返回 ((名称 . 数量) ...)，无设备返回 nil。"
  "点对表或 nil"
  "(@elec:ai-equip-stat nil)"
  (setq ents
        (if (null sel)
            (pickset:to-list (ssget "_X" '((0 . "INSERT"))))
            (@elec:sel-list sel)))
  (@elec:stat-equip ents))

(defun @elec:circut-norm-dir (dir / d)
  "内部：规范化编号方向，返回 \"above\"/\"below\"/\"along\"（缺省 above）。"
  "字符串"
  "(@elec:circut-norm-dir \"A\")"
  (setq d (strcase (if (stringp dir) (vl-string-trim " \t" dir) "")))
  (cond
    ((member d '("BELOW" "B" "DOWN" "下方")) "below")
    ((member d '("ALONG" "L" "LINE" "沿线")) "along")
    (t "above")))

(defun @elec:circut-ensure-layer (lay / nm)
  "内部：确保编号图层存在，返回图层名（空串表示不改图层）。"
  "字符串"
  "(@elec:circut-ensure-layer \"ELEC-CIRCUIT\")"
  (setq nm (if (stringp lay) (vl-string-trim " \t" lay) ""))
  (if (/= nm "")
      (progn
        (if (null layer:make) (require 'layer:*))
        (if (null (tblsearch "layer" nm))
            (layer:make nm 7 nil nil))
        nm)
    ""))

(defun @elec:circut-tangent (ent / pts p1 p2 pn ang)
  "内部：取曲线近起点切向角（弧度，规范化到 [-pi/2,pi/2]），失败返回 0.0。"
  "实数"
  "(@elec:circut-tangent (car (entsel)))"
  (setq pts (vl-catch-all-apply 'curve:get-points (list ent)))
  (if (vl-catch-all-error-p pts) (setq pts nil))
  (setq p1 (car pts))
  (if p1
      (foreach pn (cdr pts)
        (if (and (null p2)
                 (> (distance (list (car p1) (cadr p1))
                              (list (car pn) (cadr pn)))
                    1e-6))
            (setq p2 pn))))
  (if (and p1 p2)
      (progn
        (setq ang (angle p1 p2))
        (cond
          ((> ang (* 1.5 pi)) (setq ang (- ang (* 2 pi))))
          ((> ang (* 0.5 pi)) (setq ang (- ang pi))))
        ang)
    0.0))

(defun @elec:circut-group-free (grps name / base nm i hit)
  "内部：返回组集合中未占用的组名（重名追加 -1/-2…）。"
  "字符串"
  "(@elec:circut-group-free (vla-get-Groups (vla-get-ActiveDocument (vlax-get-acad-object))) \"WL-01\")"
  (setq base (if (and (stringp name)
                      (/= (vl-string-trim " \t" name) ""))
                 (vl-string-trim " \t" name)
               "ELEC-CIRCUIT"))
  (setq nm base
        i 1
        hit (vl-catch-all-apply 'vla-Item (list grps base)))
  (while (and (not (vl-catch-all-error-p hit)) (< i 500))
    (setq nm (strcat base "-" (itoa i))
          i (1+ i)
          hit (vl-catch-all-apply 'vla-Item (list grps nm))))
  nm)

(defun @elec:circut-group-add (ents name / doc grps grp nm arr i res)
  "内部：把回路线与编号文字编成组，成功返回组名，失败返回 nil。"
  "字符串或 nil"
  "(@elec:circut-group-add (list ename1 ename2) \"WL-01\")"
  (if (and ents (>= (length ents) 2))
      (progn
        (setq doc (vl-catch-all-apply 'vla-get-ActiveDocument
                                      (list (vlax-get-acad-object))))
        (if (vl-catch-all-error-p doc) (setq doc nil))
        (if doc
            (setq grps (vl-catch-all-apply 'vla-get-Groups (list doc))))
        (if (and grps (not (vl-catch-all-error-p grps)))
            (progn
              (setq nm (@elec:circut-group-free grps name))
              (setq arr (vlax-make-safearray
                         vlax-vbObject (cons 0 (1- (length ents))))
                    i 0)
              (foreach e ents
                (vlax-safearray-put-element
                 arr i (vlax-ename->vla-object e))
                (setq i (1+ i)))
              (setq grp (vl-catch-all-apply 'vla-Add (list grps nm)))
              (if (vl-catch-all-error-p grp)
                  nil
                (progn
                  (setq res (vl-catch-all-apply
                             'vla-AppendItems (list grp arr)))
                  (if (vl-catch-all-error-p res)
                      (progn
                        (vl-catch-all-apply 'vla-Delete (list grp))
                        nil)
                    nm))))
          nil))
    nil))

(defun @elec:circut-numbering-core
    (sel prefix start offset dir lay group-p
     / ents num pt txt style cur-off cur-dir cur-lay cur-group
       size ang place txtstr)
  "回路线编号核心：支持偏移/方向/图层/编组，返回编号数量。
  sel 为选择集/ename/ename 列表；prefix/start 为 nil 时取配置；
  offset 为 nil 时取 @elec:circut-offset（缺省 200）；
  dir 为 \"above\"/\"below\"/\"along\"，nil 时取 @elec:circut-direction；
  lay 为 nil 时取 @elec:circut-layer（空串=不改图层）；
  group-p 为 nil 时取 @elec:circut-group；编号文字与该回路线自动编组。
  示例: (@elec:circut-numbering-core (ssget '((0 . \"LINE\"))) \"WL\" 1 200 \"above\" \"ELEC-CIRCUIT\" T)"
  "整数"
  "(@elec:circut-numbering-core (ssget '((0 . \"LINE\"))) \"WL\" 1 nil nil nil nil)"
  (setq ents (@elec:sel-list sel))
  (if (null prefix) (setq prefix (@:get-config '@elec:circut-prefix)))
  (if (null start) (setq start (@:get-config '@elec:circut-start)))
  (if (null start) (setq start 1))
  (setq cur-off (if (numberp offset) offset (@:get-config '@elec:circut-offset)))
  (if (or (null cur-off) (not (numberp cur-off))) (setq cur-off 200.0))
  (if (< cur-off 0.0) (setq cur-off (- cur-off)))
  (setq cur-dir (@elec:circut-norm-dir
                 (if (null dir) (@:get-config '@elec:circut-direction) dir)))
  (setq cur-lay (@elec:circut-ensure-layer
                 (if (null lay) (@:get-config '@elec:circut-layer) lay)))
  (setq cur-group (if (null group-p) (@:get-config '@elec:circut-group) group-p))
  (if (or (null ents) (null prefix))
      (progn (princ "at-elec: 没有可编号的曲线") 0)
      (progn
        (setq num start)
        (setq style (if (tblsearch "style" "mm") "mm" (getvar "textstyle")))
        (setq size (* (@elec:draw-scale) 2.5))
        (foreach ent ents
          (if (and (p:enamep ent)
                   (member (entity:getdxf ent 0)
                           '("LINE" "LWPOLYLINE" "POLYLINE" "ARC" "SPLINE"
                             "CIRCLE" "ELLIPSE" "MLINE")))
              (progn
                (setq pt (curve:midpoint ent))
                (if pt
                    (progn
                      (setq txtstr (strcat prefix "-"
                                           (string:number-format
                                            (itoa num) 2 0 "0")))
                      (cond
                        ((= cur-dir "below")
                         (setq ang 0.0
                               place (polar pt (* 1.5 pi) cur-off)))
                        ((= cur-dir "along")
                         (setq ang (@elec:circut-tangent ent)
                               place (polar pt (+ ang (* 0.5 pi)) cur-off)))
                        (t
                         (setq ang 0.0
                               place (polar pt (* 0.5 pi) cur-off))))
                      (setq txt (entity:make-text txtstr place size
                                                  ang 0.72 0 style))
                      (if txt
                          (progn
                            (if (/= cur-lay "")
                                (entity:putdxf txt 8 cur-lay))
                            (if cur-group
                                (@elec:circut-group-add (list ent txt) txtstr))
                            (setq num (1+ num)))))))))
        (@:set-config '@elec:circut-start num)
        (- num start))))

(defun @elec:ai-circut-numbering (sel prefix start)
  "AI 入口：给曲线回路编号，返回编号数量（无交互）。
  sel 为选择集/ename/ename 列表；prefix 为 nil 时取配置；start 为 nil 时取配置。
  方向/偏移/图层/编组取配置 @elec:circut-direction / offset / layer / group，
  编号文字自动放入指定图层并与回路线编组；可用 @elec:circut-numbering-core 覆盖。
  示例: (@elec:ai-circut-numbering (ssget '((0 . \"*line\"))) \"WL\" 1)"
  "整数"
  "(@elec:ai-circut-numbering (ssget '((0 . \"*line\"))) \"WL\" 1)"
  (@elec:circut-numbering-core sel prefix start nil nil nil nil))

(defun @elec:ai-cable-label (ent cable-type / pts pt ang len txt style)
  "AI 入口：给一条曲线标注电缆型号，返回文字 ename；失败 nil。
  示例: (@elec:ai-cable-label (car (entsel)) \"YJV-3x2.5+1x1.5\")"
  "ename 或 nil"
  "(@elec:ai-cable-label (car (entsel)) \"YJV-3x2.5\")"
  (if (and (p:enamep ent) cable-type (setq pts (curve:get-points ent)))
      (progn
        (if (null (tblsearch "layer" (@:get-config '@elec:cable-layer)))
            (layer:make (@:get-config '@elec:cable-layer) 3 nil nil))
        (setq ang (if (cadr pts) (angle (car pts) (cadr pts)) 0.0))
        (setq len (if (cadr pts) (distance (car pts) (cadr pts)) 0.0))
        (setq pt (polar (car pts) ang (* 0.3 len)))
        (setq style (if (tblsearch "style" "mm") "mm" (getvar "textstyle")))
        (setq txt
              (entity:make-text cable-type pt
                                (* (@elec:draw-scale) 2.0)
                                ang 0.72 0 style))
        (if txt
            (progn
              (entity:putdxf txt 8 (@:get-config '@elec:cable-layer))
              txt)
            nil))
      (progn (princ "at-elec: 无效图元或电缆型号为空") nil)))

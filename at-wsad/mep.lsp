;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-wsad/mep.lsp — 给排水施工图基础：平面 + 系统图 + 设备表 + 拓扑回读
;;
;; XDATA 协议（应用名 AT_MEP，字符串组码 1000，字段以 | 分隔）：
;;   GRID|discipline|project|gridid|ox|oy|xspacings|yspacings
;;   NODE|id|type|name|model|system|qty|floor|x|y
;;   EDGE|id|type|system|from|to|size|length
;;   SNODE / SEDGE 为系统图副本，不参与平面拓扑统计。
;; 无交互 AI 入口：@wsad:ai-mep-plan / ai-mep-system / ai-mep-drawing /
;;   ai-mep-topology / ai-mep-grid-check / ai-mep-selftest
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))

(defun @wsad:mep-discipline () "plumb")

(defun @wsad:mep-sel-list (sel)
  "把选择集/ename/ename 表统一成 ename 表。"
  "ename 表 / nil"
  "(@wsad:mep-sel-list (ssget))"
  (cond
    ((null sel) nil)
    ((and p:picksetp (p:picksetp sel)) (pickset:to-list sel))
    ((and p:enamep (p:enamep sel)) (list sel))
    ((listp sel) sel)
    (T nil)))


(defun @wsad:mep-regapp (/ r)
  "确保 XDATA 应用名 AT_MEP 已注册。"
  "T / nil"
  "(@wsad:mep-regapp)"
  (if (null (tblsearch "APPID" "AT_MEP"))
      (progn
        (setq r (vl-catch-all-apply 'regapp (list "AT_MEP")))
        (not (vl-catch-all-error-p r))))
  (if (tblsearch "APPID" "AT_MEP") T nil))

(defun @wsad:mep-str (v)
  "值转字符串并清理 | 分隔符（nil -> 空串）。"
  "字符串"
  "(@wsad:mep-str 12)"
  (cond
    ((null v) "")
    ((stringp v) (vl-string-translate "|" "/" v))
    ((numberp v)
     (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    (T (vl-string-translate "|" "/" (vl-princ-to-string v)))))

(defun @wsad:mep-num (v default / n)
  "解析数值，非法返回 default。"
  "实数"
  "(@wsad:mep-num \"1.5\" 0.0)"
  (setq n (cond ((numberp v) (float v))
                ((and (stringp v) (/= (vl-string-trim " " v) ""))
                 (atof v))
                (T nil)))
  (if (numberp n) n default))

(defun @wsad:mep-split (s sep / p out)
  "按 sep 切分字符串，返回字符串表。"
  "字符串表"
  "(@wsad:mep-split \"a|b\" \"|\")"
  (if (not (stringp s))
      nil
      (progn
        (setq out nil)
        (while (setq p (vl-string-search sep s))
          (setq out (cons (substr s 1 p) out)
                s (substr s (+ p (strlen sep) 1))))
        (reverse (cons s out)))))

(defun @wsad:mep-join-nums (lst / out s)
  "数值表转逗号分隔字符串。"
  "字符串"
  "(@wsad:mep-join-nums '(3600 3600))"
  (setq out "")
  (foreach v lst
    (setq s (rtos (float v) 2 3))
    (setq out (if (= out "") s (strcat out "," s))))
  out)

(defun @wsad:mep-put-xdata (en vals / ed xd data)
  "把字符串表 vals 写入图元 en 的 AT_MEP XDATA；成功返回 en。"
  "ename / nil"
  "(@wsad:mep-put-xdata e '(\"NODE\" \"N1\"))"
  (if (and en (entget en) (@wsad:mep-regapp))
      (progn
        (setq data nil)
        (foreach v vals
          (setq data (cons (cons 1000 (@wsad:mep-str v)) data)))
        (setq xd (list -3 (cons "AT_MEP" (reverse data)))
              ed (vl-remove-if
                  '(lambda (p) (= -3 (car p)))
                  (entget en)))
        (if (entmod (append ed (list xd)))
            (progn (entupd en) en)
          nil))
    nil))

(defun @wsad:mep-get-xdata (en / ed xd rest out)
  "读取图元 en 的 AT_MEP XDATA，返回字符串表或 nil。"
  "字符串表 / nil"
  "(@wsad:mep-get-xdata e)"
  (if (and en (entget en))
      (progn
        (setq ed (vl-catch-all-apply 'entget (list en '("AT_MEP"))))
        (if (vl-catch-all-error-p ed) (setq ed nil))
        (if ed
            (progn
              (setq xd (cdr (assoc -3 ed)))
              (if xd (setq rest (cdr (assoc "AT_MEP" xd))))
              (foreach g rest
                (if (= 1000 (car g))
                    (setq out (cons (cdr g) out))))))
        (if out (reverse out) nil))))

(defun @wsad:mep-ensure-layer (name color / r)
  "确保图层存在并返回图层名。"
  "字符串"
  "(@wsad:mep-ensure-layer \"MEP-EQUIP\" 3)"
  (setq name (if (and (stringp name) (/= name "")) name "0"))
  (if (null layer:make) (vl-catch-all-apply 'require (list 'layer:*)))
  (if (not (tblsearch "LAYER" name))
      (setq r (vl-catch-all-apply 'layer:make (list name (if (numberp color) color 7) nil nil))))
  name)

(defun @wsad:mep-make-line (p1 p2 lay / e)
  "创建 LINE 图元，返回 ename 或 nil。"
  "ename / nil"
  "(@wsad:mep-make-line '(0 0 0) '(10 0 0) \"MEP\")"
  (@wsad:mep-ensure-layer lay 7)
  (setq e (entmakex
           (vl-remove nil
                      (list (cons 0 "LINE")
                            (cons 8 lay)
                            (cons 10 (list (float (car p1)) (float (cadr p1)) 0.0))
                            (cons 11 (list (float (car p2)) (float (cadr p2)) 0.0))))))
  e)

(defun @wsad:mep-make-poly (pts lay / data)
  "创建 LWPOLYLINE，返回 ename 或 nil。"
  "ename / nil"
  "(@wsad:mep-make-poly '((0 0) (10 0)) \"MEP\")"
  (if (< (length pts) 2)
      nil
      (progn
        (@wsad:mep-ensure-layer lay 7)
        (setq data (list (cons 0 "LWPOLYLINE")
                         (cons 100 "AcDbEntity")
                         (cons 8 lay)
                         (cons 100 "AcDbPolyline")
                         (cons 90 (length pts))
                         (cons 70 0)))
        (foreach p pts
          (setq data (append data
                             (list (cons 10 (list (float (car p)) (float (cadr p))))))))
        (entmakex (vl-remove nil data)))))

(defun @wsad:mep-make-circle (pt r lay / e)
  "创建 CIRCLE 图元。"
  "ename / nil"
  "(@wsad:mep-make-circle '(0 0 0) 200 \"MEP\")"
  (@wsad:mep-ensure-layer lay 7)
  (setq e (entmakex
           (vl-remove nil
                      (list (cons 0 "CIRCLE")
                            (cons 8 lay)
                            (cons 10 (list (float (car pt)) (float (cadr pt)) 0.0))
                            (cons 40 (float r))))))
  e)

(defun @wsad:mep-make-text (txt pt h lay / e)
  "创建 TEXT 图元。"
  "ename / nil"
  "(@wsad:mep-make-text \"N1\" '(0 0 0) 250 \"MEP\")"
  (@wsad:mep-ensure-layer lay 7)
  (setq e (entmakex (vl-remove nil
                               (list (cons 0 "TEXT")
                                     (cons 8 lay)
                                     (cons 10 (list (float (car pt)) (float (cadr pt)) 0.0))
                                     (cons 40 h)
                                     (cons 1 (if (stringp txt) txt (vl-princ-to-string txt)))))))
  (if (and (null e) entity:make-text)
      (setq e (entity:make-text (if (stringp txt) txt (vl-princ-to-string txt))
                                (list (float (car pt)) (float (cadr pt)) 0.0)
                                h 0.0 0.8 0.0 "Standard")))
  e)

(defun @wsad:mep-opt (alist key default / hit)
  "读取 alist（字符串键）字段，缺失返回 default。"
  "任意"
  "(@wsad:mep-opt spec \"grid\" nil)"
  (setq hit (assoc key alist))
  (if hit (cdr hit) default))

(defun @wsad:mep-node-pt (spec id dx dy / nodes n p res)
  "按节点 id 返回平面坐标 (x y 0)，找不到返回 nil。"
  "三维点 / nil"
  "(@wsad:mep-node-pt spec \"F1\" 0.0 0.0)"
  (setq nodes (@wsad:mep-opt spec "nodes" nil))
  (foreach n nodes
    (if (and (null res) (= (@wsad:mep-opt n "id" "") id))
        (setq p (list (float (+ dx (@wsad:mep-opt n "x" 0.0)))
                      (float (+ dy (@wsad:mep-opt n "y" 0.0)))
                      0.0)
              res p)))
  res)

(defun @wsad:mep-path-length (pts / len a b)
  "折线点表总长度。"
  "实数"
  "(@wsad:mep-path-length '((0 0) (10 0)))"
  (setq len 0.0)
  (while (cadr pts)
    (setq a (car pts) b (cadr pts)
          len (+ len (distance (list (float (car a)) (float (cadr a)))
                               (list (float (car b)) (float (cadr b)))))
          pts (cdr pts)))
  len)

(defun @wsad:mep-col-char (i / n)
  "轴号字母：0->A 1->B ... 26->AA。"
  "字符串"
  "(@wsad:mep-col-char 0)"
  (setq n (1+ i))
  (if (<= n 26)
      (chr (+ 64 n))
    (strcat (@wsad:mep-col-char (/ (- n 27) 26))
            (@wsad:mep-col-char (rem (- n 27) 26)))))

(defun @wsad:mep-grid-draw (spec pt lay / g origin xs ys gx gy tx ty dx dy
                            x y line first lines rec disc proj gid cur i)
  "绘制矩形轴网 + 轴号 + GRID XDATA；返回 (图元表 字段表)。"
  "list"
  "(@wsad:mep-grid-draw spec '(0 0 0) \"MEP-AXIS\")"
  (setq g (@wsad:mep-opt spec "grid" nil)
        origin (@wsad:mep-opt g "origin" '(0 0))
        xs (@wsad:mep-opt g "x" '(3600 3600))
        ys (@wsad:mep-opt g "y" '(3300 3300))
        gx (float (car origin)) gy (float (cadr origin))
        dx (+ (float (car pt)) gx)
        dy (+ (float (cadr pt)) gy)
        tx 0.0 ty 0.0)
  (foreach v xs (setq tx (+ tx (float v))))
  (foreach v ys (setq ty (+ ty (float v))))
  (@wsad:mep-ensure-layer lay 8)
  (setq lines nil first nil)
  ;; 竖轴
  (setq x dx cur 0.0 i 0)
  (foreach v (cons 0.0 (mapcar '(lambda (a) (float a)) xs))
    (setq x (+ dx cur))
    (setq line (@wsad:mep-make-line (list x dy 0.0) (list x (+ dy ty) 0.0) lay))
    (if line (setq lines (cons line lines)))
    (if (and line (null first)) (setq first line))
    (if line
        (@wsad:mep-make-text (itoa (1+ i)) (list x (- dy 500.0) 0.0) 300 lay))
    (setq cur (+ cur (float v)) i (1+ i)))
  ;; 横轴
  (setq y dy cur 0.0 i 0)
  (foreach v (cons 0.0 (mapcar '(lambda (a) (float a)) ys))
    (setq y (+ dy cur))
    (setq line (@wsad:mep-make-line (list dx y 0.0) (list (+ dx tx) y 0.0) lay))
    (if line (setq lines (cons line lines)))
    (if line
        (@wsad:mep-make-text (@wsad:mep-col-char i) (list (- dx 500.0) y 0.0) 300 lay))
    (setq cur (+ cur (float v)) i (1+ i)))
  (setq disc (@wsad:mep-opt spec "discipline" (@wsad:mep-discipline))
        proj (@wsad:mep-opt spec "project" "MEP")
        gid (@wsad:mep-opt g "id" "G1")
        rec (list "GRID" disc proj gid (@wsad:mep-str gx) (@wsad:mep-str gy)
                  (@wsad:mep-join-nums xs) (@wsad:mep-join-nums ys)))
  (if first (@wsad:mep-put-xdata first rec))
  (list (reverse lines) rec))

(defun @wsad:mep-draw-plan (spec pt / nodes edges e n id typ name model sys qty
                            floor x y ex ey pts ox oy i lay p1 p2 en
                            xd ents degraded gridres ptyp topo from to)
  "绘制 MEP 平面：轴网 + 节点设备 + 管线折线，写 NODE/EDGE XDATA。
返回 alist：plan/degraded/grid/records。"
  "alist"
  "(@wsad:mep-draw-plan spec '(0 0 0))"
  (setq ox (if pt (float (car pt)) 0.0)
        oy (if pt (float (cadr pt)) 0.0)
        ents nil degraded nil topo nil)
  (setq gridres (@wsad:mep-grid-draw spec pt "MEP-AXIS"))
  (setq ents (append (car gridres) ents))
  ;; 节点
  (foreach n (@wsad:mep-opt spec "nodes" nil)
    (setq id (@wsad:mep-opt n "id" "")
          typ (@wsad:mep-opt n "type" "EQUIPMENT")
          name (@wsad:mep-opt n "name" id)
          model (@wsad:mep-opt n "model" "-")
          sys (@wsad:mep-opt n "system" "MEP")
          qty (@wsad:mep-opt n "qty" 1)
          floor (@wsad:mep-opt n "floor" 1)
          x (+ ox (float (@wsad:mep-opt n "x" 0.0)))
          y (+ oy (float (@wsad:mep-opt n "y" 0.0)))
          lay (@wsad:mep-opt n "layer" "MEP-EQUIP"))
    (setq en (@wsad:mep-make-circle (list x y 0.0) 250.0 lay))
    (if en
        (progn
          (@wsad:mep-put-xdata
           en (list "NODE" id typ name model sys (@wsad:mep-str qty)
                    (@wsad:mep-str floor) (@wsad:mep-str x) (@wsad:mep-str y)))
          (setq ents (cons en ents))))
    (setq en (@wsad:mep-make-text id (list (+ x 320.0) (+ y 120.0) 0.0) 250.0 lay))
    (if en (setq ents (cons en ents)))
    (if (/= name "")
        (progn
          (setq en (@wsad:mep-make-text name (list (+ x 320.0) (- y 250.0) 0.0) 220.0 lay))
          (if en (setq ents (cons en ents))))))
  ;; 边（管线/风管/电缆）
  (foreach e (@wsad:mep-opt spec "edges" nil)
    (setq id (@wsad:mep-opt e "id" "")
          typ (@wsad:mep-opt e "type" "PIPE")
          sys (@wsad:mep-opt e "system" "MEP")
          from (@wsad:mep-opt e "from" "")
          to (@wsad:mep-opt e "to" "")
          pts (@wsad:mep-opt e "pts" nil)
          ptyp (@wsad:mep-opt e "topology" "")
          lay (@wsad:mep-opt e "layer" (strcat "MEP-" sys)))
    ;; 降级判定
    (if (and (stringp ptyp) (/= ptyp "") (/= (strcase ptyp) "GRAPH"))
        (setq degraded (cons (list (cons "code" "UNSUPPORTED_TOPOLOGY")
                                   (cons "target" id)
                                   (cons "message" (strcat "未实现拓扑 '" ptyp "'，按二维连接降级")))
                             degraded)))
    (if (not (member (strcase typ) '("PIPE" "DRAIN" "DUCT" "CABLE" "TRAY" "WIRE" "RISER")))
        (setq degraded (cons (list (cons "code" "UNSUPPORTED_TYPE")
                                   (cons "target" id)
                                   (cons "message" (strcat "未识别管线类型 " typ "，按 PIPE 降级")))
                             degraded)))
    (if (and (stringp from) (/= from "") (null (@wsad:mep-node-pt spec from ox oy)))
        (setq degraded (cons (list (cons "code" "UNRESOLVED_ENDPOINT")
                                   (cons "target" id)
                                   (cons "message" (strcat "起点节点不存在: " from)))
                             degraded)))
    (if (and (stringp to) (/= to "") (null (@wsad:mep-node-pt spec to ox oy)))
        (setq degraded (cons (list (cons "code" "UNRESOLVED_ENDPOINT")
                                   (cons "target" id)
                                   (cons "message" (strcat "终点节点不存在: " to)))
                             degraded)))
    ;; 路径
    (if pts
        (setq pts (mapcar '(lambda (p) (list (+ ox (float (car p))) (+ oy (float (cadr p))))) pts))
      (progn
        (setq p1 (@wsad:mep-node-pt spec from ox oy)
              p2 (@wsad:mep-node-pt spec to ox oy))
        (if (and p1 p2) (setq pts (list (list (car p1) (cadr p1)) (list (car p2) (cadr p2)))))))
    (if pts
        (progn
          (setq en (@wsad:mep-make-poly pts lay))
          (if en
              (progn
                (@wsad:mep-put-xdata
                 en (list "EDGE" id typ sys from to
                          (@wsad:mep-str (@wsad:mep-opt e "size" ""))
                          (@wsad:mep-str (@wsad:mep-path-length pts))))
                (setq ents (cons en ents)))))))
  (list (cons "plan" (reverse ents))
        (cons "degraded" (reverse degraded))
        (cons "grid" (cadr gridres))
        (cons "records" (list (cadr gridres)))))

(defun @wsad:mep-system-point (spec id pt / nodes n idx floor res)
  "系统图节点坐标：按节点序号水平排列、按楼层垂直排列。"
  "三维点 / nil"
  "(@wsad:mep-system-point spec \"F1\" '(0 0 0))"
  (setq idx 0)
  (foreach n (@wsad:mep-opt spec "nodes" nil)
    (if (and (null res) (= (@wsad:mep-opt n "id" "") id))
        (setq floor (float (@wsad:mep-opt n "floor" 1))
              res (list (+ (float (car pt)) (* idx 3500.0))
                        (- (float (cadr pt)) (* (- floor 1.0) 3000.0))
                        0.0)))
    (setq idx (1+ idx)))
  res)

(defun @wsad:mep-draw-system (spec pt / nodes edges e n id typ name model sys qty
                              floor en lay p1 p2 pts ents degraded)
  "绘制系统图（节点方框/文字 + 立管/支管连线），写 SNODE/SEDGE XDATA。"
  "alist"
  "(@wsad:mep-draw-system spec '(0 -12000 0))"
  (setq ents nil degraded nil)
  (setq lay (@wsad:mep-ensure-layer "MEP-SYSTEM" 4))
  (foreach n (@wsad:mep-opt spec "nodes" nil)
    (setq id (@wsad:mep-opt n "id" "")
          typ (@wsad:mep-opt n "type" "EQUIPMENT")
          name (@wsad:mep-opt n "name" id)
          model (@wsad:mep-opt n "model" "-")
          sys (@wsad:mep-opt n "system" "MEP")
          qty (@wsad:mep-opt n "qty" 1)
          floor (@wsad:mep-opt n "floor" 1)
          p1 (@wsad:mep-system-point spec id pt))
    (if p1
        (progn
          (setq en (@wsad:mep-make-circle p1 300.0 lay))
          (if en
              (progn
                (@wsad:mep-put-xdata
                 en (list "SNODE" id typ name model sys (@wsad:mep-str qty)
                          (@wsad:mep-str floor)))
                (setq ents (cons en ents))))
          (setq en (@wsad:mep-make-text (strcat id " " name)
                                        (list (+ (car p1) 380.0) (cadr p1) 0.0)
                                        240.0 lay))
          (if en (setq ents (cons en ents))))))
  (foreach e (@wsad:mep-opt spec "edges" nil)
    (setq id (@wsad:mep-opt e "id" "")
          typ (@wsad:mep-opt e "type" "PIPE")
          sys (@wsad:mep-opt e "system" "MEP")
          p1 (@wsad:mep-system-point spec (@wsad:mep-opt e "from" "") pt)
          p2 (@wsad:mep-system-point spec (@wsad:mep-opt e "to" "") pt))
    (if (and p1 p2)
        (progn
          (setq en (@wsad:mep-make-line p1 p2 lay))
          (if en
              (progn
                (@wsad:mep-put-xdata en (list "SEDGE" id typ sys
                                              (@wsad:mep-opt e "from" "")
                                              (@wsad:mep-opt e "to" "")))
                (setq ents (cons en ents)))))
      (setq degraded (cons (list (cons "code" "SYSTEM_ENDPOINT_MISSING")
                                 (cons "target" id)
                                 (cons "message" "系统图端点缺失，未绘制该支路"))
                           degraded))))
  (list (cons "system" (reverse ents))
        (cons "degraded" (reverse degraded))))

(defun @wsad:mep-table-rows (spec / rows n)
  "从节点生成设备表行：编号/类型/名称/型号/系统/数量/楼层。"
  "二维字符串表"
  "(@wsad:mep-table-rows spec)"
  (setq rows nil)
  (foreach n (@wsad:mep-opt spec "nodes" nil)
    (setq rows (cons (list (@wsad:mep-opt n "id" "")
                           (@wsad:mep-opt n "type" "")
                           (@wsad:mep-opt n "name" "")
                           (@wsad:mep-opt n "model" "-")
                           (@wsad:mep-opt n "system" "")
                           (@wsad:mep-str (@wsad:mep-opt n "qty" 1))
                           (@wsad:mep-opt n "unit" "台"))
                     rows)))
  (reverse rows))

(defun @wsad:mep-draw-table (spec pt / header rows data r res ents rowh i y cell l)
  "绘制主要设备表：优先 table:make，失败降级为自绘文字表。返回 (图元表 元数据alist)。"
  "list"
  "(@wsad:mep-draw-table spec '(20000 0 0))"
  (setq header (list "编号" "类型" "名称" "型号" "系统" "数量" "单位")
        rows (@wsad:mep-table-rows spec)
        data (mapcar (function (lambda (row) (mapcar (quote @wsad:mep-str) row))) rows)
        ents nil res nil)
  (if (null table:make) (vl-catch-all-apply (quote require) (list (quote table:*))))
  (if table:make
      (progn
        (setq r (vl-catch-all-apply (quote table:make)
                                    (list pt "主要设备表" header data)))
        (if (and r (not (vl-catch-all-error-p r)))
            (setq res (list (list r)
                            (list (cons "mode" "table") (cons "rows" data)))))))
  (if (null res)
      (progn
        (setq rowh 350.0 i 0 y (cadr pt))
        (foreach cell header
          (setq l (@wsad:mep-make-text cell (list (+ (car pt) (* i 1600.0)) y 0.0) 250.0 "MEP-TABLE"))
          (if l (setq ents (cons l ents)))
          (setq i (1+ i)))
        (setq y (- y rowh))
        (foreach row data
          (setq i 0)
          (foreach cell (append row (list " "))
            (if (< i 7)
                (progn
                  (setq l (@wsad:mep-make-text cell (list (+ (car pt) (* i 1600.0)) y 0.0) 220.0 "MEP-TABLE"))
                  (if l (setq ents (cons l ents)))))
            (setq i (1+ i)))
          (setq y (- y rowh)))
        (setq res (list (reverse ents)
                        (list (cons "mode" "text") (cons "rows" data))))))
  res)

(defun @wsad:ai-demo-spec ()
  "AI 入口：返回一套可直接生成给排水施工图的示例 spec（标准层平面+系统图+设备表）。
包含 3×3 轴网、6 个设备/洁具节点（生活水泵/水箱/洗手盆/地漏/雨水斗）与 5 条管线。"
  "alist"
  "(@wsad:ai-demo-spec)"
  (list
   (cons "discipline" "plumb")
   (cons "project" "DEMO-L1")
   (cons "grid" (list (cons "id" "G1")
                      (cons "origin" '(0 0))
                      (cons "x" '(3600 3600 3600))
                      (cons "y" '(3300 3300 3300))))
   (cons "nodes" (list
                  (list (cons "id" "TANK1") (cons "type" "EQUIPMENT")
                        (cons "name" "生活水箱") (cons "model" "V=12m3")
                        (cons "system" "JW") (cons "qty" 1)
                        (cons "floor" 1) (cons "x" 1000) (cons "y" 5000))
                  (list (cons "id" "WP1") (cons "type" "EQUIPMENT")
                        (cons "name" "生活水泵") (cons "model" "ISG50")
                        (cons "system" "JW") (cons "qty" 1)
                        (cons "floor" 1) (cons "x" 1800) (cons "y" 1800))
                  (list (cons "id" "F1") (cons "type" "FIXTURE")
                        (cons "name" "洗手盆") (cons "model" "P-01")
                        (cons "system" "JW") (cons "qty" 2)
                        (cons "floor" 1) (cons "x" 5400) (cons "y" 4800))
                  (list (cons "id" "F2") (cons "type" "FIXTURE")
                        (cons "name" "洗手盆") (cons "model" "P-01")
                        (cons "system" "JW") (cons "qty" 2)
                        (cons "floor" 1) (cons "x" 9000) (cons "y" 4800))
                  (list (cons "id" "D1") (cons "type" "FIXTURE")
                        (cons "name" "地漏") (cons "model" "DN50")
                        (cons "system" "YL") (cons "qty" 2)
                        (cons "floor" 1) (cons "x" 7200) (cons "y" 2400))
                  (list (cons "id" "R1") (cons "type" "FIXTURE")
                        (cons "name" "雨水斗") (cons "model" "DN100")
                        (cons "system" "YL") (cons "qty" 1)
                        (cons "floor" 1) (cons "x" 10800) (cons "y" 6600))))
   (cons "edges" (list
                  (list (cons "id" "E1") (cons "type" "PIPE")
                        (cons "system" "JW") (cons "from" "TANK1")
                        (cons "to" "WP1") (cons "size" "DN100"))
                  (list (cons "id" "E2") (cons "type" "PIPE")
                        (cons "system" "JW") (cons "from" "WP1")
                        (cons "to" "F1") (cons "size" "DN50")
                        (cons "pts" '((1800 1800) (5400 1800) (5400 4800))))
                  (list (cons "id" "E3") (cons "type" "PIPE")
                        (cons "system" "JW") (cons "from" "F1")
                        (cons "to" "F2") (cons "size" "DN32"))
                  (list (cons "id" "E4") (cons "type" "DRAIN")
                        (cons "system" "YL") (cons "from" "D1")
                        (cons "to" "R1") (cons "size" "DN100"))
                  (list (cons "id" "E5") (cons "type" "DRAIN")
                        (cons "system" "YL") (cons "from" "F2")
                        (cons "to" "D1") (cons "size" "DN75"))))))

(defun @wsad:ai-mep-plan (spec pt / r)
  "AI 入口：按 spec 生成机电平面图（轴网/MEP 设备/管线 + XDATA 关系）。
spec 为字符串键 alist：discipline/project/grid/nodes/edges。
返回 alist（plan/degraded/grid/records）；spec 为空返回 nil。"
  "alist / nil"
  "(@wsad:ai-mep-plan (@wsad:ai-demo-spec) '(0 0 0))"
  (if (null spec)
      (progn (princ "\n[wsad] spec 为空，无法生成平面。") nil)
    (progn
      (if (null pt) (setq pt '(0 0 0)))
      (@wsad:mep-draw-plan spec pt))))

(defun @wsad:ai-mep-system (spec pt / r)
  "AI 入口：按 spec 生成系统图 + 设备表，返回 alist（system/table/degraded）。"
  "alist / nil"
  "(@wsad:ai-mep-system (@wsad:ai-demo-spec) '(0 -12000 0))"
  (if (null spec)
      (progn (princ "\n[wsad] spec 为空，无法生成系统图。") nil)
    (progn
      (if (null pt) (setq pt '(0 -12000 0)))
      (setq r (@wsad:mep-draw-system spec pt))
      (setq r (append r (@wsad:mep-draw-table spec (list (+ (car pt) 16000.0) (cadr pt) 0.0))))
      r)))

(defun @wsad:ai-mep-drawing (spec plan-pt sys-pt tbl-pt / planres sysres tblres plan-ents)
  "AI 入口：一条命令生成“平面 + 系统图/设备表”，并回读拓扑。返回 alist：
plan/system/table/topology/degraded/grid。"
  "alist / nil"
  "(@wsad:ai-mep-drawing (@wsad:ai-demo-spec) '(0 0 0) '(0 -12000 0) '(16000 0 0))"
  (if (null spec)
      (progn (princ "\n[wsad] spec 为空，无法生成机电施工图。") nil)
    (progn
      (if (null plan-pt) (setq plan-pt '(0 0 0)))
      (if (null sys-pt) (setq sys-pt (list (car plan-pt) (- (cadr plan-pt) 12000.0) 0.0)))
      (if (null tbl-pt) (setq tbl-pt (list (+ (car sys-pt) 16000.0) (cadr sys-pt) 0.0)))
      (setq planres (@wsad:ai-mep-plan spec plan-pt)
            sysres (@wsad:mep-draw-system spec sys-pt)
            tblres (@wsad:mep-draw-table spec tbl-pt)
            plan-ents (@wsad:mep-opt planres "plan" nil))
      (list (cons "plan" plan-ents)
            (cons "system" (@wsad:mep-opt sysres "system" nil))
            (cons "table" (car tblres))
            (cons "table-meta" (cadr tblres))
            (cons "topology" (@wsad:ai-mep-topology plan-ents))
            (cons "degraded" (append (@wsad:mep-opt planres "degraded" nil)
                                     (@wsad:mep-opt sysres "degraded" nil)))
            (cons "grid" (@wsad:mep-opt planres "grid" nil))))))

(defun @wsad:ai-mep-topology (sel / ents ed xd vals typ out nodes edges grids
                              snodes sedges e rec disc proj i)
  "AI 入口：回读当前图中 AT_MEP 拓扑关系（NODE/EDGE/GRID，含系统图副本）。
sel 为 nil=全图或 ename 列表/选择集；返回 alist：
schema/discipline/nodes/edges/connections/grids/system_nodes/system_edges。"
  "alist / nil"
  "(@wsad:ai-mep-topology nil)"
  (vl-load-com)
  (if (null sel)
      (setq ents (pickset:to-list (ssget "_X")))
    (setq ents (@wsad:mep-sel-list sel)))
  (setq nodes nil edges nil grids nil snodes nil sedges nil)
  (foreach e ents
    (setq vals (@wsad:mep-get-xdata e))
    (if vals
        (progn
          (setq typ (car vals))
          (cond
            ((= typ "GRID")
             (setq grids (cons (list (cons "discipline" (nth 1 vals))
                                     (cons "project" (nth 2 vals))
                                     (cons "id" (nth 3 vals))
                                     (cons "origin" (list (@wsad:mep-num (nth 4 vals) 0.0)
                                                          (@wsad:mep-num (nth 5 vals) 0.0)))
                                     (cons "x" (@wsad:mep-split (nth 6 vals) ","))
                                     (cons "y" (@wsad:mep-split (nth 7 vals) ","))
                                     (cons "handle" (cdr (assoc 5 (entget e)))))
                               grids)))
            ((= typ "NODE")
             (setq nodes (cons (list (cons "id" (nth 1 vals))
                                     (cons "type" (nth 2 vals))
                                     (cons "name" (nth 3 vals))
                                     (cons "model" (nth 4 vals))
                                     (cons "system" (nth 5 vals))
                                     (cons "qty" (@wsad:mep-num (nth 6 vals) 1.0))
                                     (cons "floor" (@wsad:mep-num (nth 7 vals) 1.0))
                                     (cons "x" (@wsad:mep-num (nth 8 vals) 0.0))
                                     (cons "y" (@wsad:mep-num (nth 9 vals) 0.0))
                                     (cons "handle" (cdr (assoc 5 (entget e)))))
                               nodes)))
            ((= typ "EDGE")
             (setq edges (cons (list (cons "id" (nth 1 vals))
                                     (cons "type" (nth 2 vals))
                                     (cons "system" (nth 3 vals))
                                     (cons "from" (nth 4 vals))
                                     (cons "to" (nth 5 vals))
                                     (cons "size" (nth 6 vals))
                                     (cons "length" (@wsad:mep-num (nth 7 vals) 0.0))
                                     (cons "handle" (cdr (assoc 5 (entget e)))))
                               edges)))
            ((= typ "SNODE")
             (setq snodes (cons (list (cons "id" (nth 1 vals))
                                      (cons "type" (nth 2 vals))
                                      (cons "name" (nth 3 vals))
                                      (cons "floor" (@wsad:mep-num (nth 7 vals) 1.0)))
                                snodes)))
            ((= typ "SEDGE")
             (setq sedges (cons (list (cons "id" (nth 1 vals))
                                      (cons "from" (nth 4 vals))
                                      (cons "to" (nth 5 vals)))
                                sedges)))))))
  (setq disc nil)
  (if grids (setq disc (cdr (assoc "discipline" (car grids)))))
  (list (cons "schema" "atlisp.mep-topology.v1")
        (cons "discipline" disc)
        (cons "nodes" (reverse nodes))
        (cons "edges" (reverse edges))
        (cons "connections"
              (mapcar '(lambda (r) (cons (cdr (assoc "from" r)) (cdr (assoc "to" r))))
                      (reverse edges)))
        (cons "grids" (reverse grids))
        (cons "system_nodes" (reverse snodes))
        (cons "system_edges" (reverse sedges))))

(defun @wsad:ai-mep-grid-check (expected / ss ents vals out rec ok mism ro re)
  "AI 入口：检查全图各专业平面写出的 GRID 是否一致。
expected 为 nil 时以第一条 GRID 为基准；否则为 grid alist（origin/x/y）。
返回 alist：ok/count/grids/mismatches。未找到 GRID 时 ok=nil。"
  "alist"
  "(@wsad:ai-mep-grid-check nil)"
  (setq ss (ssget "_X"))
  (setq ents (if ss (pickset:to-list ss) nil)
        out nil)
  (foreach e ents
    (setq vals (@wsad:mep-get-xdata e))
    (if (and vals (= (car vals) "GRID"))
        (setq out (cons (list (cons "discipline" (nth 1 vals))
                              (cons "project" (nth 2 vals))
                              (cons "id" (nth 3 vals))
                              (cons "origin" (list (@wsad:mep-num (nth 4 vals) 0.0)
                                                   (@wsad:mep-num (nth 5 vals) 0.0)))
                              (cons "x" (nth 6 vals))
                              (cons "y" (nth 7 vals)))
                        out))))
  (setq out (reverse out))
  (if (null out)
      (list (cons "ok" nil) (cons "count" 0) (cons "grids" nil)
            (cons "mismatches" (list "未找到 GRID 记录")))
    (progn
      (if expected
          (setq rec (list (cons "origin" (@wsad:mep-opt expected "origin" '(0 0)))
                          (cons "x" (@wsad:mep-join-nums (@wsad:mep-opt expected "x" '(3600 3600))))
                          (cons "y" (@wsad:mep-join-nums (@wsad:mep-opt expected "y" '(3300 3300))))))
        (setq rec (car out)))
      (setq ok (quote T) mism nil)
      (foreach r out
        (setq ro (cdr (assoc "origin" r))
              re (cdr (assoc "origin" rec)))
        (if (and (stringp (car re)) (numberp (cadr re)))
            (setq re (list (@wsad:mep-num (car re) 0.0) (@wsad:mep-num (cadr re) 0.0))))
        (if (or (not (equal ro re 0.001))
                (/= (cdr (assoc "x" r))
                    (if (stringp (cdr (assoc "x" rec)))
                        (cdr (assoc "x" rec))
                      (@wsad:mep-join-nums (cdr (assoc "x" rec)))))
                (/= (cdr (assoc "y" r))
                    (if (stringp (cdr (assoc "y" rec)))
                        (cdr (assoc "y" rec))
                      (@wsad:mep-join-nums (cdr (assoc "y" rec))))))
            (setq ok nil
                  mism (cons (cdr (assoc "discipline" r)) mism))))
      (list (cons "ok" ok) (cons "count" (length out))
            (cons "grids" out) (cons "mismatches" (reverse mism))))))

(defun @wsad:ai-mep-selftest (/ spec res topo grid n m ok)
  "AI 自测：生成给排水平面+系统图+设备表，回读拓扑并校验轴网，最后清理图元。"
  "alist"
  "(@wsad:ai-mep-selftest)"
  (setq spec (@wsad:ai-demo-spec)
        res (@wsad:ai-mep-drawing spec '(0 0 0) '(0 -12000 0) '(16000 0 0))
        topo (cdr (assoc "topology" res))
        n (length (cdr (assoc "nodes" topo)))
        m (length (cdr (assoc "edges" topo)))
        grid (@wsad:ai-mep-grid-check nil)
        ok (and (= n 6) (= m 5) (cdr (assoc "ok" grid))))
  (foreach key '("plan" "system" "table")
    (foreach e (cdr (assoc key res))
      (if (and e (entget e)) (vl-catch-all-apply 'entdel (list e)))))
  (list (cons "ok" (if ok (quote T) nil))
        (cons "nodes" n) (cons "edges" m)
        (cons "grid_ok" (cdr (assoc "ok" grid)))
        (cons "degraded" (cdr (assoc "degraded" res)))))

(princ)

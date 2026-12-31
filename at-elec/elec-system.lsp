;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-elec/elec-system.lsp — 电气系统图 + 回路连接关系 XDATA 回读
;; XDATA 应用名 AT_MEP，与 at-wsad/at-hvac 的 MEP 拓扑协议兼容：
;;   NODE|id|type|name|model|system|qty|floor|x|y
;;   EDGE|id|type|system|from|to|size|length
;; 无交互 AI 入口：@elec:ai-system-from-rows / ai-system-diagram /
;;   ai-mep-topology / ai-mep-selftest
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null layer:make) (require 'layer:*))

(defun @elec:sys-sel-list (sel)
  "把选择集/ename/ename 表统一成 ename 表。"
  "ename 表 / nil"
  "(@elec:sys-sel-list (ssget))"
  (cond
    ((null sel) nil)
    ((and p:picksetp (p:picksetp sel)) (pickset:to-list sel))
    ((and p:enamep (p:enamep sel)) (list sel))
    ((listp sel) sel)
    (T nil)))

(defun @elec:sys-str (v)
  "值转字符串并清理 XDATA 分隔符 |。"
  "字符串"
  "(@elec:sys-str 1)"
  (cond
    ((null v) "")
    ((stringp v) (vl-string-translate "|" "/" v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    (T (vl-string-translate "|" "/" (vl-princ-to-string v)))))

(defun @elec:sys-ensure-layer (name color / r)
  "确保图层存在并返回图层名。"
  "字符串"
  "(@elec:sys-ensure-layer \"ELEC-SYSTEM\" 4)"
  (setq name (if (and (stringp name) (/= name "")) name "0"))
  (if (null layer:make) (vl-catch-all-apply 'require (list 'layer:*)))
  (if (not (tblsearch "LAYER" name))
      (setq r (vl-catch-all-apply 'layer:make (list name (if (numberp color) color 7) nil nil))))
  name)

(defun @elec:sys-regapp (/ r)
  "确保 AT_MEP XDATA 应用名已注册。"
  "T / nil"
  "(@elec:sys-regapp)"
  (if (null (tblsearch "APPID" "AT_MEP"))
      (setq r (vl-catch-all-apply 'regapp (list "AT_MEP"))))
  (if (tblsearch "APPID" "AT_MEP") (quote T) nil))

(defun @elec:sys-put-xdata (en vals / ed xd data)
  "写入 AT_MEP XDATA，返回 en 或 nil。"
  "ename / nil"
  "(@elec:sys-put-xdata e '(\"NODE\" \"N1\"))"
  (if (and en (entget en) (@elec:sys-regapp))
      (progn
        (setq data nil)
        (foreach v vals
          (setq data (cons (cons 1000 (@elec:sys-str v)) data)))
        (setq xd (list -3 (cons "AT_MEP" (reverse data)))
              ed (vl-remove-if (function (lambda (p) (= -3 (car p)))) (entget en)))
        (if (entmod (append ed (list xd)))
            (progn (entupd en) en)
          nil))
    nil))

(defun @elec:sys-get-xdata (en / ed xd rest out)
  "读取 AT_MEP XDATA，返回字符串表或 nil。"
  "字符串表 / nil"
  "(@elec:sys-get-xdata e)"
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

(defun @elec:sys-make-line (p1 p2 lay / e)
  "创建 LINE 图元。"
  "ename / nil"
  "(@elec:sys-make-line '(0 0 0) '(100 0 0) \"ELEC-SYSTEM\")"
  (@elec:sys-ensure-layer lay 4)
  (setq e (entmakex (list (cons 0 "LINE") (cons 8 lay)
                          (cons 10 (list (float (car p1)) (float (cadr p1)) 0.0))
                          (cons 11 (list (float (car p2)) (float (cadr p2)) 0.0)))))
  e)

(defun @elec:sys-make-circle (pt r lay / e)
  "创建 CIRCLE 图元。"
  "ename / nil"
  "(@elec:sys-make-circle '(0 0 0) 250 \"ELEC-SYSTEM\")"
  (@elec:sys-ensure-layer lay 4)
  (setq e (entmakex (list (cons 0 "CIRCLE") (cons 8 lay)
                          (cons 10 (list (float (car pt)) (float (cadr pt)) 0.0))
                          (cons 40 (float r)))))
  e)

(defun @elec:sys-make-text (txt pt h lay / e)
  "创建 TEXT 图元。"
  "ename / nil"
  "(@elec:sys-make-text \"WL-01\" '(0 0 0) 250 \"ELEC-SYSTEM\")"
  (@elec:sys-ensure-layer lay 4)
  (setq e (entmakex (list (cons 0 "TEXT") (cons 8 lay)
                          (cons 10 (list (float (car pt)) (float (cadr pt)) 0.0))
                          (cons 40 h)
                          (cons 1 (if (stringp txt) txt (vl-princ-to-string txt))))))
  e)

(defun @elec:sys-row (row key / v)
  "读取行 alist 字段为去空白字符串。"
  "字符串"
  "(@elec:sys-row row \"回路号\")"
  (setq v (cdr (assoc key row)))
  (if (stringp v) (vl-string-trim " \t" v)
    (if v (vl-princ-to-string v) "")))

(defun @elec:ai-system-from-rows (rows pt / px py ents root r i id dev model qty
                                  pw sys y en degraded seen)
  "AI 入口：由回路清单行表绘制电气系统图并写 AT_MEP 连接关系。
rows 为 @elec:ai-circuit-list 同结构 alist 表；pt 为系统图左上起点。
根节点为配电箱 PANEL，每个非空回路号生成一个分支节点及 PANEL->回路号 边。
返回 alist：diagram/degraded/nodes/edges。"
  "alist / nil"
  "(@elec:ai-system-from-rows rows '(0 0 0))"
  (if (null rows)
      (progn (princ "\n[elec] 回路行为空，无法生成系统图。") nil)
    (progn
      (if (null pt) (setq pt '(0 0 0)))
      (setq px (float (car pt)) py (float (cadr pt))
            sys "ELEC" ents nil degraded nil i 0 seen nil)
      ;; 根节点配电箱
      (setq en (@elec:sys-make-circle pt 350.0 "ELEC-SYSTEM"))
      (if en
          (progn
            (@elec:sys-put-xdata en (list "NODE" "PANEL" "PANEL" "配电箱" "AL"
                                          sys "1" "1" px py))
            (setq ents (cons en ents))
            (setq en (@elec:sys-make-text "配电箱" (list (+ px 450.0) py 0.0) 260.0 "ELEC-SYSTEM"))
            (if en (setq ents (cons en ents)))))
      (foreach r rows
        (setq id (@elec:sys-row r "回路号")
              dev (@elec:sys-row r "设备")
              model (@elec:sys-row r "型号")
              qty (@elec:sys-row r "数量")
              pw (@elec:sys-row r "功率"))
        (if (= id "")
            (setq degraded (cons (list (cons "code" "MISSING_CIRCUIT_ID")
                                       (cons "target" dev)
                                       (cons "message" "回路号为空，未生成系统图分支"))
                                 degraded))
          (if (member id seen)
              (setq degraded (cons (list (cons "code" "DUPLICATE_CIRCUIT")
                                         (cons "target" id)
                                         (cons "message" "回路号重复，仅保留首个分支"))
                                   degraded))
            (progn
              (setq seen (cons id seen)
                    i (1+ i)
                    y (- py (* i 1500.0)))
              (setq en (@elec:sys-make-line pt (list px y 0.0) "ELEC-SYSTEM"))
              (if en
                  (progn
                    (@elec:sys-put-xdata en (list "EDGE" (strcat "E-" id) "CABLE" sys
                                                  "PANEL" id "" "0"))
                    (setq ents (cons en ents))))
              (setq en (@elec:sys-make-circle (list px y 0.0) 220.0 "ELEC-SYSTEM"))
              (if en
                  (progn
                    (@elec:sys-put-xdata en (list "NODE" id "CIRCUIT" dev model sys
                                                  (if (= qty "") "1" qty) "1" px y))
                    (setq ents (cons en ents))))
              (setq en (@elec:sys-make-text (strcat id " " dev)
                                            (list (+ px 350.0) y 0.0)
                                            230.0 "ELEC-SYSTEM"))
              (if en (setq ents (cons en ents)))
              (setq en (@elec:sys-make-text (strcat "功率:" pw "W")
                                            (list (+ px 2800.0) y 0.0)
                                            200.0 "ELEC-SYSTEM"))
              (if en (setq ents (cons en ents)))))))
      (list (cons "diagram" (reverse ents))
            (cons "degraded" (reverse degraded))
            (cons "nodes" (1+ i))
            (cons "edges" i)))))

(defun @elec:ai-system-diagram (sel pt / rows)
  "AI 入口：扫描设备/回路线生成电气系统图（配电箱→回路分支）并写连接关系。
返回 alist（diagram/degraded/nodes/edges）；无回路数据返回 nil。"
  "alist / nil"
  "(@elec:ai-system-diagram nil '(0 0 0))"
  (setq rows (@elec:ai-circuit-list sel))
  (if (null rows)
      (progn (princ "\n[elec] 未找到回路数据，无法生成系统图。") nil)
    (@elec:ai-system-from-rows rows pt)))

(defun @elec:ai-mep-topology (sel / ents vals typ out nodes edges conns)
  "AI 入口：回读电气系统图写出的 NODE/EDGE 连接关系。
返回 alist：schema/nodes/edges/connections。"
  "alist / nil"
  "(@elec:ai-mep-topology nil)"
  (if (null sel)
      (setq ents (pickset:to-list (ssget "_X")))
    (setq ents (@elec:sys-sel-list sel)))
  (setq nodes nil edges nil conns nil)
  (foreach en ents
    (setq vals (@elec:sys-get-xdata en))
    (if vals
        (cond
          ((= (car vals) "NODE")
           (setq nodes (cons (list (cons "id" (nth 1 vals))
                                   (cons "type" (nth 2 vals))
                                   (cons "name" (nth 3 vals))
                                   (cons "model" (nth 4 vals))
                                   (cons "system" (nth 5 vals))
                                   (cons "qty" (nth 6 vals))
                                   (cons "handle" (cdr (assoc 5 (entget en)))))
                             nodes)))
          ((= (car vals) "EDGE")
           (setq edges (cons (list (cons "id" (nth 1 vals))
                                   (cons "type" (nth 2 vals))
                                   (cons "system" (nth 3 vals))
                                   (cons "from" (nth 4 vals))
                                   (cons "to" (nth 5 vals))
                                   (cons "handle" (cdr (assoc 5 (entget en)))))
                             edges))
           (setq conns (cons (cons (nth 4 vals) (nth 5 vals)) conns))))))
  (list (cons "schema" "atlisp.mep-topology.v1")
        (cons "discipline" "elec")
        (cons "nodes" (reverse nodes))
        (cons "edges" (reverse edges))
        (cons "connections" (reverse conns))))

(defun @elec:ai-mep-selftest (/ rows res topo n m ok)
  "AI 自测：由最小回流行生成系统图并回读连接关系，最后清理图元。"
  "alist"
  "(@elec:ai-mep-selftest)"
  (setq rows (list
              (list (cons "回路号" "WL-01") (cons "设备" "灯具")
                    (cons "型号" "LED-18W") (cons "数量" 4) (cons "功率" 72.0))
              (list (cons "回路号" "WL-02") (cons "设备" "插座")
                    (cons "型号" "SOCKET") (cons "数量" 3) (cons "功率" 300.0))))
  (setq res (@elec:ai-system-from-rows rows '(0 0 0))
        topo (@elec:ai-mep-topology nil)
        n (length (cdr (assoc "nodes" topo)))
        m (length (cdr (assoc "edges" topo)))
        ok (and (= n 3) (= m 2) (= (length (cdr (assoc "connections" topo))) 2)))
  (foreach e (cdr (assoc "diagram" res))
    (if (and e (entget e)) (vl-catch-all-apply 'entdel (list e))))
  (list (cons "ok" (if ok (quote T) nil))
        (cons "nodes" n) (cons "edges" m)
        (cons "degraded" (cdr (assoc "degraded" res)))))

(princ)

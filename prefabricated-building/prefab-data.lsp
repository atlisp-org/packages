;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; prefabricated-building/prefab-data.lsp — 装配式构件 BOM / 生产状态 / 导出
;; schema: atlisp.prefab.v1；依赖 base（block:get-attributes 懒加载）。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@prefab:block-rules
                 "PC-WALL*:墙板;PC-SLAB*:叠合板;PC-STAIR*:楼梯;PC-BEAM*:梁;PC-COLUMN*:柱;PC-BALCONY*:阳台板;*预制*:预制构件"
                 "构件块名规则：模式:类型，分号分隔")
(@:define-config '@prefab:attr-aliases
                 "id=编号,ID,构件编号,构件号;type=类型,TYPE;spec=规格,型号,SPEC;floor=楼层,FLOOR;zone=区域,分区,ZONE;volume=体积,VOLUME;weight=重量,WEIGHT;qty=数量,QTY;status=状态,STATUS"
                 "构件属性别名：字段=别名1,别名2;...")
(@:define-config '@prefab:status-values "待产;在生产;已检;入库;发运"
                 "允许的生产状态，分号分隔")
(@:define-config '@prefab:regapp "AT-PREFAB" "构件状态写入的 XData 应用名")

;; ---------- 通用辅助 ----------

(defun prefab:--split (s sep / res cur pos n)
  "按分隔字符串拆分字符串。"
  "字符串列表"
  "(prefab:--split \"a;b\" \";\")"
  (setq s (if (stringp s) s "")
        n (strlen sep)
        res nil)
  (if (= n 0)
      (list s)
      (progn
        (while (setq pos (vl-string-search sep s))
          (setq cur (substr s 1 pos))
          (if (/= cur "") (setq res (cons cur res)))
          (setq s (substr s (+ pos n 1))))
        (if (/= s "") (setq res (cons s res)))
        (reverse res))))

(defun prefab:--wild-p (str pat / s p i j star match n m ch pc ok)
  "大小写不敏感通配符匹配（*?）。"
  "T 或 nil"
  "(prefab:--wild-p \"PC-WALL-A\" \"PC-WALL*\")"
  (setq s (strcase (if (eq 'str (type str)) str ""))
        p (strcase (if (eq 'str (type pat)) pat ""))
        i 1 j 1 star 0 match 0 n (strlen s) m (strlen p) ok T)
  (while (and ok (<= i n))
    (setq ch (substr s i 1)
          pc (if (<= j m) (substr p j 1) ""))
    (cond
      ((and (<= j m) (or (= pc "?") (= pc ch)))
       (setq i (1+ i) j (1+ j)))
      ((and (<= j m) (= pc "*"))
       (setq star j match i j (1+ j)))
      ((> star 0)
       (setq match (1+ match) i match j (1+ star)))
      (t (setq ok nil))))
  (while (and ok (<= j m) (= (substr p j 1) "*"))
    (setq j (1+ j)))
  (if (and ok (> j m)) T nil))

(defun prefab:--rules (/ cfg res txt pos pat typ)
  "解析 @prefab:block-rules 为 ((模式 . 类型) ...)。"
  "alist"
  "(prefab:--rules)"
  (setq cfg (@:get-config '@prefab:block-rules))
  (if (or (null cfg) (= cfg ""))
      (setq cfg "PC-WALL*:墙板;PC-SLAB*:叠合板;PC-STAIR*:楼梯;PC-BEAM*:梁;PC-COLUMN*:柱;PC-BALCONY*:阳台板;*预制*:预制构件"))
  (foreach txt (prefab:--split cfg ";")
    (setq pos (vl-string-search ":" txt))
    (if pos
        (setq pat (substr txt 1 pos)
              typ (substr txt (+ pos 2)))
        (setq pat txt typ "构件"))
    (setq res (cons (cons pat typ) res)))
  (reverse res))

(defun prefab:--type-for (block-name rules / hit)
  "按规则匹配块名的构件类型；未命中返回 nil。"
  "字符串或 nil"
  "(prefab:--type-for \"PC-WALL-A\" (prefab:--rules))"
  (setq hit nil)
  (foreach r rules
    (if (and (null hit) (prefab:--wild-p block-name (car r)))
        (setq hit (cdr r))))
  hit)

(defun prefab:--attr-tab (/ cfg res txt pos key aliases)
  "解析 @prefab:attr-aliases 为 ((规范字段 别名...) ...)。"
  "alist"
  "(prefab:--attr-tab)"
  (setq cfg (@:get-config '@prefab:attr-aliases))
  (if (or (null cfg) (= cfg ""))
      (setq cfg "id=编号,ID,构件编号,构件号;type=类型,TYPE;spec=规格,型号,SPEC;floor=楼层,FLOOR;zone=区域,分区,ZONE;volume=体积,VOLUME;weight=重量,WEIGHT;qty=数量,QTY;status=状态,STATUS"))
  (foreach txt (prefab:--split cfg ";")
    (setq pos (vl-string-search "=" txt))
    (if pos
        (setq key (substr txt 1 pos)
              aliases (prefab:--split (substr txt (+ pos 2)) ","))
        (setq key txt aliases (list txt)))
    (setq res (cons (cons key aliases) res)))
  (reverse res))

(defun prefab:--attr-value (attrs field tab / aliases hit a res)
  "按规范字段名从属性 alist 取值（大小写不敏感别名匹配）。"
  "字符串或 nil"
  "(prefab:--attr-value '(("编号" . "PC-1")) \"id\" nil)"
  (setq aliases (cdr (assoc field tab))
        res nil)
  (foreach a aliases
    (if (null res)
        (foreach p attrs
          (if (and (null res) (stringp (car p))
                   (= (strcase (car p)) (strcase a)))
              (setq res (cdr p))))))
  res)

(defun prefab:--num (v / n)
  "属性值转实数；空/nil 转 0.0。"
  "实数"
  "(prefab:--num \"0.12\") => 0.12"
  (cond
    ((numberp v) (float v))
    ((and (stringp v) (> (strlen (vl-string-trim " " v)) 0))
     (setq n (atof v))
     (if (numberp n) n 0.0))
    (t 0.0)))

(defun prefab:--status-values (/ cfg res)
  "允许的生产状态列表。"
  "字符串列表"
  "(prefab:--status-values)"
  (setq cfg (@:get-config '@prefab:status-values))
  (if (or (null cfg) (= cfg ""))
      (setq cfg "待产;在生产;已检;入库;发运"))
  (foreach x (prefab:--split cfg ";")
    (setq res (cons x res)))
  (reverse res))

(defun prefab:--default-status (/ vals)
  "默认生产状态（状态列表第一项）。"
  "字符串"
  "(prefab:--default-status)"
  (setq vals (prefab:--status-values))
  (if vals (car vals) "待产"))

(defun prefab:--sel-ents (sel / res i n)
  "nil=全图 INSERT/选择集/ename/ename 列表 → ename 列表。"
  "ename 列表"
  "(prefab:--sel-ents nil)"
  (cond
    ((null sel)
     (setq sel (ssget "_X" '((0 . "INSERT")))))
    ((eq 'ename (type sel)) (setq sel (list sel)))
    ((listp sel) (setq res sel)))
  (if (and sel (eq 'pickset (type sel)))
      (progn
        (setq i 0 n (sslength sel) res nil)
        (while (< i n)
          (setq res (cons (ssname sel i) res) i (1+ i)))
        (setq res (reverse res))))
  res)

(defun prefab:--attrs (en / res)
  "读取 INSERT 属性 alist（懒加载 block:get-attributes）。"
  "alist 或 nil"
  "(prefab:--attrs (car (entsel)))"
  (if (null block:get-attributes) (require 'block:*))
  (setq res (vl-catch-all-apply 'block:get-attributes (list en)))
  (if (or (vl-catch-all-error-p res) (null res)) nil res))

(defun prefab:--regapp-name (/ r)
  "当前 XData 应用名。"
  "字符串"
  "(prefab:--regapp-name)"
  (setq r (@:get-config '@prefab:regapp))
  (if (or (null r) (not (stringp r)) (= r "")) "AT-PREFAB" r))

(defun prefab:--xdata-set (en id status / app ed new)
  "把构件编号/生产状态写入 XData，返回 T/nil。"
  "T 或 nil"
  "(prefab:--xdata-set en \"PC-W-001\" \"在生产\")"
  (setq app (prefab:--regapp-name))
  (vl-catch-all-apply 'regapp (list app))
  (setq ed (vl-remove-if '(lambda (x) (= -3 (car x))) (entget en)))
  (setq new (list -3 (cons app (list (cons 1000 (if id id ""))
                                     (cons 1000 (if status status ""))))))
  (if (entmod (append ed (list new)))
      (progn (entupd en) T)
      nil))

(defun prefab:--xdata-get (en / app ed xd items)
  "读取 XData 中的 (编号 状态)；无则 nil。"
  "list 或 nil"
  "(prefab:--xdata-get en)"
  (setq app (prefab:--regapp-name)
        ed (entget en (list app))
        xd (cdr (assoc -3 ed)))
  (if xd
      (progn
        (setq items (cdr (assoc app xd)))
        (if items
            (list (if (nth 0 items) (cdr (nth 0 items)) nil)
                  (if (nth 1 items) (cdr (nth 1 items)) nil))
            nil))
      nil))

(defun prefab:--pad2 (n)
  "两位数补零。"
  "字符串"
  "(prefab:--pad2 3)"
  (if (< n 10) (strcat "0" (itoa n)) (itoa n)))

(defun prefab:--timestamp (/ c d tm)
  "本地时间 ISO 8601 字符串。"
  "字符串"
  "(prefab:--timestamp)"
  (setq c (getvar "CDATE") d (fix c) tm (fix (* (- c d) 1000000)))
  (strcat (itoa (/ d 10000)) "-" (prefab:--pad2 (rem (/ d 100) 100)) "-"
          (prefab:--pad2 (rem d 100)) "T" (prefab:--pad2 (/ tm 10000)) ":"
          (prefab:--pad2 (rem (/ tm 100) 100)) ":" (prefab:--pad2 (rem tm 100))))

(defun prefab:--open-write (path / fp)
  "以 UTF-8 写打开文件；失败回退默认编码。"
  "文件对象或 nil"
  "(prefab:--open-write \"d:/out/a.json\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil fp))

(defun prefab:--json-esc (s / out i n ch c)
  "JSON 字符串转义（含引号）。"
  "字符串"
  "(prefab:--json-esc \"a\\\"b\")"
  (setq out "\"" n (strlen s) i 1)
  (while (<= i n)
    (setq ch (substr s i 1) c (ascii ch))
    (setq out (strcat out (cond ((= c 34) "\\\"") ((= c 92) "\\\\")
                                ((= c 10) "\\n") ((= c 13) "\\r")
                                ((= c 9) "\\t") (t ch))))
    (setq i (1+ i)))
  (strcat out "\""))

(defun prefab:--json-alist-p (v / ok p)
  "字符串键 alist 判断。"
  "T 或 nil"
  "(prefab:--json-alist-p '((\"a\" . 1)))"
  (setq ok (and (listp v) (vl-consp v) (vl-consp (car v))))
  (if ok
      (foreach p v
        (if (not (and (vl-consp p) (stringp (car p)))) (setq ok nil))))
  ok)

(defun prefab:--json-encode (v / out)
  "极简 JSON 编码。"
  "字符串"
  "(prefab:--json-encode '((\"a\" . 1)))"
  (cond
    ((null v) "null")
    ((= 'str (type v)) (prefab:--json-esc v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    ((= 'sym (type v)) (prefab:--json-esc (vl-symbol-name v)))
    ((listp v)
     (if (prefab:--json-alist-p v)
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out (if (= out "") "" ",")
                               (prefab:--json-esc (car p)) ":"
                               (prefab:--json-encode (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",")
                               (prefab:--json-encode x))))
           (strcat "[" out "]"))))
    (t "null")))

(defun prefab:--csv-cell (v / s)
  "CSV 单元格（含逗号/引号时加引号）。"
  "字符串"
  "(prefab:--csv-cell \"a,b\")"
  (setq s (cond ((null v) "")
                ((stringp v) v)
                ((numberp v) (rtos v 2 4))
                (t (vl-princ-to-string v))))
  (if (or (vl-string-search "," s) (vl-string-search "\"" s)
          (vl-string-search "\n" s))
      (strcat "\"" (vl-string-translate "\"" "\"\"" s) "\"")
      s))

;; ---------- 构件 BOM ----------

(defun prefab:--component-row (en rules tab statuses / block typ attrs id row status xd qv)
  "读取单个 INSERT 构件行；非构件返回 nil。"
  "alist 或 nil"
  "(prefab:--component-row (car (entsel)) nil nil nil)"
  (if (and (entget en) (= "INSERT" (cdr (assoc 0 (entget en)))))
      (progn
        (setq block (cdr (assoc 2 (entget en)))
              typ (prefab:--type-for block rules))
        (if typ
            (progn
              (setq attrs (prefab:--attrs en)
                    id (prefab:--attr-value attrs "id" tab))
              (if (or (null id) (= id ""))
                  (setq id (strcat block "-" (cdr (assoc 5 (entget en))))))
              (if (or (null typ) (= typ ""))
                  (setq typ (prefab:--attr-value attrs "type" tab)))
              (if (or (null typ) (= typ "")) (setq typ "构件"))
              (setq status (prefab:--attr-value attrs "status" tab)
                    xd (prefab:--xdata-get en))
              (if (and xd (nth 1 xd) (/= (nth 1 xd) ""))
                  (setq status (nth 1 xd)))
              (if (or (null status) (= status ""))
                  (setq status (if statuses (car statuses) "待产")))
              (setq qv (prefab:--num (prefab:--attr-value attrs "qty" tab)))
              (if (<= qv 0.0) (setq qv 1.0))
              (if (= qv (fix qv)) (setq qv (fix qv)))
              (setq row
                    (list (cons "id" id)
                          (cons "type" typ)
                          (cons "spec" (if (setq xd (prefab:--attr-value attrs "spec" tab)) xd ""))
                          (cons "floor" (if (setq xd (prefab:--attr-value attrs "floor" tab)) xd ""))
                          (cons "zone" (if (setq xd (prefab:--attr-value attrs "zone" tab)) xd ""))
                          (cons "qty" qv)
                          (cons "volume" (prefab:--num (prefab:--attr-value attrs "volume" tab)))
                          (cons "weight" (prefab:--num (prefab:--attr-value attrs "weight" tab)))
                          (cons "status" status)
                          (cons "handle" (cdr (assoc 5 (entget en))))))
              row)))
      nil))

(defun prefab:--bom-rows (ss opts / ents rules tab statuses rows r seen dup idtab p hit)
  "构造 BOM 行与重复编号表。"
  "list (rows duplicates)"
  (setq ents (prefab:--sel-ents ss)
        rules (prefab:--rules)
        tab (prefab:--attr-tab)
        statuses (prefab:--status-values)
        rows nil
        seen nil)
  (foreach en ents
    (setq r (vl-catch-all-apply 'prefab:--component-row
                                (list en rules tab statuses)))
    (if (and r (not (vl-catch-all-error-p r)))
        (setq rows (cons r rows)
              seen (cons (list (cdr (assoc "id" r)) (cdr (assoc "handle" r))) seen))))
  (setq rows (reverse rows)
        seen (reverse seen)
        idtab nil
        dup nil)
  (foreach p seen
    (setq hit (assoc (car p) idtab))
    (if hit
        (setq idtab (subst (cons (car p) (append (cdr hit) (list (cadr p)))) hit idtab))
        (setq idtab (cons (cons (car p) (list (cadr p))) idtab))))
  (foreach p (reverse idtab)
    (if (> (length (cdr p)) 1)
        (setq dup (cons (list (cons "id" (car p))
                              (cons "count" (length (cdr p)))
                              (cons "handles" (cdr p)))
                        dup))))
  (list rows (reverse dup)))

(defun prefab:--bom-summary (rows / bytype qty vol wt hit r)
  "汇总 BOM 行。"
  "alist"
  "(prefab:--bom-summary nil)"
  (setq bytype nil qty 0 vol 0.0 wt 0.0)
  (foreach r rows
    (setq qty (+ qty (cdr (assoc "qty" r)))
          vol (+ vol (cdr (assoc "volume" r)))
          wt (+ wt (cdr (assoc "weight" r))))
    (setq hit (assoc (cdr (assoc "type" r)) bytype))
    (if hit
        (setq bytype (subst (cons (car hit) (1+ (cdr hit))) hit bytype))
        (setq bytype (cons (cons (cdr (assoc "type" r)) 1) bytype))))
  (list (cons "by-type"
              (mapcar '(lambda (p) (list (cons "type" (car p))
                                         (cons "count" (cdr p))))
                      (reverse bytype)))
        (cons "total-qty" qty)
        (cons "total-volume" vol)
        (cons "total-weight" wt)))

(defun prefabricated-building:ai-prefab-bom (ss opts / b rows dup res)
  "AI 入口：装配式构件 BOM（无交互）。
   ss: 选择集/nil=全图 INSERT/ename 列表；opts 可 nil（当前使用配置规则）。
   return: alist（schema atlisp.prefab.v1 / generated / count / rows / duplicates / summary）；
   无有效构件返回 nil。"
  "alist 或 nil"
  "(prefabricated-building:ai-prefab-bom nil nil)"
  (setq b (prefab:--bom-rows ss opts)
        rows (car b)
        dup (cadr b))
  (if (null rows)
      (progn (princ "\nprefabricated-building: 未找到构件（检查 @prefab:block-rules）。") nil)
      (list (cons "schema" "atlisp.prefab.v1")
            (cons "generated" (prefab:--timestamp))
            (cons "count" (length rows))
            (cons "rows" rows)
            (cons "duplicates" dup)
            (cons "summary" (prefab:--bom-summary rows)))))

;; ---------- 生产状态 ----------

(defun prefabricated-building:ai-prefab-status-set (sel status / ents ok r id)
  "AI 入口：批量设置构件生产状态（写 XData），返回更新数量；非法状态返回 nil。"
  "整数或 nil"
  "(prefabricated-building:ai-prefab-status-set (ssget) \"在生产\")"
  (if (or (null status) (not (stringp status))
          (not (member status (prefab:--status-values))))
      (progn (princ (strcat "\nprefabricated-building: 非法状态 " (if status status ""))) nil)
      (progn
        (setq ents (prefab:--sel-ents sel)
              ok 0)
        (foreach en ents
          (if (setq r (vl-catch-all-apply 'prefab:--component-row
                                          (list en (prefab:--rules)
                                                (prefab:--attr-tab)
                                                (prefab:--status-values))))
              (if (and r (not (vl-catch-all-error-p r)))
                  (progn
                    (setq id (cdr (assoc "id" r)))
                    (if (prefab:--xdata-set en id status)
                        (setq ok (1+ ok)))))))
        ok)))

(defun prefabricated-building:ai-prefab-status-get (sel / ents res r st xd)
  "AI 入口：读取构件生产状态，返回 ((handle id status) alist ...)。"
  "alist 列表"
  "(prefabricated-building:ai-prefab-status-get nil)"
  (setq ents (prefab:--sel-ents sel) res nil)
  (foreach en ents
    (if (setq r (vl-catch-all-apply 'prefab:--component-row
                                    (list en (prefab:--rules) (prefab:--attr-tab)
                                          (prefab:--status-values))))
        (if (and r (not (vl-catch-all-error-p r)))
            (progn
              (setq st (cdr (assoc "status" r)))
              (setq xd (prefab:--xdata-get en))
              (if (and xd (nth 1 xd) (/= (nth 1 xd) "")) (setq st (nth 1 xd)))
              (setq res (cons (list (cons "handle" (cdr (assoc "handle" r)))
                                    (cons "id" (cdr (assoc "id" r)))
                                    (cons "status" (if (or (null st) (= st ""))
                                                       (prefab:--default-status)
                                                       st)))
                              res))))))
  (reverse res))

;; ---------- 导出 ----------

(defun prefab:--export-csv (bom path / fp rows)
  "写 BOM CSV；成功返回路径。"
  "字符串或 nil"
  "(prefab:--export-csv (prefabricated-building:ai-prefab-bom nil nil) \"d:/a.csv\")"
  (setq fp (prefab:--open-write path))
  (if (null fp)
      (progn (princ (strcat "\nprefab: 无法写入 " path)) nil)
      (progn
        (write-line "构件编号,类型,规格,楼层,区域,数量,体积,重量,状态,句柄" fp)
        (foreach r (cdr (assoc "rows" bom))
          (write-line
           (prefab:--csv-cell-list
            (list (cdr (assoc "id" r))
                  (cdr (assoc "type" r))
                  (cdr (assoc "spec" r))
                  (cdr (assoc "floor" r))
                  (cdr (assoc "zone" r))
                  (cdr (assoc "qty" r))
                  (cdr (assoc "volume" r))
                  (cdr (assoc "weight" r))
                  (cdr (assoc "status" r))
                  (cdr (assoc "handle" r))))
           fp))
        (close fp)
        path)))

(defun prefab:--csv-cell-list (lst / s x)
  "列表按 CSV 单元格拼接。"
  "字符串"
  "(prefab:--csv-cell-list '(1 \"a\"))"
  (setq s "")
  (foreach x lst
    (setq s (strcat s (if (= s "") "" ",") (prefab:--csv-cell x))))
  s)

(defun prefabricated-building:ai-prefab-export (path opts / bom fp json)
  "AI 入口：导出构件 BOM 为 JSON/CSV（无交互），返回实际路径；失败返回 nil。
   path: 目标路径（.json / .csv；其他扩展名视为 JSON 并保留/补后缀）；
   opts: 可选 alist（可传 \"ss\" 选择集）。"
  "字符串或 nil"
  "(prefabricated-building:ai-prefab-export \"d:/out/prefab.json\" nil)"
  (if (or (null path) (not (stringp path)) (= path ""))
      (progn (princ "\nprefabricated-building: 路径无效。") nil)
      (progn
        (setq bom (prefabricated-building:ai-prefab-bom
                   (if (listp opts) (cdr (assoc "ss" opts)) nil) opts))
        (if (null bom)
            nil
            (if (= ".CSV" (strcase (if (vl-filename-extension path)
                                       (vl-filename-extension path) "")))
                (prefab:--export-csv bom path)
                (progn
                  (if (null (vl-filename-extension path))
                      (setq path (strcat path ".json")))
                  (setq fp (prefab:--open-write path))
                  (if (null fp)
                      (progn (princ (strcat "\nprefab: 无法写入 " path)) nil)
                      (progn
                        (write-line (prefab:--json-encode bom) fp)
                        (close fp)
                        path))))))))

;; ---------- 交互命令 ----------

(defun prefabricated-building:prefab-bom (/ ss res rows)
  "交互：选择构件（或回车全图）→ 打印 BOM 汇总。"
  "alist 或 nil"
  "(prefabricated-building:prefab-bom)"
  (setq ss (ssget '((0 . "INSERT"))))
  (setq res (prefabricated-building:ai-prefab-bom ss nil))
  (if res
      (progn
        (princ (strcat "\n构件 " (itoa (cdr (assoc "count" res))) " 个"
                       (if (cdr (assoc "duplicates" res)) "（存在重复编号）" "")))
        (setq rows (cdr (assoc "rows" res)))
        (foreach r rows
          (princ (strcat "\n  " (cdr (assoc "id" r)) " " (cdr (assoc "type" r))
                         " " (cdr (assoc "spec" r)) " x"
                         (itoa (cdr (assoc "qty" r))) " " (cdr (assoc "status" r)))))
        (princ (strcat "\n汇总：数量 " (itoa (cdr (assoc "total-qty"
                                                     (cdr (assoc "summary" res)))))
                       "，体积 " (rtos (cdr (assoc "total-volume" (cdr (assoc "summary" res)))) 2 3)
                       "，重量 " (rtos (cdr (assoc "total-weight" (cdr (assoc "summary" res)))) 2 3)))))
  res)

(defun prefabricated-building:prefab-status (/ sel st n)
  "交互：选择构件并设置生产状态。"
  "整数或 nil"
  "(prefabricated-building:prefab-status)"
  (setq sel (ssget '((0 . "INSERT"))))
  (setq st (getstring T (strcat "\n生产状态[" (string:from-list (prefab:--status-values) "/") "]: ")))
  (setq n (prefabricated-building:ai-prefab-status-set sel st))
  (if n (princ (strcat "\n已更新 " (itoa n) " 个构件状态。"))
      (princ "\n未更新（状态非法或无匹配构件）。"))
  n)

(princ)

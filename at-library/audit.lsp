;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 图块合规审查（ATLIB-CHECK）：扫描当前图纸的块参照，对照在线图库与标准节点库，
;; 标出标准节点候选 / 图库符号 / 未入库（未知）图块并给出替换建议；
;; 支持一键把旧块参照替换为标准节点或图库符号。
;;
;; 与网页「质量 → 合规 / 一致性审查」对应：
;;   - CAD 内审查的是「当前图纸里实际用了哪些块」
;;   - 网页里审查的是「某个名字/ID 是否在图库、是否标准节点候选」
;;
;; 标准节点均为 standard-candidate（依据参考图重绘/整理，不含原图签、署名与项目
;; 坐标），正式用于施工前须项目专业负责人按现行规范及地方要求复核。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'library:*)

;; 未知图块最多给几条图库搜索建议
(setq *at-library:audit-max-suggest* 3)

(defun at-library:--std-node-ids (/ f)
  "标准节点 ID 列表：优先 *std-catalog*（std-details 已加载时），否则从本地包目录
直接 load std-catalog.lsp（不经包管理器，避免弹窗/联网）；都没有返回 nil。"
  (if (not (boundp '*std-catalog*))
      (progn
        (setq f (or (findfile "packages/std-details/std-catalog.lsp")
                    (and (boundp '@::*prefix*)
                         (findfile (strcat @::*prefix* "packages/std-details/std-catalog.lsp")))))
        (if (and f (not (vl-catch-all-error-p (vl-catch-all-apply 'load (list f)))))
            T)))
  (if (boundp '*std-catalog*)
      (mapcar 'car *std-catalog*)))

(defun at-library:--node-id-shape-p (tok / n i c hyphens ok)
  "判断字符串是否像标准节点 ID：大写字母/数字/连字符，≥2 个连字符，末段 3 位数字。"
  (setq n (strlen tok) i 1 hyphens 0 ok (>= n 9))
  (while (and ok (<= i n))
    (setq c (ascii (substr tok i 1)))
    (cond
      ((= c 45)
       (if (= i 1) (setq ok nil) (setq hyphens (1+ hyphens))))
      ((or (and (>= c 65) (<= c 90)) (and (>= c 48) (<= c 57))) T)
      (t (setq ok nil)))
    (setq i (1+ i)))
  (and ok (>= hyphens 2)
       (= (substr tok (- n 3) 1) "-")
       (>= (ascii (substr tok (- n 2) 1)) 48) (<= (ascii (substr tok (- n 2) 1)) 57)
       (>= (ascii (substr tok (- n 1) 1)) 48) (<= (ascii (substr tok (- n 1) 1)) 57)
       (>= (ascii (substr tok n 1)) 48) (<= (ascii (substr tok n 1)) 57)))

(defun at-library:--node-id-token (s / n i start c tok out)
  "从字符串中提取像标准节点 ID 的片段（*std-catalog* 不可用时的后备识别）。
示例：(at-library:--node-id-token \"园林-通用做法-PAV-TPZ-PED-001 人行透水砖铺装构造\")"
  (setq n (strlen s) i 1 out nil)
  (while (and (<= i n) (null out))
    (setq c (ascii (substr s i 1)))
    (if (and (>= c 65) (<= c 90))
        (progn
          (setq start i)
          (while (and (<= i n)
                      (setq c (ascii (substr s i 1)))
                      (or (and (>= c 65) (<= c 90))
                          (and (>= c 48) (<= c 57))
                          (= c 45)))
            (setq i (1+ i)))
          (setq tok (substr s start (1- i)))
          (if (at-library:--node-id-shape-p tok) (setq out tok)))
      (setq i (1+ i))))
  out)

(defun at-library:--find-std-node (block-name / ids up hit)
  "块名里包含的标准节点 ID；不是标准节点返回 nil。
示例：(at-library:--find-std-node \"园林-通用做法-PAV-TPZ-PED-001 人行透水砖铺装构造\")"
  (setq ids (at-library:--std-node-ids)
        up (strcase block-name))
  (foreach id ids
    (if (and (null hit) (vl-string-search (strcase id) up))
        (setq hit id)))
  (if (null hit) (setq hit (at-library:--node-id-token up)))
  hit)

(defun at-library:--insert-counts (/ ss i e name tbl hit)
  "当前图纸所有块参照（INSERT）的块名计数 alist：((块名 . 数量) ...)。"
  (setq ss (ssget "_X" '((0 . "INSERT")))
        i 0
        tbl nil)
  (if ss
      (while (< i (sslength ss))
        (setq e (ssname ss i)
              name (cdr (assoc 2 (entget e))))
        (if (and name (/= name ""))
            (if (setq hit (assoc name tbl))
                (setq tbl (subst (cons name (1+ (cdr hit))) hit tbl))
              (setq tbl (cons (cons name 1) tbl))))
        (setq i (1+ i))))
  (reverse tbl))

(defun at-library:--local-rows (/ f)
  "仅读取本地图库索引缓存（不联网更新）；未缓存返回 nil。"
  "行表或 nil"
  "(at-library:--local-rows)"
  (if (and (boundp '*library:rows*) *library:rows*)
      *library:rows*
      (progn
        (setq f (library:index-file))
        (if (and f (findfile f))
            (progn
              (library:--load-file f)
              (if (boundp '*library:rows*) *library:rows*))
            nil))))

(defun at-library:--local-search (kw limit / rows qlow res pair item n)
  "在已缓存的本地图库索引中按关键字检索（不触发联网更新）。"
  "alist 列表"
  "(at-library:--local-search \"门\" 3)"
  (setq rows (at-library:--local-rows)
        qlow (vl-string-trim " \t" (strcase (if kw kw "") T))
        res nil n 0)
  (foreach pair rows
    (if (< n limit)
        (if (vl-string-search qlow (car pair))
            (progn
              (setq item (library:--parse (cdr pair))
                    res (cons item res)
                    n (1+ n))))))
  (reverse res))

(defun at-library:--library-name-map (names / out lens line pos id sn pair rows)
  "一次性把块名映射到图库 id（单遍扫描 *library:rows*，比逐个 by-block-name 快）。
返回 alist：((块名 . 图库id) ...)。"
  "(at-library:--library-name-map (list \"门\"))"
  (setq rows (at-library:--local-rows)
        lens (mapcar 'strlen names))
  (foreach pair rows
    (setq line (cdr pair)
          pos (vl-string-search "\t" line)
          id (if pos (substr line 1 pos) line))
    (if (member (strlen id) lens)
        (progn
          (setq sn (library:--safe-name id))
          (if (and (member sn names) (null (assoc sn out)))
              (setq out (cons (cons sn id) out))))))
  out)

(defun at-library:ai-audit-drawing (/ tbl names nmap out name n std-id id sugg status
                                        total unknown standard entry)
  "审查当前图纸的图块合规性（只读，不修改图纸）。"
  "返回 alist（字符串键）：
  total / unique / standard / unknown 为计数；
  items 为 ((name . 块名) (count . n) (status . 状态) (id . 图库id)
            (std_node . 标准节点id) (suggestions . (图库id...)))。
状态为 standard-candidate（标准节点候选，须专业复核）/ library（图库符号）/
unknown（未入库，suggestions 给图库搜索建议）。"
  "(at-library:ai-audit-drawing)"
  (setq tbl (at-library:--insert-counts)
        names (mapcar 'car tbl)
        nmap (at-library:--library-name-map names)
        out nil
        total 0
        unknown 0
        standard 0)
  (foreach pair tbl
    (setq name (car pair)
          n (cdr pair)
          total (+ total n)
          std-id (at-library:--find-std-node name)
          id (cdr (assoc name nmap))
          sugg nil)
    (cond
     (std-id
      (setq status "standard-candidate"
            standard (+ standard n)))
     (id
      (setq status "library"))
     (t
      (setq status "unknown"
            unknown (+ unknown n))
      (setq sugg
            (mapcar (function (lambda (it) (cdr (assoc "id" it))))
                    (at-library:--local-search name *at-library:audit-max-suggest*)))))
    (setq entry (list (cons "name" name)
                      (cons "count" n)
                      (cons "status" status)
                      (cons "id" id)
                      (cons "std_node" std-id)
                      (cons "suggestions" sugg)))
    (setq out (cons entry out)))
  (list (cons "total" total)
        (cons "unique" (length tbl))
        (cons "standard" standard)
        (cons "unknown" unknown)
        (cons "items" (reverse out))))

(defun at-library:--json-esc (s / out i n ch c)
  "把字符串转义为 JSON 字符串字面量（含双引号）。"
  (setq out "\"" n (strlen s) i 1)
  (while (<= i n)
    (setq ch (substr s i 1) c (ascii ch))
    (setq out (strcat out (cond
                            ((= c 34) "\\\"")
                            ((= c 92) "\\\\")
                            ((= c 10) "\\n")
                            ((= c 13) "\\r")
                            ((= c 9) "\\t")
                            ((< c 32) " ")
                            (t ch))))
    (setq i (1+ i)))
  (strcat out "\""))

(defun at-library:--json-alist-p (v / ok p)
  "判断列表是否为字符串键 alist（用于 JSON 对象/数组区分）。"
  (setq ok (and (listp v) (vl-consp v) (vl-consp (car v))))
  (if ok
      (progn
        (setq ok T)
        (foreach p v
          (if (not (and (vl-consp p) (= (type (car p)) 'STR)))
              (setq ok nil)))))
  ok)

(defun at-library:--json-encode (v / out)
  "极简 JSON 编码：字符串/数字/nil/字符串键 alist(对象)/列表(数组)。
不依赖 funlib 的 json:encode，避免在未同步函数库的 CAD 上失效。"
  (cond
    ((null v) "null")
    ((= (type v) 'STR) (at-library:--json-esc v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    ((= (type v) 'SYM) (at-library:--json-esc (vl-symbol-name v)))
    ((listp v)
     (if (at-library:--json-alist-p v)
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-library:--json-esc (car p)) ":"
                               (at-library:--json-encode (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",") (at-library:--json-encode x))))
           (strcat "[" out "]"))))
    (t "null")))

(defun at-library:ai-audit-json (/ res)
  "返回当前图纸图块合规审查的 JSON 字符串（供 MCP / Agent 调用）。"
  "JSON 字符串：total/unique/standard/unknown 计数与 items 明细。"
  "(at-library:ai-audit-json)"
  (setq res (at-library:ai-audit-drawing))
  (at-library:--json-encode res))

(defun at-library:--ensure-block (target / info id blk ent)
  "确保目标块定义存在于当前图形：TARGET 可为已存在的块名或图库 id。
返回目标块名；失败返回 nil。"
  (if (tblsearch "BLOCK" target)
      target
      (progn
        (setq info (vl-catch-all-apply 'library:info (list target))
              id (and info (not (vl-catch-all-error-p info)) (cdr (assoc "id" info))))
        (if (and id (equal id target))
            (progn
              (setq blk (library:--safe-name id))
              (if (not (tblsearch "BLOCK" blk))
                  (progn
                    (setq ent (library:insert id '(0.0 0.0 0.0) 1 0 nil))
                    (if ent (vl-catch-all-apply 'entdel (list ent)))))
              (if (tblsearch "BLOCK" blk) blk))))))

(defun at-library:ai-replace-block (old new / newblk ss i e d n)
  "把当前图纸中所有块名 OLD 的块参照替换为 NEW。
NEW 可为目标块名，或图库 id（会自动载入块定义）。
只改块参照，不删除旧块定义（避免影响其他引用/属性）。"
  "返回替换的块参照数量；目标无法载入时返回 nil。"
  "(at-library:ai-replace-block \"旧块名\" \"园林/各式亭子/A木亭\")"
  (if (or (null old) (null new) (= old new))
      0
      (progn
        (setq newblk (at-library:--ensure-block new))
        (if newblk
            (progn
              (setq ss (ssget "_X" (list '(0 . "INSERT") (cons 2 old)))
                    i 0
                    n 0)
              (if ss
                  (while (< i (sslength ss))
                    (setq e (ssname ss i)
                          d (entget e))
                    (if (entmod (subst (cons 2 newblk) (assoc 2 d) d))
                        (progn (entupd e) (setq n (1+ n))))
                    (setq i (1+ i))))
              n)))))

(defun at-library:check (/ res items i it sugg name std-id target cnt n)
  "命令 ATLIB-CHECK：审查当前图纸图块的合规性，并可逐项替换为标准节点/图库符号。
返回 at-library:ai-audit-drawing 的结果。
示例：(at-library:check)"
  (setq res (at-library:ai-audit-drawing)
        items (cdr (assoc "items" res))
        i 0)
  (princ "\n===== 图块合规审查（@图库）=====")
  (princ (strcat "\n块参照 " (itoa (cdr (assoc "total" res)))
                 " 个 / 唯一块名 " (itoa (cdr (assoc "unique" res)))
                 " 个 / 标准节点候选 " (itoa (cdr (assoc "standard" res)))
                 " / 未入库 " (itoa (cdr (assoc "unknown" res)))))
  (princ "\n提示：标准节点为 standard-candidate，正式用于施工前须专业负责人复核。")
  (foreach it items
    (setq i (1+ i)
          name (cdr (assoc "name" it))
          std-id (cdr (assoc "std_node" it))
          sugg (cdr (assoc "suggestions" it)))
    (princ (strcat "\n" (itoa i) ". [" (itoa (cdr (assoc "count" it))) "] "
                   (cdr (assoc "status" it)) "  " name))
    (if std-id
        (princ (strcat "  → 标准节点 " std-id)))
    (if (and sugg (> (length sugg) 0))
        (progn
          (princ "  → 建议: ")
          (foreach s sugg (princ (strcat s "  "))))))
  (setq n (getint "\n输入要替换的序号（回车结束）: "))
  (while (and n (> n 0) (<= n (length items)))
    (setq it (nth (1- n) items)
          name (cdr (assoc "name" it))
          sugg (cdr (assoc "suggestions" it)))
    (setq target (getstring T
                           (strcat "\n替换为（图库 id 或块名"
                                   (if (and sugg (car sugg))
                                       (strcat "，回车用建议 " (car sugg)) "")
                                   "）: ")))
    (if (or (null target) (= target ""))
        (setq target (if (and sugg (car sugg)) (car sugg) "")))
    (if (= target "")
        (princ "\n已跳过。")
      (progn
        (setq cnt (at-library:ai-replace-block name target))
        (if cnt
            (princ (strcat "\n已替换 " (itoa cnt) " 个 " name " → " target))
          (princ "\n替换失败：目标无法载入（请确认图库 id 或块名）。"))))
    (setq n (getint "\n继续替换的序号（回车结束）: ")))
  (princ)
  res)

(defun c:ATLIB-CHECK ()
  "命令入口：图块合规审查（只读审查 + 可选一键替换）。"
  (at-library:check)
  (princ))

(@:add-menu "@图库" "图块合规审查" "(at-library:check)")

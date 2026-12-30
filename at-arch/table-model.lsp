;;; table-model.lsp — 施工图表格单一模型（生成/回读/对齐/同步）
(vl-load-com)
;;; 模型契约 atlisp.table-model.v1 见 docs/schemas/atlisp.table-model.v1.schema.json。
;;; 所有门类（门窗表、房间面积表、材料表、设备表、负荷表、配筋表、图纸目录、
;;; 设计说明/图例）共用同一模型结构；落图只通过 table:make 生成 ACAD_TABLE，
;;; 回读使用 ActiveX GetText 对比全部单元格，绝不截断行/列。

(defun at-arch:table-cell (v)
  "内部：规整为单个单元格字符串，不丢弃内容（nil -> 空串）。"
  "字符串"
  "(at-arch:table-cell nil) => \"\""
  (cond
    ((null v) "")
    ((stringp v) (vl-string-trim " \t\r\n" v))
    (t (vl-string-trim " \t\r\n" (vl-princ-to-string v)))))

(defun at-arch:table-join (items sep / s first)
  "内部：字符串列表用分隔符连接。"
  "字符串"
  "(at-arch:table-join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq s "" first T)
  (foreach it items
    (setq s (if first (at-arch:table-cell it)
                (strcat s sep (at-arch:table-cell it)))
          first nil))
  s)

(defun at-arch:table-model-hash (title headers rows / s i h row-lines)
  "内部：表格内容（标题/表头/全部数据行）确定性校验串。"
  "字符串（TM+校验码）"
  "(at-arch:table-model-hash \"T\" '(\"A\") '((\"1\")))"
  (setq row-lines nil)
  (foreach r rows
    (setq row-lines (cons (at-arch:table-join r "\t") row-lines)))
  (setq s (strcat (at-arch:table-cell title) "|"
                  (at-arch:table-join headers "\t") "|"
                  (at-arch:table-join (reverse row-lines) "\n"))
        i 1 h 0)
  (while (<= i (strlen s))
    (setq h (rem (+ (* 31 h) (ascii (substr s i 1))) 999983)
          i (1+ i)))
  (strcat "TM" (itoa h)))

(defun at-arch:table-model-rows-norm (headers rows / ncol norm-h norm-rows row cells)
  "内部：按最大列数补齐表头/各行（只补空串，不截断任何单元格或行）。"
  "点对 (表头 . 行表)"
  "(at-arch:table-model-rows-norm '(\"A\") '((\"1\" \"2\")))"
  (setq ncol (length headers))
  (foreach row rows
    (if (and (listp row) (> (length row) ncol))
        (setq ncol (length row))))
  (setq norm-h nil)
  (foreach h headers (setq norm-h (cons (at-arch:table-cell h) norm-h)))
  (while (< (length norm-h) ncol)
    (setq norm-h (cons "" norm-h)))
  (setq norm-h (reverse norm-h)
        norm-rows nil)
  (foreach row rows
    (setq cells nil)
    (if (listp row)
        (foreach v row (setq cells (cons (at-arch:table-cell v) cells))))
    (setq cells (reverse cells))
    (while (< (length cells) ncol)
      (setq cells (append cells (list ""))))
    (setq norm-rows (cons cells norm-rows)))
  (cons norm-h (reverse norm-rows)))

(defun at-arch:table-model-build (kind key title headers rows source sheet revision
                                 / norm norm-h norm-rows)
  "构造单一表格模型（atlisp.table-model.v1）。
kind: 表格类型（door-window/room-area/material/equipment/load/rebar/drawing-list/notes/legend 等）；
key: 模型唯一键；title: 表标题；headers: 表头；rows: 数据行；
source/sheet: 来源与图页标识（可为 nil）；revision: 版本号（nil 取 1）。"
  "模型 alist；无效输入（kind/headers 缺失）返回 nil"
  "(at-arch:table-model-build \"material\" \"M-01\" \"材料表\" '(\"名称\") '((\"C30\")) nil nil 1)"
  (cond
    ((or (null kind) (= kind "") (null headers)) nil)
    (t
     (setq norm (at-arch:table-model-rows-norm headers rows)
           norm-h (car norm)
           norm-rows (cdr norm))
     (setq kind (at-arch:table-cell kind)
           key (at-arch:table-cell (if (and (stringp key) (/= key "")) key kind))
           title (at-arch:table-cell title))
     (list (cons "schema" "atlisp.table-model.v1")
           (cons "kind" kind)
           (cons "key" key)
           (cons "title" title)
           (cons "headers" norm-h)
           (cons "rows" norm-rows)
           (cons "row_count" (length norm-rows))
           (cons "col_count" (length norm-h))
           (cons "source_count" (length rows))
           (cons "truncated" nil)
           (cons "source" (if (stringp source) source ""))
           (cons "sheet" (if (stringp sheet) sheet ""))
           (cons "revision" (if (and (numberp revision) (> revision 0)) revision 1))
           (cons "hash" (at-arch:table-model-hash title norm-h norm-rows))))))

(defun at-arch:table-model-validate (model / errors headers rows ncol i)
  "校验模型完整性与无静默截断；返回错误列表（nil 表示通过）。"
  "字符串列表或 nil"
  "(at-arch:table-model-validate (at-arch:table-model-build \"notes\" \"N1\" \"说明\" '(\"内容\") '((\"a\")) nil nil 1))"
  (setq errors nil)
  (cond
    ((null model) (setq errors (cons "empty-model" errors)))
    (t
     (if (not (equal "atlisp.table-model.v1" (cdr (assoc "schema" model))))
         (setq errors (cons "schema" errors)))
     (if (or (null (cdr (assoc "kind" model)))
             (= "" (cdr (assoc "kind" model))))
         (setq errors (cons "kind" errors)))
     (if (or (null (cdr (assoc "key" model)))
             (= "" (cdr (assoc "key" model))))
         (setq errors (cons "key" errors)))
     (setq headers (cdr (assoc "headers" model))
           rows (cdr (assoc "rows" model))
           ncol (length headers))
     (if (or (null headers) (= ncol 0))
         (setq errors (cons "empty-headers" errors)))
     (if (not (equal ncol (cdr (assoc "col_count" model))))
         (setq errors (cons "col-count" errors)))
     (if (not (equal (length rows) (cdr (assoc "row_count" model))))
         (setq errors (cons "row-count" errors)))
     (if (and (assoc "source_count" model)
              (not (equal (length rows) (cdr (assoc "source_count" model)))))
         (setq errors (cons "silent-truncation" errors)))
     (if (eq T (cdr (assoc "truncated" model)))
         (setq errors (cons "truncated" errors)))
     (setq i 0)
     (foreach r rows
       (if (not (equal (length r) ncol))
           (setq errors (cons (strcat "row-width:" (itoa i)) errors)))
       (setq i (1+ i)))
     (if (and (assoc "hash" model)
              (not (equal (cdr (assoc "hash" model))
                          (at-arch:table-model-hash
                           (cdr (assoc "title" model)) headers rows))))
         (setq errors (cons "hash" errors)))))
  (reverse errors))

(defun at-arch:table-model-valid-p (model)
  "(null (at-arch:table-model-validate model))"
  "(at-arch:table-model-valid-p model)"
  (null (at-arch:table-model-validate model)))

(defun at-arch:table-model-table-args (model)
  "模型转 table:make 参数 (title headers rows)；模型无效时返回 nil。"
  "三点列表或 nil"
  "(at-arch:table-model-table-args model)"
  (if (or (null model) (at-arch:table-model-validate model))
      nil
      (list (cdr (assoc "title" model))
            (cdr (assoc "headers" model))
            (cdr (assoc "rows" model)))))

(defun at-arch:table-model-diff (expected actual / ok title-diff headers-diff
                                 exp-rows act-rows nrow ncol r c er ar
                                 missing extra cell-diffs)
  "对比期望模型与实际回读表格，逐行逐列检查（缺失行/多余行均报告，不截断）。"
  "alist：ok/title_diff/headers_diff/missing_rows/extra_rows/cell_diffs"
  "(at-arch:table-model-diff model (at-arch:table-model-read ent))"
  (cond
    ((or (null expected) (null actual))
     (list (cons "ok" nil) (cons "reason" "no-table")))
    (t
     (setq ok T
           title-diff (not (equal (at-arch:table-cell (cdr (assoc "title" expected)))
                                  (at-arch:table-cell (cdr (assoc "title" actual)))))
           headers-diff (not (equal (cdr (assoc "headers" expected))
                                    (cdr (assoc "headers" actual))))
           exp-rows (cdr (assoc "rows" expected))
           act-rows (cdr (assoc "rows" actual))
           nrow (max (length exp-rows) (length act-rows))
           missing nil extra nil cell-diffs nil)
     (if (or title-diff headers-diff) (setq ok nil))
     (setq r 0)
     (while (< r nrow)
       (setq er (nth r exp-rows)
             ar (nth r act-rows))
       (cond
         ((null er) (setq extra (cons r extra) ok nil))
         ((null ar) (setq missing (cons r missing) ok nil))
         (t
          (setq ncol (max (length er) (length ar)) c 0)
          (while (< c ncol)
            (if (not (equal (at-arch:table-cell (nth c er))
                            (at-arch:table-cell (nth c ar))))
                (setq cell-diffs
                      (cons (list r c (nth c er) (nth c ar)) cell-diffs)
                      ok nil))
            (setq c (1+ c)))))
       (setq r (1+ r)))
     (list (cons "ok" ok)
           (cons "title_diff" title-diff)
           (cons "headers_diff" headers-diff)
           (cons "missing_rows" (reverse missing))
           (cons "extra_rows" (reverse extra))
           (cons "cell_diffs" (reverse cell-diffs))))))

(defun at-arch:table-model-xdata (ent / xd data)
  "内部：读取表格上的 AT_TABLE_MODEL 元数据（alist），无则返回 nil。"
  "alist 或 nil"
  "(at-arch:table-model-xdata (car (entsel)))"
  (if (and ent (setq xd (assoc -3 (entget ent '("AT_TABLE_MODEL")))))
      (progn
        (setq data (cdr (assoc "AT_TABLE_MODEL" (cdr xd))))
        (if data
            (list (cons "schema" (cdr (nth 0 data)))
                  (cons "kind" (cdr (nth 1 data)))
                  (cons "key" (cdr (nth 2 data)))
                  (cons "source" (cdr (nth 3 data)))
                  (cons "sheet" (cdr (nth 4 data)))
                  (cons "hash" (cdr (nth 5 data)))
                  (cons "revision" (cdr (nth 6 data)))
                  (cons "row_count" (cdr (nth 7 data)))
                  (cons "col_count" (cdr (nth 8 data))))))))

(defun at-arch:table-model-attach (ent model / base payload)
  "内部：把模型元数据（键/来源/哈希/版本）写入表格 XDATA，便于查找与同步。"
  "T 或 nil"
  "(at-arch:table-model-attach ent model)"
  (if (and ent model (not (at-arch:table-model-validate model)))
      (progn
        (if (not (tblsearch "appid" "AT_TABLE_MODEL"))
            (regapp "AT_TABLE_MODEL"))
        (setq payload
              (list (cons 1000 (cdr (assoc "schema" model)))
                    (cons 1000 (cdr (assoc "kind" model)))
                    (cons 1000 (cdr (assoc "key" model)))
                    (cons 1000 (cdr (assoc "source" model)))
                    (cons 1000 (cdr (assoc "sheet" model)))
                    (cons 1000 (cdr (assoc "hash" model)))
                    (cons 1070 (cdr (assoc "revision" model)))
                    (cons 1070 (cdr (assoc "row_count" model)))
                    (cons 1070 (cdr (assoc "col_count" model))))
              base (vl-remove-if
                    (function (lambda (p) (= -3 (car p))))
                    (entget ent)))
        (entmod (append base
                        (list (list -3 (cons "AT_TABLE_MODEL" payload))))))))

(defun at-arch:table-model-read (ent / obj rows cols r c row data cell
                                 xd title headers bodycontent)
  "回读 ACAD_TABLE 实际标题/表头/数据行并构造模型（含元数据与内容哈希）。"
  "模型 alist（含 handle/insert/layer/layout/meta）；非表格返回 nil"
  "(at-arch:table-model-read (car (entsel)))"
  (if (and ent (entget ent) (= "ACAD_TABLE" (cdr (assoc 0 (entget ent)))))
      (progn
        (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
        (if (vl-catch-all-error-p obj)
            nil
            (progn
              (setq rows (vl-catch-all-apply 'vlax-get-property (list obj 'Rows))
                    cols (vl-catch-all-apply 'vlax-get-property (list obj 'Columns)))
              (if (or (vl-catch-all-error-p rows) (vl-catch-all-error-p cols)
                      (null rows) (null cols) (< rows 1) (< cols 1))
                  nil
                  (progn
                    (setq data nil r 0)
                    (while (< r rows)
                      (setq c 0 row nil)
                      (while (< c cols)
                        (setq cell (vl-catch-all-apply
                                    'vlax-invoke (list obj 'GetText r c)))
                        (if (vl-catch-all-error-p cell) (setq cell ""))
                        (setq row (cons (at-arch:table-cell cell) row)
                              c (1+ c)))
                      (setq data (cons (reverse row) data)
                            r (1+ r)))
                    (setq data (reverse data)
                          title (if data (car (car data)) "")
                          headers (if (cadr data) (cadr data) nil)
                          bodycontent (if (cddr data) (cddr data) nil)
                          xd (at-arch:table-model-xdata ent))
                    (list (cons "schema" "atlisp.table-model.v1")
                          (cons "kind" (if xd (cdr (assoc "kind" xd)) ""))
                          (cons "key" (if xd (cdr (assoc "key" xd)) ""))
                          (cons "title" title)
                          (cons "headers" headers)
                          (cons "rows" bodycontent)
                          (cons "row_count" (length bodycontent))
                          (cons "col_count" (length headers))
                          (cons "source_count" (length bodycontent))
                          (cons "truncated" nil)
                          (cons "source" (if xd (cdr (assoc "source" xd)) ""))
                          (cons "sheet" (if xd (cdr (assoc "sheet" xd)) ""))
                          (cons "revision" (if xd (cdr (assoc "revision" xd)) 0))
                          (cons "hash" (at-arch:table-model-hash
                                        title headers bodycontent))
                          (cons "handle" (cdr (assoc 5 (entget ent))))
                          (cons "layer" (cdr (assoc 8 (entget ent))))
                          (cons "insert" (cdr (assoc 10 (entget ent))))
                          (cons "layout" (cdr (assoc 410 (entget ent))))
                          (cons "meta" xd)))))))))

(defun at-arch:table-model-write (model pt / args tbl actual diff)
  "用 table:make 将模型落为 ACAD_TABLE；落图后立即回读校验，失败则撤销该表。"
  "表格 ename 或 nil"
  "(at-arch:table-model-write model '(0 0 0))"
  (setq args (if (and pt (at-arch:table-model-table-args model))
                 (at-arch:table-model-table-args model)
               nil))
  (cond
    ((null args) nil)
    ((null table:make)
     (princ "\nat-arch: 缺少 table:make，无法落表。")
     nil)
    (t
     (setq tbl (vl-catch-all-apply
                'table:make (list pt (nth 0 args) (nth 1 args) (nth 2 args))))
     (if (or (vl-catch-all-error-p tbl) (null tbl) (null (entget tbl)))
         (progn (princ "\nat-arch: table:make 落表失败。") nil)
         (progn
           (setq actual (at-arch:table-model-read tbl)
                 diff (at-arch:table-model-diff model actual))
           (if (cdr (assoc "ok" diff))
               (progn
                 (at-arch:table-model-attach tbl model)
                 tbl)
             (progn
               (entdel tbl)
               (princ "\nat-arch: 表格落图回读不一致，已撤销。")
               nil)))))))

(defun at-arch:table-model-verify (model ent / actual diff meta content-ok meta-ok)
  "回读表格与模型逐单元格对比，并核对元数据哈希。"
  "alist：ok/table/handle/content_ok/meta_ok/hash/diff/readback"
  "(at-arch:table-model-verify model ent)"
  (setq actual (at-arch:table-model-read ent)
        diff (at-arch:table-model-diff model actual))
  (if actual
      (progn
        (setq meta (cdr (assoc "meta" actual))
              content-ok (and (cdr (assoc "ok" diff))
                              (equal (cdr (assoc "hash" actual))
                                     (cdr (assoc "hash" model))))
              meta-ok (and meta
                           (equal (cdr (assoc "hash" meta))
                                  (cdr (assoc "hash" model)))
                           (equal (cdr (assoc "key" meta))
                                  (cdr (assoc "key" model)))))
        (list (cons "ok" (and content-ok meta-ok))
              (cons "table" ent)
              (cons "handle" (cdr (assoc "handle" actual)))
              (cons "content_ok" content-ok)
              (cons "meta_ok" meta-ok)
              (cons "hash" (cdr (assoc "hash" model)))
              (cons "diff" diff)
              (cons "readback" actual)))
      (list (cons "ok" nil)
            (cons "table" ent)
            (cons "content_ok" nil)
            (cons "meta_ok" nil)
            (cons "diff" diff)
            (cons "readback" nil))))

(defun at-arch:table-model-find (key / ss i e xd found)
  "按模型键查找当前图纸中的 ACAD_TABLE 图元。"
  "ename 或 nil"
  "(at-arch:table-model-find \"door-window\")"
  (setq found nil)
  (if (and (stringp key) (/= key ""))
      (progn
        (setq ss (ssget "X" '((0 . "ACAD_TABLE"))) i 0)
        (if ss
            (while (and (< i (sslength ss)) (null found))
              (setq e (ssname ss i)
                    xd (at-arch:table-model-xdata e))
              (if (and xd (= (cdr (assoc "key" xd)) key))
                  (setq found e))
              (setq i (1+ i))))))
  found)

(defun at-arch:table-model-sync (model pt / errors old old-handle actual diff meta meta-ok
                                 new pos layer nverify)
  "同步模型到图纸表格：未变化保持原表；有变化则在原位置重建并回读校验后替换旧表。"
  "alist：status(unchanged/updated/created/failed)/key/table/handle/diff/verify"
  "(at-arch:table-model-sync model '(0 0 0))"
  (setq errors (at-arch:table-model-validate model)
        old nil new nil actual nil diff nil)
  (cond
    (errors
     (princ (strcat "\nat-arch: 表格模型无效: " (at-arch:table-join errors ",")))
     nil)
    (t
     (setq old (at-arch:table-model-find (cdr (assoc "key" model))))
     (cond
       ((null old)
        (if (null pt)
            (progn (princ "\nat-arch: 未找到既有表格且未提供插入点。") nil)
            (progn
              (setq new (at-arch:table-model-write model pt))
              (if new
                  (list (cons "status" "created")
                        (cons "key" (cdr (assoc "key" model)))
                        (cons "table" new)
                        (cons "handle" (cdr (assoc 5 (entget new))))
                        (cons "diff" nil)
                        (cons "verify" (at-arch:table-model-verify model new)))
                (list (cons "status" "failed")
                      (cons "key" (cdr (assoc "key" model))))))))
       (t
        (setq actual (at-arch:table-model-read old)
              diff (at-arch:table-model-diff model actual)
              meta (if actual (cdr (assoc "meta" actual)) nil)
              meta-ok (and meta
                           (equal (cdr (assoc "hash" meta))
                                  (cdr (assoc "hash" model)))
                           (equal (cdr (assoc "revision" meta))
                                  (cdr (assoc "revision" model)))))
        (if (and (cdr (assoc "ok" diff)) meta-ok)
            (list (cons "status" "unchanged")
                  (cons "key" (cdr (assoc "key" model)))
                  (cons "table" old)
                  (cons "handle" (cdr (assoc 5 (entget old))))
                  (cons "diff" diff)
                  (cons "verify" (at-arch:table-model-verify model old)))
          (progn
            (setq pos (if actual (cdr (assoc "insert" actual)) nil)
                  layer (if actual (cdr (assoc "layer" actual)) nil)
                  new (at-arch:table-model-write model (if pos pos pt)))
            (if (null new)
                (list (cons "status" "failed")
                      (cons "key" (cdr (assoc "key" model)))
                      (cons "table" old)
                      (cons "preserved" T))
              (progn
                (if (and layer (/= layer ""))
                    (entity:putdxf new 8 layer))
                (setq nverify (at-arch:table-model-verify model new))
                (if (cdr (assoc "ok" nverify))
                    (progn
                      (setq old-handle (cdr (assoc 5 (entget old))))
                      (entdel old)
                      (list (cons "status" "updated")
                            (cons "key" (cdr (assoc "key" model)))
                            (cons "table" new)
                            (cons "handle" (cdr (assoc 5 (entget new))))
                            (cons "previous_handle" old-handle)
                            (cons "diff" diff)
                            (cons "verify" nverify)))
                  (progn
                    (entdel new)
                    (list (cons "status" "failed")
                          (cons "key" (cdr (assoc "key" model)))
                          (cons "table" old)
                          (cons "preserved" T)
                          (cons "verify" nverify)))))))))))))

(defun at-arch:table-model-sync-all (models pt / reports m r)
  "批量同步模型列表，只重建内容/版本变化的表格，返回逐表报告。"
  "报告列表（每项含 key/status/table/handle）"
  "(at-arch:table-model-sync-all (list m1 m2) nil)"
  (setq reports nil)
  (foreach m models
    (setq r (at-arch:table-model-sync m pt))
    (if r (setq reports (cons r reports))))
  (reverse reports))

;;; ============================================================
;;; 既有表格接入单一模型
;;; ============================================================

(defun at-arch:door-window-model (stats key sheet / matrix)
  "由门窗统计生成单一表格模型（kind=door-window）。"
  "模型 alist 或 nil"
  "(at-arch:door-window-model '((\"M1\" . 2)) nil nil)"
  (setq matrix (at-arch:door-window-matrix stats))
  (if matrix
      (at-arch:table-model-build
       "door-window"
       (if (and (stringp key) (/= key "")) key "door-window")
       "门窗统计表"
       (list "序号" "门窗型号" "数量")
       matrix "door-window-data"
       (if (stringp sheet) sheet "")
       1)))

(defun at-arch:area-report-model (data key sheet / matrix)
  "由面积汇总数据生成单一表格模型（kind=room-area）。"
  "模型 alist 或 nil"
  "(at-arch:area-report-model data nil nil)"
  (if data
      (progn
        (setq matrix (at-arch:area-report-matrix data))
        (at-arch:table-model-build
         "room-area"
         (if (and (stringp key) (/= key "")) key "room-area")
         "建筑面积汇总表"
         (list "楼层" "房间名称" "数量" "面积(㎡)")
         matrix "area-summary-data"
         (if (stringp sheet) sheet "")
         1))))

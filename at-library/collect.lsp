;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @图库 (at-library) — 图元采集入库
;; 把图纸中的块参照/图元导出为 dwg 收进本地图库，并写入/更新元数据目录（CSV）。
;; 无交互 AI 入口失败返回 nil 并 princ，不弹模态框。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require '(block:* entity:*))
(vl-load-com)

(@:add-menu "@图库" "采集为图库符号" "(at-library:collect-symbol)")
(@:add-menu "@图库" "编辑图库元数据" "(at-library:metadata-edit)")

;; ================= 路径 / 文件工具 =================

(defun at-library:collect-join-path (dir name / d n)
  "内部：拼接目录与名称（统一用 / 分隔）。"
  "字符串"
  "(at-library:collect-join-path \"D:/lib\" \"门.dwg\")"
  (setq d (if (stringp dir) (vl-string-right-trim "\\/" dir) "")
        n (if (stringp name) name ""))
  (cond
   ((= d "") n)
   ((= n "") d)
   (t (strcat d "/" n))))

(defun at-library:collect-root (root / r)
  "内部：解析图库根目录（字符串/列表首项/配置 at-library:local-roots），返回 / 结尾。"
  "字符串（未配置返回空串）"
  "(at-library:collect-root nil)"
  (setq r (cond
           ((and root (stringp root) (/= (at-library:meta-trim root) "")) root)
           ((and root (listp root) (stringp (car root))) (car root))
           (t (car (at-library:local-roots-list)))))
  (if (and r (stringp r) (/= (at-library:meta-trim r) ""))
      (at-library:local-norm r)
      ""))

(defun at-library:collect-mkdir-p (dir / norm parent)
  "内部：递归创建目录，成功（目录存在）返回 T。"
  "T 或 nil"
  "(at-library:collect-mkdir-p \"D:/lib/门\")"
  (if (or (null dir) (not (stringp dir)) (= (at-library:meta-trim dir) ""))
      nil
      (progn
        (setq norm (vl-string-right-trim "\\/" dir))
        (cond
         ((= norm "") nil)
         ((vl-file-directory-p norm) T)
         (t
          (setq parent (vl-filename-directory norm))
          (if (and parent
                   (not (equal parent norm))
                   (> (strlen parent) 0)
                   (not (and (>= (strlen parent) 2)
                             (= (substr parent 2 1) ":")))
                   (not (vl-file-directory-p parent)))
              (at-library:collect-mkdir-p parent))
          (if (not (vl-file-directory-p norm))
              (vl-catch-all-apply 'vl-mkdir (list norm)))
          (if (vl-file-directory-p norm) T nil))))))

(defun at-library:collect-ensure-parent (file / dir)
  "内部：确保文件所在目录存在，返回目录字符串或 nil。"
  "字符串或 nil"
  "(at-library:collect-ensure-parent \"D:/lib/门/a.dwg\")"
  (setq dir (if (stringp file) (vl-filename-directory file) nil))
  (if (and dir (/= (at-library:meta-trim dir) ""))
      (progn
        (if (not (vl-file-directory-p dir))
            (at-library:collect-mkdir-p dir))
        dir)
      nil))

(defun at-library:collect-delete-file (file)
  "内部：删除已存在的文件（忽略失败），返回 T。"
  "T"
  "(at-library:collect-delete-file \"D:/tmp/old.dwg\")"
  (if (and file (stringp file) (findfile file))
      (vl-catch-all-apply 'vl-file-delete (list file)))
  T)

(defun at-library:collect-dwg-path (file / fp ext dir base)
  "内部：规范化输出路径并确保扩展名为 .dwg；空路径返回 nil。"
  "字符串或 nil"
  "(at-library:collect-dwg-path \"D:/lib/门/双开门\")"
  (if (or (null file) (not (stringp file))
          (= (at-library:meta-trim file) ""))
      nil
      (progn
        (setq fp (at-library:meta-trim file)
              ext (strcase (if (vl-filename-extension fp)
                               (vl-filename-extension fp)
                               "")))
        (cond
         ((= ext ".DWG") fp)
         ((= ext "") (strcat fp ".dwg"))
         (t
          (setq dir (vl-filename-directory fp)
                base (vl-filename-base fp))
          (at-library:collect-join-path dir (strcat base ".dwg")))))))

(defun at-library:collect-sld-path (file / fp ext dir base)
  "内部：规范化幻灯片输出路径并确保扩展名为 .sld；空路径返回 nil。"
  "字符串或 nil"
  "(at-library:collect-sld-path \"D:/lib/门/双开门\")"
  (if (or (null file) (not (stringp file))
          (= (at-library:meta-trim file) ""))
      nil
      (progn
        (setq fp (at-library:meta-trim file)
              ext (strcase (if (vl-filename-extension fp)
                               (vl-filename-extension fp)
                               "")))
        (cond
         ((= ext ".SLD") fp)
         ((= ext "") (strcat fp ".sld"))
         (t
          (setq dir (vl-filename-directory fp)
                base (vl-filename-base fp))
          (at-library:collect-join-path dir (strcat base ".sld")))))))

(defun at-library:collect-sanitize (s / v res i c n)
  "内部：文件名清理（非法字符替换为 _，去首尾空格和点），空结果用 symbol。"
  "字符串"
  "(at-library:collect-sanitize \"门/双开门\")"
  (setq v (at-library:meta-trim
           (if (stringp s) s (if s (vl-princ-to-string s) "")))
        res "" i 1 n (strlen v))
  (while (<= i n)
    (setq c (substr v i 1))
    (if (vl-string-search c "\\/:*?\"<>|")
        (setq res (strcat res "_"))
        (setq res (strcat res c)))
    (setq i (1+ i)))
  (setq res (vl-string-trim " .\t\r\n" res))
  (if (= res "") "symbol" res))

(defun at-library:collect-sanitize-rel (s / v res pos seg san)
  "内部：类别相对路径清理（按 / 分段，逐段清理非法字符）。"
  "字符串"
  "(at-library:collect-sanitize-rel \"门/双开门\")"
  (setq v (vl-string-translate "\\" "/"
                               (at-library:meta-trim (if (stringp s) s "")))
        res "")
  (while (setq pos (vl-string-search "/" v))
    (setq seg (vl-string-trim " \t"
                              (if (> pos 0) (substr v 1 pos) ""))
          v (substr v (+ pos 2)))
    (if (/= seg "")
        (progn
          (setq san (at-library:collect-sanitize seg))
          (setq res (if (= res "") san (strcat res "/" san))))))
  (setq seg (vl-string-trim " \t" v))
  (if (/= seg "")
      (progn
        (setq san (at-library:collect-sanitize seg))
        (setq res (if (= res "") san (strcat res "/" san)))))
  res)

(defun at-library:collect-timestamp (/ s)
  "内部：生成时间戳字符串（缺省符号名）。"
  "字符串"
  "(at-library:collect-timestamp)"
  (setq s (rtos (getvar "CDATE") 2 6))
  (if (or (null s) (= s ""))
      "symbol"
      (vl-string-translate "." "" s)))

;; ================= 元数据读取 / 合并 / 写入 =================

(defun at-library:collect-path-key (p)
  "内部：路径比较键（统一斜杠并大写）。"
  "字符串"
  "(at-library:collect-path-key \"D:\\lib\\a.dwg\")"
  (strcase (vl-string-translate "\\" "/" (at-library:meta-val p))))

(defun at-library:collect-same-target-p (row file name / rf rn ibase fbase ok)
  "内部：已有元数据行是否与 file/name 指向同一符号。"
  "T 或 nil"
  "(at-library:collect-same-target-p row \"D:/lib/a.dwg\" \"a\")"
  (if (or (null row) (not (listp row)))
      nil
      (progn
        (setq rf (at-library:meta-val (at-library:meta-field row "文件"))
              rn (at-library:meta-val (at-library:meta-field row "名称"))
              ibase (at-library:meta-path-base file)
              fbase (at-library:meta-path-base rf)
              ok nil)
        (if (and (/= rf "") (/= ibase ""))
            (if (or (= (at-library:collect-path-key rf)
                       (at-library:collect-path-key file))
                    (and (/= fbase "")
                         (= (strcase fbase) (strcase ibase))))
                (setq ok T)))
        (if (and (not ok) (/= rn "")
                 (/= "" (at-library:meta-val name)))
            (if (= (strcase rn) (strcase (at-library:meta-val name)))
                (setq ok T)))
        (if ok T nil))))

(defun at-library:collect-merge-row (old new / out pair k v ov keepold)
  "内部：把新元数据行合并进旧行（新行非空字段覆盖旧值，空值保留旧值）。
文件字段：新值是不带路径的裸文件名而旧值带路径时保留旧路径。"
  "元数据行 alist"
  "(at-library:collect-merge-row oldrow newrow)"
  (setq out (if (listp old) old nil))
  (foreach pair (if (listp new) new nil)
    (if (consp pair)
        (progn
          (setq k (car pair)
                v (at-library:meta-val (cdr pair))
                keepold nil)
          (if (/= v "")
              (progn
                (if (= (strcase (at-library:meta-trim
                                 (at-library:meta-val k)))
                       (strcase "文件"))
                    (progn
                      (setq ov (at-library:meta-val
                                (at-library:meta-field-direct out "文件")))
                      (if (and (/= ov "")
                               (not (vl-string-search "/" v))
                               (not (vl-string-search "\\" v))
                               (or (vl-string-search "/" ov)
                                   (vl-string-search "\\" ov)))
                          (setq keepold T))))
                (if (not keepold)
                    (setq out (at-library:meta-attach out k v))))))))
  out)

(defun at-library:collect-merge-list (rows newrow file name / out hit row)
  "内部：在元数据行表中按 file/name 查找并更新，找不到则追加。"
  "元数据行表"
  "(at-library:collect-merge-list rows newrow \"D:/lib/a.dwg\" \"a\")"
  (setq out nil hit nil)
  (foreach row (if (listp rows) rows nil)
    (if (and (not hit) (at-library:collect-same-target-p row file name))
        (progn
          (setq out (cons (at-library:collect-merge-row row newrow) out)
                hit T))
        (setq out (cons row out))))
  (if (not hit)
      (setq out (cons newrow out)))
  (reverse out))

(defun at-library:collect-find-row (rows file name / hit row)
  "内部：在元数据行表中按 file/name 查找对应行。"
  "元数据行或 nil"
  "(at-library:collect-find-row rows \"D:/lib/a.dwg\" \"a\")"
  (setq hit nil)
  (if (listp rows)
      (foreach row rows
        (if (and (null hit) (at-library:collect-same-target-p row file name))
            (setq hit row))))
  hit)

(defun at-library:collect-default-catalog (root / r)
  "内部：root 下默认 catalog.csv 路径；未指定根返回 nil。"
  "字符串或 nil"
  "(at-library:collect-default-catalog \"D:/lib\")"
  (setq r (at-library:collect-root root))
  (if (= r "") nil (strcat r "catalog.csv")))

(defun at-library:collect-catalog-path (root / cfg ext r dir)
  "内部：决定元数据 CSV 写入路径：
  @library:catalog-file 配置为 CSV/TXT 时用该文件；否则用 root/catalog.csv。"
  "字符串或 nil"
  "(at-library:collect-catalog-path \"D:/lib\")"
  (setq cfg (@:get-config '@library:catalog-file)
        r (at-library:collect-root root))
  (if (and cfg (stringp cfg) (/= (at-library:meta-trim cfg) ""))
      (progn
        (setq ext (at-library:meta-ext cfg)
              dir (vl-filename-directory cfg))
        (if (or (= ext "CSV") (= ext "TXT"))
            (if (and dir (/= (at-library:meta-trim dir) ""))
                cfg
                (if (= r "") cfg (strcat r cfg)))
            (if (= r "") nil (strcat r "catalog.csv"))))
      (if (= r "") nil (strcat r "catalog.csv"))))

(defun at-library:collect-csv-escape (v / s out i c n need)
  "内部：CSV 单元转义（含逗号/引号/换行时加双引号并转义引号）。"
  "字符串"
  "(at-library:collect-csv-escape \"a,b\")"
  (setq s (at-library:meta-val v)
        n (strlen s)
        need nil)
  (if (or (vl-string-search "," s)
          (vl-string-search "\"" s)
          (vl-string-search "\n" s)
          (vl-string-search "\r" s))
      (setq need T))
  (if need
      (progn
        (setq out "\"" i 1)
        (while (<= i n)
          (setq c (substr s i 1))
          (if (= c "\"")
              (setq out (strcat out "\"\""))
              (setq out (strcat out c)))
          (setq i (1+ i)))
        (strcat out "\""))
      s))

(defun at-library:collect-csv-line (cells / out x)
  "内部：把单元格字符串表拼成一行 CSV。"
  "字符串"
  "(at-library:collect-csv-line '(\"A\" \"B\"))"
  (setq out nil)
  (foreach x cells
    (setq out (append out (list (at-library:collect-csv-escape x)))))
  (at-library:local-join out ","))

(defun at-library:collect-headers (rows / hs pair k)
  "内部：CSV 列头 = 规范 schema 字段 + 已出现的未知列。"
  "字符串列表"
  "(at-library:collect-headers rows)"
  (setq hs (at-library:meta-schema))
  (foreach row (if (listp rows) rows nil)
    (foreach pair (if (listp row) row nil)
      (if (consp pair)
          (progn
            (setq k (at-library:meta-trim (at-library:meta-val (car pair))))
            (if (and (/= k "")
                     (not (member (strcase k) (mapcar 'strcase hs))))
                (setq hs (append hs (list k))))))))
  hs)

(defun at-library:collect-write-catalog (path rows / headers lines row cells fp)
  "内部：把元数据行表写为 CSV（优先 UTF-8），成功返回 path。"
  "字符串或 nil"
  "(at-library:collect-write-catalog \"D:/lib/catalog.csv\" rows)"
  (setq headers (at-library:collect-headers rows)
        lines (list (at-library:collect-csv-line headers)))
  (foreach row (if (listp rows) rows nil)
    (setq cells nil)
    (foreach h headers
      (setq cells (append cells
                          (list (at-library:meta-val
                                 (at-library:meta-field-direct row h))))))
    (setq lines (append lines (list (at-library:collect-csv-line cells)))))
  (at-library:collect-ensure-parent path)
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (progn
        (princ (strcat "\nat-library: 无法写入元数据文件: " path))
        nil)
      (progn
        (foreach line lines
          (write-line line fp))
        (close fp)
        path)))

;; ================= AI 入口：写入元数据 =================

(defun at-library:ai-collect-meta (name root meta / nm newrow fpath fnm path rows)
  "AI 调用入口：为本地图库 dwg 写入/更新元数据（CSV）。
name: 符号名或 dwg 文件名（用于缺省 名称/文件 字段及匹配已有行）；
root: 图库根目录（nil 时取 at-library:local-roots 第一个）；
meta: 字符串键 alist（编码/名称/规格/型号/供应商/适配孔径/最小外径/最大外径/
      最小线径/最大线径/类别/文件/描述，兼容别名）。
若 @library:catalog-file 配置为 CSV/TXT，则合并该文件已有行（按文件名/名称
更新，空字段不覆盖旧值）；否则在 root 下写 catalog.csv。
返回写入文件路径，失败返回 nil 并 princ。"
  "字符串或 nil"
  "(at-library:ai-collect-meta \"双开门\" \"D:/lib\" '((\"名称\" . \"双开门\") (\"类别\" . \"门\")))"
  (setq nm (at-library:meta-trim (if name (at-library:meta-val name) ""))
        newrow (at-library:meta-normalize-row (if (listp meta) meta nil)))
  (if (= nm "")
      (setq nm (at-library:meta-val
                (at-library:meta-field-direct newrow "名称"))))
  (if (= (at-library:meta-val (at-library:meta-field-direct newrow "名称")) "")
      (setq newrow (at-library:meta-attach newrow "名称"
                    (at-library:meta-path-base nm))))
  (if (and (/= nm "")
           (= (at-library:meta-val (at-library:meta-field-direct newrow "文件")) ""))
      (setq newrow (at-library:meta-attach newrow "文件"
                    (if (= (at-library:meta-ext nm) "DWG")
                        nm
                        (strcat nm ".dwg")))))
  (setq fpath (at-library:meta-val (at-library:meta-field-direct newrow "文件"))
        fnm (at-library:meta-val (at-library:meta-field-direct newrow "名称"))
        path (at-library:collect-catalog-path root))
  (cond
   ((null path)
    (princ "\nat-library:ai-collect-meta: 未配置图库根目录或元数据文件。")
    nil)
   ((and (= nm "") (= fpath ""))
    (princ "\nat-library:ai-collect-meta: 缺少名称。")
    nil)
   (t
    (setq rows (if (findfile path) (at-library:meta-load path) nil))
    (setq rows (at-library:collect-merge-list rows newrow fpath fnm))
    (at-library:collect-write-catalog path rows))))

;; ================= AI 入口：导出 DWG =================

(defun at-library:collect-getvar (nm)
  "内部：安全读取系统变量（失败返回 nil）。"
  "值或 nil"
  "(at-library:collect-getvar \"FILEDIA\")"
  (setq nm (vl-catch-all-apply 'getvar (list nm)))
  (if (vl-catch-all-error-p nm) nil nm))

(defun at-library:collect-setvar (nm val)
  "内部：安全设置系统变量（失败返回 nil）。"
  "值或 nil"
  "(at-library:collect-setvar \"FILEDIA\" 0)"
  (if (null val)
      nil
      (progn
        (setq val (vl-catch-all-apply 'setvar (list nm val)))
        (if (vl-catch-all-error-p val) nil val))))

(defun at-library:collect-ent-list (ents / res x)
  "内部：把选择集/单个 ename/ename 表统一成 ename 表。"
  "ename 表或 nil"
  "(at-library:collect-ent-list (ssget))"
  (cond
   ((null ents) nil)
   ((= (type ents) 'PICKSET)
    (setq res (vl-catch-all-apply 'pickset:to-list (list ents)))
    (if (vl-catch-all-error-p res) nil res))
   ((= (type ents) 'ENAME) (list ents))
   ((listp ents)
    (foreach x ents
      (cond
       ((= (type x) 'ENAME)
        (setq res (append res (list x))))
       ((= (type x) 'PICKSET)
        (setq res (append res (at-library:collect-ent-list x))))))
    res)
   (t nil)))

(defun at-library:collect-block-name-of (e / raw eff)
  "内部：取块参照/块定义对应的块名（优先动态块有效名）。"
  "字符串或 nil"
  "(at-library:collect-block-name-of (car (entsel)))"
  (if (null e)
      nil
      (progn
        (setq raw (cdr (assoc 2 (entget e))))
        (setq eff (if block:get-effectivename
                      (vl-catch-all-apply 'block:get-effectivename (list e))
                      nil))
        (if (or (null eff) (vl-catch-all-error-p eff) (= eff ""))
            raw
            eff))))

(defun at-library:collect-ents-block-name (ents / lst dxf tp)
  "内部：若 ents 是单个块参照/块定义/块名，返回其块名；否则 nil。"
  "字符串或 nil"
  "(at-library:collect-ents-block-name (ssget))"
  (cond
   ((null ents) nil)
   ((stringp ents) (at-library:meta-trim ents))
   ((= (type ents) 'ENAME)
    (setq dxf (vl-catch-all-apply 'entget (list ents)))
    (if (or (null dxf) (vl-catch-all-error-p dxf))
        nil
        (progn
          (setq tp (cdr (assoc 0 dxf)))
          (cond
           ((= tp "INSERT") (at-library:collect-block-name-of ents))
           ((= tp "BLOCK") (cdr (assoc 2 dxf)))
           (t nil)))))
   ((or (= (type ents) 'PICKSET) (listp ents))
    (setq lst (at-library:collect-ent-list ents))
    (if (and lst (= (length lst) 1) (= (type (car lst)) 'ENAME))
        (at-library:collect-ents-block-name (car lst))
        nil))
   (t nil)))

(defun at-library:collect-export-block (blk file / fd ce doc ms sets ss ins arr
                                        tmpent cmdres err res)
  "内部：把块定义 blk 导出为 DWG 文件 file，成功返回 file。
优先用 -WBLOCK 导出块定义内容；命令不可用时退回 VLA WBlock + 临时块参照。"
  "字符串或 nil"
  "(at-library:collect-export-block \"双开门\" \"D:/lib/门/双开门.dwg\")"
  (if (or (null blk) (= blk "") (not (tblsearch "block" blk)))
      (progn
        (princ (strcat "\nat-library: 块不存在: " (if blk blk "")))
        nil)
      (progn
        (at-library:collect-ensure-parent file)
        (at-library:collect-delete-file file)
        (setq fd (at-library:collect-getvar "FILEDIA")
              ce (at-library:collect-getvar "CMDECHO"))
        (at-library:collect-setvar "FILEDIA" 0)
        (at-library:collect-setvar "CMDECHO" 0)
        (setq res nil)
        ;; 1) 命令行 -WBLOCK（块定义内容展开到模型空间）
        (setq cmdres (vl-catch-all-apply 'command
                                         (list "_.-WBLOCK" file blk)))
        (if (and (not (vl-catch-all-error-p cmdres)) (findfile file))
            (setq res file))
        ;; 2) 备选：VLA WBlock（临时插入块参照 + 临时选择集）
        (if (null res)
            (progn
              (at-library:collect-delete-file file)
              (setq doc (vl-catch-all-apply
                         'vla-get-activedocument
                         (list (vlax-get-acad-object))))
              (if (and doc (not (vl-catch-all-error-p doc)))
                  (progn
                    (setq ms (vl-catch-all-apply 'vla-get-modelspace (list doc)))
                    (if (and ms (not (vl-catch-all-error-p ms)))
                        (progn
                          (setq ins (vl-catch-all-apply
                                     'vla-InsertBlock
                                     (list ms (vlax-3d-point 0.0 0.0 0.0)
                                           blk 1.0 1.0 1.0 0.0)))
                          (if (and ins (not (vl-catch-all-error-p ins)))
                              (progn
                                (setq sets (vl-catch-all-apply
                                            'vla-get-selectionsets (list doc)))
                                (if (and sets (not (vl-catch-all-error-p sets)))
                                    (progn
                                      (setq ss (vl-catch-all-apply
                                                'vla-item
                                                (list sets "ATLIB_WBLOCK")))
                                      (if (vl-catch-all-error-p ss)
                                          (setq ss (vl-catch-all-apply
                                                    'vla-add
                                                    (list sets "ATLIB_WBLOCK"))))
                                      (if (and ss (not (vl-catch-all-error-p ss)))
                                          (progn
                                            (vl-catch-all-apply 'vla-clear (list ss))
                                            (setq arr (vlax-make-safearray
                                                       vlax-vbObject (cons 0 0)))
                                            (vlax-safearray-put-element arr 0 ins)
                                            (vl-catch-all-apply
                                             'vla-additems (list ss arr))
                                            (setq err (vl-catch-all-apply
                                                       'vla-wblock
                                                       (list doc file ss)))
                                            (if (and (not (vl-catch-all-error-p err))
                                                     (findfile file))
                                                (setq res file))
                                            (vl-catch-all-apply
                                             'vla-delete (list ss))))))
                                (setq tmpent (vl-catch-all-apply
                                              'vlax-vla-object->ename
                                              (list ins)))
                                (if (and tmpent (not (vl-catch-all-error-p tmpent)))
                                    (vl-catch-all-apply 'entdel (list tmpent)))
                                (vl-catch-all-apply
                                 'vlax-release-object (list ins))))))))))
        (if (and fd (not (vl-catch-all-error-p fd)))
            (at-library:collect-setvar "FILEDIA" fd))
        (if (and ce (not (vl-catch-all-error-p ce)))
            (at-library:collect-setvar "CMDECHO" ce))
        (if res
            file
            (progn
              (princ (strcat "\nat-library:ai-export-symbol 导出块失败: " blk))
              nil)))))

(defun at-library:collect-export-ents (enames file / doc sets ss objs arr e obj
                                       res err)
  "内部：把 ename 表用 VLA WBlock 导出为 DWG 文件，成功返回 file。"
  "字符串或 nil"
  "(at-library:collect-export-ents (pickset:to-list (ssget)) \"D:/lib/a.dwg\")"
  (if (or (null enames) (null file))
      nil
      (progn
        (at-library:collect-ensure-parent file)
        (at-library:collect-delete-file file)
        (setq doc (vl-catch-all-apply 'vla-get-activedocument
                                      (list (vlax-get-acad-object))))
        (if (or (null doc) (vl-catch-all-error-p doc))
            (progn (princ "\nat-library:ai-export-symbol 无法取得当前文档。") nil)
            (progn
              (setq objs nil)
              (foreach e enames
                (if (and e (= (type e) 'ENAME))
                    (progn
                      (setq obj (vl-catch-all-apply
                                 'vlax-ename->vla-object (list e)))
                      (if (and obj (not (vl-catch-all-error-p obj)))
                          (setq objs (append objs (list obj)))))))
              (if (null objs)
                  (progn
                    (princ "\nat-library:ai-export-symbol 没有可导出的图元。")
                    nil)
                  (progn
                    (setq sets (vl-catch-all-apply
                                'vla-get-selectionsets (list doc)))
                    (if (or (null sets) (vl-catch-all-error-p sets))
                        (progn
                          (princ "\nat-library:ai-export-symbol 无法访问选择集。")
                          nil)
                        (progn
                          (setq ss (vl-catch-all-apply
                                    'vla-item (list sets "ATLIBEXPORT")))
                          (if (vl-catch-all-error-p ss)
                              (setq ss (vl-catch-all-apply
                                        'vla-add (list sets "ATLIBEXPORT"))))
                          (if (or (null ss) (vl-catch-all-error-p ss))
                              (progn
                                (princ "\nat-library:ai-export-symbol 无法创建选择集。")
                                nil)
                              (progn
                                (vl-catch-all-apply 'vla-clear (list ss))
                                (setq arr (vlax-make-safearray
                                           vlax-vbObject
                                           (cons 0 (1- (length objs)))))
                                (vlax-safearray-fill arr objs)
                                (vl-catch-all-apply 'vla-additems (list ss arr))
                                (setq err (vl-catch-all-apply
                                           'vla-wblock (list doc file ss)))
                                (setq res (if (and (not (vl-catch-all-error-p err))
                                                   (findfile file))
                                              file
                                              nil))
                                (vl-catch-all-apply 'vla-delete (list ss))
                                (if res
                                    file
                                    (progn
                                      (princ "\nat-library:ai-export-symbol 导出失败。")
                                      nil)))))))))))))

(defun at-library:ai-export-symbol (ents name file / path lst blk res)
  "AI 调用入口：把选择集/块参照/块定义/图元集合导出为 DWG 文件。
ents: 选择集（pickset）、单个图元 ename、图元 ename 表，或块名（字符串）；
      单个块参照/块定义时优先导出块定义本身；其余图元集合用临时选择集导出。
name: 可选块名提示（ents 无法取得块名且该名称是已定义块时使用）。
file: 输出 DWG 路径（自动补 .dwg 扩展名；目录不存在会创建）。
成功返回导出路径，失败返回 nil 并 princ。"
  "字符串或 nil"
  "(at-library:ai-export-symbol (ssget \"_X\") nil \"D:/lib/门/双开门.dwg\")"
  (setq path (at-library:collect-dwg-path file))
  (cond
   ((null path)
    (princ "\nat-library:ai-export-symbol: 未指定输出文件。")
    nil)
   (t
    (at-library:collect-ensure-parent path)
    (setq blk (at-library:collect-ents-block-name ents))
    (if (and (or (null blk) (= blk ""))
             name (stringp name)
             (/= (at-library:meta-trim name) "")
             (tblsearch "block" (at-library:meta-trim name)))
        (setq blk (at-library:meta-trim name)))
    (cond
     ((and blk (/= blk "") (tblsearch "block" blk))
      (setq res (at-library:collect-export-block blk path)))
     (t
      (setq lst (at-library:collect-ent-list ents))
      (if lst
          (setq res (at-library:collect-export-ents lst path))
          (progn
            (princ "\nat-library:ai-export-symbol: 没有可导出的图元/块。")
            (setq res nil)))))
    (if res
        res
        (progn
          (princ (strcat "\nat-library:ai-export-symbol: 导出失败 " path))
          nil)))))

;; ================= AI 入口：采集符号（导出 + 元数据） =================

(defun at-library:ai-collect-symbol (ents name root meta / r nm defname cat
                                     san file ex meta2 metafile)
  "AI 调用入口：把图元/块参照采集为本地图库符号（导出 DWG + 写元数据）。
ents: 选择集/块参照/块定义/图元 ename 表（同 ai-export-symbol）；
name: 符号名（nil 时取块名，取不到用时间戳）；非法文件名字符替换为 _；
root: 图库根目录（nil 时取 at-library:local-roots 第一个）；
meta: 字符串键 alist（可含 类别 子目录及 编码/规格/型号/供应商/适配孔径/
      最小外径/最大外径/最小线径/最大线径/描述 等字段）。
生成 root/<类别?>/<清理后名称>.dwg，写入元数据，返回 alist：
((\"file\" . 导出路径) (\"name\" . 名称) (\"meta-file\" . 元数据文件路径))；
导出或写元数据失败返回 nil 并 princ。"
  "alist 或 nil"
  "(at-library:ai-collect-symbol (ssget \"_X\") \"双开门\" \"D:/lib\" '((\"类别\" . \"门\")))"
  (setq r (at-library:collect-root root))
  (cond
   ((= r "")
    (princ "\nat-library:ai-collect-symbol: 未配置图库根目录（at-library:local-roots）。")
    nil)
   (t
    (setq nm (if (and name (stringp name)) (at-library:meta-trim name) ""))
    (if (= nm "")
        (progn
          (setq defname (at-library:collect-ents-block-name ents))
          (if (or (null defname) (= defname ""))
              (setq defname (at-library:collect-timestamp)))
          (setq nm defname)))
    (setq cat (at-library:meta-val (at-library:meta-field meta "类别"))
          san (at-library:collect-sanitize nm))
    (setq file (at-library:collect-join-path
                r
                (at-library:collect-join-path
                 (at-library:collect-sanitize-rel cat)
                 (strcat san ".dwg"))))
    (setq ex (at-library:ai-export-symbol ents nm file))
    (if (null ex)
        (progn
          (princ "\nat-library:ai-collect-symbol: 导出失败。")
          nil)
        (progn
          (setq meta2 (if (listp meta) meta nil))
          (setq meta2 (at-library:meta-attach meta2 "文件" ex))
          (if (= (at-library:meta-val (at-library:meta-field meta2 "名称")) "")
              (setq meta2 (at-library:meta-attach meta2 "名称" nm)))
          (setq metafile (at-library:ai-collect-meta san r meta2))
          (if metafile
              (list (cons "file" ex)
                    (cons "name" nm)
                    (cons "meta-file" metafile))
              (progn
                (princ "\nat-library:ai-collect-symbol: 元数据写入失败。")
                nil)))))))

;; ================= 可选：幻灯片 =================

(defun at-library:ai-make-sld (file / path fd ce cmdres res)
  "AI 调用入口（可选）：用 MSLIDE 把当前视图保存为幻灯片文件。
file: 输出 .sld 路径（自动补扩展名，目录不存在会创建）。
成功返回幻灯片路径，失败/不支持返回 nil 并 princ。"
  "字符串或 nil"
  "(at-library:ai-make-sld \"D:/lib/门/双开门\")"
  (setq path (at-library:collect-sld-path file))
  (cond
   ((null path)
    (princ "\nat-library:ai-make-sld: 未指定输出文件。")
    nil)
   (t
    (at-library:collect-ensure-parent path)
    (at-library:collect-delete-file path)
    (setq fd (at-library:collect-getvar "FILEDIA")
          ce (at-library:collect-getvar "CMDECHO"))
    (at-library:collect-setvar "FILEDIA" 0)
    (at-library:collect-setvar "CMDECHO" 0)
    (setq cmdres (vl-catch-all-apply 'command (list "_.MSLIDE" path)))
    (if (and fd (not (vl-catch-all-error-p fd)))
        (at-library:collect-setvar "FILEDIA" fd))
    (if (and ce (not (vl-catch-all-error-p ce)))
        (at-library:collect-setvar "CMDECHO" ce))
    (setq res (if (and (not (vl-catch-all-error-p cmdres))
                       (findfile path))
                  path
                  nil))
    (if res
        res
        (progn
          (princ "\nat-library:ai-make-sld: 当前 CAD 不支持 MSLIDE 或保存失败。")
          nil)))))

;; ================= 交互入口 =================

(defun at-library:collect-symbol (/ ss defname name defroot root cat meta res)
  "交互入口：选图元/块参照 → 输入名称 → 输入图库目录 → 采集入库。"
  "alist 或 nil"
  "(at-library:collect-symbol)"
  (@:help '("采集为图库符号：选择图元或块参照，输入名称与图库根目录后导出 DWG 并写元数据。"))
  (setq ss (ssget "\n选择要采集的图元/块参照: "))
  (cond
   ((null ss)
    (princ "\n未选择图元。")
    nil)
   (t
    (setq defname (at-library:collect-ents-block-name ss))
    (if (or (null defname) (= defname ""))
        (setq defname (at-library:collect-timestamp)))
    (setq name (getstring T (strcat "\n符号名称 <" defname ">: ")))
    (if (= (at-library:meta-trim name) "")
        (setq name defname))
    (setq defroot (car (at-library:local-roots-list)))
    (if (or (null defroot) (= defroot "")) (setq defroot ""))
    (setq root (getstring T (strcat "\n图库根目录"
                                    (if (= defroot "") "" (strcat " <" defroot ">"))
                                    ": ")))
    (if (= (at-library:meta-trim root) "")
        (setq root defroot))
    (cond
     ((= (at-library:meta-trim root) "")
      (princ "\n未指定图库根目录。")
      nil)
     (t
      (setq cat (getstring T "\n类别子目录（可空）: "))
      (setq meta (if (/= (at-library:meta-trim cat) "")
                     (list (cons "类别" (at-library:meta-trim cat)))
                     nil))
      (setq res (at-library:ai-collect-symbol ss name root meta))
      (if res
          (princ (strcat "\n已采集图库符号: " (cdr (assoc "file" res))
                         "，元数据: " (cdr (assoc "meta-file" res))))
          (princ "\n采集失败。"))
      res)))))

(defun at-library:collect-parse-kv (s / res pos seg k v rest)
  "内部：解析「字段=值;字段=值」为字符串键 alist。"
  "alist"
  "(at-library:collect-parse-kv \"名称=双开门;规格=M6\")"
  (setq res nil rest (if (stringp s) s ""))
  (while (/= (at-library:meta-trim rest) "")
    (setq pos (vl-string-search ";" rest))
    (if pos
        (setq seg (if (> pos 0) (substr rest 1 pos) "")
              rest (substr rest (+ pos 2)))
        (setq seg rest rest ""))
    (setq seg (at-library:meta-trim seg))
    (if (/= seg "")
        (progn
          (setq pos (vl-string-search "=" seg))
          (if pos
              (progn
                (setq k (at-library:meta-trim
                         (if (> pos 0) (substr seg 1 pos) ""))
                      v (at-library:meta-trim (substr seg (+ pos 2))))
                (if (/= k "")
                    (setq res (append res (list (cons k v))))))))))
  res)

(defun at-library:metadata-edit (/ file root name path rows row pair
                                 schema key input meta res)
  "交互入口：编辑本地图库 dwg 的元数据（写入 catalog CSV）。"
  "alist 或 nil"
  "(at-library:metadata-edit)"
  (@:help '("编辑图库元数据：选择 dwg 文件，输入 字段=值;字段=值 更新元数据。"))
  (setq file (getfiled "选择要编辑元数据的 DWG 文件" "" "dwg" 0))
  (cond
   ((null file)
    (princ "\n未选择文件。")
    nil)
   (t
    (setq root (at-library:collect-root nil))
    (if (= root "")
        (setq root (vl-filename-directory file)))
    (setq name (at-library:meta-path-base file)
          path (at-library:collect-catalog-path root)
          rows (if (and path (findfile path))
                   (at-library:meta-load path)
                   nil)
          row (at-library:collect-find-row rows file name))
    (princ (strcat "\n当前元数据（" (if row "已有" "新建") "）:"))
    (if row
        (progn
          (setq schema (at-library:meta-schema))
          (foreach key schema
            (setq pair (at-library:meta-field-direct row key))
            (if (and pair (/= (at-library:meta-val pair) ""))
                (princ (strcat "\n  " key "=" (at-library:meta-val pair)))))))
    (setq input (getstring T
                           "\n输入 字段=值;字段=值（如 名称=双开门;规格=M6;类别=门，回车=不改）: "))
    (setq meta (at-library:collect-parse-kv input))
    (setq meta (at-library:meta-attach meta "文件" file))
    (if (= (at-library:meta-val (at-library:meta-field meta "名称")) "")
        (setq meta (at-library:meta-attach meta "名称" name)))
    (setq res (at-library:ai-collect-meta name root meta))
    (if res
        (princ (strcat "\n元数据已保存: " res))
        (princ "\n元数据保存失败。"))
    res)))

(princ)

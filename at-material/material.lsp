;;; ============================================================
;;; at-material/material.lsp — 材料设备目录检查与材料表统计
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R4.1（需求 Z9）
;;; 定位：自检辅助。目录由项目维护，本工具只比对并输出「已登记/未登记/
;;;       限制/禁止」提示，不替代施工图审查或产品认证。
;;; 目录格式：CSV（UTF-8），表头须含「名称」，可选「类别/规格/厂商/状态/依据/单位」。
;;; 匹配规则：图块名或属性值包含目录行的「名称」或「规格」即视为已登记。
;;; 入口：at-material:check（交互）/ at-material:ai-check（AI，无交互）
;;; ============================================================
(vl-load-com)

(@:define-config '@material:catalog-file "" "材料设备目录 CSV 路径；空=每次选择")
(@:define-config '@material:report-file "" "材料检查报告 CSV 输出路径；空=不写文件")
(@:define-config '@material:bom-file "" "材料表 CSV 输出路径；空=不写文件")
(@:define-config '@material:whitelist "*图框*,*标题*,*TK-*"
                 "不参与检查的块名模式，逗号分隔（支持 * 与 ?）")

(@:add-menus
 '(("材料设备"
    ("目录检查" "(at-material:check)")
    ("材料表统计" "(at-material:bom)")
    ("显示目录" "(at-material:catalog-show)"))))

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-material:trim (s)
  "去掉字符串首尾空格。"
  "字符串"
  "(at-material:trim \"  abc \") => \"abc\""
  (setq s (if (stringp s) s ""))
  (while (and (> (strlen s) 0) (= (substr s 1 1) " "))
    (setq s (substr s 2)))
  (while (and (> (strlen s) 0)
              (= (substr s (strlen s) 1) " "))
    (setq s (substr s 1 (1- (strlen s)))))
  s)

(defun at-material:split-simple (str sep / res cur i ch)
  "按单字符分隔符拆分字符串（不去空项）。"
  "字符串表"
  "(at-material:split-simple \"a,b\" \",\") => (\"a\" \"b\")"
  (setq res nil cur "" i 1)
  (while (<= i (strlen (if (stringp str) str "")))
    (setq ch (substr str i 1))
    (if (= ch sep)
        (setq res (cons cur res) cur "")
      (setq cur (strcat cur ch)))
    (setq i (1+ i)))
  (reverse (cons cur res)))

(defun at-material:csv-split (line / res cur i ch inq)
  "拆分一行 CSV，支持双引号包裹与双引号转义。"
  "字符串表"
  "(at-material:csv-split \"a,\\\"b,c\\\"\") => (\"a\" \"b,c\")"
  (setq res nil cur "" i 1 inq nil)
  (while (<= i (strlen (if (stringp line) line "")))
    (setq ch (substr line i 1))
    (cond
      ((= ch "\"")
       (if (and inq (= (substr line (1+ i) 1) "\""))
           (progn (setq cur (strcat cur "\"")) (setq i (1+ i)))
         (setq inq (not inq))))
      ((and (= ch ",") (null inq))
       (setq res (cons cur res) cur ""))
      (t (setq cur (strcat cur ch))))
    (setq i (1+ i)))
  (reverse (cons cur res)))

(defun at-material:csv-cell (x)
  "CSV 单元格转义（逗号/引号/换行替换为安全字符）。"
  "字符串"
  "(at-material:csv-cell \"a,b\") => \"a，b\""
  (setq x (cond ((null x) "")
                ((stringp x) x)
                ((numberp x) (rtos x 2 3))
                (t (vl-princ-to-string x))))
  (while (vl-string-search "," x) (setq x (vl-string-subst "，" "," x)))
  (while (vl-string-search "\"" x) (setq x (vl-string-subst "”" "\"" x)))
  (while (vl-string-search "\n" x) (setq x (vl-string-subst " " "\n" x)))
  x)

(defun at-material:csv-save (rows file / fp row)
  "二维表写 CSV（UTF-8，无 BOM）；成功返回文件路径。"
  "字符串或 nil"
  "(at-material:csv-save rows \"d:/material.csv\")"
  (if (or (null rows) (null file) (= file ""))
      (progn (princ "\nat-material: 无数据或路径为空。") nil)
    (progn
      (setq fp (open file "w"))
      (if (null fp)
          (progn (princ (strcat "\nat-material: 无法写入 " file)) nil)
        (progn
          (foreach row rows
            (write-line
             (at-material:join (mapcar 'at-material:csv-cell row) ",") fp))
          (close fp)
          (princ (strcat "\nat-material: 已写入 " file))
          file)))))

(defun at-material:join (lst sep / s x)
  "用分隔符拼接字符串表。"
  "字符串"
  "(at-material:join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") x (strcat s sep x))))
  s)

(defun at-material:pat-match (str pat / s p)
  "简单通配匹配，支持 * 与 ?，不区分大小写。"
  "T 或 nil"
  "(at-material:pat-match \"TK-A3\" \"TK-*\") => T"
  (setq s (strcase (if (stringp str) str "")))
  (setq p (strcase (if (stringp pat) pat "")))
  (cond
    ((= p "") (= s ""))
    ((= (substr p 1 1) "*")
     (if (= (strlen p) 1)
         T
       (if (at-material:pat-match s (substr p 2))
           T
         (if (= s "") nil (at-material:pat-match (substr s 2) p)))))
    ((= s "") nil)
    ((or (= (substr p 1 1) "?")
         (= (substr p 1 1) (substr s 1 1)))
     (at-material:pat-match (substr s 2) (substr p 2)))
    (t nil)))

(defun at-material:whitelist (/ s res p)
  "读取白名单块名模式表（配置为空时返回 nil）。"
  "字符串表或 nil"
  "(at-material:whitelist)"
  (setq s (if (@:get-config '@material:whitelist)
              (@:get-config '@material:whitelist) ""))
  (setq res nil)
  (foreach p (at-material:split-simple s ",")
    (setq p (at-material:trim p))
    (if (/= p "") (setq res (cons p res))))
  (reverse res))

(defun at-material:whitelisted-p (name / hit)
  "块名是否命中白名单。"
  "T 或 nil"
  "(at-material:whitelisted-p \"TK-A3\")"
  (setq hit nil)
  (foreach p (at-material:whitelist)
    (if (at-material:pat-match name p) (setq hit T)))
  (if hit T nil))

(defun at-material:ent-list (ss / res i n)
  "选择集 / ename / ename 列表统一成 ename 列表。"
  "ename 列表或 nil"
  "(at-material:ent-list (ssget))"
  (cond
    ((null ss) nil)
    ((listp ss) ss)
    ((= (type ss) 'ENAME) (list ss))
    ((= (type ss) 'PICKSET)
     (setq res nil i 0 n (sslength ss))
     (while (< i n)
       (setq res (cons (ssname ss i) res))
       (setq i (1+ i)))
     (reverse res))
    (t nil)))

(defun at-material:attribs (e / sub ed res)
  "读取块参照属性表 ((标签 . 值) ...)。"
  "alist 或 nil"
  "(at-material:attribs (car (entsel)))"
  (setq sub (entnext e) res nil)
  (while (and sub (setq ed (entget sub))
              (/= "SEQEND" (cdr (assoc 0 ed))))
    (if (= "ATTRIB" (cdr (assoc 0 ed)))
        (setq res (cons (cons (cdr (assoc 2 ed))
                              (if (cdr (assoc 1 ed)) (cdr (assoc 1 ed)) ""))
                        res)))
    (setq sub (entnext sub)))
  (reverse res))

(defun at-material:ent-text (e / txt pair)
  "图块的匹配文本：块名 + 全部属性标签/值。"
  "字符串"
  "(at-material:ent-text (car (entsel)))"
  (setq txt (strcat (if (entity:getdxf e 2) (entity:getdxf e 2) "") " "))
  (foreach pair (at-material:attribs e)
    (setq txt (strcat txt (car pair) " " (cdr pair) " ")))
  txt)

(defun at-material:contains-p (hay needle / h n)
  "不区分大小写的子串包含判断（needle 为空返回 nil）。"
  "T 或 nil"
  "(at-material:contains-p \"断桥铝合金窗 C65\" \"铝合金\") => T"
  (setq h (strcase (if (stringp hay) hay ""))
        n (strcase (if (stringp needle) needle "")))
  (if (= n "") nil (if (vl-string-search n h) T nil)))

;;; ---------------------------------------------------------------
;;; 目录
;;; ---------------------------------------------------------------

(defun at-material:catalog-index (header / idx i name)
  "表头名 → 列序号 alist。"
  "alist"
  "(at-material:catalog-index '(\"名称\" \"规格\")) => ((\"名称\" . 0) (\"规格\" . 1))"
  (setq idx nil i 0)
  (foreach name header
    (setq idx (cons (cons (at-material:trim name) i) idx))
    (setq i (1+ i)))
  (reverse idx))

(defun at-material:cell (cells n)
  "取第 n 列（越界返回空串）。"
  "字符串"
  "(at-material:cell '(\"a\" \"b\") 1) => \"b\""
  (if (and (numberp n) (nth n cells)) (nth n cells) ""))

(defun at-material:catalog-load (file / fp header idx line cells rows name
                                 category spec vendor status basis unit
                                 i h hit)
  "读取材料设备目录 CSV，返回行 alist（字符串键）或 nil。
必需列：名称；可选列：类别/规格/厂商/状态/依据/单位。"
  "行表或 nil"
  "(at-material:catalog-load \"catalog-sample.csv\")"
  (cond
    ((or (null file) (= file "") (null (findfile file)))
     (princ (strcat "\nat-material: 目录文件不存在 "
                    (if file file "")))
     nil)
    (t
     (setq fp (open file "r"))
     (if (null fp)
         (progn (princ (strcat "\nat-material: 无法读取 " file)) nil)
       (progn
         (setq header (at-material:csv-split (read-line fp))
               idx (at-material:catalog-index header)
               rows nil)
         ;; 容忍 UTF-8 BOM 或「材料名称」等列名
         (if (null (assoc "名称" idx))
             (progn
               (setq i 0 hit nil)
               (foreach h header
                 (if (and (null hit) (vl-string-search "名称" h))
                     (setq hit (cons "名称" i)))
                 (setq i (1+ i)))
               (if hit (setq idx (cons hit idx)))))
         (if (null (assoc "名称" idx))
             (progn
               (close fp)
               (princ "\nat-material: 目录缺少「名称」列。")
               nil)
           (progn
             (while (setq line (read-line fp))
               (if (/= (at-material:trim line) "")
                   (progn
                     (setq cells (at-material:csv-split line)
                           name (at-material:trim
                                 (at-material:cell cells (cdr (assoc "名称" idx))))
                           category (at-material:trim
                                     (at-material:cell
                                      cells (cdr (assoc "类别" idx))))
                           spec (at-material:trim
                                 (at-material:cell cells (cdr (assoc "规格" idx))))
                           vendor (at-material:trim
                                   (at-material:cell cells (cdr (assoc "厂商" idx))))
                           status (at-material:trim
                                   (at-material:cell cells (cdr (assoc "状态" idx))))
                           basis (at-material:trim
                                  (at-material:cell cells (cdr (assoc "依据" idx))))
                           unit (at-material:trim
                                 (at-material:cell cells (cdr (assoc "单位" idx)))))
                     (if (/= name "")
                         (setq rows
                               (cons (list (cons "category" category)
                                           (cons "name" name)
                                           (cons "spec" spec)
                                           (cons "vendor" vendor)
                                           (cons "status" (if (= status "") "未标注" status))
                                           (cons "basis" basis)
                                           (cons "unit" unit))
                                     rows))))))
             (close fp)
             (reverse rows))))))))

(defun at-material:row-match-p (txt row / name spec)
  "目录行是否命中匹配文本（名称或规格子串命中）。"
  "T 或 nil"
  "(at-material:row-match-p \"C65 铝合金窗\" '((\"name\" . \"铝合金窗\")))"
  (setq name (cdr (assoc "name" row))
        spec (cdr (assoc "spec" row)))
  (if (or (at-material:contains-p txt name)
          (at-material:contains-p txt spec))
      T nil))

(defun at-material:find-row (txt catalog / hit r)
  "返回首个命中的目录行；未命中返回 nil。"
  "alist 或 nil"
  "(at-material:find-row \"C65\" catalog)"
  (setq hit nil)
  (foreach r catalog
    (if (and (null hit) (at-material:row-match-p txt r)) (setq hit r)))
  hit)

;;; ---------------------------------------------------------------
;;; 检查与统计
;;; ---------------------------------------------------------------

(defun at-material:scan (ss catalog / hits e row txt)
  "扫描块参照，返回 ((ename . 目录行) ...)；白名单块跳过。"
  "点对表或 nil"
  "(at-material:scan (ssget '((0 . \"INSERT\"))) catalog)"
  (setq hits nil)
  (foreach e (at-material:ent-list ss)
    (if (and (= (entity:getdxf e 0) "INSERT")
             (not (at-material:whitelisted-p (entity:getdxf e 2))))
        (progn
          (setq txt (at-material:ent-text e)
                row (at-material:find-row txt catalog))
          (if row (setq hits (cons (cons e row) hits))))))
  (reverse hits))

(defun at-material:ai-check (ss catalog / hits e row txt unreg
                             allowed restricted forbidden other)
  "AI 入口：目录合规检查（不取点、不弹框），返回统计与明细 alist 或 nil。"
  "alist 或 nil"
  "(at-material:ai-check (ssget '((0 . \"INSERT\")))
   (at-material:catalog-load \"catalog-sample.csv\"))"
  (if (or (null catalog) (null (listp catalog)))
      (progn (princ "\nat-material: 目录为空或未加载。") nil)
    (progn
      (setq hits nil unreg nil allowed 0 restricted 0 forbidden 0 other 0)
      (foreach e (at-material:ent-list ss)
        (if (and (= (entity:getdxf e 0) "INSERT")
                 (not (at-material:whitelisted-p (entity:getdxf e 2))))
            (progn
              (setq txt (at-material:ent-text e)
                    row (at-material:find-row txt catalog))
              (if row
                  (progn
                    (setq hits (cons (cons e row) hits))
                    (cond ((= (cdr (assoc "status" row)) "禁止")
                           (setq forbidden (1+ forbidden)))
                          ((= (cdr (assoc "status" row)) "限制")
                           (setq restricted (1+ restricted)))
                          ((= (cdr (assoc "status" row)) "允许")
                           (setq allowed (1+ allowed)))
                          (t (setq other (1+ other)))))
                (setq unreg (cons e unreg))))))
      (list (cons "allowed" allowed)
            (cons "restricted" restricted)
            (cons "forbidden" forbidden)
            (cons "unlabeled" other)
            (cons "unregistered" (length unreg))
            (cons "hits" (reverse hits))
            (cons "unregistered-ents" (reverse unreg))))))

(defun at-material:ai-report (ss catalog)
  "AI 入口别名：同 at-material:ai-check，便于计划/文档统一按 report 调用。"
  "alist 或 nil"
  "(at-material:ai-report (ssget '((0 . \"INSERT\"))) catalog)"
  (at-material:ai-check ss catalog))

(defun at-material:report-rows (report / rows pair e row)
  "把检查结果转成报告行（首行表头）。"
  "二维表或 nil"
  "(at-material:report-rows (at-material:ai-check ss catalog))"
  (if (null report)
      nil
    (progn
      (setq rows (list (list "状态" "类别" "名称" "规格" "厂商" "图块名"
                             "图层" "依据")))
      (foreach pair (cdr (assoc "hits" report))
        (setq e (car pair) row (cdr pair))
        (setq rows
              (append rows
                      (list (list (cdr (assoc "status" row))
                                  (cdr (assoc "category" row))
                                  (cdr (assoc "name" row))
                                  (cdr (assoc "spec" row))
                                  (cdr (assoc "vendor" row))
                                  (entity:getdxf e 2)
                                  (entity:getdxf e 8)
                                  (cdr (assoc "basis" row)))))))
      (foreach e (cdr (assoc "unregistered-ents" report))
        (setq rows
              (append rows
                      (list (list "未登记" "" "" "" ""
                                  (entity:getdxf e 2)
                                  (entity:getdxf e 8)
                                  "目录无匹配项")))))
      rows)))

(defun at-material:bom-rows (report / rows pair row key counts qty)
  "按目录行汇总材料数量，返回二维表（首行表头）。"
  "二维表或 nil"
  "(at-material:bom-rows (at-material:ai-check ss catalog))"
  (if (null report)
      nil
    (progn
      (setq counts nil)
      (foreach pair (cdr (assoc "hits" report))
        (setq row (cdr pair)
              key (at-material:join
                   (list (cdr (assoc "category" row))
                         (cdr (assoc "name" row))
                         (cdr (assoc "spec" row))
                         (cdr (assoc "vendor" row))
                         (cdr (assoc "unit" row))) "\t"))
        (if (setq qty (assoc key counts))
            (setq counts (subst (cons key (1+ (cdr qty))) qty counts))
          (setq counts (cons (cons key 1) counts))))
      (setq rows (list (list "类别" "名称" "规格" "厂商" "单位" "数量")))
      (foreach pair (reverse counts)
        (setq key (at-material:split-simple (car pair) "\t"))
        (setq rows
              (append rows
                      (list (append key (list (itoa (cdr pair))))))))
      rows)))

(defun at-material:print-report (report / rows row line x)
  "命令行打印检查统计与明细。"
  "nil"
  "(at-material:print-report (at-material:ai-check ss catalog))"
  (if report
      (progn
        (princ "\n=== 材料设备目录检查（自检辅助，不代表审查结论）===")
        (princ (strcat "\n  允许 " (itoa (cdr (assoc "allowed" report)))
                       " / 限制 " (itoa (cdr (assoc "restricted" report)))
                       " / 禁止 " (itoa (cdr (assoc "forbidden" report)))
                       " / 未标注 " (itoa (cdr (assoc "unlabeled" report)))
                       " / 未登记 " (itoa (cdr (assoc "unregistered" report)))))
        (setq rows (at-material:report-rows report))
        (foreach row rows
          (setq line "")
          (foreach x row
            (setq line (strcat line (if (= line "") "" " | ") (if x x ""))))
          (princ (strcat "\n  " line))))
    (princ "\nat-material: 无检查结果。"))
  (princ))

(defun at-material:catalog-show (catalog / file row)
  "命令行显示材料设备目录；未传入时按配置/交互加载。"
  "目录行表或 nil"
  "(at-material:catalog-show)"
  (if (null catalog)
      (progn
        (setq file (@:get-config '@material:catalog-file))
        (if (or (null file) (= file ""))
            (setq file (getfiled "选择材料设备目录 CSV" "" "csv" 0)))
        (setq catalog (if (and file (/= file ""))
                          (at-material:catalog-load file) nil))))
  (if catalog
      (progn
        (princ "\n=== 材料设备目录 ===")
        (foreach row catalog
          (princ (strcat "\n  [" (cdr (assoc "status" row)) "] "
                         (cdr (assoc "category" row)) " / "
                         (cdr (assoc "name" row)) " / "
                         (cdr (assoc "spec" row)) " / "
                         (cdr (assoc "vendor" row)))))
        (princ (strcat "\n  共 " (itoa (length catalog)) " 条。")))
    (princ "\nat-material: 目录为空。"))
  (princ)
  catalog)

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-material:check (/ file catalog ss report rows)
  "交互命令：加载目录、选择块参照、输出检查报告并按配置写 CSV。"
  "报告 alist 或 nil"
  "(at-material:check)"
  (setq file (@:get-config '@material:catalog-file))
  (if (or (null file) (= file ""))
      (setq file (getfiled "选择材料设备目录 CSV" "" "csv" 0)))
  (setq catalog (if (and file (/= file ""))
                    (at-material:catalog-load file) nil))
  (if (null catalog)
      (progn (princ "\nat-material: 未加载目录，已取消。") nil)
    (progn
      (setq ss (ssget '((0 . "INSERT"))))
      (if (null ss)
          (progn (princ "\nat-material: 未选择块参照。") nil)
        (progn
          (setq report (at-material:ai-check ss catalog))
          (at-material:print-report report)
          (setq rows (at-material:report-rows report))
          (if (and (@:get-config '@material:report-file)
                   (/= (@:get-config '@material:report-file) ""))
              (at-material:csv-save rows (@:get-config '@material:report-file)))
          report)))))

(defun at-material:bom (ss catalog / file report rows row)
  "统计材料数量：传 ss + catalog 时无交互返回二维表；省略参数时交互选目录/块并打印。
参数：ss 选择集/ename 表；catalog 为 at-material:catalog-load 的行表。"
  "二维表或 nil"
  "(at-material:bom (ssget '((0 . \"INSERT\"))) catalog) / (at-material:bom)"
  (if (and ss catalog (listp catalog))
      (at-material:bom-rows (at-material:ai-check ss catalog))
    (progn
      (setq file (@:get-config '@material:catalog-file))
      (if (or (null file) (= file ""))
          (setq file (getfiled "选择材料设备目录 CSV" "" "csv" 0)))
      (setq catalog (if (and file (/= file ""))
                        (at-material:catalog-load file) nil))
      (if (null catalog)
          (progn (princ "\nat-material: 未加载目录，已取消。") nil)
        (progn
          (setq ss (if ss ss (ssget '((0 . "INSERT")))))
          (if (null ss)
              (progn (princ "\nat-material: 未选择块参照。") nil)
            (progn
              (setq report (at-material:ai-check ss catalog)
                    rows (at-material:bom-rows report))
              (at-material:print-report report)
              (princ "\n=== 材料表统计（已登记项）===")
              (foreach row rows
                (princ (strcat "\n  " (at-material:join row " | "))))
              (if (and (@:get-config '@material:bom-file)
                       (/= (@:get-config '@material:bom-file) ""))
                  (at-material:csv-save rows (@:get-config '@material:bom-file)))
              rows)))))))

;;; ============================================================
;;; at-green/green.lsp — 绿色建筑评分表 + 绿色建材标识申报表
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R5（需求 Z11）
;;; 定位：自检辅助。指标、分值、等级阈值均为示例，须按项目适用评价标准校核；
;;;       只做汇总/出表，不替代绿色建筑评价或标识认定。
;;; 入口：at-green:ai-score（AI，无交互）/ at-green:score-file（交互）
;;;       at-green:ai-material-decl（绿色建材申报表 CSV）
;;; ============================================================
(vl-load-com)

(@:define-config '@green:criteria-file "" "评分指标文件(.lsp，末表达式返回指标表)；空=内置示例")
(@:define-config '@green:report-file "" "评分表 CSV 输出路径；空=交互时再选择")
(@:define-config '@green:material-file "" "绿色建材申报表 CSV 输出路径；空=不自动写")

(@:add-menus
 '(("绿色建筑"
    ("评分表（答案文件）" "(at-green:score-file)")
    ("显示评分指标" "(at-green:criteria-show)")
    ("评分说明" "(at-green:help)"))))

;; 等级阈值（示例值，按项目适用评价标准校核）
(setq at-green:levels
      '(("一星级" . 60) ("二星级" . 75) ("三星级" . 90)))

;;; ---------------------------------------------------------------
;;; 指标表（示例指标，非正式评价标准）
;;; ---------------------------------------------------------------

(defun at-green:item (code name level mx mode source note)
  "构造一条评分指标（字符串键 alist）。"
  "alist"
  "(at-green:item \"G1\" \"控制项：基本规定\" \"control\" 0 \"manual\" \"示例\" \"\")"
  (list (cons "code" code)
        (cons "name" name)
        (cons "level" level)
        (cons "max" mx)
        (cons "mode" mode)
        (cons "source" source)
        (cons "note" note)))

(setq at-green:criteria
      (list
       (at-green:item "G1" "控制项：基本规定" "control" 0 "manual"
                       "示例指标-待校核" "不满足则总分记 0")
       (at-green:item "G2" "控制项：室内空气质量" "control" 0 "manual"
                       "示例指标-待校核" "不满足则总分记 0")
       (at-green:item "G3" "节能与能源利用" "score" 20 "auto"
                       "示例指标-待校核" "由调用方传入得分")
       (at-green:item "G4" "节水与水资源利用" "score" 15 "auto"
                       "示例指标-待校核" "由调用方传入得分")
       (at-green:item "G5" "节材与材料资源利用" "score" 15 "auto"
                       "示例指标-待校核" "由调用方传入得分")
       (at-green:item "G6" "室内环境质量" "score" 20 "auto"
                       "示例指标-待校核" "由调用方传入得分")
       (at-green:item "G7" "施工与运营管理" "score" 10 "manual"
                       "示例指标-待校核" "由调用方传入得分")
       (at-green:item "G8" "生活方式与创新" "score" 10 "manual"
                       "示例指标-待校核" "由调用方传入得分")
       (at-green:item "G9" "绿色建材应用" "score" 10 "auto"
                       "示例指标-待校核" "由调用方传入得分")
       (at-green:item "G10" "加分项：创新与提高" "bonus" 10 "manual"
                       "示例指标-待校核" "加分项，单独累计")))

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-green:join (lst sep / s x)
  "用分隔符拼接字符串表。"
  "字符串"
  "(at-green:join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") (if x x "") (strcat s sep (if x x "")))))
  s)

(defun at-green:fmt (x)
  "把值转成字符串。"
  "字符串"
  "(at-green:fmt 2.5) => \"2.50\""
  (cond ((null x) "")
        ((stringp x) x)
        ((numberp x) (rtos x 2 2))
        (t (vl-princ-to-string x))))

(defun at-green:truthy-p (x)
  "控制项判定：T/非零数字/除「0 否 不满足 N NO 空」外的字符串视为满足。"
  "T 或 nil"
  "(at-green:truthy-p \"满足\") => T"
  (if (null x)
      nil
    (cond
      ((numberp x) (/= x 0))
      ((stringp x)
       (not (member (strcase x) '("0" "否" "不满足" "N" "NO" ""))))
      (t T))))

(defun at-green:score-value (x mx / v)
  "把答案转成得分：非数字记 0，负数记 0，超过满分按满分截断。"
  "实数"
  "(at-green:score-value \"18\" 20) => 18.0"
  (setq v (cond ((numberp x) x)
                ((stringp x) (atof x))
                (t 0.0)))
  (if (< v 0.0) (setq v 0.0))
  (if (and (numberp mx) (> v mx)) (setq v mx))
  v)

(defun at-green:level-threshold (level / hit pair)
  "取等级阈值；未配置返回 nil。"
  "实数或 nil"
  "(at-green:level-threshold \"二星级\") => 75"
  (setq hit nil)
  (foreach pair at-green:levels
    (if (= (car pair) level) (setq hit (cdr pair))))
  hit)

(defun at-green:level-for (score / hit pair)
  "按分数取最高达到的等级；低于最低阈值返回「未达星级」。"
  "字符串"
  "(at-green:level-for 76) => \"二星级\""
  (setq hit "未达星级")
  (foreach pair at-green:levels
    (if (>= score (cdr pair)) (setq hit (car pair))))
  hit)

;;; ---------------------------------------------------------------
;;; 指标 / 答案文件
;;; ---------------------------------------------------------------

(defun at-green:criteria-valid-p (tab / ok item lvl)
  "校验指标表：code/level/max 必须存在且类型正确。"
  "T 或 nil"
  "(at-green:criteria-valid-p at-green:criteria) => T"
  (setq ok (if (and tab (listp tab)) T nil))
  (foreach item tab
    (setq lvl (cdr (assoc "level" item)))
    (if (not (and (listp item)
                  (stringp (cdr (assoc "code" item)))
                  (member lvl '("control" "score" "bonus"))
                  (numberp (cdr (assoc "max" item)))))
        (setq ok nil)))
  (if ok T nil))

(defun at-green:criteria-load (file / res)
  "从 .lsp 文件加载指标表（末表达式返回 at-green:item 表）；失败 nil。"
  "指标表或 nil"
  "(at-green:criteria-load \"d:/green-criteria.lsp\")"
  (cond
    ((or (null file) (= file "") (null (findfile file)))
     (princ (strcat "\nat-green: 指标文件不存在 " (if file file "")))
     nil)
    (t
     (setq res (vl-catch-all-apply 'load (list file)))
     (if (or (vl-catch-all-error-p res) (not (at-green:criteria-valid-p res)))
         (progn (princ "\nat-green: 指标文件无效（需 code/level/max）。") nil)
       res))))

(defun at-green:criteria-active (/ file tab)
  "取当前指标表：配置了文件且有效则用文件，否则用内置示例。"
  "指标表"
  "(at-green:criteria-active)"
  (setq file (@:get-config '@green:criteria-file))
  (if (and file (/= file ""))
      (setq tab (at-green:criteria-load file)))
  (if tab tab at-green:criteria))

(defun at-green:answers-load (file / res)
  "从 .lsp 文件加载答案表（末表达式返回 ((编号 . 判定) ...)）；失败 nil。"
  "alist 或 nil"
  "(at-green:answers-load \"d:/answers.lsp\")"
  (cond
    ((or (null file) (= file "") (null (findfile file)))
     (princ (strcat "\nat-green: 答案文件不存在 " (if file file "")))
     nil)
    (t
     (setq res (vl-catch-all-apply 'load (list file)))
     (if (or (vl-catch-all-error-p res) (not (listp res)))
         (progn (princ "\nat-green: 答案文件无效（末表达式须返回 alist）。") nil)
       res))))

;;; ---------------------------------------------------------------
;;; 评分
;;; ---------------------------------------------------------------

(defun at-green:score (answers criteria / rows missing total maxsum ctl-ok
                       item code name lvl mx note val sc)
  "按指标表汇总答案。answers 为 ((编号 . 判定) ...)，控制项缺失视为不满足。
返回字符串键 alist：control-ok / score / max / level / threshold / missing / rows。"
  "alist"
  "(at-green:score '((\"G1\" . T) (\"G2\" . T) (\"G3\" . 18)) at-green:criteria)"
  (if (null criteria) (setq criteria at-green:criteria))
  (setq rows (list (list "编号" "名称" "类别" "判定" "得分" "满分" "说明"))
        missing nil total 0.0 maxsum 0.0 ctl-ok T)
  (foreach item criteria
    (setq code (cdr (assoc "code" item))
          name (cdr (assoc "name" item))
          lvl (cdr (assoc "level" item))
          mx (cdr (assoc "max" item))
          note (if (cdr (assoc "note" item)) (cdr (assoc "note" item)) "")
          val (cdr (assoc code answers)))
    (cond
      ((= lvl "control")
       (if (at-green:truthy-p val)
           (setq rows (append rows
                              (list (list code name "控制项" "满足" "" "0" note))))
         (setq ctl-ok nil
               missing (cons code missing)
               rows (append rows
                            (list (list code name "控制项" "不满足" "" "0" note))))))
      (t
       (setq sc (at-green:score-value val mx))
       (setq total (+ total sc)
             maxsum (+ maxsum (if (numberp mx) mx 0.0)))
       (setq rows (append rows
                          (list (list code name
                                      (if (= lvl "bonus") "加分项" "评分项")
                                      (if (or (null val) (= (at-green:fmt val) ""))
                                          "未填" (at-green:fmt val))
                                      (rtos sc 2 2)
                                      (if (numberp mx) (rtos mx 2 0) "0")
                                      note)))))))
  (if (null ctl-ok) (setq total 0.0))
  (list (cons "control-ok" (if ctl-ok T nil))
        (cons "score" total)
        (cons "max" maxsum)
        (cons "level" (if ctl-ok (at-green:level-for total) "不合格"))
        (cons "threshold" (if ctl-ok
                               (at-green:level-threshold (at-green:level-for total))
                             nil))
        (cons "missing" (reverse missing))
        (cons "rows" rows)))

(defun at-green:ai-score (answers)
  "AI 入口：按当前指标表评分（不取点、不弹框），返回 alist。
answers 为 ((编号 . 判定) ...)；控制项缺省/不满足时总分 0。"
  "alist"
  "(at-green:ai-score '((\"G1\" . T) (\"G2\" . T) (\"G3\" . 18)))"
  (at-green:score answers (at-green:criteria-active)))

(defun at-green:print-result (res / row line x)
  "命令行打印评分摘要与明细。"
  "nil"
  "(at-green:print-result (at-green:ai-score answers))"
  (if res
      (progn
        (princ "\n=== 绿色建筑评分（自检辅助，不代表评价结论）===")
        (princ (strcat "\n  得分 " (rtos (cdr (assoc "score" res)) 2 2)
                       " / " (rtos (cdr (assoc "max" res)) 2 2)
                       "，等级：" (cdr (assoc "level" res))))
        (if (cdr (assoc "missing" res))
            (princ (strcat "\n  控制项未满足："
                           (at-green:join (cdr (assoc "missing" res)) ","))))
        (foreach row (cdr (assoc "rows" res))
          (setq line "")
          (foreach x row
            (setq line (strcat line (if (= line "") "" " | ") (if x x ""))))
          (princ (strcat "\n  " line))))
    (princ "\nat-green: 无评分结果。"))
  (princ))

;;; ---------------------------------------------------------------
;;; CSV
;;; ---------------------------------------------------------------

(defun at-green:csv-cell (x)
  "CSV 单元格转义。"
  "字符串"
  "(at-green:csv-cell \"a,b\") => \"a，b\""
  (setq x (at-green:fmt x))
  (while (vl-string-search "," x) (setq x (vl-string-subst "，" "," x)))
  (while (vl-string-search "\"" x) (setq x (vl-string-subst "”" "\"" x)))
  (while (vl-string-search "\n" x) (setq x (vl-string-subst " " "\n" x)))
  x)

(defun at-green:csv-save (rows file / fp row)
  "二维表写 CSV（UTF-8，无 BOM）；成功返回文件路径。"
  "字符串或 nil"
  "(at-green:csv-save rows \"d:/green.csv\")"
  (if (or (null rows) (null file) (= file ""))
      (progn (princ "\nat-green: 无数据或路径为空。") nil)
    (progn
      (setq fp (open file "w"))
      (if (null fp)
          (progn (princ (strcat "\nat-green: 无法写入 " file)) nil)
        (progn
          (foreach row rows
            (write-line
             (at-green:join (mapcar 'at-green:csv-cell row) ",") fp))
          (close fp)
          (princ (strcat "\nat-green: 已写入 " file))
          file)))))

(defun at-green:score-sheet (answers file / res rows)
  "评分表：传 file 时写 CSV 并返回路径；file 为空返回二维表。"
  "字符串 / 二维表 / nil"
  "(at-green:score-sheet answers \"d:/score.csv\")"
  (setq res (at-green:ai-score answers))
  (setq rows (cdr (assoc "rows" res)))
  (if (and file (/= file ""))
      (at-green:csv-save rows file)
    rows))

;;; ---------------------------------------------------------------
;;; 绿色建材标识申报表
;;; ---------------------------------------------------------------

(defun at-green:material-decl-rows (rows / out row)
  "把材料行转成申报表二维（首行表头）。
行可为 alist（name/spec/vendor/level/basis）或 5 元素列表。"
  "二维表"
  "(at-green:material-decl-rows '(((\"name\" . \"断桥铝合金窗\"))))"
  (setq out (list (list "材料名称" "规格" "厂商" "标识等级" "依据")))
  (foreach row rows
    (cond
      ((and (listp row) (listp (car row)) (assoc "name" row))
       (setq out (append out
                         (list (list (cdr (assoc "name" row))
                                     (cdr (assoc "spec" row))
                                     (cdr (assoc "vendor" row))
                                     (cdr (assoc "level" row))
                                     (cdr (assoc "basis" row)))))))
      ((and (listp row) (vl-list-length row) (>= (vl-list-length row) 5))
       (setq out (append out
                         (list (list (nth 0 row) (nth 1 row) (nth 2 row)
                                     (nth 3 row) (nth 4 row))))))))
  out)

(defun at-green:ai-material-decl (rows file)
  "AI 入口：生成绿色建材标识申报表；传 file 写 CSV，否则返回二维表。"
  "字符串 / 二维表 / nil"
  "(at-green:ai-material-decl '(((\"name\" . \"断桥铝合金窗\"))) \"d:/decl.csv\")"
  (if (null rows)
      (progn (princ "\nat-green: 无材料行。") nil)
    (progn
      (setq rows (at-green:material-decl-rows rows))
      (if (and file (/= file ""))
          (at-green:csv-save rows file)
        rows))))

;;; ---------------------------------------------------------------
;;; 交互与说明
;;; ---------------------------------------------------------------

(defun at-green:criteria-show (/ item)
  "命令行显示当前评分指标。"
  "nil"
  "(at-green:criteria-show)"
  (princ "\n=== 绿色建筑评分指标（示例，按项目适用标准校核）===")
  (foreach item (at-green:criteria-active)
    (princ (strcat "\n  " (cdr (assoc "code" item))
                   " [" (cdr (assoc "level" item)) "] "
                   (cdr (assoc "name" item))
                   " 满分 " (rtos (cdr (assoc "max" item)) 2 0)
                   "（" (cdr (assoc "mode" item)) "）")))
  (princ "\n  等级阈值：")
  (foreach item at-green:levels
    (princ (strcat " " (car item) "≥" (rtos (cdr item) 2 0))))
  (princ))

(defun at-green:help ()
  "命令行打印评分文件格式说明。"
  "nil"
  "(at-green:help)"
  (princ "\n绿色建筑评分：指标表与答案表均为字符串键 alist，可放 .lsp 文件。")
  (princ "\n答案示例：'((\"G1\" . T) (\"G2\" . T) (\"G3\" . 18) (\"G10\" . 5))")
  (princ "\n控制项：T/1/\"满足\" 为满足，nil/0/\"不满足\" 为不满足；缺失按不满足。")
  (princ "\n评分项：数值 0~满分，超满分截断，负数记 0；加分项单独累计。")
  (princ "\n入口：at-green:ai-score / at-green:score-sheet / at-green:ai-material-decl。")
  (princ "\n指标与阈值均为示例，使用前须按项目适用评价标准校核。")
  (princ))

(defun at-green:score-file (/ file answers res rows)
  "交互命令：选择答案 .lsp 文件 → 评分 → 打印 → 保存 CSV。"
  "评分结果 alist 或 nil"
  "(at-green:score-file)"
  (setq file (getfiled "选择评分答案文件（.lsp）" "" "lsp" 0))
  (if (null file)
      (progn (princ "\nat-green: 已取消。") nil)
    (progn
      (setq answers (at-green:answers-load file))
      (if (null answers)
          nil
        (progn
          (setq res (at-green:ai-score answers)
                rows (cdr (assoc "rows" res)))
          (at-green:print-result res)
          (if (and (@:get-config '@green:report-file)
                   (/= (@:get-config '@green:report-file) ""))
              (at-green:csv-save rows (@:get-config '@green:report-file))
            (progn
              (setq file (getfiled "保存评分表 CSV（取消=不保存）"
                                   "@green-score" "csv" 1))
              (if (and file (/= file ""))
                  (at-green:csv-save rows file))))
          res)))))

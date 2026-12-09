;;; ============================================================
;;; prefabricated-building/rate.lsp — 装配率计算（住建局职责 5）
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R5（需求 Z10）
;;; 口径：装配率 = Σ(类别预制比例 × 类别权重) × 100%
;;; 权重、等级阈值均为示例，须按项目适用评价标准校核。
;;; 入口：prefabricated-building:ai-rate（AI，无交互）
;;;       prefabricated-building:rate（交互）
;;; ============================================================
(vl-load-com)

(@:define-config '@prefab:rate-weights-file "" "装配率权重文件(.lsp，末表达式返回 alist)；空=内置示例")
(@:define-config '@prefab:rate-levels-file "" "装配率等级文件(.lsp，末表达式返回 alist)；空=内置示例")
(@:define-config '@prefab:rate-report-file "" "装配率 CSV 输出路径；空=交互时再选择")

(@:add-menus
 '(("装配建筑"
    ("装配率计算" "(prefabricated-building:rate)")
    ("装配率权重/等级" "(prefabricated-building:rate-show)"))))

;; 类别权重（示例，按项目适用评价标准校核）
(setq prefabricated-building:rate-weights
      '(("vertical" . 0.30) ("horizontal" . 0.30) ("envelope" . 0.15)
        ("partition" . 0.10) ("finish" . 0.15)))

;; 类别中文名
(setq prefabricated-building:rate-labels
      '(("vertical" . "竖向构件") ("horizontal" . "水平构件")
        ("envelope" . "围护墙") ("partition" . "内隔墙")
        ("finish" . "装修与设备管线")))

;; 等级阈值（示例，按项目适用评价标准校核）
(setq prefabricated-building:rate-levels
      '(("A级" . 60) ("AA级" . 75) ("AAA级" . 90)))

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun prefabricated-building:rate-join (lst sep / s x)
  "内部：字符串表用分隔符拼接。"
  "字符串"
  "(prefabricated-building:rate-join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") (if x x "") (strcat s sep (if x x "")))))
  s)

(defun prefabricated-building:rate-fmt (x)
  "把值转成报告字符串。"
  "字符串"
  "(prefabricated-building:rate-fmt 0.3) => \"0.300\""
  (cond ((null x) "")
        ((stringp x) x)
        ((numberp x) (rtos x 2 3))
        (t (vl-princ-to-string x))))

(defun prefabricated-building:rate-norm (x / v)
  "把预制比例归一到 0~1：>1 按百分数处理，负数记 0，超过 1 截断。"
  "实数"
  "(prefabricated-building:rate-norm 30) => 0.3"
  (setq v (cond ((numberp x) x)
                ((stringp x) (atof x))
                (t 0.0)))
  (if (> v 1.0) (setq v (/ v 100.0)))
  (if (< v 0.0) (setq v 0.0))
  (if (> v 1.0) (setq v 1.0))
  v)

(defun prefabricated-building:rate-label (key / hit)
  "取类别中文名；未知类别返回键本身。"
  "字符串"
  "(prefabricated-building:rate-label \"vertical\") => \"竖向构件\""
  (setq hit (assoc key prefabricated-building:rate-labels))
  (if hit (cdr hit) key))

(defun prefabricated-building:rate-level-for (total levels / hit pair)
  "按总分取最高达到的等级；低于最低阈值返回「未达 A 级」。"
  "字符串"
  "(prefabricated-building:rate-level-for 76 prefabricated-building:rate-levels) => \"AA级\""
  (setq hit "未达 A 级")
  (foreach pair levels
    (if (>= total (cdr pair)) (setq hit (car pair))))
  hit)

(defun prefabricated-building:rate-level-threshold (level levels / hit pair)
  "取某等级阈值；未配置返回 nil。"
  "实数或 nil"
  "(prefabricated-building:rate-level-threshold \"A级\" prefabricated-building:rate-levels) => 60"
  (setq hit nil)
  (foreach pair levels
    (if (= (car pair) level) (setq hit (cdr pair))))
  hit)

;;; ---------------------------------------------------------------
;;; 权重/等级文件
;;; ---------------------------------------------------------------

(defun prefabricated-building:rate-load (file kind / res ok pair)
  "加载权重或等级文件（kind 为 \"weights\" 或 \"levels\"）；失败 nil。"
  "alist 或 nil"
  "(prefabricated-building:rate-load \"d:/weights.lsp\" \"weights\")"
  (cond
    ((or (null file) (= file "") (null (findfile file)))
     (princ (strcat "\nprefabricated-building: 文件不存在 "
                    (if file file "")))
     nil)
    (t
     (setq res (vl-catch-all-apply 'load (list file)))
     (if (or (vl-catch-all-error-p res) (not (listp res)))
         (progn (princ "\nprefabricated-building: 文件无效（末表达式须返回 alist）。") nil)
       (progn
         (setq ok T)
         (foreach pair res
           (if (= kind "weights")
               (if (not (and (consp pair) (stringp (car pair))
                             (numberp (cdr pair))))
                   (setq ok nil))
             (if (not (and (consp pair) (stringp (car pair))
                           (numberp (cdr pair))))
                 (setq ok nil))))
         (if ok res
           (progn (princ "\nprefabricated-building: 数据项格式不正确。") nil)))))))

(defun prefabricated-building:rate-active-weights (/ file tab)
  "当前权重表：配置文件有效则用文件，否则用内置示例。"
  "alist"
  "(prefabricated-building:rate-active-weights)"
  (setq file (@:get-config '@prefab:rate-weights-file))
  (if (and file (/= file ""))
      (setq tab (prefabricated-building:rate-load file "weights")))
  (if tab tab prefabricated-building:rate-weights))

(defun prefabricated-building:rate-active-levels (/ file tab)
  "当前等级表：配置文件有效则用文件，否则用内置示例。"
  "alist"
  "(prefabricated-building:rate-active-levels)"
  (setq file (@:get-config '@prefab:rate-levels-file))
  (if (and file (/= file ""))
      (setq tab (prefabricated-building:rate-load file "levels")))
  (if tab tab prefabricated-building:rate-levels))

;;; ---------------------------------------------------------------
;;; 计算
;;; ---------------------------------------------------------------

(defun prefabricated-building:ai-rate (items params
                                       / weights levels parts total rows
                                       missing pair key ratio score level th)
  "AI 入口：按类别预制比例计算装配率（不取点、不弹框），返回 alist。
items 为 ((\"vertical\" . 0.3) ...)（比例 0~1，>1 按百分数处理）。
params 可选：(\"weights\" . alist) / (\"levels\" . alist)；nil 用内置示例。
返回：parts / total / level / threshold / missing / rows。"
  "alist 或 nil"
  "(prefabricated-building:ai-rate '((\"vertical\" . 0.3) (\"horizontal\" . 0.5)
   (\"envelope\" . 0.8) (\"partition\" . 0.6) (\"finish\" . 0.9)) nil)"
  (if (and items (not (listp items)))
      (progn (princ "\nprefabricated-building: items 须为 alist。") nil)
    (progn
      (setq weights (if (and params (cdr (assoc "weights" params)))
                        (cdr (assoc "weights" params))
                      (prefabricated-building:rate-active-weights))
            levels (if (and params (cdr (assoc "levels" params)))
                       (cdr (assoc "levels" params))
                     (prefabricated-building:rate-active-levels))
            parts nil total 0.0 rows nil missing nil)
      (foreach pair weights
        (setq key (car pair)
              ratio (prefabricated-building:rate-norm
                     (cdr (assoc key items)))
              score (* ratio (cdr pair) 100.0)
              total (+ total score)
              parts (cons (cons key score) parts))
        (if (null (assoc key items))
            (setq missing (cons key missing)))
        (setq rows
              (append rows
                      (list (list (prefabricated-building:rate-label key)
                                  (prefabricated-building:rate-fmt (cdr pair))
                                  (prefabricated-building:rate-fmt ratio)
                                  (prefabricated-building:rate-fmt score))))))
      (setq parts (reverse parts)
            missing (reverse missing)
            level (prefabricated-building:rate-level-for total levels)
            th (prefabricated-building:rate-level-threshold level levels))
      (list (cons "parts" parts)
            (cons "total" total)
            (cons "level" level)
            (cons "threshold" th)
            (cons "missing" missing)
            (cons "rows" (append (list (list "类别" "权重" "预制比例"
                                             "得分(百分点)"))
                                 (reverse rows)
                                 (list (list "合计" "" ""
                                             (prefabricated-building:rate-fmt total)))))))))

(defun prefabricated-building:rate-print (res / row line x)
  "命令行打印装配率结果。"
  "nil"
  "(prefabricated-building:rate-print (prefabricated-building:ai-rate items nil))"
  (if res
      (progn
        (princ "\n=== 装配率计算（自检辅助，不代表评价结论）===")
        (princ (strcat "\n  装配率 " (rtos (cdr (assoc "total" res)) 2 2)
                       "%，等级：" (cdr (assoc "level" res))))
        (if (cdr (assoc "threshold" res))
            (princ (strcat "（阈值 " (rtos (cdr (assoc "threshold" res)) 2 0) "%）")))
        (if (cdr (assoc "missing" res))
            (princ (strcat "\n  未提供类别："
                           (prefabricated-building:rate-join
                            (mapcar 'prefabricated-building:rate-label
                                    (cdr (assoc "missing" res))) ","))))
        (foreach row (cdr (assoc "rows" res))
          (setq line "")
          (foreach x row
            (setq line (strcat line (if (= line "") "" " | ") (if x x ""))))
          (princ (strcat "\n  " line))))
    (princ "\nprefabricated-building: 无计算结果。"))
  (princ))

;;; ---------------------------------------------------------------
;;; CSV / 交互
;;; ---------------------------------------------------------------

(defun prefabricated-building:csv-cell (x)
  "CSV 单元格转义。"
  "字符串"
  "(prefabricated-building:csv-cell \"a,b\") => \"a，b\""
  (setq x (prefabricated-building:rate-fmt x))
  (while (vl-string-search "," x) (setq x (vl-string-subst "，" "," x)))
  (while (vl-string-search "\"" x) (setq x (vl-string-subst "”" "\"" x)))
  (while (vl-string-search "\n" x) (setq x (vl-string-subst " " "\n" x)))
  x)

(defun prefabricated-building:rate-save (rows file / fp row)
  "装配率二维表写 CSV（UTF-8，无 BOM）；成功返回文件路径。"
  "字符串或 nil"
  "(prefabricated-building:rate-save rows \"d:/rate.csv\")"
  (if (or (null rows) (null file) (= file ""))
      (progn (princ "\nprefabricated-building: 无数据或路径为空。") nil)
    (progn
      (setq fp (open file "w"))
      (if (null fp)
          (progn (princ (strcat "\nprefabricated-building: 无法写入 " file)) nil)
        (progn
          (foreach row rows
            (write-line
             (prefabricated-building:rate-join
              (mapcar 'prefabricated-building:csv-cell row) ",") fp))
          (close fp)
          (princ (strcat "\nprefabricated-building: 已写入 " file))
          file)))))

(defun prefabricated-building:rate-csv (items file / res)
  "计算装配率并写 CSV；成功返回文件路径。"
  "字符串或 nil"
  "(prefabricated-building:rate-csv items \"d:/rate.csv\")"
  (setq res (prefabricated-building:ai-rate items nil))
  (if res
      (prefabricated-building:rate-save (cdr (assoc "rows" res)) file)
    nil))

(defun prefabricated-building:rate-show (/ pair)
  "命令行显示装配率权重与等级阈值。"
  "nil"
  "(prefabricated-building:rate-show)"
  (princ "\n=== 装配率权重（示例，按项目适用标准校核）===")
  (foreach pair (prefabricated-building:rate-active-weights)
    (princ (strcat "\n  " (prefabricated-building:rate-label (car pair))
                   "：" (rtos (cdr pair) 2 3))))
  (princ "\n=== 等级阈值（示例）===")
  (foreach pair (prefabricated-building:rate-active-levels)
    (princ (strcat "\n  " (car pair) " ≥ " (rtos (cdr pair) 2 0) "%")))
  (princ))

(defun prefabricated-building:rate (/ res items file rows v)
  "交互命令：输入各类别预制比例 → 计算装配率 → 可选导出 CSV。"
  "计算结果 alist 或 nil"
  "(prefabricated-building:rate)"
  (setq res (ui:input
             "装配率计算"
             '(("竖向构件" 0.0 "预制比例 0~1（可输 0~100 的百分数）")
               ("水平构件" 0.0 "预制比例 0~1")
               ("围护墙" 0.0 "预制比例 0~1")
               ("内隔墙" 0.0 "预制比例 0~1")
               ("装修与设备管线" 0.0 "预制比例 0~1"))))
  (if res
      (progn
        (setq items
              (list (cons "vertical" (cdr (assoc "竖向构件" res)))
                    (cons "horizontal" (cdr (assoc "水平构件" res)))
                    (cons "envelope" (cdr (assoc "围护墙" res)))
                    (cons "partition" (cdr (assoc "内隔墙" res)))
                    (cons "finish" (cdr (assoc "装修与设备管线" res))))
              res (prefabricated-building:ai-rate items nil))
        (prefabricated-building:rate-print res)
        (setq rows (cdr (assoc "rows" res)))
        (if (and (@:get-config '@prefab:rate-report-file)
                 (/= (@:get-config '@prefab:rate-report-file) ""))
            (prefabricated-building:rate-save
             rows (@:get-config '@prefab:rate-report-file))
          (progn
            (setq file (getfiled "保存装配率 CSV（取消=不保存）"
                                 "@prefab-rate" "csv" 1))
            (if (and file (/= file ""))
                (prefabricated-building:rate-save rows file))))
        res)
    (progn (princ "\nprefabricated-building: 已取消。") nil)))

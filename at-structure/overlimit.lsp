;;; ============================================================
;;; at-structure/overlimit.lsp — 超限高层判定（住建局职责 9~11）
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R3.1
;;; 仅做「高度」与「高宽比」两项可量化判定；扭转/刚度比等需计算模型，
;;; 不在本文件范围（输出中明确提示人工补充）。
;;; 限值表为参考示例，转 stable 前须按现行标准校核。
;;; 入口：at-structure:overlimit（交互）/ at-structure:ai-overlimit（AI，无交互）
;;; ============================================================
(vl-load-com)

(@:add-menus
 '(("结构抗震"
    ("超限高层判定" "(at-structure:overlimit)")
    ("抗震设防审查表" "(at-structure:seismic-sheet)")
    ("超限限值表" "(at-structure:overlimit-limits-show)"))))

;; A 级高度限值（m）：现浇结构常用档，按「结构体系 + 设防烈度」查表
;; 8 = 8 度(0.20g)，8.5 = 8 度(0.30g)；9 度仅作提示用。
(setq at-structure:height-limits
      '(("框架结构" .
         (("6" . 60.0) ("7" . 50.0) ("8" . 40.0) ("8.5" . 35.0) ("9" . 24.0)))
        ("框架-剪力墙结构" .
         (("6" . 130.0) ("7" . 120.0) ("8" . 100.0) ("8.5" . 80.0) ("9" . 50.0)))
        ("剪力墙结构" .
         (("6" . 140.0) ("7" . 120.0) ("8" . 100.0) ("8.5" . 80.0) ("9" . 60.0)))
        ("框架-核心筒结构" .
         (("6" . 180.0) ("7" . 150.0) ("8" . 130.0) ("8.5" . 110.0) ("9" . 80.0)))
        ("筒中筒结构" .
         (("6" . 200.0) ("7" . 180.0) ("8" . 150.0) ("8.5" . 120.0) ("9" . 100.0)))))

;; 高宽比限值：按「结构体系 + 设防烈度」查表
(setq at-structure:ratio-limits
      '(("框架结构" .
         (("6" . 6.0) ("7" . 6.0) ("8" . 5.0) ("8.5" . 5.0) ("9" . 4.0)))
        ("框架-剪力墙结构" .
         (("6" . 6.0) ("7" . 6.0) ("8" . 5.0) ("8.5" . 5.0) ("9" . 4.0)))
        ("剪力墙结构" .
         (("6" . 6.0) ("7" . 6.0) ("8" . 5.0) ("8.5" . 5.0) ("9" . 4.0)))
        ("框架-核心筒结构" .
         (("6" . 8.0) ("7" . 8.0) ("8" . 7.0) ("8.5" . 7.0) ("9" . 6.0)))
        ("筒中筒结构" .
         (("6" . 8.0) ("7" . 8.0) ("8" . 7.0) ("8.5" . 7.0) ("9" . 6.0)))))

;;; ---------------------------------------------------------------
;;; 表查询
;;; ---------------------------------------------------------------

(defun at-structure:overlimit-liedu-key (liedu)
  "把设防烈度换算成限值表键（7.5 与 7 同档，8.5 单列）。"
  "字符串或 nil"
  "(at-structure:overlimit-liedu-key 8.5) => \"8.5\""
  (cond ((null liedu) nil)
        ((not (numberp liedu)) nil)
        ((= liedu 8.5) "8.5")
        ((= liedu 7.5) "7")
        (t (itoa (fix liedu)))))

(defun at-structure:overlimit-norm-type (stype)
  "结构体系名归一：去掉空格/全角横线，统一为半角连字符。"
  "字符串"
  "(at-structure:overlimit-norm-type \"框架－剪力墙\") => \"框架-剪力墙\""
  (setq stype (if (stringp stype) stype ""))
  (while (vl-string-search "－" stype)
    (setq stype (vl-string-subst "-" "－" stype)))
  (while (vl-string-search " " stype)
    (setq stype (vl-string-subst "" " " stype)))
  stype)

(defun at-structure:overlimit-lookup (stype liedu table / key row hit t2)
  "按结构体系与设防烈度查限值表；精确匹配失败时用归一化名匹配。"
  "实数或 nil"
  "(at-structure:overlimit-lookup \"框架结构\" 7 at-structure:height-limits)"
  (setq key (at-structure:overlimit-liedu-key liedu)
        t2 (at-structure:overlimit-norm-type stype))
  (if (and key (setq row (assoc stype table)))
      (if (setq hit (assoc key (cdr row))) (cdr hit) nil)
    (progn
      (setq hit nil)
      (foreach row table
        (if (and (null hit)
                 (= (at-structure:overlimit-norm-type (car row)) t2)
                 (setq hit (assoc key (cdr row))))
            (setq hit (cdr hit))))
      hit)))

(defun at-structure:overlimit-height-limit (stype liedu)
  "取 A 级高度限值（m）。"
  "实数或 nil"
  "(at-structure:overlimit-height-limit \"框架结构\" 7) => 50.0"
  (at-structure:overlimit-lookup stype liedu at-structure:height-limits))

(defun at-structure:overlimit-ratio-limit (stype liedu)
  "取高宽比限值。"
  "实数或 nil"
  "(at-structure:overlimit-ratio-limit \"框架结构\" 7) => 6.0"
  (at-structure:overlimit-lookup stype liedu at-structure:ratio-limits))

;;; ---------------------------------------------------------------
;;; 判定
;;; ---------------------------------------------------------------

(defun at-structure:overlimit-check (stype liedu height width
                                     / hl rl ratio viol)
  "超限判定：返回高度、高宽比两项判定与违规说明；参数无效返回 nil。
stype 结构体系；liedu 设防烈度（6/7/7.5/8/8.5/9）；height 房屋高度(m)；
width 平面最小宽度(m)。"
  "alist 或 nil"
  "(at-structure:overlimit-check \"框架结构\" 7 55.0 15.0)"
  (if (or (null stype)
          (= (at-structure:overlimit-norm-type stype) "")
          (not (numberp liedu))
          (not (numberp height)) (<= height 0.0)
          (not (numberp width)) (<= width 0.0))
      (progn (princ "\nat-structure: 结构体系/高度/宽度无效。") nil)
      (progn
        (setq hl (at-structure:overlimit-height-limit stype liedu)
              rl (at-structure:overlimit-ratio-limit stype liedu)
              ratio (/ height width)
              viol nil)
        (if (and hl (> height hl))
            (setq viol (cons (strcat "高度 " (rtos height 2 2) " m > A 级限值 "
                                     (rtos hl 2 2) " m") viol)))
        (if (and rl (> ratio rl))
            (setq viol (cons (strcat "高宽比 " (rtos ratio 2 2) " > 限值 "
                                     (rtos rl 2 2)) viol)))
        (list (cons "type" stype)
              (cons "liedu" liedu)
              (cons "height" height)
              (cons "height-limit" hl)
              (cons "height-ok" (if hl (<= height hl) nil))
              (cons "width" width)
              (cons "ratio" ratio)
              (cons "ratio-limit" rl)
              (cons "ratio-ok" (if rl (<= ratio rl) nil))
              (cons "violations" (reverse viol))
              (cons "note" "扭转/刚度比等需计算模型，本工具不判定")))))

(defun at-structure:ai-overlimit (stype liedu height width)
  "AI 入口：超限高层判定（不取点、不弹框），返回 alist 或 nil。"
  "alist 或 nil"
  "(at-structure:ai-overlimit \"框架-剪力墙结构\" 7 110.0 20.0)"
  (at-structure:overlimit-check stype liedu height width))

(defun at-structure:overlimit-print (res / x)
  "命令行打印超限判定结果。"
  "nil"
  "(at-structure:overlimit-print (at-structure:ai-overlimit ...))"
  (if res
      (progn
        (princ (strcat "\n=== 超限高层判定：" (cdr (assoc "type" res))
                       "，设防烈度 " (at-structure:overlimit-liedu-key
                                       (cdr (assoc "liedu" res))) " 度 ==="))
        (princ (strcat "\n  房屋高度 " (rtos (cdr (assoc "height" res)) 2 2) " m"
                       (if (cdr (assoc "height-limit" res))
                           (strcat "（A 级限值 " (rtos (cdr (assoc "height-limit" res)) 2 2)
                                   " m，" (if (cdr (assoc "height-ok" res)) "满足" "超限") "）")
                         "（无对应限值）")))
        (princ (strcat "\n  高宽比 " (rtos (cdr (assoc "ratio" res)) 2 2)
                       (if (cdr (assoc "ratio-limit" res))
                           (strcat "（限值 " (rtos (cdr (assoc "ratio-limit" res)) 2 2)
                                   "，" (if (cdr (assoc "ratio-ok" res)) "满足" "超限") "）")
                         "（无对应限值）")))
        (if (cdr (assoc "violations" res))
            (progn
              (princ "\n  [超限项]")
              (foreach x (cdr (assoc "violations" res))
                (princ (strcat "\n   - " x))))
          (princ "\n  结论：高度与高宽比均未超限"))
        (princ (strcat "\n  备注：" (cdr (assoc "note" res)))))
    (princ "\nat-structure: 判定参数无效。"))
  (princ))

(defun at-structure:overlimit-limits-show (/ stype row)
  "命令行显示 A 级高度与高宽比限值表。"
  "nil"
  "(at-structure:overlimit-limits-show)"
  (princ "\n=== A 级高度限值（m）/ 高宽比限值 ===")
  (foreach stype at-structure:height-limits
    (princ (strcat "\n  " (car stype)))
    (foreach row (cdr stype)
      (princ (strcat "  " (car row) "度:"
                     (rtos (cdr row) 2 0)
                     "/" (rtos (at-structure:overlimit-ratio-limit
                                (car stype) (atof (car row))) 2 1)))))
  (princ "\n  数值为参考示例，须按现行标准与地方超限细则校核。")
  (princ))

(defun at-structure:overlimit (/ res stype liedu height width)
  "交互命令：超限高层判定（高度 + 高宽比）。"
  "结果 alist 或 nil"
  "(at-structure:overlimit)"
  (setq res (ui:input
             "超限高层判定"
             '(("结构体系" ("框架结构" "框架-剪力墙结构" "剪力墙结构"
                            "框架-核心筒结构" "筒中筒结构") "结构体系")
               ("设防烈度" (6 7 7.5 8 8.5 9) "抗震设防烈度")
               ("房屋高度" 60.0 "室外地坪至主要屋面高度(m)")
               ("平面宽度" 20.0 "结构平面最小宽度(m)"))))
  (if res
      (progn
        (setq stype (cdr (assoc "结构体系" res)))
        (setq liedu (cdr (assoc "设防烈度" res)))
        (setq height (cdr (assoc "房屋高度" res)))
        (setq width (cdr (assoc "平面宽度" res)))
        (at-structure:overlimit-print
         (at-structure:overlimit-check stype liedu height width)))
    (princ "\nat-structure: 已取消。"))
  (princ))

;;; ---------------------------------------------------------------
;;; 抗震设防审查表（职责 9~11 归档输出）
;;; ---------------------------------------------------------------

(defun at-structure:seismic-join (lst sep / s x)
  "用分隔符拼接字符串表。"
  "字符串"
  "(at-structure:seismic-join '(\"a\" \"b\") \"；\") => \"a；b\""
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") x (strcat s sep x))))
  s)

(defun at-structure:csv-cell (x)
  "CSV 单元格转义（避免逗号/引号破坏列）。"
  "字符串"
  "(at-structure:csv-cell \"a,b\") => \"a，b\""
  (setq x (cond ((null x) "")
                ((stringp x) x)
                ((numberp x) (rtos x 2 3))
                (t (vl-princ-to-string x))))
  (while (vl-string-search "," x) (setq x (vl-string-subst "，" "," x)))
  (while (vl-string-search "\"" x) (setq x (vl-string-subst "”" "\"" x)))
  x)

(defun at-structure:seismic-sheet-rows (params / res stype liedu height width
                                        site group site-name amax tg ratio viol)
  "生成抗震设防审查表（8 列，表头 + 1 行数据）；参数无效返回 nil。
params 为字符串键 alist：type 结构体系、liedu 设防烈度、height 高度(m)、
width 平面宽度(m)、site 场地类别(0~4，默认 2=II)、group 设计分组(1~3，默认 1)。
结论列同时给出 amax、Tg 与「不含扭转/刚度比」限制说明。"
  "二维表或 nil"
  "(at-structure:seismic-sheet-rows '((\"type\" . \"框架结构\") (\"liedu\" . 7)
   (\"height\" . 55.0) (\"width\" . 15.0) (\"site\" . 2) (\"group\" . 1)))"
  (setq stype (cdr (assoc "type" params))
        liedu (cdr (assoc "liedu" params))
        height (cdr (assoc "height" params))
        width (cdr (assoc "width" params))
        site (if (and (numberp (cdr (assoc "site" params)))
                      (<= 0 (cdr (assoc "site" params)) 4))
                 (cdr (assoc "site" params)) 2)
        group (if (and (numberp (cdr (assoc "group" params)))
                       (<= 1 (cdr (assoc "group" params)) 3))
                  (cdr (assoc "group" params)) 1))
  (setq res (at-structure:overlimit-check stype liedu height width))
  (if (null res)
      nil
    (progn
      (setq site-name (nth site '("I0" "I1" "II" "III" "IV"))
            ratio (cdr (assoc "ratio" res))
            viol (cdr (assoc "violations" res)))
      (setq amax (if (and seismic:amax (numberp liedu)
                           (member liedu '(6 7 7.5 8 8.5 9)))
                     (seismic:amax liedu T) nil))
      (setq tg (if (and seismic:period-of-ground-motion
                        (member group '(1 2 3)) (member site '(0 1 2 3 4)))
                   (seismic:period-of-ground-motion group site) nil))
      (list
       (list "设防烈度" "场地类别" "设计分组" "结构体系" "房屋高度(m)"
             "平面宽度(m)" "超限项" "结论")
       (list (strcat (if (= liedu (fix liedu))
                          (itoa (fix liedu))
                        (rtos liedu 2 1))
                     " 度")
             (if site-name site-name "未定")
             (itoa group)
             stype
             (rtos height 2 2)
             (rtos width 2 2)
             (if viol (at-structure:seismic-join viol "；") "无")
             (strcat (if amax (strcat "amax=" (rtos amax 2 3)) "amax=未计算")
                     "；" (if tg (strcat "Tg=" (rtos tg 2 2) "s") "Tg=未计算")
                     "；高宽比 " (rtos ratio 2 2)
                     "；" (if viol "存在超限项，需按规定进行专项论证"
                                 "未发现高度/高宽比超限")
                     "；不含扭转/刚度比等需计算模型项"))))))

(defun at-structure:ai-seismic-sheet (params)
  "AI 入口：生成抗震设防审查表（不取点、不弹框），返回二维表或 nil。"
  "二维表或 nil"
  "(at-structure:ai-seismic-sheet '((\"type\" . \"框架结构\") (\"liedu\" . 7)
   (\"height\" . 55.0) (\"width\" . 15.0)))"
  (at-structure:seismic-sheet-rows params))

(defun at-structure:seismic-sheet-save (rows file / fp row)
  "审查表写 CSV（UTF-8，无 BOM）；成功返回文件路径。"
  "字符串或 nil"
  "(at-structure:seismic-sheet-save rows \"d:/seismic.csv\")"
  (if (or (null rows) (null file) (= file ""))
      (progn (princ "\nat-structure: 无审查表数据或路径为空。") nil)
    (progn
      (setq fp (open file "w"))
      (if (null fp)
          (progn (princ (strcat "\nat-structure: 无法写入 " file)) nil)
        (progn
          (foreach row rows
            (write-line
             (at-structure:seismic-join
              (mapcar 'at-structure:csv-cell row) ",") fp))
          (close fp)
          (princ (strcat "\nat-structure: 已写入 " file))
          file)))))

(defun at-structure:overlimit-csv (stype liedu height width site group file)
  "超限判定 + 审查表 CSV 一步完成；成功返回文件路径，失败 nil。
stype 结构体系；liedu 设防烈度；height 高度(m)；width 平面宽度(m)；
site 场地类别(0~4)；group 设计分组(1~3)；file CSV 路径。"
  "字符串或 nil"
  "(at-structure:overlimit-csv \"框架结构\" 7 55.0 15.0 2 1 \"d:/s.csv\")"
  (at-structure:seismic-sheet-save
   (at-structure:seismic-sheet-rows
    (list (cons "type" stype)
          (cons "liedu" liedu)
          (cons "height" height)
          (cons "width" width)
          (cons "site" site)
          (cons "group" group)))
   file))

(defun at-structure:seismic-sheet-print (rows / row line x)
  "命令行打印审查表。"
  "nil"
  "(at-structure:seismic-sheet-print rows)"
  (if rows
      (progn
        (princ "\n=== 抗震设防审查表（自检辅助，不代表审查结论）===")
        (foreach row rows
          (setq line "")
          (foreach x row
            (setq line (strcat line (if (= line "") "" " | ") (if x x ""))))
          (princ (strcat "\n  " line))))
    (princ "\nat-structure: 无审查表数据。"))
  (princ))

(defun at-structure:seismic-sheet (/ res rows file)
  "交互命令：填写参数生成审查表，可选导出 CSV。"
  "二维表或 nil"
  "(at-structure:seismic-sheet)"
  (setq res (ui:input
             "抗震设防审查表"
             '(("结构体系" ("框架结构" "框架-剪力墙结构" "剪力墙结构"
                            "框架-核心筒结构" "筒中筒结构") "结构体系")
               ("设防烈度" (6 7 7.5 8 8.5 9) "抗震设防烈度")
               ("房屋高度" 60.0 "室外地坪至主要屋面高度(m)")
               ("平面宽度" 20.0 "结构平面最小宽度(m)")
               ("场地类别" (0 1 2 3 4) "0=I0 1=I1 2=II 3=III 4=IV")
               ("设计分组" (1 2 3) "第一/二/三组"))))
  (if res
      (progn
        (setq rows
              (at-structure:seismic-sheet-rows
               (list (cons "type" (cdr (assoc "结构体系" res)))
                     (cons "liedu" (cdr (assoc "设防烈度" res)))
                     (cons "height" (cdr (assoc "房屋高度" res)))
                     (cons "width" (cdr (assoc "平面宽度" res)))
                     (cons "site" (cdr (assoc "场地类别" res)))
                     (cons "group" (cdr (assoc "设计分组" res))))))
        (at-structure:seismic-sheet-print rows)
        (setq file (getfiled "导出审查表 CSV（取消=不导出）"
                             "@structure-seismic-sheet" "csv" 1))
        (if (and file (/= file ""))
            (at-structure:seismic-sheet-save rows file)))
    (princ "\nat-structure: 已取消。"))
  rows)

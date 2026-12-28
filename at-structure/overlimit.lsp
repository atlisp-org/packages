;;; ============================================================
;;; at-structure/overlimit.lsp — 超限高层判定（住建局职责 9~11）
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R3.1/R3.3
;;; 仅做「高度」与「高宽比」两项可量化判定；扭转/刚度比等需计算模型，
;;; 不在本文件范围（输出中明确提示人工补充）。
;;; 限值校核（2026-12-28）：A 级高度按 GB50011-2010（2016年版）表6.1.1，
;;; 高宽比按 JGJ3-2010 表3.3.2；GB55002-2021 为全文强制通用规范；
;;; 地方超限细则更严时通过 at-structure:overlimit-limits-set 或整表 setq 覆盖。
;;; 入口：at-structure:overlimit（交互）/ at-structure:ai-overlimit（AI，无交互）
;;; ============================================================
(vl-load-com)

(@:add-menus
 '(("结构抗震"
    ("超限高层判定" "(at-structure:overlimit)")
    ("抗震设防审查表" "(at-structure:seismic-sheet)")
    ("超限限值表" "(at-structure:overlimit-limits-show)"))))

;; A 级高度限值（m）：GB50011-2010（2016年版）表6.1.1 现浇钢筋混凝土房屋
;; 适用的最大高度（A 级高度，与 JGJ3-2010 表3.3.1-1 一致）。
;; 表键："6"=6度(0.05g)，"7"=7度(0.10g/0.15g)，"8"=8度(0.20g)，
;; "8.5"=8度(0.30g) 的历史兼容键（新接口请用 8 + accel 0.30），"9"=9度(0.40g)。
;; GB55002-2021 为全文强制通用规范；地方超限细则更严时以地方细则覆盖本表。
(setq at-structure:height-limits
      '(("框架结构" .
         (("6" . 60.0) ("7" . 50.0) ("8" . 40.0) ("8.5" . 35.0) ("9" . 24.0)))
        ("框架-剪力墙结构" .
         (("6" . 130.0) ("7" . 120.0) ("8" . 100.0) ("8.5" . 80.0) ("9" . 50.0)))
        ("剪力墙结构" .
         (("6" . 140.0) ("7" . 120.0) ("8" . 100.0) ("8.5" . 80.0) ("9" . 60.0)))
        ("框架-核心筒结构" .
         (("6" . 150.0) ("7" . 130.0) ("8" . 100.0) ("8.5" . 90.0) ("9" . 70.0)))
        ("筒中筒结构" .
         (("6" . 180.0) ("7" . 150.0) ("8" . 120.0) ("8.5" . 100.0) ("9" . 80.0)))))

;; 高宽比限值：JGJ3-2010 表3.3.2 钢筋混凝土高层建筑结构适用的最大高宽比
;; （6、7 度同档；8 度 0.20g/0.30g 同档；9 度单列）。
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

(setq at-structure:overlimit-basis
      "GB50011-2010(2016年版)表6.1.1 A级高度 / JGJ3-2010表3.3.2 高宽比；GB55002-2021；地方超限细则更严时覆盖限值表")

;;; ---------------------------------------------------------------
;;; 表查询
;;; ---------------------------------------------------------------

(defun at-structure:overlimit-base-liedu (liedu)
  "把设防烈度归一为 6/7/8/9 度；7.5/8.5 为历史加速度别名（归一为 7/8）。"
  "整数或 nil"
  "(at-structure:overlimit-base-liedu 8.5) => 8"
  (cond ((null liedu) nil)
        ((not (numberp liedu)) nil)
        ((= liedu 8.5) 8)
        ((= liedu 7.5) 7)
        (t (fix liedu))))

(defun at-structure:overlimit-accel (liedu accel / base a)
  "解析设计基本地震加速度（g）；accel 可为 0.20/0.30 或 20/30（百分数）。
缺省按烈度取常用档：6=0.05、7=0.10、7.5=0.15、8=0.20、8.5=0.30、9=0.40。
无效组合返回 nil。"
  "实数或 nil"
  "(at-structure:overlimit-accel 8 0.30) => 0.3"
  (setq base (at-structure:overlimit-base-liedu liedu))
  (cond
    ((null base) nil)
    ((null accel)
     (cond ((= base 6) 0.05)
           ((= base 7) (if (= liedu 7.5) 0.15 0.10))
           ((= base 8) (if (= liedu 8.5) 0.30 0.20))
           ((= base 9) 0.40)
           (t nil)))
    ((not (numberp accel)) nil)
    (t
     (setq a (if (> accel 1.0) (/ accel 100.0) accel))
     (cond ((= base 6) (if (equal a 0.05 1e-6) 0.05 nil))
           ((= base 7) (cond ((equal a 0.10 1e-6) 0.10)
                             ((equal a 0.15 1e-6) 0.15)
                             (t nil)))
           ((= base 8) (cond ((equal a 0.20 1e-6) 0.20)
                             ((equal a 0.30 1e-6) 0.30)
                             (t nil)))
           ((= base 9) (if (equal a 0.40 1e-6) 0.40 nil))
           (t nil)))))

(defun at-structure:overlimit-resolve-key (liedu accel / base a)
  "把设防烈度 + 设计基本地震加速度换算成限值表键（内部核心）。
支持 6/7/7.5/8/8.5/9，accel 可显式区分 8 度 0.20g/0.30g；
8.5 为 8 度 0.30g 的历史兼容别名，7.5 与 7 同表键。无效返回 nil。"
  "字符串或 nil"
  "(at-structure:overlimit-resolve-key 8 0.30) => \"8.5\""
  (setq base (at-structure:overlimit-base-liedu liedu)
        a (at-structure:overlimit-accel liedu accel))
  (cond ((and base a)
         (cond ((and (= base 8) (equal a 0.30 1e-6)) "8.5")
               ((member base '(6 7 8 9)) (itoa base))
               (t nil)))
        (t nil)))

(defun at-structure:overlimit-liedu-key (liedu)
  "把设防烈度换算成限值表键（7.5 与 7 同档，8.5=8 度 0.30g）。"
  "字符串或 nil"
  "(at-structure:overlimit-liedu-key 8.5) => \"8.5\""
  (at-structure:overlimit-resolve-key liedu nil))

(defun at-structure:overlimit-liedu-label (liedu accel / base a)
  "生成「8 度(0.30g)」形式的烈度/加速度标签；无效返回 nil。"
  "字符串或 nil"
  "(at-structure:overlimit-liedu-label 8 0.30) => \"8 度(0.30g)\""
  (setq base (at-structure:overlimit-base-liedu liedu)
        a (at-structure:overlimit-accel liedu accel))
  (if (and base a (member base '(6 7 8 9)))
      (strcat (itoa base) " 度(" (rtos a 2 2) "g)")
    nil))

(defun at-structure:overlimit-key-label (key)
  "限值表键 → 规范烈度/加速度标签。"
  "字符串"
  "(at-structure:overlimit-key-label \"8.5\") => \"8 度(0.30g)\""
  (cond ((= key "6") "6 度(0.05g)")
        ((= key "7") "7 度(0.10g/0.15g)")
        ((= key "8") "8 度(0.20g)")
        ((= key "8.5") "8 度(0.30g)")
        ((= key "9") "9 度(0.40g)")
        (t key)))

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

(defun at-structure:overlimit-lookup-accel (stype liedu table accel
                                            / key row hit t2)
  "按结构体系与设防烈度/加速度查限值表；精确匹配失败时用归一化名匹配。"
  "实数或 nil"
  "(at-structure:overlimit-lookup-accel \"框架结构\" 8 at-structure:height-limits 0.30)"
  (setq key (at-structure:overlimit-resolve-key liedu accel)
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
      (if (numberp hit) hit nil))))

(defun at-structure:overlimit-lookup (stype liedu table)
  "按结构体系与设防烈度查限值表；精确匹配失败时用归一化名匹配。"
  "实数或 nil"
  "(at-structure:overlimit-lookup \"框架结构\" 7 at-structure:height-limits)"
  (at-structure:overlimit-lookup-accel stype liedu table nil))

(defun at-structure:overlimit-height-limit-accel (stype liedu accel)
  "取 A 级高度限值（m）；accel 区分 8 度 0.20g/0.30g。"
  "实数或 nil"
  "(at-structure:overlimit-height-limit-accel \"框架-核心筒结构\" 8 0.30) => 90.0"
  (at-structure:overlimit-lookup-accel stype liedu at-structure:height-limits accel))

(defun at-structure:overlimit-height-limit (stype liedu)
  "取 A 级高度限值（m）；8.5 为 8 度 0.30g 别名。"
  "实数或 nil"
  "(at-structure:overlimit-height-limit \"框架结构\" 7) => 50.0"
  (at-structure:overlimit-lookup stype liedu at-structure:height-limits))

(defun at-structure:overlimit-ratio-limit-accel (stype liedu accel)
  "取高宽比限值；accel 可选区分 8 度 0.20g/0.30g（两者同档）。"
  "实数或 nil"
  "(at-structure:overlimit-ratio-limit-accel \"框架-核心筒结构\" 8 0.30) => 7.0"
  (at-structure:overlimit-lookup-accel stype liedu at-structure:ratio-limits accel))

(defun at-structure:overlimit-ratio-limit (stype liedu)
  "取高宽比限值；8.5 为 8 度 0.30g 别名。"
  "实数或 nil"
  "(at-structure:overlimit-ratio-limit \"框架结构\" 7) => 6.0"
  (at-structure:overlimit-lookup stype liedu at-structure:ratio-limits))

(defun at-structure:overlimit-table-valid-p (table / ok row item)
  "校验限值表结构：((体系 . ((烈度键 . 正实数) ...)) ...)。"
  "T 或 nil"
  "(at-structure:overlimit-table-valid-p at-structure:height-limits)"
  (setq ok (if (and (listp table) (> (length table) 0)) T nil))
  (foreach row table
    (if (and ok
             (consp row)
             (stringp (car row))
             (/= (car row) "")
             (listp (cdr row))
             (> (length (cdr row)) 0))
        (foreach item (cdr row)
          (if (not (and (consp item)
                        (stringp (car item))
                        (numberp (cdr item))
                        (> (cdr item) 0.0)))
              (setq ok nil)))
      (setq ok nil)))
  (if ok T nil))

(defun at-structure:overlimit-limits-valid-p (height-table ratio-table / ok)
  "校验 A 级高度表与高宽比表（用于地方超限细则覆盖前检查）。"
  "T 或 nil"
  "(at-structure:overlimit-limits-valid-p at-structure:height-limits at-structure:ratio-limits)"
  (setq ok (and (at-structure:overlimit-table-valid-p height-table)
                (at-structure:overlimit-table-valid-p ratio-table)))
  (if ok T nil))

(defun at-structure:overlimit-limits-set (height-table ratio-table)
  "替换 A 级高度/高宽比限值表（适配地方超限细则）；校验失败不改动。
任一表为 nil 时保留原表；成功返回 T，失败 nil。"
  "T 或 nil"
  "(at-structure:overlimit-limits-set at-structure:height-limits at-structure:ratio-limits)"
  (if (and (or (null height-table)
               (at-structure:overlimit-table-valid-p height-table))
           (or (null ratio-table)
               (at-structure:overlimit-table-valid-p ratio-table)))
      (progn
        (if height-table (setq at-structure:height-limits height-table))
        (if ratio-table (setq at-structure:ratio-limits ratio-table))
        T)
    (progn
      (princ "\nat-structure: 限值表格式无效（需 (体系 . ((键 . 正数)...))）。")
      nil)))

;;; ---------------------------------------------------------------
;;; 判定
;;; ---------------------------------------------------------------

(defun at-structure:overlimit-check-accel (stype liedu height width accel
                                           / hl rl ratio viol)
  "超限判定（显式加速度）：返回高度、高宽比两项判定与违规说明；参数无效返回 nil。
stype 结构体系；liedu 设防烈度（6/7/7.5/8/8.5/9，7.5/8.5 为历史别名）；
height 房屋高度(m)；width 平面最小宽度(m)；accel 设计基本地震加速度(g)，
如 0.20/0.30，用于区分 8 度 0.20g 与 0.30g。"
  "alist 或 nil"
  "(at-structure:overlimit-check-accel \"框架结构\" 8 38.0 15.0 0.30)"
  (if (or (null stype)
          (= (at-structure:overlimit-norm-type stype) "")
          (not (numberp liedu))
          (null (at-structure:overlimit-resolve-key liedu accel))
          (not (numberp height)) (<= height 0.0)
          (not (numberp width)) (<= width 0.0))
      (progn (princ "\nat-structure: 结构体系/设防烈度(加速度)/高度/宽度无效。") nil)
      (progn
        (setq hl (at-structure:overlimit-height-limit-accel stype liedu accel)
              rl (at-structure:overlimit-ratio-limit-accel stype liedu accel)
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
              (cons "accel" (at-structure:overlimit-accel liedu accel))
              (cons "liedu-label" (at-structure:overlimit-liedu-label liedu accel))
              (cons "height" height)
              (cons "height-limit" hl)
              (cons "height-ok" (if hl (<= height hl) nil))
              (cons "width" width)
              (cons "ratio" ratio)
              (cons "ratio-limit" rl)
              (cons "ratio-ok" (if rl (<= ratio rl) nil))
              (cons "violations" (reverse viol))
              (cons "basis" at-structure:overlimit-basis)
              (cons "note" "扭转/刚度比等需计算模型，本工具不判定")))))

(defun at-structure:overlimit-check (stype liedu height width)
  "超限判定：返回高度、高宽比两项判定与违规说明；参数无效返回 nil。
stype 结构体系；liedu 设防烈度（6/7/7.5/8/8.5/9，8.5=8 度 0.30g）；
height 房屋高度(m)；width 平面最小宽度(m)。显式加速度请用
at-structure:overlimit-check-accel。"
  "alist 或 nil"
  "(at-structure:overlimit-check \"框架结构\" 7 55.0 15.0)"
  (at-structure:overlimit-check-accel stype liedu height width nil))

(defun at-structure:ai-overlimit-accel (stype liedu height width accel)
  "AI 入口（显式加速度）：超限高层判定（不取点、不弹框），返回 alist 或 nil。
liedu 为设防烈度（6/7/7.5/8/8.5/9）；accel 设计基本地震加速度(g)，
用于显式区分 8 度 0.20g/0.30g（示例：8 + 0.30 等价于历史键 8.5）。"
  "alist 或 nil"
  "(at-structure:ai-overlimit-accel \"框架-核心筒结构\" 8 95.0 20.0 0.30)"
  (at-structure:overlimit-check-accel stype liedu height width accel))

(defun at-structure:ai-overlimit (stype liedu height width)
  "AI 入口：超限高层判定（不取点、不弹框），返回 alist 或 nil。
liedu 为设防烈度（6/7/7.5/8/8.5/9，8.5=8 度 0.30g）；需要显式传加速度请用
at-structure:ai-overlimit-accel。"
  "alist 或 nil"
  "(at-structure:ai-overlimit \"框架-剪力墙结构\" 7 110.0 20.0)"
  (at-structure:overlimit-check stype liedu height width))

(defun at-structure:overlimit-print (res / x lbl)
  "命令行打印超限判定结果。"
  "nil"
  "(at-structure:overlimit-print (at-structure:ai-overlimit ...))"
  (if res
      (progn
        (setq lbl (cdr (assoc "liedu-label" res)))
        (if (null lbl)
            (setq lbl (strcat (at-structure:overlimit-liedu-key
                               (cdr (assoc "liedu" res))) " 度")))
        (princ (strcat "\n=== 超限高层判定：" (cdr (assoc "type" res))
                       "，设防烈度 " lbl " ==="))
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
        (princ (strcat "\n  备注：" (cdr (assoc "note" res))))
        (if (cdr (assoc "basis" res))
            (princ (strcat "\n  限值依据：" (cdr (assoc "basis" res))))))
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
      (princ (strcat "  " (at-structure:overlimit-key-label (car row)) ":"
                     (rtos (cdr row) 2 0)
                     "/" (rtos (at-structure:overlimit-ratio-limit
                                (car stype) (atof (car row))) 2 1)))))
  (princ (strcat "\n  限值依据：" at-structure:overlimit-basis "。"))
  (princ "\n  数值为高度(m)/高宽比；地方超限细则更严时请覆盖限值表。")
  (princ))

(defun at-structure:overlimit (/ res stype liedu height width)
  "交互命令：超限高层判定（高度 + 高宽比）。"
  "结果 alist 或 nil"
  "(at-structure:overlimit)"
  (setq res (ui:input
             "超限高层判定"
             '(("结构体系" ("框架结构" "框架-剪力墙结构" "剪力墙结构"
                            "框架-核心筒结构" "筒中筒结构") "结构体系")
               ("设防烈度" (6 7 7.5 8 8.5 9) "抗震设防烈度（8.5=8度0.30g兼容档）")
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

(defun at-structure:seismic-sheet-rows (params / res stype liedu height width accel
                                        site group site-name amax tg ratio viol)
  "生成抗震设防审查表（8 列，表头 + 1 行数据）；参数无效返回 nil。
params 为字符串键 alist：type 结构体系、liedu 设防烈度、height 高度(m)、
width 平面宽度(m)、site 场地类别(0~4，默认 2=II)、group 设计分组(1~3，默认 1)、
accel 可选设计基本地震加速度(g，区分 8 度 0.20g/0.30g)。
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
  (setq accel (cdr (assoc "accel" params)))
  (setq res (at-structure:overlimit-check-accel stype liedu height width accel))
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
       (list (if accel
                 (at-structure:overlimit-liedu-label liedu accel)
                 (strcat (if (= liedu (fix liedu))
                             (itoa (fix liedu))
                           (rtos liedu 2 1))
                         " 度"))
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

(defun at-structure:overlimit-csv-accel (stype liedu height width site group file accel)
  "超限判定 + 审查表 CSV 一步完成（显式加速度）；成功返回文件路径，失败 nil。
stype 结构体系；liedu 设防烈度；height 高度(m)；width 平面宽度(m)；
site 场地类别(0~4)；group 设计分组(1~3)；file CSV 路径；
accel 设计基本地震加速度(g，区分 8 度 0.20g/0.30g)。"
  "字符串或 nil"
  "(at-structure:overlimit-csv-accel \"框架结构\" 8 38.0 15.0 2 1 \"d:/s.csv\" 0.30)"
  (at-structure:seismic-sheet-save
   (at-structure:seismic-sheet-rows
    (list (cons "type" stype)
          (cons "liedu" liedu)
          (cons "height" height)
          (cons "width" width)
          (cons "site" site)
          (cons "group" group)
          (cons "accel" accel)))
   file))

(defun at-structure:overlimit-csv (stype liedu height width site group file)
  "超限判定 + 审查表 CSV 一步完成；成功返回文件路径，失败 nil。
stype 结构体系；liedu 设防烈度；height 高度(m)；width 平面宽度(m)；
site 场地类别(0~4)；group 设计分组(1~3)；file CSV 路径。"
  "字符串或 nil"
  "(at-structure:overlimit-csv \"框架结构\" 7 55.0 15.0 2 1 \"d:/s.csv\")"
  (at-structure:overlimit-csv-accel stype liedu height width site group file nil))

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
               ("设防烈度" (6 7 7.5 8 8.5 9) "抗震设防烈度（8.5=8度0.30g兼容档）")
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

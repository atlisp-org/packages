;;; ============================================================
;;; at-validate/fire.lsp — 消防设计审查规则集（住建局职责 13，需求 Z6）
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R2.2
;;; 范围：防火分区面积、疏散距离、消防车道宽度/净高/转弯半径。
;;; 定位：自检辅助，只输出提示/不符合项，不出具审查结论；
;;;       数值为示例，须按现行消防规范与地方细则校核。
;;; 入口：at-validate:ai-fire-check（AI，无交互）/ at-validate:fire-check（交互）
;;; ============================================================
(vl-load-com)

(@:define-config '@validate:fire-rules-file "" "消防限值文件(.lsp，末表达式返回规则表)；空=内置示例")
(@:define-config '@validate:fire-report-file "" "消防检查报告 CSV 输出路径；空=不自动写")
(@:define-config '@validate:fire-units-per-meter 1000.0 "图形单位/米（面积换算按平方）")
(@:define-config '@validate:fire-category "公共" "默认建筑类别：住宅/公共/地下")

(@:add-menus
 '(("消防审查"
    ("消防规则检查" "(at-validate:fire-check)")
    ("消防限值表" "(at-validate:fire-rules-show)"))))

;; 消防限值（示例，按建筑类别/耐火等级与地方细则校核）
;; 类别条目：(("area" . 防火分区最大面积m²) ("egress" . 疏散距离上限m))
;; 车道条目： "road" → (("width" . 4.0) ("height" . 4.0) ("radius" . 12.0))
(setq at-validate:fire-rules
      '(("住宅" ("area" . 2500.0) ("egress" . 40.0) ("source" . "示例-待校核"))
        ("公共" ("area" . 2500.0) ("egress" . 40.0) ("source" . "示例-待校核"))
        ("地下" ("area" . 1000.0) ("egress" . 30.0) ("source" . "示例-待校核"))
        ("road" ("width" . 4.0) ("height" . 4.0) ("radius" . 12.0)
         ("source" . "示例-待校核"))))

;;; ---------------------------------------------------------------
;;; 基础工具
;;; ---------------------------------------------------------------

(defun at-validate:fire-join (lst sep / s x)
  "内部：字符串表拼接。"
  "字符串"
  "(at-validate:fire-join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") (if x x "") (strcat s sep (if x x "")))))
  s)

(defun at-validate:fire-fmt (x)
  "把值转成报告字符串。"
  "字符串"
  "(at-validate:fire-fmt 2400.0) => \"2400.00\""
  (cond ((null x) "")
        ((stringp x) x)
        ((numberp x) (rtos x 2 2))
        (t (vl-princ-to-string x))))

(defun at-validate:fire-ent-list (ss / res i n)
  "选择集 / ename / ename 列表统一成 ename 列表。"
  "ename 列表或 nil"
  "(at-validate:fire-ent-list (ssget))"
  (if (null ss)
      nil
    (cond
      ((listp ss) ss)
      ((= (type ss) 'ENAME) (list ss))
      ((= (type ss) 'PICKSET)
       (setq res nil i 0 n (sslength ss))
       (while (< i n)
         (setq res (cons (ssname ss i) res))
         (setq i (1+ i)))
       (reverse res))
      (t nil))))

(defun at-validate:fire-scale (/ s)
  "图形单位/米（配置非法回退 1000）。"
  "实数"
  "(at-validate:fire-scale) => 1000.0"
  (setq s (@:get-config '@validate:fire-units-per-meter))
  (if (and (numberp s) (> s 0.0)) s 1000.0))

(defun at-validate:fire-area (e / obj a)
  "取闭合图元面积（m²）；失败返回 nil。"
  "实数或 nil"
  "(at-validate:fire-area (car (entsel)))"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (or (null obj) (vl-catch-all-error-p obj))
      nil
    (progn
      (setq a (vl-catch-all-apply 'vla-get-Area (list obj)))
      (if (and (numberp a) (>= a 0.0))
          (/ a (* (at-validate:fire-scale) (at-validate:fire-scale)))
        nil))))

(defun at-validate:fire-length (e / len)
  "取曲线长度（m）；失败返回 nil。"
  "实数或 nil"
  "(at-validate:fire-length (car (entsel)))"
  (setq len (vl-catch-all-apply
             'vlax-curve-getDistAtParam
             (list e (vl-catch-all-apply 'vlax-curve-getEndParam (list e)))))
  (if (numberp len) (/ len (at-validate:fire-scale)) nil))

(defun at-validate:fire-box-width (e / box w h)
  "取图元包围盒短边作为宽度（m）；失败返回 nil。"
  "实数或 nil"
  "(at-validate:fire-box-width (car (entsel)))"
  (setq box (if entity:getbox (vl-catch-all-apply 'entity:getbox (list e 0)) nil))
  (if (or (null box) (vl-catch-all-error-p box))
      nil
    (progn
      (setq w (- (car (cadr box)) (car (car box)))
            h (- (cadr (cadr box)) (cadr (car box))))
      (if (and (numberp w) (numberp h))
          (/ (min (abs w) (abs h)) (at-validate:fire-scale))
        nil))))

;;; ---------------------------------------------------------------
;;; 规则表
;;; ---------------------------------------------------------------

(defun at-validate:fire-rules-valid-p (tab / ok pair)
  "校验规则表：键为字符串，值为 alist。"
  "T 或 nil"
  "(at-validate:fire-rules-valid-p at-validate:fire-rules) => T"
  (setq ok (if (and tab (listp tab)) T nil))
  (foreach pair tab
    (if (not (and (consp pair) (stringp (car pair)) (listp (cdr pair))))
        (setq ok nil)))
  (if ok T nil))

(defun at-validate:fire-rules-load (file / res)
  "从 .lsp 文件加载消防限值表；失败 nil。"
  "alist 或 nil"
  "(at-validate:fire-rules-load \"d:/fire-rules.lsp\")"
  (cond
    ((or (null file) (= file "") (null (findfile file)))
     (princ (strcat "\nat-validate: 消防限值文件不存在 " (if file file "")))
     nil)
    (t
     (setq res (vl-catch-all-apply 'load (list file)))
     (if (or (vl-catch-all-error-p res)
             (not (at-validate:fire-rules-valid-p res)))
         (progn (princ "\nat-validate: 消防限值文件无效。") nil)
       res))))

(defun at-validate:fire-active-rules (/ file tab)
  "当前消防限值表：配置了文件且有效则用文件，否则用内置示例。"
  "alist"
  "(at-validate:fire-active-rules)"
  (setq file (@:get-config '@validate:fire-rules-file))
  (if (and file (/= file ""))
      (setq tab (at-validate:fire-rules-load file)))
  (if tab tab at-validate:fire-rules))

(defun at-validate:fire-rules-show (/ tab pair cat)
  "命令行显示消防限值表。"
  "nil"
  "(at-validate:fire-rules-show)"
  (setq tab (at-validate:fire-active-rules))
  (princ "\n=== 消防审查限值（示例，按建筑类别/耐火等级与地方细则校核）===")
  (foreach pair tab
    (setq cat (car pair))
    (cond
      ((= cat "road")
       (princ (strcat "\n  消防车道：宽 ≥" (rtos (cdr (assoc "width" (cdr pair))) 2 2)
                      " m，净高 ≥" (rtos (cdr (assoc "height" (cdr pair))) 2 2)
                      " m，转弯半径 ≥" (rtos (cdr (assoc "radius" (cdr pair))) 2 2) " m")))
      (t
       (princ (strcat "\n  " cat "：防火分区 ≤"
                      (rtos (cdr (assoc "area" (cdr pair))) 2 0) " m²，疏散距离 ≤"
                      (rtos (cdr (assoc "egress" (cdr pair))) 2 1) " m")))))
  (princ))

;;; ---------------------------------------------------------------
;;; 检查
;;; ---------------------------------------------------------------

(defun at-validate:ai-fire-check (params
                                  / tab category cfg road
                                  area-lim egress-lim road-w road-h road-r
                                  viols rows e a len road-pair w h r ename)
  "AI 入口：消防规则检查（不取点、不弹框），返回 alist。
params 字符串键 alist：
  category   建筑类别（住宅/公共/地下，默认公共）
  fire-areas 闭合多段线/面域 ename 表
  corridors  疏散路径（LINE/LWPOLYLINE）ename 表
  roads      车道表：alist（width/height/radius，单位 m）或闭合多段线 ename 表
返回：violations / rows / category / area-limit / egress-limit / road-rules。"
  "alist 或 nil"
  "(at-validate:ai-fire-check '((\"category\" . \"公共\")
   (\"fire-areas\" . areas) (\"corridors\" . paths)))"
  (setq tab (at-validate:fire-active-rules)
        category (cdr (assoc "category" params)))
  (if (or (null category) (= category ""))
      (setq category (@:get-config '@validate:fire-category)))
  (if (or (null category) (= category "")) (setq category "公共"))
  (setq cfg (assoc category tab))
  (if (null cfg) (setq cfg (assoc "公共" tab)))
  (setq road (cdr (assoc "road" tab))
        area-lim (if cfg (cdr (assoc "area" (cdr cfg))) nil)
        egress-lim (if cfg (cdr (assoc "egress" (cdr cfg))) nil)
        road-w (cdr (assoc "width" road))
        road-h (cdr (assoc "height" road))
        road-r (cdr (assoc "radius" road)))
  (setq viols nil
        rows (list (list "检查项" "对象" "实测" "限值" "结论")))
  (foreach e (at-validate:fire-ent-list (cdr (assoc "fire-areas" params)))
    (setq a (at-validate:fire-area e))
    (if (and (numberp a) (numberp area-lim))
        (progn
          (setq rows (append rows
                             (list (list "防火分区面积(m²)" "闭合图元"
                                         (at-validate:fire-fmt a)
                                         (at-validate:fire-fmt area-lim)
                                         (if (> a area-lim) "超限" "满足")))))
          (if (> a area-lim)
              (setq viols (cons (list "FIRE-AREA" e a area-lim) viols))))))
  (foreach e (at-validate:fire-ent-list (cdr (assoc "corridors" params)))
    (setq len (at-validate:fire-length e))
    (if (and (numberp len) (numberp egress-lim))
        (progn
          (setq rows (append rows
                             (list (list "疏散距离(m)" "路径"
                                         (at-validate:fire-fmt len)
                                         (at-validate:fire-fmt egress-lim)
                                         (if (> len egress-lim) "超限" "满足")))))
          (if (> len egress-lim)
              (setq viols (cons (list "FIRE-EGRESS" e len egress-lim) viols))))))
  (foreach road-pair (cdr (assoc "roads" params))
    (cond
      ((and (listp road-pair) (assoc "width" road-pair))
       (setq w (cdr (assoc "width" road-pair))
             h (cdr (assoc "height" road-pair))
             r (cdr (assoc "radius" road-pair))
             ename nil))
      ((= (type road-pair) 'ENAME)
       (setq w (at-validate:fire-box-width road-pair)
             h nil r nil ename road-pair))
      (t (setq w nil h nil r nil ename nil)))
    (if (and (numberp w) (numberp road-w))
        (progn
          (setq rows (append rows
                             (list (list "消防车道宽度(m)" (if ename "闭合图元" "参数")
                                         (at-validate:fire-fmt w)
                                         (at-validate:fire-fmt road-w)
                                         (if (< w road-w) "不足" "满足")))))
          (if (< w road-w)
              (setq viols (cons (list "FIRE-ROAD-W" ename w road-w) viols)))))
    (if (and (numberp h) (numberp road-h))
        (progn
          (setq rows (append rows
                             (list (list "消防车道净高(m)" "参数"
                                         (at-validate:fire-fmt h)
                                         (at-validate:fire-fmt road-h)
                                         (if (< h road-h) "不足" "满足")))))
          (if (< h road-h)
              (setq viols (cons (list "FIRE-ROAD-H" ename h road-h) viols)))))
    (if (and (numberp r) (numberp road-r))
        (progn
          (setq rows (append rows
                             (list (list "消防车道转弯半径(m)" "参数"
                                         (at-validate:fire-fmt r)
                                         (at-validate:fire-fmt road-r)
                                         (if (< r road-r) "不足" "满足")))))
          (if (< r road-r)
              (setq viols (cons (list "FIRE-TURN" ename r road-r) viols))))))
  (list (cons "violations" (reverse viols))
        (cons "rows" rows)
        (cons "category" category)
        (cons "area-limit" area-lim)
        (cons "egress-limit" egress-lim)
        (cons "road-rules" road)))

(defun at-validate:fire-print (res / row line x)
  "命令行打印消防检查结果。"
  "nil"
  "(at-validate:fire-print (at-validate:ai-fire-check params))"
  (if res
      (progn
        (princ "\n=== 消防设计自检（自检辅助，不代表审查结论）===")
        (princ (strcat "\n  建筑类别：" (cdr (assoc "category" res))
                       "；不符合项 " (itoa (length (cdr (assoc "violations" res))))
                       " 条"))
        (foreach row (cdr (assoc "rows" res))
          (setq line "")
          (foreach x row
            (setq line (strcat line (if (= line "") "" " | ") (if x x ""))))
          (princ (strcat "\n  " line))))
    (princ "\nat-validate: 无消防检查结果。"))
  (princ))

(defun at-validate:fire-save (rows file / fp row)
  "消防检查二维表写 CSV（UTF-8，无 BOM）；成功返回路径。"
  "字符串或 nil"
  "(at-validate:fire-save rows \"d:/fire.csv\")"
  (if (or (null rows) (null file) (= file ""))
      (progn (princ "\nat-validate: 无数据或路径为空。") nil)
    (progn
      (setq fp (open file "w"))
      (if (null fp)
          (progn (princ (strcat "\nat-validate: 无法写入 " file)) nil)
        (progn
          (foreach row rows
            (write-line
             (at-validate:fire-join
              (mapcar (function (lambda (x) (at-validate:fire-fmt x))) row)
              ",") fp))
          (close fp)
          (princ (strcat "\nat-validate: 已写入 " file))
          file)))))

(defun at-validate:fire-check (/ cat ss1 ss2 res)
  "交互命令：选防火分区/疏散路径 → 按类别检查 → 打印 → 可选 CSV。"
  "检查结果 alist 或 nil"
  "(at-validate:fire-check)"
  (setq cat (ui:input
             "消防规则检查"
             '(("建筑类别" ("住宅" "公共" "地下") "按项目适用规范选择"))))
  (if cat
      (progn
        (princ "\n选择防火分区（闭合多段线/面域）：")
        (setq ss1 (ssget '((0 . "LWPOLYLINE,POLYLINE,REGION"))))
        (princ "\n选择疏散路径（LINE/LWPOLYLINE，可回车跳过）：")
        (setq ss2 (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE"))))
        (setq res (at-validate:ai-fire-check
                   (list (cons "category" (cdr (assoc "建筑类别" cat)))
                         (cons "fire-areas" (at-validate:fire-ent-list ss1))
                         (cons "corridors" (at-validate:fire-ent-list ss2)))))
        (at-validate:fire-print res)
        (if (and (@:get-config '@validate:fire-report-file)
                 (/= (@:get-config '@validate:fire-report-file) ""))
            (at-validate:fire-save
             (cdr (assoc "rows" res))
             (@:get-config '@validate:fire-report-file)))
        res)
    (progn (princ "\nat-validate: 已取消。") nil)))

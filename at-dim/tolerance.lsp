;;; ============================================================
;;; at-dim/tolerance.lsp — 尺寸公差查询与标注（复现 SLdesign `slgc-ccao`）
;;; 依据 GB/T 1800.1 常用标准公差数值（IT5~IT12，<=500mm）：
;;;   孔 H -> EI=0、ES=+IT；轴 h -> es=0、ei=-IT；js/JS -> +/-IT/2
;;; AI 入口：at-dim:it-value / ai-tolerance / ai-tolerance-text /
;;;          ai-tolerance-apply / ai-tolerance-insert
;;; 命令：C:TOL
;;; ============================================================
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null string:substr) (require 'string:*))

(@:add-menu "标注增强" "尺寸公差" "(at-dim:tolerance)")

;; 尺寸分段上限（mm，含上限）
(setq at-dim:*it-ranges* '(3 6 10 18 30 50 80 120 180 250 315 400 500))

;; 标准公差数值（um）：(等级 . 各分段值)
(setq at-dim:*it-table*
  (list
   (cons 5  '(4 5 6 8 9 11 13 15 18 20 23 25 27))
   (cons 6  '(6 8 9 11 13 16 19 22 25 29 32 36 40))
   (cons 7  '(10 12 15 18 21 25 30 35 40 46 52 57 63))
   (cons 8  '(14 18 22 27 33 39 46 54 63 72 81 89 97))
   (cons 9  '(25 30 36 43 52 62 74 87 100 115 130 140 155))
   (cons 10 '(40 48 58 70 84 100 120 140 160 185 210 230 250))
   (cons 11 '(60 75 90 110 130 160 190 220 250 290 320 360 400))
   (cons 12 '(100 120 150 180 210 250 300 350 400 460 520 570 630))))

;;; ---------------------------------------------------------------
;;; 查询
;;; ---------------------------------------------------------------

(defun at-dim:it-value (size grade / row i n)
  "AI: 查标准公差值（um）。size 为基本尺寸(mm)，grade 为 IT 等级(5~12)。
  返回 Real 或 nil。"
  "Real 或 nil"
  "(at-dim:it-value 20 7) => 21.0"
  (setq row (cdr (assoc grade at-dim:*it-table*)))
  (cond
    ((or (null row) (not (numberp size)) (<= size 0.0)) nil)
    (t
     (setq i 0 n (length at-dim:*it-ranges*))
     (while (and (< i n) (> size (nth i at-dim:*it-ranges*)))
       (setq i (1+ i)))
     (if (< i n) (* 1.0 (nth i row)) nil))))

(defun at-dim:parse-code (code / s i ch letters grade)
  "内部：拆分工差代号，如 \"H7\" -> (\"H\" . 7)；无法解析返回 nil。"
  "点对 (字母 . 等级) 或 nil"
  "(at-dim:parse-code \"H7\") => (\"H\" . 7)"
  (setq s (if (eq 'str (type code)) code ""))
  (setq letters "" i 1)
  (while (and (<= i (strlen s))
              (null (vl-string-search (substr s i 1) "0123456789")))
    (setq letters (strcat letters (substr s i 1)))
    (setq i (1+ i)))
  (setq grade (atoi (substr s i)))
  (if (and (/= letters "") (> grade 0))
      (cons letters grade)
      nil))

(defun at-dim:fmt-mm (um / v s)
  "内部：微米值格式化为带符号的 mm 字符串（3 位小数）。"
  "字符串"
  "(at-dim:fmt-mm 21) => \"+0.021\""
  (if (null um) ""
      (progn
        (setq v (/ (* 1.0 um) 1000.0)
              s (rtos (abs v) 2 3))
        (cond
          ((> v 0.0) (strcat "+" s))
          ((< v 0.0) (strcat "-" s))
          (t "0")))))

(defun at-dim:ai-tolerance (size code / pc letters grade it up lo res txt)
  "AI 入口：按基本尺寸与公差代号计算上下偏差，返回关联表。
  size: 基本尺寸(mm)；code: 公差代号，支持 H5~H12 / h5~h12 / js5~js12（大小写均可）。
  返回值: ((code . ) (IT . um) (upper . mm) (lower . mm) (text . H7(+0.021/0))) 或 nil。
  示例: 见第三段示例字符串。"
  "关联表或 nil"
  "(at-dim:ai-tolerance 30 \"H7\")"
  (setq pc (at-dim:parse-code code))
  (cond
    ((null pc)
     (princ "at-dim: 公差代号无效（示例 H7 / h6 / js6）")
     nil)
    (t
     (setq letters (car pc)
           grade (cdr pc)
           it (at-dim:it-value size grade))
     (cond
       ((null it)
        (princ "at-dim: 查不到该尺寸/等级的标准公差（支持 IT5~IT12、<=500mm）")
        nil)
       ((and (= (strcase letters) "H") (= letters "H"))
        (setq up it lo 0.0))
       ((and (= (strcase letters) "H") (/= letters "H"))
        (setq up 0.0 lo (- it)))
       ((= (strcase letters) "JS")
        (setq up (/ it 2.0) lo (/ it -2.0)))
       (t
        (princ (strcat "at-dim: 暂只支持 H/h/js 代号，收到 " letters))
        (setq it nil)))
     (if (null it)
         nil
         (progn
           (if (= (strcase letters) "JS")
               (setq txt (strcat code "(+/-" (rtos (/ up 1000.0) 2 3) ")"))
               (setq txt (strcat code "(" (at-dim:fmt-mm up)
                                 "/" (at-dim:fmt-mm lo) ")")))
           (setq res (list (cons "code" code)
                           (cons "IT" it)
                           (cons "upper" (/ up 1000.0))
                           (cons "lower" (/ lo 1000.0))
                           (cons "text" txt)))
           res)))))

(defun at-dim:ai-tolerance-text (size code / d)
  "AI 入口：返回公差文字串，如 \"H7(+0.021/0)\"；失败返回 nil。
  示例: (at-dim:ai-tolerance-text 30 \"H7\")"
  "字符串或 nil"
  "(at-dim:ai-tolerance-text 30 \"H7\")"
  (setq d (at-dim:ai-tolerance size code))
  (if d (cdr (assoc "text" d)) nil))

;;; ---------------------------------------------------------------
;;; 应用到标注 / 独立文字
;;; ---------------------------------------------------------------

(defun at-dim:ai-tolerance-apply (dim code size / txt)
  "AI 入口：把公差写到已有尺寸标注上（尺寸值用 <> 占位），返回写入的文字。
  dim: DIMENSION ename；code: 公差代号；size: 基本尺寸(nil 时自动取标注测量值)。
  示例: (at-dim:ai-tolerance-apply (car (entsel)) \"H7\" nil)"
  "字符串或 nil"
  "(at-dim:ai-tolerance-apply (car (entsel)) \"H7\" nil)"
  (cond
    ((or (null dim) (/= "DIMENSION" (entity:getdxf dim 0)))
     (princ "at-dim: 公差标注 - 请选择尺寸标注") nil)
    (t
     (if (null size) (setq size (at-dim:dim-measure dim)))
     (setq txt (at-dim:ai-tolerance-text size code))
     (if (null txt)
         nil
         (progn
           (entity:putdxf dim 1 (strcat "<>" txt))
           (entupd dim)
           txt)))))

(defun at-dim:ai-tolerance-insert (pt code size h layer / txt e)
  "AI 入口：在 pt 写一个独立公差文字，返回 TEXT 图元。
  pt: 插入点；code: 公差代号；size: 基本尺寸；h: 字高（nil 取 2.5mmx比例）；
  layer: 图层（nil 用当前层）。
  示例: (at-dim:ai-tolerance-insert '(0 0) \"h6\" 30 nil nil)"
  "TEXT 图元或 nil"
  "(at-dim:ai-tolerance-insert '(0 0) \"h6\" 30 nil nil)"
  (cond
    ((null pt) (princ "at-dim: 公差文字 - 缺少插入点") nil)
    (t
     (setq txt (at-dim:ai-tolerance-text size code))
     (if (null txt)
         nil
         (progn
           (setq h (if (numberp h) h (@:scale 2.5)))
           (setq e (entity:make-text txt (list (car pt) (cadr pt) 0.0)
                                     h 0 1.0 0 "LB"))
           (if (and e layer (/= layer ""))
               (progn
                 (if (null (tblsearch "LAYER" layer))
                     (layer:make layer 7 nil nil))
                 (entity:putdxf e 8 layer)))
           e)))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-dim:tolerance (/ size code d var)
  "交互入口：输入基本尺寸与公差代号，显示上下偏差并可写到标注上。"
  "关联表或 nil"
  "(at-dim:tolerance)"
  (setq size (getreal "\n基本尺寸(mm): "))
  (setq code (getstring "\n公差代号(H7/h6/js6): "))
  (setq d (at-dim:ai-tolerance size code))
  (if d
      (progn
        (princ (strcat "\n" code "  IT=" (rtos (cdr (assoc "IT" d)) 2 0)
                       "um  上偏差 " (at-dim:fmt-mm (* 1000.0 (cdr (assoc "upper" d))))
                       "  下偏差 " (at-dim:fmt-mm (* 1000.0 (cdr (assoc "lower" d))))))
        (princ (strcat "\n文字: " (cdr (assoc "text" d))))
        (setq var (getstring "\n写到尺寸标注? [是(Y)/否(N)] <N>: "))
        (if (= (strcase var) "Y")
            (setq var (car (entsel "\n选择尺寸标注: ")))
            (setq var nil))
        (if var (at-dim:ai-tolerance-apply var code size))
        d)))

(defun c:tol () "命令入口：尺寸公差查询。" (at-dim:tolerance) (princ))

(princ)

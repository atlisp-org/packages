;;; ============================================================
;;; at-structure/takeoff.lsp — 钢构件提料表 / 构件表（复现 `mggl` 门钢构件表、`bhtlcp` 提料重排）
;;; 从图中的构件文字解析型材规格与长度，汇总数量/单重/总重并画出提料表。
;;; AI 入口：at-structure:takeoff-parse / ai-takeoff / ai-takeoff-table / ai-member-table
;;;          at-structure:takeoff-zone / ai-takeoff-zoned / ai-takeoff-reorder-table
;;; 命令：C:TLCP（提料表）、C:BHTLCP（区隔提料重排）
;;; ============================================================
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null entity:make-text) (require 'entity:*))
(if (null layer:make) (require 'layer:*))
(if (null string:to-list) (require 'string:*))
(if (null text:get-mtext) (require 'text:*))

(@:add-menus
 '(("结构工具"
    ("提料表/构件表" "(at-structure:takeoff)")
    ("区隔提料重排" "(at-structure:takeoff-reorder)"))))

;;; ---------------------------------------------------------------
;;; 解析
;;; ---------------------------------------------------------------

(defun at-structure:takeoff-tokens (str / s toks)
  "内部：按空白和常见分隔符切分构件文字。"
  "字符串列表"
  "(at-structure:takeoff-tokens \"GJ-1 H400x200x8x13 L=6000 x2\")"
  (setq s (if (eq 'str (type str)) str ""))
  (foreach a '("，" "," "；" ";" "、" "|")
    (while (vl-string-search a s)
      (setq s (string:subst-all " " a s))))
  (setq toks nil)
  (foreach tk (string:to-list s " ")
    (if (/= tk "") (setq toks (append toks (list tk)))))
  toks)

(defun at-structure:takeoff-spec (toks / hit tk spec d)
  "内部：从词表里找第一个可解析的型材规格。"
  "字符串或 nil"
  "(at-structure:takeoff-spec '(\"GJ-1\" \"H400x200x8x13\"))"
  (setq hit nil)
  (foreach tk toks
    (if (null hit)
        (progn
          (setq spec (at-structure:profile-spec tk))
          (if (and spec (setq d (at-structure:ai-steel-section spec)))
              (setq hit spec)))))
  hit)

(defun at-structure:first-number (s / i c cur res)
  "内部：取字符串中第一段连续数字（可含小数点）。"
  "字符串"
  "(at-structure:first-number \"L=6000 x2\") => \"6000\""
  (setq i 1 cur "" res "")
  (while (and (= res "") (<= i (strlen s)))
    (setq c (substr s i 1))
    (if (vl-string-search c "0123456789.")
        (setq cur (strcat cur c))
        (if (/= cur "") (setq res cur)))
    (setq i (1+ i)))
  (if (and (= res "") (/= cur "")) (setq res cur))
  res)

(defun at-structure:takeoff-length (str / pos s num)
  "内部：从文字中取长度(mm)（支持 L=6000 / 长3500 / LENGTH=6000），没有返回 nil。"
  "Real 或 nil"
  "(at-structure:takeoff-length \"GJ-1 H400x200x8x13 L=6000\") => 6000.0"
  (setq pos (vl-string-search "L=" (strcase str)))
  (cond
    (pos (setq s (substr str (+ pos 3))))
    ((setq pos (vl-string-search "长" str)) (setq s (substr str (+ pos 2))))
    ((setq pos (vl-string-search "LENGTH" (strcase str))) (setq s (substr str (+ pos 7))))
    (t (setq s nil)))
  (if s
      (progn
        (setq s (at-structure:first-number s))
        (setq num (atof s))
        (if (> num 0.0) num nil))
      nil))

(defun at-structure:takeoff-qty (toks / n tk rest c)
  "内部：从词表里解析数量（x2 / *2 / 2件 / 2根），缺省 1。"
  "Real"
  "(at-structure:takeoff-qty '(\"x2\")) => 2.0"
  (setq n 1.0)
  (foreach tk toks
    (setq c (substr tk 1 1))
    (cond
      ((and (> (strlen tk) 1) (member c '("x" "X" "*" "x")))
       (setq rest (atof (substr tk 2)))
       (if (> rest 0.0) (setq n rest)))
      ((and (> (strlen tk) 1)
            (member (substr tk (strlen tk) 1) '("件" "根" "块" "个" "套")))
       (setq rest (atof tk))
       (if (> rest 0.0) (setq n rest)))))
  n)

(defun at-structure:takeoff-parse (str / toks spec len qty)
  "AI 入口：解析一条构件文字，返回 (规格 长度mm 数量) 或 nil。
  str: 构件文字，如 \"GJ-1 H400x200x8x13 L=6000 x2\" / \"C20a L=3000\"。
  示例: (at-structure:takeoff-parse \"H400x200x8x13 L=6000\")"
  "列表或 nil"
  "(at-structure:takeoff-parse \"H400x200x8x13 L=6000 x2\")"
  (setq toks (at-structure:takeoff-tokens str))
  (setq spec (at-structure:takeoff-spec toks))
  (setq len (at-structure:takeoff-length str))
  (setq qty (at-structure:takeoff-qty toks))
  (if spec (list spec len qty) nil))

(defun at-structure:takeoff-zone (str / toks tk pos s zone pending)
  "AI 入口：从构件文字提取区隔/分区号（区隔1 / 1区 / A区），无则返回 nil。
  str: 构件文字；支持 \"区隔1\"、\"区隔 A\"、\"1区\"、\"A区\"。
  示例: (at-structure:takeoff-zone \"1区 GJ-1 H400x200x8x13 L=6000 x2\") => \"1\""
  "字符串或 nil"
  "(at-structure:takeoff-zone \"A区 C20a L=3000\")"
  (setq toks (at-structure:takeoff-tokens str) zone nil pending nil)
  (foreach tk toks
    (cond
      ((and (null zone) pending)
       (setq zone tk pending nil))
      ((and (null zone) (vl-string-search "区隔" tk))
       (setq pos (vl-string-search "区隔" tk))
       (setq s (substr tk (+ pos 3)))
       (if (/= s "") (setq zone s) (setq pending T)))
      ((and (null zone) (> (strlen tk) 1)
            (= "区" (substr tk (strlen tk) 1)))
       (setq zone (substr tk 1 (1- (strlen tk)))))
      ((and (null zone) (> (strlen tk) 1)
            (= "区" (substr tk 1 1)))
       (setq zone (substr tk 2)))))
  (if (and zone (/= zone "")) zone nil))

;;; ---------------------------------------------------------------
;;; 汇总
;;; ---------------------------------------------------------------

(defun at-structure:takeoff-texts (ents / e content texts)
  "内部：从文字图元/选择集提取文字内容列表（MTEXT 去格式）。"
  "字符串列表"
  "(at-structure:takeoff-texts (ssget))"
  (setq texts nil)
  (foreach e (cond ((null ents) (pickset:to-list (ssget "_X" '((0 . "TEXT,MTEXT")))))
                   ((eq 'pickset (type ents)) (pickset:to-list ents))
                   ((p:enamep ents) (list ents))
                   ((listp ents) (vl-remove-if-not 'p:enamep ents)))
    (setq content (cond ((= "TEXT" (entity:getdxf e 0)) (entity:getdxf e 1))
                        ((= "MTEXT" (entity:getdxf e 0))
                         (text:remove-fmt (text:get-mtext e)))
                        (t nil)))
    (if (and content (stringp content) (/= content ""))
        (setq texts (cons content texts))))
  (reverse texts))

(defun at-structure:ai-takeoff (ents / content p key keys row res
                                spec len qty unit total g)
  "AI 入口：从图中构件文字汇总提料数据，返回行表；无可用文字返回 nil。
  ents: 文字或选择集（nil 取全图 TEXT/MTEXT）；
  每行: (规格 长度mm或nil 数量 单重kg或nil 总重kg或nil)。
  说明: 规格按型材型号库解析（H/I/C/L/PL 等）；有 L=长度时按 gxL/1000 计单重，
        无长度时单重按 kg/m 计（总重为 kg/mx数量）。
  示例: (at-structure:ai-takeoff (ssget))"
  "列表或 nil"
  "(at-structure:ai-takeoff (ssget))"
  (setq keys nil)
  (foreach content (at-structure:takeoff-texts ents)
    (setq row (at-structure:takeoff-parse content))
    (if row
        (progn
          (setq spec (car row) len (cadr row) qty (caddr row))
          (setq key (list spec len))
          (setq p (assoc key keys))
          (if p
              (setq keys (subst (cons key (+ (cdr p) qty)) p keys))
              (setq keys (append keys (list (cons key qty))))))))
  (setq res nil)
  (foreach p keys
    (setq spec (car (car p))
          len (cadr (car p))
          qty (cdr p))
    (setq g (at-structure:profile-weight spec))
    (setq unit (if (and (numberp g) (numberp len))
                   (/ (* g len) 1000.0)
                   g))
    (setq total (if (numberp unit) (* unit qty) nil))
    (setq res (append res
                      (list (list spec len qty unit total)))))
  (if res
      (vl-sort res
               (function (lambda (a b) (< (car a) (car b)))))
      (progn (princ "at-structure: 提料 - 未找到可解析的构件文字") nil)))

(defun at-structure:takeoff-reorder-rows (texts / content p key keys row res
                                             zone spec len qty unit total g)
  "AI 入口：按区隔分组并重排提料行（纯逻辑，无图元操作）。
  texts: 构件文字字符串列表；行格式 (区隔 规格 长度mm 数量 单重kg 总重kg)，
  先按区隔、再按规格排序；无区隔记号归入 \"未分区\"。
  示例: (at-structure:takeoff-reorder-rows '("1区 I16 L=6000 x2"))"
  "列表或 nil"
  "(at-structure:takeoff-reorder-rows (list \"1区 I16 L=6000 x2\"))"
  (setq keys nil)
  (foreach content texts
    (setq row (at-structure:takeoff-parse content))
    (if row
        (progn
          (setq zone (at-structure:takeoff-zone content))
          (if (null zone) (setq zone "未分区"))
          (setq spec (car row) len (cadr row) qty (caddr row))
          (setq key (list zone spec len))
          (setq p (assoc key keys))
          (if p
              (setq keys (subst (cons key (+ (cdr p) qty)) p keys))
              (setq keys (append keys (list (cons key qty))))))))
  (setq res nil)
  (foreach p keys
    (setq zone (car (car p))
          spec (cadr (car p))
          len (caddr (car p))
          qty (cdr p))
    (setq g (at-structure:profile-weight spec))
    (setq unit (if (and (numberp g) (numberp len))
                   (/ (* g len) 1000.0)
                   g))
    (setq total (if (numberp unit) (* unit qty) nil))
    (setq res (append res (list (list zone spec len qty unit total)))))
  (if res
      (vl-sort res
               (function (lambda (a b)
                 (if (= (car a) (car b))
                     (< (cadr a) (cadr b))
                     (< (car a) (car b))))))
      nil))

(defun at-structure:ai-takeoff-zoned (ents / data)
  "AI 入口：从图中构件文字按区隔分组汇总提料，返回行表；无数据返回 nil。
  ents: 文字或选择集（nil 取全图 TEXT/MTEXT）；
  每行: (区隔 规格 长度mm或nil 数量 单重kg或nil 总重kg或nil)，
  按区隔与规格排序，可直接用于重排后的提料表。
  示例: (at-structure:ai-takeoff-zoned (ssget))"
  "列表或 nil"
  "(at-structure:ai-takeoff-zoned (ssget))"
  (setq data (at-structure:takeoff-reorder-rows
              (at-structure:takeoff-texts ents)))
  (if (null data)
      (progn (princ "at-structure: 提料重排 - 未找到可解析的构件文字") nil)
      data))

;; profile-weight 由 steel-lib.lsp 提供（优先型号库表值），此处不再重复定义。

;;; ---------------------------------------------------------------
;;; 画表
;;; ---------------------------------------------------------------

(defun at-structure:ai-member-table (rows pt col-w row-h h layer
                                     / lay x y e res i j ncols)
  "AI 入口：把行表画成表格（第一行为表头），返回图元列表。
  rows: 二维字符串表，如 ((\"序号\" \"规格\" \"数量\") (\"1\" \"H400\" \"2\") ...)；
  pt: 表格左上角；col-w: 各列宽表（nil 按行高自动）；
  row-h: 行高（nil 取 8mmx比例）；h: 字高（nil 取 2.5mmx比例）；
  layer: 图层（nil 用当前层）。
  示例: (at-structure:ai-member-table rows '(0 0) nil nil nil nil)"
  "ename 列表或 nil"
  "(at-structure:ai-member-table '((\"A\" \"B\")) '(0 0) nil nil nil nil)"
  (cond
    ((or (null rows) (null pt)) (princ "at-structure: 构件表 - 缺少行表或插入点") nil)
    (t
     (setq ncols (apply 'max (mapcar 'length rows)))
     (setq row-h (if (and (numberp row-h) (> row-h 0.0)) row-h
                     (* 8.0 (at-structure:num-scale))))
     (setq h (if (numberp h) h (* 2.5 (at-structure:num-scale))))
     (setq col-w (if (and (listp col-w) (= (length col-w) ncols))
                     col-w
                     (mapcar (function (lambda (c) (* 22.0 (at-structure:num-scale))))
                             (at-structure:iota ncols))))
     (setq lay (if (and layer (/= layer "")) layer (getvar "CLAYER")))
     (if (null (tblsearch "layer" lay)) (layer:make lay 7 nil nil))
     (setq x (car pt) y (cadr pt) res nil)
     ;; 横线
     (setq i 0)
     (while (<= i (length rows))
       (setq e (entity:make-line
                (list x (- y (* i row-h)) 0.0)
                (list (+ x (apply '+ col-w)) (- y (* i row-h)) 0.0)))
       (if e (setq res (cons e res)))
       (setq i (1+ i)))
     ;; 竖线
     (setq j 0)
     (while (<= j ncols)
       (setq e (entity:make-line
                (list (+ x (apply '+ (at-structure:take col-w j))) y 0.0)
                (list (+ x (apply '+ (at-structure:take col-w j)))
                      (- y (* (length rows) row-h)) 0.0)))
       (if e (setq res (cons e res)))
       (setq j (1+ j)))
     ;; 文字
     (setq i 0)
     (foreach row rows
       (setq j 0)
       (foreach cell row
         (setq e (entity:make-text
                  (if (eq 'str (type cell)) cell (at-structure:fmt cell 2))
                  (list (+ x (apply '+ (at-structure:take col-w j))
                           (* 0.08 (nth j col-w)))
                        (- y (* i row-h) (* 0.5 row-h)) 0.0)
                  h 0 1.0 0 "LM"))
         (if e (setq res (cons e res)))
         (setq j (1+ j)))
       (setq i (1+ i)))
     (setq res (vl-remove nil res))
     (foreach e res (entity:putdxf e 8 lay))
     res)))

(defun at-structure:iota (n / i res)
  "内部：生成 0..n-1 的表。"
  "列表"
  "(at-structure:iota 3) => (0 1 2)"
  (setq i 0 res nil)
  (while (< i n) (setq res (append res (list i)) i (1+ i)))
  res)

(defun at-structure:take (lst n / i res)
  "内部：取表前 n 个元素。"
  "列表"
  "(at-structure:take '(1 2 3) 2) => (1 2)"
  (setq i 0 res nil)
  (while (and (< i n) (< i (length lst)))
    (setq res (append res (list (nth i lst))))
    (setq i (1+ i)))
  res)

(defun at-structure:ai-takeoff-table (ents pt layer / data rows r i total)
  "AI 入口：汇总构件文字并画出提料表，返回表格图元列表。
  ents: 文字或选择集；pt: 表格左上角；layer: 表格图层（nil 用当前层）。
  列: 序号 | 规格 | 长度(mm) | 数量 | 单重(kg) | 总重(kg)。
  示例: (at-structure:ai-takeoff-table (ssget \"_X\") '(0 0) nil)"
  "ename 列表或 nil"
  "(at-structure:ai-takeoff-table (ssget \"_X\") '(0 0) nil)"
  (setq data (at-structure:ai-takeoff ents))
  (cond
    ((null data) nil)
    (t
     (setq rows (list (list "序号" "规格" "长度(mm)" "数量" "单重(kg)" "总重(kg)"))
           i 1
           total 0.0)
     (foreach r data
       (if (numberp (nth 4 r)) (setq total (+ total (nth 4 r))))
       (setq rows (append rows
                          (list (list (itoa i)
                                      (nth 0 r)
                                      (if (nth 1 r) (at-structure:fmt (nth 1 r) 0) "-")
                                      (at-structure:fmt (nth 2 r) 0)
                                      (if (nth 3 r) (at-structure:fmt (nth 3 r) 2) "-")
                                      (if (nth 4 r) (at-structure:fmt (nth 4 r) 2) "-")))))
       (setq i (1+ i)))
     (setq rows (append rows (list (list "合计" "" "" ""
                                       "" (at-structure:fmt total 2)))))
     (at-structure:ai-member-table rows pt nil nil nil layer))))

(defun at-structure:ai-takeoff-reorder-table (ents pt layer / data rows r i total)
  "AI 入口：按区隔分组重排并画出提料表，返回表格图元列表。
  ents: 文字或选择集；pt: 表格左上角；layer: 表格图层（nil 用当前层）。
  列: 序号 | 区隔 | 规格 | 长度(mm) | 数量 | 单重(kg) | 总重(kg)，
  序号按区隔/规格重排后连续编号（1..N），末行合计总重。
  示例: (at-structure:ai-takeoff-reorder-table (ssget) '(0 0) nil)"
  "ename 列表或 nil"
  "(at-structure:ai-takeoff-reorder-table (ssget) '(0 0) nil)"
  (setq data (at-structure:ai-takeoff-zoned ents))
  (cond
    ((null data) nil)
    (t
     (setq rows (list (list "序号" "区隔" "规格" "长度(mm)" "数量"
                            "单重(kg)" "总重(kg)"))
           i 1
           total 0.0)
     (foreach r data
       (if (numberp (nth 5 r)) (setq total (+ total (nth 5 r))))
       (setq rows (append rows
                          (list (list (itoa i)
                                      (nth 0 r)
                                      (nth 1 r)
                                      (if (nth 2 r) (at-structure:fmt (nth 2 r) 0) "-")
                                      (at-structure:fmt (nth 3 r) 0)
                                      (if (nth 4 r) (at-structure:fmt (nth 4 r) 2) "-")
                                      (if (nth 5 r) (at-structure:fmt (nth 5 r) 2) "-")))))
       (setq i (1+ i)))
     (setq rows (append rows (list (list "合计" "" "" "" ""
                                       "" (at-structure:fmt total 2)))))
     (at-structure:ai-member-table rows pt nil nil nil layer))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-structure:takeoff (/ ss pt)
  "交互入口：选构件文字后在指定点画提料表。"
  "ename 列表或 nil"
  "(at-structure:takeoff)"
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))
  (if (and ss (setq pt (getpoint "\n表格左上角点: ")))
      (at-structure:ai-takeoff-table ss pt nil)
      (if (null ss) (princ "\n未选择构件文字。"))))

(defun at-structure:takeoff-reorder (/ ss pt)
  "交互入口：选构件文字，按区隔重排并画提料表。"
  "ename 列表或 nil"
  "(at-structure:takeoff-reorder)"
  (setq ss (ssget '((0 . "TEXT,MTEXT"))))
  (if (and ss (setq pt (getpoint "\n表格左上角点: ")))
      (at-structure:ai-takeoff-reorder-table ss pt nil)
      (if (null ss) (princ "\n未选择构件文字。"))))

(defun c:tlcpt () "命令入口：提料表。" (at-structure:takeoff) (princ))
(defun c:bhtlcp () "命令入口：区隔提料重排。" (at-structure:takeoff-reorder) (princ))

(princ)

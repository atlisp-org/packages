;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layer/layer-extra.lsp — 图层增强命令
;; 复现贱人工具箱 6.6 的图层类命令：打印开关、关闭非打印层、状态反向、
;; 只显当前层、复制层名、图层改名、层名前后缀、批量改特性、导入图层 CSV。
;; AI 入口统一 @layer:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null std:layers) (require 'std:*))
(if (null layer:list) (require 'layer:*))
(if (null clipboard:setdata) (require 'clipboard:*))
(if (null string:to-list) (require 'string:*))
(vl-load-com)

(@:add-menus
 '(("图层扩展"
    ("打印开关" "(@layer:plot-toggle)")
    ("关闭非打印" "(@layer:off-nonplot)")
    ("反向状态" "(@layer:invert)")
    ("只显当前" "(@layer:isolate-current)")
    ("复制层名" "(@layer:copy-name)")
    ("图层改名" "(@layer:rename)")
    ("层名前后缀" "(@layer:prefix-suffix)")
    ("导入图层" "(@layer:import-csv)"))))

;; ============ 公共辅助 ============

(defun @layer:find-obj (name / res)
  "按名称查找图层 VLA 对象（不区分大小写）。"
  "VLA 对象或 nil"
  "(@layer:find-obj \"0\")"
  (vlax-for lay (std:layers)
    (if (= (strcase (vla-get-name lay)) (strcase name))
        (setq res lay)))
  res)

(defun @layer:name-list (layers / lst)
  "把 nil/字符串/字符串表规范化为图层名表；nil 表示全部图层。"
  "字符串表"
  "(@layer:name-list \"0\") => (\"0\")"
  (setq lst (cond ((null layers) (layer:list))
                  ((eq 'str (type layers)) (list layers))
                  ((listp layers) layers)
                  (t nil)))
  lst)

(defun @layer:vla-true-p (v)
  "判断 VLA 布尔值是否为真（:vlax-true）。"
  "T 或 nil"
  "(@layer:vla-true-p :vlax-true)"
  (if (= v :vlax-true) t nil))

(defun @layer:bool-str (s / v)
  "把 CSV 中的是/否、1/0、true/false 转为布尔值。"
  "T 或 nil"
  "(@layer:bool-str \"是\")"
  (setq v (strcase (if (eq 'str (type s)) (vl-string-trim " \t" s) "")))
  (if (member v (list "是" "1" "T" "TRUE" "Y" "YES")) t nil))

;; ============ 打印开关 ============

(defun @layer:set-plot (obj state / r rec)
  "设置图层可打印状态（先试 VLA，失败退回 DXF 组码 290）。"
  "T 或 nil"
  "(@layer:set-plot (@layer:find-obj \"0\") t)"
  (setq r (vl-catch-all-apply 'vla-put-plottable
                              (list obj (if state :vlax-true :vlax-false))))
  (if (not (vl-catch-all-error-p r))
      t
      (progn
        (setq rec (entget (tblobjname "layer" (vla-get-name obj))))
        (if (null rec)
            nil
            (progn
              (if (assoc 290 rec)
                  (setq rec (subst (cons 290 (if state 1 0)) (assoc 290 rec) rec))
                  (setq rec (append rec (list (cons 290 (if state 1 0))))))
              (entmod rec))))))

(defun @layer:plot-p (obj / v rec)
  "判断图层是否可打印（VLA 失败时读 DXF 组码 290）。"
  "T 或 nil"
  "(@layer:plot-p (@layer:find-obj \"0\"))"
  (setq v (vl-catch-all-apply 'vla-get-plottable (list obj)))
  (cond
    ((vl-catch-all-error-p v)
     (setq rec (entget (tblobjname "layer" (vla-get-name obj))))
     (if (and rec (assoc 290 rec) (= 1 (cdr (assoc 290 rec)))) t nil))
    (t (@layer:vla-true-p v))))

(defun @layer:ai-plot-toggle (layers state / res name obj)
  "设置图层可打印状态（AI 入口，无交互）。
   layers: 图层名/名表/nil(全部)；state: t=可打印，nil=不可打印。
   返回被修改的图层名表，失败返回 nil。"
  "字符串表或 nil"
  "(@layer:ai-plot-toggle nil t)"
  (setq layers (@layer:name-list layers))
  (if (null layers)
      (progn (princ "@layer:ai-plot-toggle: 无图层") nil)
      (progn
        (setq res nil)
        (foreach name layers
          (if (setq obj (@layer:find-obj name))
              (if (@layer:set-plot obj state)
                  (setq res (cons name res)))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个图层的打印状态"))
        (if res (reverse res) nil))))

(defun @layer:plot-toggle (/ layers state)
  "打印开关：选择图层或输入层名，设置是否可打印。
   返回 nil。"
  "nil"
  "(@layer:plot-toggle)"
  (setq layers (getstring t "\n图层名（逗号分隔，回车=全部）: "))
  (initget "Yes No")
  (setq state (not (= "No" (getkword "\n可打印? [是(Y)/否(N)] <是>: "))))
  (@layer:ai-plot-toggle
   (if (= layers "") nil (string:to-list layers ","))
   state)
  (princ))

(defun @layer:ai-off-nonplot (/ res name obj)
  "关闭所有非打印图层（AI 入口，无交互）。
   返回被关闭的图层名表，失败返回 nil。"
  "字符串表或 nil"
  "(@layer:ai-off-nonplot)"
  (setq res nil)
  (vlax-for obj (std:layers)
    (setq name (vla-get-name obj))
    (if (and (not (@layer:plot-p obj))
             (@layer:vla-true-p (vla-get-layeron obj)))
        (if (@layer:set-layer-on obj nil)
            (setq res (cons name res)))))
  (princ (strcat "\n已关闭 " (itoa (length res)) " 个非打印图层"))
  (if res (reverse res) nil))

(defun @layer:off-nonplot ()
  "关闭非打印：把所有不可打印的图层关闭。
   返回 nil。"
  "nil"
  "(@layer:off-nonplot)"
  (command "_.UNDO" "Begin")
  (@layer:ai-off-nonplot)
  (command "_.UNDO" "End")
  (princ))

;; ============ 状态反向 ============

(defun @layer:ai-invert (what / res lay name v)
  "反向图层状态（AI 入口，无交互）。
   what: on(开关)/freeze(冻结)/lock(锁定)。
   返回被修改的图层名表，失败返回 nil。"
  "字符串表或 nil"
  "(@layer:ai-invert \"on\")"
  (setq what (strcase (if (eq 'str (type what)) what "ON")))
  (if (not (member what (list "ON" "FREEZE" "LOCK")))
      (progn (princ "@layer:ai-invert: what 须为 on/freeze/lock") nil)
      (progn
        (setq res nil)
        (vlax-for lay (std:layers)
          (setq name (vla-get-name lay))
          (cond
            ((= what "ON")
             (setq v (not (@layer:vla-true-p (vla-get-layeron lay))))
             (if (@layer:set-layer-on lay v)
                 (setq res (cons name res))))
            ((= what "FREEZE")
             (setq v (if (@layer:vla-true-p (vla-get-freeze lay))
                         :vlax-false
                         :vlax-true))
             (if (not (vl-catch-all-error-p
                       (vl-catch-all-apply 'vla-put-freeze (list lay v))))
                 (setq res (cons name res))))
            (t
             (setq v (if (@layer:vla-true-p (vla-get-lock lay))
                         :vlax-false
                         :vlax-true))
             (if (not (vl-catch-all-error-p
                       (vl-catch-all-apply 'vla-put-lock (list lay v))))
                 (setq res (cons name res))))))
        (princ (strcat "\n已反向 " (itoa (length res)) " 个图层的状态"))
        (if res (reverse res) nil))))

(defun @layer:invert (/ what)
  "反向状态：把所有图层的开关/冻结/锁定状态取反。
   返回 nil。"
  "nil"
  "(@layer:invert)"
  (initget "On Freeze Lock")
  (setq what (getkword "\n反向 [开关(O)/冻结(F)/锁定(L)] <开关>: "))
  (if (null what) (setq what "On"))
  (command "_.UNDO" "Begin")
  (@layer:ai-invert what)
  (command "_.UNDO" "End")
  (princ))

;; ============ 只显当前层 ============

(defun @layer:ai-isolate-current (/ cur res name obj)
  "只显当前层（AI 入口，无交互）。
   关闭除当前层外的全部图层，被关闭的层记录到 *layer-iso* 供恢复。
   返回被关闭的图层名表，失败返回 nil。"
  "字符串表或 nil"
  "(@layer:ai-isolate-current)"
  (setq cur (getvar "clayer"))
  (setq res nil)
  (vlax-for obj (std:layers)
    (setq name (vla-get-name obj))
    (if (and (/= (strcase name) (strcase cur))
             (@layer:vla-true-p (vla-get-layeron obj)))
        (if (@layer:set-layer-on obj nil)
            (progn
              (if (not (member name *layer-iso*))
                  (setq *layer-iso* (append *layer-iso* (list name))))
              (setq res (cons name res))))))
  (princ (strcat "\n只显示当前层 " cur "，关闭 " (itoa (length res)) " 层"))
  (if res (reverse res) nil))

(defun @layer:isolate-current ()
  "只显当前：关闭除当前图层外的所有图层。
   返回 nil。"
  "nil"
  "(@layer:isolate-current)"
  (command "_.UNDO" "Begin")
  (@layer:ai-isolate-current)
  (command "_.UNDO" "End")
  (princ))

;; ============ 复制层名 ============

(defun @layer:ai-copy-name (layers / lst s)
  "复制图层名到剪贴板（AI 入口，无交互）。
   layers: 图层名/名表/nil(全部)。
   返回复制进剪贴板的字符串，失败返回 nil。"
  "string 或 nil"
  "(@layer:ai-copy-name nil)"
  (setq lst (@layer:name-list layers))
  (if (null lst)
      (progn (princ "@layer:ai-copy-name: 无图层") nil)
      (progn
        (setq s (if (null clipboard:setdata)
                    nil
                    (progn
                      (clipboard:setdata (@layer:join lst "\n"))
                      (@layer:join lst "\n"))))
        (if s
            (progn (princ "\n图层名已复制到剪贴板") s)
            (progn (princ "\n复制失败") nil)))))

(defun @layer:copy-name (/ layers s)
  "复制层名：把一个或多个图层名复制到剪贴板。
   返回 nil。"
  "nil"
  "(@layer:copy-name)"
  (setq layers (getstring t "\n图层名（逗号分隔，回车=全部）: "))
  (setq s (@layer:ai-copy-name
           (if (= layers "") nil (string:to-list layers ","))))
  (if s (princ (strcat "\n已复制: " s)))
  (princ))

;; ============ 图层改名 ============

(defun @layer:ai-rename (old new / obj)
  "图层改名（AI 入口，无交互）。
   old: 原层名；new: 新层名（已存在则失败）。
   返回新层名，失败返回 nil。"
  "string 或 nil"
  "(@layer:ai-rename \"旧层\" \"新层\")"
  (cond
    ((or (null old) (null new) (= old "") (= new ""))
     (princ "@layer:ai-rename: 层名不能为空") nil)
    ((null (setq obj (@layer:find-obj old)))
     (princ (strcat "@layer:ai-rename: 图层不存在 " old)) nil)
    ((and (@layer:find-obj new) (/= (strcase old) (strcase new)))
     (princ (strcat "@layer:ai-rename: 目标层已存在 " new)) nil)
    (t
     (if (vl-catch-all-error-p
          (vl-catch-all-apply 'vla-put-name (list obj new)))
         (progn (princ "@layer:ai-rename: 改名失败") nil)
         (progn (princ (strcat "\n图层已改名: " old " -> " new)) new)))))

(defun @layer:rename (/ old new)
  "图层改名：输入原层名和新层名。
   返回 nil。"
  "nil"
  "(@layer:rename)"
  (setq old (getstring t "\n原图层名: "))
  (setq new (getstring t "\n新图层名: "))
  (@layer:ai-rename old new)
  (princ))

;; ============ 层名前后缀 ============

(defun @layer:ai-prefix-suffix (prefix suffix layers / lst res name new obj)
  "层名批量加前后缀（AI 入口，无交互）。
   prefix/suffix: 前缀/后缀（可 nil）；layers: 图层名/名表/nil(全部)。
   已存在同名目标层的跳过。
   返回 (旧层名 . 新层名) 列表，失败返回 nil。"
  "alist 或 nil"
  "(@layer:ai-prefix-suffix \"A-\" \"-新\" nil)"
  (setq lst (@layer:name-list layers))
  (if (null lst)
      (progn (princ "@layer:ai-prefix-suffix: 无图层") nil)
      (progn
        (setq res nil)
        (foreach name lst
          (setq new (strcat (if prefix prefix "") name (if suffix suffix "")))
          (if (and (/= new name) (null (@layer:find-obj new)))
              (progn
                (setq obj (@layer:find-obj name))
                (if (and obj
                         (not (vl-catch-all-error-p
                               (vl-catch-all-apply 'vla-put-name (list obj new)))))
                    (setq res (cons (cons name new) res))))))
        (princ (strcat "\n已改名 " (itoa (length res)) " 个图层"))
        (if res (reverse res) nil))))

(defun @layer:prefix-suffix (/ prefix suffix layers)
  "层名前后缀：给选中/全部图层名批量加前缀和后缀。
   返回 nil。"
  "nil"
  "(@layer:prefix-suffix)"
  (setq prefix (getstring t "\n前缀 (回车不加): "))
  (setq suffix (getstring t "\n后缀 (回车不加): "))
  (setq layers (getstring t "\n图层名（逗号分隔，回车=全部）: "))
  (@layer:ai-prefix-suffix (if (= prefix "") nil prefix)
                           (if (= suffix "") nil suffix)
                           (if (= layers "") nil (string:to-list layers ",")))
  (princ))

;; ============ 批量改层特性 ============

(defun @layer:apply-props (obj props / color lt lw plot on fr lk r)
  "把一个字符串键 alist 的图层特性应用到图层对象（内部函数）。"
  "修改项数"
  "(@layer:apply-props obj '((\"color\" . 1)))"
  (setq r 0)
  (if (setq color (cdr (assoc "color" props)))
      (if (not (vl-catch-all-error-p
                (vl-catch-all-apply 'vla-put-color (list obj color))))
          (setq r (1+ r))))
  (if (setq lt (cdr (assoc "linetype" props)))
      (if (not (vl-catch-all-error-p
                (vl-catch-all-apply 'vla-put-linetype (list obj lt))))
          (setq r (1+ r))))
  (if (setq lw (cdr (assoc "lineweight" props)))
      (if (not (vl-catch-all-error-p
                (vl-catch-all-apply 'vla-put-lineweight (list obj lw))))
          (setq r (1+ r))))
  (if (setq plot (assoc "plot" props))
      (if (@layer:set-plot obj (cdr plot)) (setq r (1+ r))))
  (if (setq on (assoc "on" props))
      (if (@layer:set-layer-on obj (cdr on)) (setq r (1+ r))))
  (if (setq fr (assoc "freeze" props))
      (if (not (vl-catch-all-error-p
                (vl-catch-all-apply 'vla-put-freeze
                                    (list obj (if (cdr fr) :vlax-true :vlax-false)))))
          (setq r (1+ r))))
  (if (setq lk (assoc "lock" props))
      (if (not (vl-catch-all-error-p
                (vl-catch-all-apply 'vla-put-lock
                                    (list obj (if (cdr lk) :vlax-true :vlax-false)))))
          (setq r (1+ r))))
  r)

(defun @layer:ai-set-props (layers props / lst res name obj n)
  "批量设置图层特性（AI 入口，无交互）。
   layers: 图层名/名表/nil(全部)；
   props: 字符串键 alist，支持
     (\"color\" . 1) (\"linetype\" . \"Continuous\") (\"lineweight\" . 25)
     (\"plot\" . t) (\"on\" . t) (\"freeze\" . nil) (\"lock\" . nil)。
   返回被修改的图层名表，失败返回 nil。"
  "字符串表或 nil"
  "(@layer:ai-set-props nil '((\"color\" . 1)))"
  (setq lst (@layer:name-list layers))
  (if (or (null lst) (null props))
      (progn (princ "@layer:ai-set-props: 参数无效") nil)
      (progn
        (setq res nil)
        (foreach name lst
          (if (setq obj (@layer:find-obj name))
              (progn
                (setq n (@layer:apply-props obj props))
                (if (> n 0) (setq res (cons name res))))))
        (princ (strcat "\n已修改 " (itoa (length res)) " 个图层的特性"))
        (if res (reverse res) nil))))

;; ============ 导入图层 CSV ============

(defun @layer:csv-split (line / res cur i n c inq)
  "拆分一行 CSV（支持双引号转义）。"
  "字符串表"
  "(@layer:csv-split \"a,\\\"b,c\\\"\")"
  (setq res nil
        cur ""
        i 1
        n (strlen line)
        inq nil)
  (while (<= i n)
    (setq c (substr line i 1))
    (cond
      (inq
       (if (= c "\"")
           (if (= "\"" (substr line (1+ i) 1))
               (progn (setq cur (strcat cur "\"") i (1+ i)))
               (setq inq nil))
           (setq cur (strcat cur c))))
      ((= c "\"") (setq inq t))
      ((= c ",") (setq res (cons cur res) cur ""))
      (t (setq cur (strcat cur c))))
    (setq i (1+ i)))
  (reverse (cons cur res)))

(defun @layer:csv-index (header name / i res h)
  "在 CSV 表头中查找列序号。"
  "整数或 nil"
  "(@layer:csv-index '(\"图层名\" \"颜色\") \"颜色\") => 1"
  (setq i 0
        res nil)
  (foreach h header
    (if (and (null res) (= (vl-string-trim " \t" h) name))
        (setq res i))
    (setq i (1+ i)))
  res)

(defun @layer:ai-import-csv (file / f header line cols ci cc cl clw con cfr clk name
                             color lt lw onp frp lkp obj res)
  "导入图层 CSV（AI 入口，无交互）。
   file: 文件路径，格式与 @layer:extract 导出的表头一致：
     图层名,颜色,线型,线宽,打开,冻结,锁定,实体数
   图层不存在时创建，已存在时更新颜色/线型/线宽/开关/冻结/锁定。
   返回处理过的图层名表，失败返回 nil。"
  "字符串表或 nil"
  "(@layer:ai-import-csv \"C:/layers.csv\")"
  (if (or (null file) (not (findfile file)))
      (progn (princ "@layer:ai-import-csv: 文件不存在") nil)
      (if (null (setq f (open file "r")))
          (progn (princ "@layer:ai-import-csv: 无法打开文件") nil)
          (progn
            (setq res nil)
            (setq header (@layer:csv-split
                          (@layer:replace-str (read-line f) "\r" "")))
            (setq ci (@layer:csv-index header "图层名")
                  cc (@layer:csv-index header "颜色")
                  cl (@layer:csv-index header "线型")
                  clw (@layer:csv-index header "线宽")
                  con (@layer:csv-index header "打开")
                  cfr (@layer:csv-index header "冻结")
                  clk (@layer:csv-index header "锁定"))
            (if (null ci) (setq ci 0))
            (if (null cc) (setq cc 1))
            (if (null cl) (setq cl 2))
            (if (null clw) (setq clw 3))
            (if (null con) (setq con 4))
            (if (null cfr) (setq cfr 5))
            (if (null clk) (setq clk 6))
            (command "_.UNDO" "Begin")
            (while (setq line (read-line f))
              (setq line (@layer:replace-str line "\r" "")
                    cols (@layer:csv-split line)
                    name (nth ci cols))
              (if (and name (/= name ""))
                  (progn
                    (setq color (atoi (nth cc cols))
                          lt (nth cl cols)
                          lw (atoi (nth clw cols))
                          onp (@layer:bool-str (nth con cols))
                          frp (@layer:bool-str (nth cfr cols))
                          lkp (@layer:bool-str (nth clk cols)))
                    (if (null (tblsearch "layer" name))
                        (layer:make name
                                    (if (> color 0) color 7)
                                    (if (and lt (/= lt "")) lt "Continuous")
                                    0))
                    (setq obj (@layer:find-obj name))
                    (if obj
                        (progn
                          (if (> color 0)
                              (vl-catch-all-apply 'vla-put-color (list obj color)))
                          (if (and lt (/= lt ""))
                              (vl-catch-all-apply 'vla-put-linetype (list obj lt)))
                          (if (and lw (> lw 0))
                              (vl-catch-all-apply 'vla-put-lineweight (list obj lw)))
                          (if (not onp) (@layer:set-layer-on obj nil))
                          (if frp
                              (progn
                                (vl-catch-all-apply 'vla-put-lock (list obj :vlax-false))
                                (vl-catch-all-apply 'vla-put-freeze (list obj :vlax-true)))
                              (vl-catch-all-apply 'vla-put-freeze (list obj :vlax-false)))
                          (if onp (@layer:set-layer-on obj t))
                          (if lkp
                              (vl-catch-all-apply 'vla-put-lock (list obj :vlax-true)))
                          (setq res (cons name res)))))))
            (close f)
            (command "_.UNDO" "End")
            (princ (strcat "\n已导入 " (itoa (length res)) " 个图层"))
            (if res (reverse res) nil)))))

(defun @layer:import-csv (/ file)
  "导入图层：读取 CSV（与图层提取器格式一致）批量建层/更新特性。
   返回 nil。"
  "nil"
  "(@layer:import-csv)"
  (setq file (getstring t "\nCSV 文件路径: "))
  (@layer:ai-import-csv file)
  (princ))

(princ)

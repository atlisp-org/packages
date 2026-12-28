;;; ============================================================
;;; at-dim/sum-dim.lsp — 标注求和：命令行汇总 + 文字/表格落图
;;; 支持按图层/块（所属块定义或空间）分组求和。
;;; 交互入口：@dim:sum-dim（原有求和）/ at-dim:sum-dim-draw（分组落图）
;;; AI 入口：at-dim:ai-sum-dim（无交互、失败返回 nil、不弹模态框）
;;; ============================================================
(vl-load-com)
(if (null entity:make-text) (require 'entity:*))
(if (null entity:make-mtext) (require 'entity:*))
(if (null entity:putdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))
(if (null p:enamep) (require 'p:*))

(@:add-menu "标注" "标注求和落图" "(at-dim:sum-dim-draw)")

;;; ---------------------------------------------------------------
;;; 内部辅助：输入、量测、分组、格式化
;;; ---------------------------------------------------------------
(defun at-dim:sum-opt (opts key default)
  "取字符串键 opts alist 字段值，缺省返回 default。"
  "任意值"
  "(at-dim:sum-opt opts \"mode\" nil)"
  (if (and (listp opts) (assoc key opts))
      (cdr (assoc key opts))
    default))

(defun at-dim:sum-ent-list (ents)
  "把选择集、单个图元或图元列表统一为图元列表，空输入返回 nil。"
  "图元名列表 或 nil"
  "(at-dim:sum-ent-list (ssget))"
  (if ents
    (cond
      ((= (type ents) 'pickset) (pickset:to-list ents))
      ((listp ents) ents)
      (t (list ents)))))

(defun at-dim:sum-measure (en / res)
  "读取 DIMENSION 实测值；优先 vla-get-measurement，失败回退 13/14 组码量测。"
  "数值 或 nil"
  "(at-dim:sum-measure (car (entsel)))"
  (setq res (vl-catch-all-apply
              (function
               (lambda ()
                 (vla-get-measurement (vlax-ename->vla-object en))))))
  (if (vl-catch-all-error-p res)
    (if at-dim:dim-measure (at-dim:dim-measure en) nil)
    res))

(defun at-dim:sum-block-name (en / own od nm)
  "读取图元所属块定义名；模型/图纸空间分别返回 模型空间/图纸空间。"
  "字符串"
  "(at-dim:sum-block-name (car (entsel)))"
  (setq own (cdr (assoc 330 (entget en))))
  (while (and own (setq od (entget own))
              (/= "BLOCK_RECORD" (cdr (assoc 0 od))))
    (setq own (cdr (assoc 330 od))))
  (if (and od (= "BLOCK_RECORD" (cdr (assoc 0 od)))
           (setq nm (cdr (assoc 2 od))))
    (cond
      ((= nm "*Model_Space") "模型空间")
      ((= nm "*Paper_Space") "图纸空间")
      ((and (>= (strlen nm) 12)
            (= "*Paper_Space" (substr nm 1 12))) "图纸空间")
      (t nm))
    "当前空间"))

(defun at-dim:sum-collect (ents / lst res en d v lay)
  "收集图元列表中的 DIMENSION 求和行 ((ename 图层 块 数值) ...)。"
  "行列表 或 nil"
  "(at-dim:sum-collect (ssget '((0 . \"DIMENSION\"))))"
  (setq lst (at-dim:sum-ent-list ents)
        res nil)
  (foreach en lst
    (setq d (if (and en (not (vl-catch-all-error-p en)))
              (vl-catch-all-apply 'entget (list en))
              nil))
    (if (and d (not (vl-catch-all-error-p d))
             (= "DIMENSION" (cdr (assoc 0 d))))
      (progn
        (setq v (at-dim:sum-measure en)
              lay (cdr (assoc 8 d))
              lay (if (stringp lay) lay "0"))
        (if (numberp v)
          (setq res (append res
                            (list (list en lay
                                        (at-dim:sum-block-name en)
                                        v))))))))
  res)

(defun at-dim:sum-group-rows (rows group / mode g key e)
  "按 group(nil/layer/block) 对求和行分组，返回 ((键 数量 合计) ...)。
保持分组首次出现的顺序；未分组时返回单组 (\"合计\" 数量 合计)。"
  "分组结果表 或 nil"
  "(at-dim:sum-group-rows rows \"layer\")"
  (setq mode (if (stringp group) (strcase group) "NONE")
        g nil)
  (foreach r rows
    (setq key (cond
                ((= mode "LAYER") (nth 1 r))
                ((= mode "BLOCK") (nth 2 r))
                (t "合计")))
    (setq e (assoc key g))
    (if e
      (setq g (mapcar
               (function
                (lambda (x)
                  (if (equal (car x) key)
                    (list key (1+ (nth 1 x)) (+ (nth 2 x) (nth 3 r)))
                    x)))
               g))
      (setq g (append g (list (list key 1 (nth 3 r)))))))
  (if (and (/= mode "LAYER") (/= mode "BLOCK"))
    (list (list "合计" (length rows)
                (if rows (apply '+ (mapcar (function (lambda (x) (nth 3 x))) rows)) 0.0)))
    g))

(defun at-dim:sum-decimals (dec / cfg n)
  "规范化小数位数：dec 优先，其次 @dim:units，缺省 3。"
  "整数"
  "(at-dim:sum-decimals nil)"
  (setq cfg (if @:get-config (@:get-config '@dim:units) nil)
        n (cond
            ((and (numberp dec) (>= dec 0) (<= dec 8)) (fix dec))
            ((and (numberp cfg) (>= cfg 0) (<= cfg 8)) (fix cfg))
            (t 3)))
  n)

(defun at-dim:sum-fmt (v dec)
  "按小数位数格式化求和数值。"
  "字符串"
  "(at-dim:sum-fmt 123.456 2)"
  (if (numberp v) (rtos v 2 dec) ""))

(defun at-dim:sum-table-rows (groups total count dec grouped / rows g)
  "生成表格二维行表：分组行 + 总计行（未分组仅一行合计）。"
  "二维字符串表"
  "(at-dim:sum-table-rows groups total count 2 nil)"
  (setq rows nil)
  (foreach g groups
    (setq rows (append rows
                       (list (list (car g)
                                   (itoa (nth 1 g))
                                   (at-dim:sum-fmt (nth 2 g) dec))))))
  (if grouped
    (append rows (list (list "总计" (itoa count)
                             (at-dim:sum-fmt total dec))))
    rows))

(defun at-dim:sum-text-lines (groups total count dec grouped / lines g)
  "生成文字输出行表：每组分一行，最后一行总计。"
  "字符串列表"
  "(at-dim:sum-text-lines groups total count 2 nil)"
  (if grouped
    (progn
      (setq lines nil)
      (foreach g groups
        (setq lines (append lines
                            (list (strcat (car g) ": "
                                          (itoa (nth 1 g)) " 个, 小计 "
                                          (at-dim:sum-fmt (nth 2 g) dec))))))
      (append lines (list (strcat "总计: " (itoa count) " 个, 合计 "
                                  (at-dim:sum-fmt total dec)))))
    (list (strcat "标注求和: " (itoa count) " 个, 合计 "
                  (at-dim:sum-fmt total dec)))))

(defun at-dim:sum-join (lst sep / s)
  "用分隔符 sep 连接字符串列表。"
  "字符串"
  "(at-dim:sum-join '(\"a\" \"b\") \"\\\\P\")"
  (setq s "")
  (foreach x lst
    (setq s (if (= s "") x (strcat s sep x))))
  s)

(defun at-dim:sum-valid-pt-p (pt)
  "判断 pt 是否为合法坐标点。"
  "t 或 nil"
  "(at-dim:sum-valid-pt-p '(0 0 0))"
  (and (listp pt) (numberp (car pt)) (numberp (cadr pt))))

(defun at-dim:sum-ensure-table-lib ()
  "懒加载 @lisp 表格库 table:*；table:make 可用返回 T，否则 nil。"
  "t 或 nil"
  "(at-dim:sum-ensure-table-lib)"
  (if (null table:make)
    (vl-catch-all-apply 'require (list 'table:*)))
  (if table:make T))

;;; ---------------------------------------------------------------
;;; 落图：文字 / 表格
;;; ---------------------------------------------------------------
(defun at-dim:sum-draw-text (pt lines height layer / h txt mt)
  "在 pt 创建 MTEXT 输出求和行表，返回 ename，失败返回 nil。"
  "MTEXT ename 或 nil"
  "(at-dim:sum-draw-text '(0 0 0) '(\"合计 10\") 2.5 nil)"
  (setq h (if (and (numberp height) (> height 0))
            height
            (* 1.6 (if at-dim:txt-h (at-dim:txt-h) 2.5)))
        txt (at-dim:sum-join lines "\\P"))
  (if (and (stringp layer) (/= layer ""))
    (progn (if at-dim:ensure-layer (at-dim:ensure-layer layer))))
  (setq mt (vl-catch-all-apply
             'entity:make-mtext
             (list txt (at-dim:sum-pt3 pt) h (* h 20.0) h)))
  (cond
    ((vl-catch-all-error-p mt)
     (princ (strcat "\nat-dim: 标注求和文字生成失败: "
                    (vl-catch-all-error-message mt)))
     nil)
    ((null mt) nil)
    (t
     (if (and (stringp layer) (/= layer ""))
       (vl-catch-all-apply 'entity:putdxf (list mt 8 layer)))
     mt)))

(defun at-dim:sum-pt3 (pt)
  "二维点补 z=0 转三维点。"
  "三维点"
  "(at-dim:sum-pt3 '(1 2))"
  (if (caddr pt) pt (list (car pt) (cadr pt) 0.0)))

(defun at-dim:sum-draw-table (pt title header rows layer / res)
  "用 table:make 在 pt 创建求和表格，返回表格 ename，失败返回 nil。"
  "表格 ename 或 nil"
  "(at-dim:sum-draw-table '(0 0 0) \"标注求和\" '(\"分组\" \"数量\" \"合计\") rows nil)"
  (if (null (at-dim:sum-ensure-table-lib))
    (progn
      (princ "\nat-dim: 缺少 @lisp 表格库 table (table:make)。")
      nil)
    (progn
      (setq res (vl-catch-all-apply
                  'table:make
                  (list (at-dim:sum-pt3 pt) title header rows)))
      (cond
        ((vl-catch-all-error-p res)
         (princ (strcat "\nat-dim: 标注求和表生成失败: "
                        (vl-catch-all-error-message res)))
         nil)
        ((null res) nil)
        (t
         (if (and (stringp layer) (/= layer "")
                  (not (vl-catch-all-error-p res)))
           (vl-catch-all-apply 'entity:putdxf (list res 8 layer)))
         res)))))

;;; ---------------------------------------------------------------
;;; AI 无交互入口
;;; ---------------------------------------------------------------
(defun at-dim:ai-sum-dim (ents opts / lst rows groups total cnt group mode gname
                          grouped pt height layer dec title header trows lines
                          ent res mname)
  "AI 调用入口：对所选标注求和，可按图层/块分组并落为文字或表格。
ents 可为选择集/图元列表/nil（全图 DIMENSION）。
opts 为字符串键 alist（均可省略）：
  (\"group\" . nil/\"layer\"/\"block\")  分组方式，缺省不分组
  (\"mode\" . nil/\"text\"/\"table\")    输出方式，缺省只计算不落图
  (\"pt\" . (x y z))                    文字/表格插入点（mode 非空时必填）
  (\"height\" . n)                      文字高度（mode=\"text\" 时可选）
  (\"layer\" . \"层\")                  输出图元图层（nil=当前层）
  (\"decimals\" . n)                    小数位数（缺省 @dim:units）
  (\"title\" . \"标题\")                表格标题（缺省 标注求和）
返回 ((\"count\" . n) (\"total\" . 数值) (\"groups\" . ((键 数量 合计)...))
      (\"entity\" . ename/nil))；无有效标注或失败返回 nil，不弹模态框。"
  "alist 或 nil"
  "(at-dim:ai-sum-dim (ssget '((0 . \"DIMENSION\"))) '((\"group\" . \"layer\") (\"mode\" . \"table\") (\"pt\" . (0 0 0))))"
  (setq lst (at-dim:sum-ent-list ents))
  (if (null lst)
    (setq lst (pickset:to-list (ssget "_X" '((0 . "DIMENSION"))))))
  (setq rows (at-dim:sum-collect lst))
  (cond
    ((null rows)
     (princ "\nat-dim:ai-sum-dim: 没有可求和的标注。")
     nil)
    (t
     (setq group (at-dim:sum-opt opts "group" nil)
           gname (if (stringp group) (strcase group) "NONE")
           grouped (if (or (= gname "LAYER") (= gname "BLOCK")) T nil)
           mode (at-dim:sum-opt opts "mode" nil)
           mname (if (stringp mode) (strcase mode) "NONE")
           pt (at-dim:sum-opt opts "pt" nil)
           height (at-dim:sum-opt opts "height" nil)
           layer (at-dim:sum-opt opts "layer" nil)
           dec (at-dim:sum-decimals (at-dim:sum-opt opts "decimals" nil))
           title (at-dim:sum-opt opts "title" "标注求和")
           total 0.0
           cnt (length rows))
     (foreach r rows
       (setq total (+ total (nth 3 r))))
     (setq groups (at-dim:sum-group-rows rows group))
     (cond
       ((member mname '("TEXT" "TABLE"))
        (if (not (at-dim:sum-valid-pt-p pt))
          (progn
            (princ "\nat-dim:ai-sum-dim: 输出文字/表格须提供合法插入点 pt。")
            nil)
          (progn
            (if (and (stringp layer) (/= layer "")
                     at-dim:ensure-layer)
              (at-dim:ensure-layer layer))
            (vl-catch-all-apply 'at-dim:undo-begin nil)
            (setq trows (at-dim:sum-table-rows groups total cnt dec grouped)
                  header '("分组" "数量" "合计"))
            (if (= mname "TABLE")
              (setq ent (at-dim:sum-draw-table pt title header trows layer))
              (progn
                (setq lines (at-dim:sum-text-lines groups total cnt dec grouped)
                      ent (at-dim:sum-draw-text pt lines height layer))))
            (vl-catch-all-apply 'at-dim:undo-end nil)
            (if ent
              (progn
                (princ (strcat "\n标注求和完成: " (itoa cnt) " 个, 合计 "
                               (at-dim:sum-fmt total dec)))
                (list (cons "count" cnt)
                      (cons "total" total)
                      (cons "groups" groups)
                      (cons "entity" ent)))
              nil))))
       ((or (= mname "NONE") (= mode nil))
        (princ (strcat "\n标注求和: " (itoa cnt) " 个, 合计 "
                       (at-dim:sum-fmt total dec)))
        (list (cons "count" cnt)
              (cons "total" total)
              (cons "groups" groups)
              (cons "entity" nil)))
       (t
        (princ "\nat-dim:ai-sum-dim: mode 须为 nil、\"text\" 或 \"table\"。")
        nil)))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------
(defun @dim:sum-dim (/ ss dims rows total)
  "选择要求和的尺寸"
  (setq ss (ssget '((0 . "DIMENSION")))
        dims (if ss (pickset:to-list ss) nil)
        rows (at-dim:sum-collect dims))
  (if (null rows)
    (princ "\n未选择标注。")
    (progn
      (setq total 0.0)
      (foreach r rows
        (setq total (+ total (nth 3 r))))
      (princ (strcat "所选尺寸值的和:"
                     (rtos total 2 3)))))
  (princ))

(defun at-dim:sum-dim-draw (/ ss dims kw mkw grp mode pt res)
  "交互入口：选标注 → 选分组方式 → 选文字/表格 → 指定插入点，分组求和落图。"
  "结果 alist 或 nil"
  "(at-dim:sum-dim-draw)"
  (setq ss (ssget '((0 . "DIMENSION")))
        dims (if ss (pickset:to-list ss) nil))
  (if (null dims)
    (progn (princ "\n未选择标注。") nil)
    (progn
      (initget "N L B")
      (setq kw (getkword "\n分组方式 [不分组(N)/按图层(L)/按块(B)] <N>: "))
      (setq grp (cond
                  ((= kw "L") "layer")
                  ((= kw "B") "block")
                  (t nil)))
      (initget "T B")
      (setq mkw (getkword "\n输出方式 [文字(T)/表格(B)] <T>: "))
      (setq mode (if (= mkw "B") "table" "text"))
      (setq pt (getpoint "\n指定输出插入点: "))
      (if (null pt)
        (progn (princ "\n未指定插入点，已取消。") nil)
        (progn
          (setq res (at-dim:ai-sum-dim
                     dims
                     (list (cons "group" grp)
                           (cons "mode" mode)
                           (cons "pt" pt))))
          (if res
            (princ "\n已生成求和标注。")
            (princ "\n生成失败或已取消。"))
          res)))))


;;; at-dim: 前缀别名（双前缀并存）
(defun at-dim:sum-dim ()
  "选择尺寸并求和（@dim:sum-dim 的 at-dim: 前缀别名）。"
  (@dim:sum-dim))

(princ)

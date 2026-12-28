;;; ============================================================
;;; at-material/material-draw.lsp — 材料表 / 二维表出图（R4.4）
;;; 把 at-material:bom-rows / report-rows 等二维表绘制到图面。
;;; 依赖（均为可选懒加载，不写死在 pkg.lsp :REQUIRED）：
;;;   at-stat:make-table（at-stat 包）→ table:make（表格库）
;;;   → 内置 entmake 线 + 单行文字兜底（无外部依赖）。
;;; at-text 包仅提供文字工具，仓库中不存在 at-table 包；表格能力实际由
;;; at-stat:make-table / table:make 提供，故按上述顺序解析。
;;; 入口：at-material:table-draw（通用二维表）
;;;       at-material:ai-bom-table（AI，无交互）
;;;       at-material:bom-draw-interactive（菜单交互）
;;; ============================================================

(defun at-material:try-require (ns / res)
  "内部：尝试加载命名空间，失败不抛错（返回 T / nil）。"
  "T 或 nil"
  "(at-material:try-require 'at-stat:*)"
  (setq res (vl-catch-all-apply 'require (list ns)))
  (if (vl-catch-all-error-p res) nil T))

(defun at-material:draw-layer (opts / lay)
  "内部：从 opts 取表格图层（缺省 \"0\"），不存在则创建（不切换当前图层）。"
  "图层名字符串"
  "(at-material:draw-layer nil) => \"0\""
  (setq lay (if (and (listp opts) (cdr (assoc "layer" opts))
                     (stringp (cdr (assoc "layer" opts)))
                     (/= (at-material:trim (cdr (assoc "layer" opts))) ""))
                (at-material:trim (cdr (assoc "layer" opts)))
              "0"))
  (if (and (/= lay "0") (null (tblsearch "LAYER" lay)))
      (if layer:make
          (vl-catch-all-apply 'layer:make (list lay 7 "Continuous" 0))))
  (if (and (/= lay "0") (null (tblsearch "LAYER" lay)))
      (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                     '(100 . "AcDbLayerTableRecord") (cons 2 lay)
                     '(70 . 0) '(62 . 7) '(6 . "Continuous"))))
  lay)

(defun at-material:draw-line (p1 p2 lay)
  "内部：entmakex 画直线。"
  "ename 或 nil"
  "(at-material:draw-line '(0 0 0) '(10 0 0) \"0\")"
  (entmakex (vl-remove nil
                       (list (cons 0 "LINE") (cons 8 lay)
                             (cons 10 p1) (cons 11 p2)))))

(defun at-material:draw-text (str pt h lay)
  "内部：entmakex 写单行文字。"
  "ename 或 nil"
  "(at-material:draw-text \"A\" '(0 0 0) 2.5 \"0\")"
  (entmakex (vl-remove nil
                       (list (cons 0 "TEXT") (cons 8 lay) (cons 10 pt)
                             (cons 40 h) (cons 1 (if str str ""))))))

(defun at-material:draw-widths (rows avail / widths i ncols n w len total f)
  "内部：按各列最长文字估算列宽（mm），超出 avail 时等比缩放。"
  "实数表"
  "(at-material:draw-widths '((\"A\" \"BB\")) nil)"
  (setq widths nil i 0
        ncols (if (and rows (car rows)) (length (car rows)) 0))
  (while (< i ncols)
    (setq n 0)
    (foreach row rows
      (setq len (strlen (at-material:val-str (nth i row))))
      (if (> len n) (setq n len)))
    (setq w (max 12.0 (min 60.0 (* 3.0 n))))
    (setq widths (append widths (list w)))
    (setq i (1+ i)))
  (setq total 0.0)
  (foreach w widths (setq total (+ total w)))
  (if (and (numberp avail) (> avail 0.0) (> total avail))
      (progn
        (setq f (/ avail total))
        (setq widths (mapcar (function (lambda (x) (* x f))) widths))))
  widths)

(defun at-material:draw-builtin (rows pt title h lay widths / rh x0 y0 total-w
                                 ytop ybot enames i cx j row tx)
  "内部：内置 entmake 兜底绘制二维表（线框 + 单行文字），返回 ename 表。"
  "ename 表或 nil"
  "(at-material:draw-builtin '((\"A\" \"B\") (\"1\" \"2\")) '(0 0 0) \"表\" 2.5 \"0\" nil)"
  (if (or (null rows) (null (car rows)) (null pt))
      nil
      (progn
        (setq rh (* h 2.2)
              widths (if widths widths (at-material:draw-widths rows nil))
              x0 (car pt) y0 (cadr pt)
              total-w 0.0
              enames nil)
        (foreach w widths (setq total-w (+ total-w w)))
        (if (and title (/= title ""))
            (setq enames (cons (at-material:draw-text
                                title (list x0 (+ y0 (* h 1.4)) 0) (* h 1.4) lay)
                               enames)))
        (setq ytop y0
              ybot (- y0 (* rh (length rows))))
        ;; 横线
        (setq i 0)
        (while (<= i (length rows))
          (setq enames (cons (at-material:draw-line
                              (list x0 (- y0 (* rh i)) 0)
                              (list (+ x0 total-w) (- y0 (* rh i)) 0) lay)
                             enames))
          (setq i (1+ i)))
        ;; 竖线
        (setq cx x0)
        (setq enames (cons (at-material:draw-line
                            (list cx ytop 0) (list cx ybot 0) lay) enames))
        (foreach w widths
          (setq cx (+ cx w))
          (setq enames (cons (at-material:draw-line
                              (list cx ytop 0) (list cx ybot 0) lay) enames)))
        ;; 文字
        (setq i 0)
        (foreach row rows
          (setq cx x0 j 0)
          (foreach val row
            (setq tx (at-material:val-str val)
                  enames (cons (at-material:draw-text
                                tx
                                (list (+ cx 1.2) (- y0 (* rh i) (* rh 0.72)) 0)
                                h lay)
                               enames))
            (setq cx (+ cx (if (nth j widths) (nth j widths) 0.0))
                  j (1+ j)))
          (setq i (1+ i)))
        (reverse (vl-remove nil enames)))))

(defun at-material:table-draw (rows pt opts / title h lay widths header data
                               res)
  "AI 入口：把二维表 rows（首行表头）绘制到图面，无交互、不弹框。
rows: 二维表（如 at-material:bom-rows 的返回值）；pt: 表格左上角插入点；
opts: 可选 alist（字符串键）：
  \"title\"   标题（缺省空串）
  \"height\"  字高 mm（缺省 2.5，仅内置兜底生效）
  \"layer\"   图层名（缺省 \"0\"，仅内置兜底生效）
  \"widths\"  列宽实数表（nil=按文字长度估算，仅内置兜底生效）
绘制顺序：at-stat:make-table → table:make → 内置 entmake 线+文字兜底。
返回：表格 ename（at-stat/table）或 ename 表（内置兜底）；无数据/失败 nil。"
  "ename / ename 表 / nil"
  "(at-material:table-draw (list (list \"名称\" \"数量\") (list \"风机\" \"2\")) '(0 0 0) '((\"title\" . \"材料表\")))"
  (setq rows (vl-remove nil rows))
  (cond
    ((null rows) (princ "\nat-material: 无表格数据。") nil)
    ((null pt) (princ "\nat-material: 缺少表格插入点。") nil)
    ((null (car rows)) (princ "\nat-material: 表格表头为空。") nil)
    (t
     (setq title (if (and (listp opts) (stringp (cdr (assoc "title" opts))))
                     (cdr (assoc "title" opts))
                   "")
           h (if (and (listp opts) (numberp (cdr (assoc "height" opts)))
                      (> (cdr (assoc "height" opts)) 0.0))
                 (float (cdr (assoc "height" opts)))
               2.5)
           lay (at-material:draw-layer opts)
           widths (if (and (listp opts) (listp (cdr (assoc "widths" opts)))
                           (cadr (assoc "widths" opts)))
                      (cdr (assoc "widths" opts))
                    (at-material:draw-widths rows nil))
           header (mapcar 'at-material:val-str (car rows))
           data (mapcar (function (lambda (r) (mapcar 'at-material:val-str r)))
                        (cdr rows))
           res nil)
     ;; 1) at-stat:make-table
     (if (null at-stat:make-table)
         (at-material:try-require 'at-stat:*))
     (if at-stat:make-table
         (progn
           (setq res (vl-catch-all-apply
                      'at-stat:make-table
                      (list title header data pt)))
           (if (or (null res) (vl-catch-all-error-p res)) (setq res nil))))
     ;; 2) table:make（表格库；at-text/at-stat 均依赖它）
     (if (null res)
         (progn
           (if (null table:make)
               (at-material:try-require 'table:*))
           (if table:make
               (progn
                 (setq res (vl-catch-all-apply
                            'table:make
                            (list pt title header data)))
                 (if (or (null res) (vl-catch-all-error-p res))
                     (setq res nil))))))
     ;; 3) 内置兜底（纯 entmake，无外部依赖）
     (if (null res)
         (setq res (at-material:draw-builtin rows pt title h lay widths)))
     (if (null res)
         (progn
           (princ "\nat-material: 表格绘制失败。")
           nil)
       res))))

(defun at-material:ai-bom-table (ss catalog pt opts / rows res title)
  "AI 入口：材料表出图（目录检查 → 汇总材料表 → 绘制到图面），无交互。
ss: 选择集/ename 表；catalog: at-material:catalog-load 行表；
pt: 插入点（nil 用 (0 0 0)）；opts: 同 at-material:table-draw（\"title\"
缺省 \"材料表\"）。优先 at-stat:make-table，回退 table:make / 内置绘制。
返回：表格 ename 或 ename 表；无已登记材料/失败返回 nil。"
  "ename / ename 表 / nil"
  "(at-material:ai-bom-table (ssget '((0 . \"INSERT\"))) catalog '(0 0 0) nil)"
  (if (or (null catalog) (null ss))
      (progn (princ "\nat-material: 缺少选择集或目录。") nil)
    (progn
      (setq rows (at-material:bom-rows (at-material:ai-check ss catalog)))
      (if (or (null rows) (null (cdr rows)))
          (progn (princ "\nat-material: 没有可出图的材料表。") nil)
        (progn
          (if (null pt) (setq pt '(0 0 0)))
          (setq title (if (and (listp opts) (stringp (cdr (assoc "title" opts))))
                          (cdr (assoc "title" opts))
                        "材料表"))
          (cond
            ((and (listp opts) (assoc "title" opts))
             (setq res (at-material:table-draw rows pt opts)))
            (t
             (setq res (at-material:table-draw
                        rows pt (append (list (cons "title" title))
                                        (if (listp opts) opts)))))))))))

(defun at-material:bom-draw-interactive (/ catalog ss pt res)
  "菜单：加载目录 → 选块 → 输入插入点 → 绘制材料表；返回表格 ename/ename 表。
目录来自配置 @material:catalog-file，空则提示选择。"
  "ename / ename 表 / nil"
  "(at-material:bom-draw-interactive)"
  (setq catalog (at-material:load-config-catalog))
  (if (null catalog)
      (progn (princ "\nat-material: 未加载目录。") nil)
    (progn
      (setq ss (ssget '((0 . "INSERT"))))
      (if (null ss)
          (progn (princ "\nat-material: 未选择块参照。") nil)
        (progn
          (setq pt (getpoint "\n材料表左上角插入点: "))
          (if (null pt)
              (progn (princ "\nat-material: 未指定插入点。") nil)
            (progn
              (setq res (at-material:ai-bom-table ss catalog pt nil))
              (if res
                  (princ "\nat-material: 已绘制材料表。")
                (princ "\nat-material: 材料表绘制失败。"))
              res)))))))

(princ)

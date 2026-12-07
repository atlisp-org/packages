;;; ============================================================
;;; at-validate/report.lsp — 图审意见书出图（住建局职责 12，需求 Z5）
;;; 依据：packages/docs/feature-plan-20261207-zhujianju.md §4 R2.3
;;; 流程：报告行 → CAD 表格 → 图框 → PDF
;;; 定位：自检意见书，标题固定「施工图自检意见书」，不出具审查结论。
;;; 入口：at-validate:ai-report-table / ai-report-sheet / report-plot
;;;       at-validate:dwg-check-sheet（交互）
;;; ============================================================
(vl-load-com)

(@:define-config '@validate:sheet-mapsheet "A3" "意见书图幅：A0/A1/A2/A3/A4")
(@:define-config '@validate:sheet-scale 1.0 "图框插入比例")
(@:define-config '@validate:sheet-layer "0" "意见书表格/图框图层")
(@:define-config '@validate:sheet-title "施工图自检意见书" "意见书标题（固定为自检口径）")
(@:define-config '@validate:table-text-height 2.5 "表格文字字高(mm)")

(@:add-menus
 '(("图审规则"
    ("规则检查" "(at-validate:dwg-check-rules)")
    ("意见书出图" "(at-validate:dwg-check-sheet)")
    ("显示规则" "(at-validate:rules-show)")
    ("规则格式说明" "(at-validate:rules-help)"))))

;; 图幅尺寸（mm，长边 × 短边，横向）
(setq at-validate:sheet-sizes
      '(("A0" 1189.0 841.0) ("A1" 841.0 594.0) ("A2" 594.0 420.0)
        ("A3" 420.0 297.0) ("A4" 297.0 210.0)))

;;; ---------------------------------------------------------------
;;; 基础图元
;;; ---------------------------------------------------------------

(defun at-validate:sheet-layer (/ lay)
  "当前意见书图层名（配置为空时用 0 层）。"
  "字符串"
  "(at-validate:sheet-layer)"
  (setq lay (@:get-config '@validate:sheet-layer))
  (if (and lay (/= lay "")) lay "0"))

(defun at-validate:make-line (p1 p2 / lay)
  "在意见书图层画直线，返回 ename。"
  "ename 或 nil"
  "(at-validate:make-line '(0 0 0) '(10 0 0))"
  (setq lay (at-validate:sheet-layer))
  (entmakex (list (cons 0 "LINE") (cons 8 lay)
                  (cons 10 p1) (cons 11 p2))))

(defun at-validate:make-text (str pt h / lay)
  "在意见书图层写单行文字，返回 ename。"
  "ename 或 nil"
  "(at-validate:make-text \"表头\" '(0 0 0) 2.5)"
  (setq lay (at-validate:sheet-layer))
  (entmakex (list (cons 0 "TEXT") (cons 8 lay) (cons 10 pt)
                  (cons 40 h) (cons 1 (if str str "")))))

(defun at-validate:sheet-size (/ name hit)
  "按图幅名取 (长边 短边)；未知图幅回退 A3。"
  "实数表"
  "(at-validate:sheet-size) => (420.0 297.0)"
  (setq name (strcase (if (@:get-config '@validate:sheet-mapsheet)
                          (@:get-config '@validate:sheet-mapsheet) "A3")))
  (setq hit (assoc name at-validate:sheet-sizes))
  (if hit (list (cadr hit) (caddr hit)) (list 420.0 297.0)))

;;; ---------------------------------------------------------------
;;; 表格
;;; ---------------------------------------------------------------

(defun at-validate:table-widths (rows avail / widths i n ncols len w total f)
  "按各列最长文字估算列宽（mm），并按可用宽度等比缩放。"
  "实数表"
  "(at-validate:table-widths rows 390.0)"
  (setq widths nil i 0
        ncols (if (and rows (car rows)) (length (car rows)) 0))
  (while (< i ncols)
    (setq n 0)
    (foreach row rows
      (setq len (strlen (at-validate:fmt (nth i row))))
      (if (> len n) (setq n len)))
    (setq w (max 12.0 (min 60.0 (* 3.0 n))))
    (setq widths (append widths (list w)))
    (setq i (1+ i)))
  (setq total 0.0)
  (foreach w widths (setq total (+ total w)))
  (if (and (numberp avail) (> total avail) (> total 0.0))
      (progn
        (setq f (/ avail total))
        (setq widths (mapcar (function (lambda (x) (* x f))) widths))))
  widths)

(defun at-validate:table-size (rows widths h / rh)
  "表格总宽/总高（mm）。"
  "实数表"
  "(at-validate:table-size rows widths 2.5)"
  (setq rh (* h 2.2))
  (list (apply '+ widths) (* rh (length rows))))

(defun at-validate:ai-report-table (rows pt widths
                                    / h rh x0 y0 total-w ytop ybot
                                    enames i j cx x1 y1 row tx)
  "AI 入口：把报告行画成 CAD 表格（线 + 单行文字），返回图元表。
rows 为 at-validate:report-rows 的结果（首行表头）；pt 为表格左上角；
widths 为 8 列列宽（nil=按文字长度估算）。"
  "ename 表或 nil"
  "(at-validate:ai-report-table rows '(0 0 0) nil)"
  (if (or (null rows) (null pt))
      (progn (princ "\nat-validate: 无报告行或插入点。") nil)
    (progn
      (setq h (@:get-config '@validate:table-text-height))
      (if (or (null h) (not (numberp h)) (<= h 0.0)) (setq h 2.5))
      (setq rh (* h 2.2)
            widths (if widths (at-validate:table-widths rows
                                                        (apply '+ widths))
                       (at-validate:table-widths rows nil))
            x0 (car pt) y0 (cadr pt)
            total-w (apply '+ widths)
            ytop y0
            ybot (- y0 (* rh (length rows)))
            enames nil)
      ;; 横线
      (setq i 0)
      (while (<= i (length rows))
        (setq enames (cons (at-validate:make-line
                            (list x0 (- y0 (* rh i)) 0)
                            (list (+ x0 total-w) (- y0 (* rh i)) 0))
                           enames))
        (setq i (1+ i)))
      ;; 竖线
      (setq cx x0)
      (setq enames (cons (at-validate:make-line
                          (list cx ytop 0) (list cx ybot 0)) enames))
      (foreach w widths
        (setq cx (+ cx w))
        (setq enames (cons (at-validate:make-line
                            (list cx ytop 0) (list cx ybot 0)) enames)))
      ;; 文字
      (setq i 0)
      (foreach row rows
        (setq cx x0 j 0)
        (foreach tx row
          (setq x1 (+ cx 1.2)
                y1 (- y0 (* rh i) (* rh 0.72)))
          (setq enames (cons (at-validate:make-text
                              (at-validate:fmt tx) (list x1 y1 0) h)
                             enames))
          (setq cx (+ cx (nth j widths)))
          (setq j (1+ j)))
        (setq i (1+ i)))
      (reverse enames))))

;;; ---------------------------------------------------------------
;;; 图框
;;; ---------------------------------------------------------------

(defun at-validate:sheet-frame (pt w h title / x y enames p1 p2)
  "画一个简易图幅框（外框 + 内框 + 标题 + 页脚），返回图元表。
用于 at-pm 不可用时的兜底；pt 为左下角。"
  "ename 表"
  "(at-validate:sheet-frame '(0 0 0) 420.0 297.0 \"施工图自检意见书\")"
  (setq x (car pt) y (cadr pt))
  (setq p1 (list x y 0) p2 (list (+ x w) (+ y h) 0))
  (setq enames (list (at-validate:make-line p1 (list (car p2) y 0))
                     (at-validate:make-line (list (car p2) y 0) p2)
                     (at-validate:make-line p2 (list x (cadr p2) 0))
                     (at-validate:make-line (list x (cadr p2) 0) p1)))
  ;; 内框
  (setq enames (append enames
                       (list (at-validate:make-line
                              (list (+ x 10) (+ y 10) 0)
                              (list (+ x w -10) (+ y 10) 0))
                             (at-validate:make-line
                              (list (+ x w -10) (+ y 10) 0)
                              (list (+ x w -10) (+ y h -10) 0))
                             (at-validate:make-line
                              (list (+ x w -10) (+ y h -10) 0)
                              (list (+ x 10) (+ y h -10) 0))
                             (at-validate:make-line
                              (list (+ x 10) (+ y h -10) 0)
                              (list (+ x 10) (+ y 10) 0)))))
  (setq enames (append enames
                       (list (at-validate:make-text (if title title "")
                                                    (list (+ x 15) (+ y h -20) 0) 5.0)
                             (at-validate:make-text
                              "自检辅助 · 不代表审查结论"
                              (list (+ x 15) (+ y 8) 0) 2.5))))
  enames)

;;; ---------------------------------------------------------------
;;; 意见书
;;; ---------------------------------------------------------------

(defun at-validate:ai-report-sheet (rows title pt use-pm
                                    / mapsheet scale tk box frame table
                                    x y w h ox oy avail widths size t0)
  "AI 入口：生成「施工图自检意见书」图框 + 表体，返回 alist。
rows 为报告行；title 为空时用配置；pt 为插入点（nil=原点）；
use-pm 非 nil 时尝试 at-pm 图框，失败自动用内置图框。"
  "alist 或 nil"
  "(at-validate:ai-report-sheet rows nil '(0 0 0) nil)"
  (if (null rows)
      (progn (princ "\nat-validate: 无报告行，未出意见书。") nil)
    (progn
      (setq t0 (@:get-config '@validate:sheet-title)
            title (if (and title (/= title ""))
                      title
                    (if (and t0 (/= t0 "")) t0 "施工图自检意见书"))
            mapsheet (@:get-config '@validate:sheet-mapsheet)
            scale (@:get-config '@validate:sheet-scale)
            pt (if pt pt '(0 0 0))
            tk nil frame nil)
      (if use-pm
          (progn
            (if (null @pm:ai-insert-tukuang)
                (setq tk nil)
              (progn
                (setq tk (vl-catch-all-apply
                          '@pm:ai-insert-tukuang
                          (list mapsheet pt (if scale scale 1.0))))
                (if (vl-catch-all-error-p tk) (setq tk nil))))
            (if (and tk (= (type tk) 'ENAME))
                (setq frame (list tk)
                      box (entity:getbox tk 0))
              (setq tk nil))))
      (if (null box)
          (progn
            (setq size (at-validate:sheet-size)
                  w (car size) h (cadr size)
                  x (car pt) y (cadr pt)
                  box (list x y (+ x w) (+ y h))
                  frame (at-validate:sheet-frame pt w h title))))
      (setq x (car box) y (cadr box)
            w (- (nth 2 box) x) h (- (nth 3 box) y)
            ox (+ x 15.0)
            oy (- (nth 3 box) 32.0)
            avail (- w 30.0)
            widths (at-validate:table-widths rows avail)
            table (at-validate:ai-report-table rows (list ox oy 0) widths))
      (if (and table (> (length table) 0))
          (list (cons "frame" frame)
                (cons "table" table)
                (cons "box" box)
                (cons "title" title)
                (cons "rows" (length rows))
                (cons "mapsheet" mapsheet))
        (progn (princ "\nat-validate: 表格生成失败。") nil)))))

(defun at-validate:report-plot (sheet pdf / box res)
  "把意见书图框窗口打印为 PDF（复用 base 的 plot:ai-pdf）；成功返回路径。
sheet 为 at-validate:ai-report-sheet 的返回值；pdf 为输出路径。"
  "字符串或 nil"
  "(at-validate:report-plot sheet \"d:/review.pdf\")"
  (cond
    ((or (null sheet) (null pdf) (= pdf ""))
     (princ "\nat-validate: 缺少意见书数据或 PDF 路径。")
     nil)
    ((null (cdr (assoc "box" sheet)))
     (princ "\nat-validate: 意见书缺少图框范围。")
     nil)
    (t
     (setq box (cdr (assoc "box" sheet)))
     (if plot:ai-pdf
         (setq res (vl-catch-all-apply
                    'plot:ai-pdf
                    (list (list (car box) (cadr box))
                          (list (nth 2 box) (nth 3 box))
                          pdf
                          (list (cons 'paper (@:get-config '@validate:sheet-mapsheet))
                                (cons 'orient "L")
                                (cons 'scale nil)
                                (cons 'center T))))))
     (if (and (findfile pdf) (> (vl-file-size pdf) 0))
         pdf
       ;; 部分 CAD 的 plot:ai-pdf 在 -plot 交互上失败，退回 plot:to-pdf。
       (if plot:to-pdf
           (progn
             (setq res (vl-catch-all-apply
                        'plot:to-pdf
                        (list (@:get-config '@validate:sheet-mapsheet) "L"
                              (list (car box) (cadr box))
                              (list (nth 2 box) (nth 3 box))
                              pdf)))
             (if (and (findfile pdf) (> (vl-file-size pdf) 0))
                 pdf
               (progn
                 (if (vl-catch-all-error-p res)
                     (princ (strcat "\nat-validate: PDF 导出出错: "
                                    (vl-catch-all-error-message res))))
                 (princ "\nat-validate: PDF 未生成。")
                 nil)))
         (progn (princ "\nat-validate: 当前环境无 PDF 打印入口。") nil))))))

(defun at-validate:ai-check-sheet (rules pt pdf
                                   / rows sheet)
  "AI 入口：检查全图 → 生成意见书 → 可选导 PDF，返回 sheet（含 rows）。
rules 为 nil 时按配置/内置规则；pt 为插入点；pdf 为空不导出。"
  "alist 或 nil"
  "(at-validate:ai-check-sheet nil '(0 0 0) \"d:/review.pdf\")"
  (setq rules (if rules rules (at-validate:rules-load nil)))
  (setq rows (at-validate:report-rows
              (at-validate:check-rules rules (ssget "_X")) rules))
  (setq sheet (at-validate:ai-report-sheet rows nil pt T))
  (if (and sheet pdf (/= pdf ""))
      (at-validate:report-plot sheet pdf))
  sheet)

(defun at-validate:dwg-check-sheet (/ file rules rows pt sheet pdf)
  "交互命令：按规则检查全图 → 插入意见书图框与表格 → 可选导 PDF。"
  "意见书 alist 或 nil"
  "(at-validate:dwg-check-sheet)"
  (setq file (getfiled "选择图审规则文件（取消=配置/内置）" "" "lsp" 0))
  (setq rules (at-validate:rules-load file))
  (setq rows (at-validate:report-rows
              (at-validate:check-rules rules (ssget "_X")) rules))
  (if (null (cdr rows))
      (progn (princ "\nat-validate: 未发现违规，未生成意见书。") nil)
    (progn
      (setq pt (getpoint "\n意见书插入点（图框左下角）："))
      (if (null pt)
          (progn (princ "\nat-validate: 已取消。") nil)
        (progn
          (setq sheet (at-validate:ai-report-sheet rows nil pt T))
          (if sheet
              (progn
                (princ (strcat "\nat-validate: 已生成意见书，表体 "
                               (itoa (length (cdr (assoc "table" sheet))))
                               " 个图元。"))
                (setq pdf (getfiled "导出 PDF（取消=不导出）" "review" "pdf" 1))
                (if (and pdf (/= pdf ""))
                    (at-validate:report-plot sheet pdf))))
          sheet)))))

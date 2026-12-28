;;; 批量打印：按图框实际尺寸识别图幅/横竖后输出 PDF，可选用 pdftk 合并成一个文件。

(@:add-menu "通用打印" "批打输出" "(@plot:plot-all)")
(@:add-menu "通用打印" "批打并合并" "(@plot:ai-plot-all nil T)")

(defun @plot:dir-normalize (dir / sep)
  "目录字符串规范化：去掉尾部斜杠，再按当前平台补一个分隔符。"
  "string - 以分隔符结尾的目录；dir 为 nil 时返回 nil"
  "(@plot:dir-normalize \"D:/out\") => 以分隔符结尾的目录字符串"
  (if (null dir)
      nil
    (progn
      (while (and (> (strlen dir) 0)
                  (member (last (vl-string->list dir)) '(47 92)))
        (setq dir (substr dir 1 (1- (strlen dir)))))
      (setq sep (if (and (boundp '$platform) (eq $platform 'linux)) "/" "\\"))
      (strcat dir sep))))

(defun @plot:ensure-dir (dir)
  "确保目录存在（逐级创建），返回规范化后的目录；无法创建返回 nil。"
  "string - 以分隔符结尾的目录；失败返回 nil"
  "(@plot:ensure-dir \"D:/out\") => 已存在的目录（以分隔符结尾）"
  (if (null dir)
      nil
    (progn
      (setq dir (@plot:dir-normalize dir))
      (if (null (vl-file-directory-p dir))
          (progn
            (vl-catch-all-apply 'vl-directory-make (list dir))
            (if (null (vl-file-directory-p dir))
                (vl-catch-all-apply '@::mkdir (list (@::path dir))))))
      (if (vl-file-directory-p dir) dir nil))))

(defun @plot:sort-frames (recs / tol sorted rows cur-row cur-y row out box y)
  "图框按行聚类排序：按底边 y 从上到下分行，同一行底边容差内再从
左到右（x 升序）。同一行图框顶部高低不同也不会错序。
recs 的元素为 (四点表 . 外框)，外框为 (xmin ymin xmax ymax)。"
  "list - 排序后的图框表"
  "(@plot:sort-frames @plot:frames)"
  (setq tol 1.0)
  ;; 先按底边 y 降序、y 相同按 x 升序，保证同行图框连续
  (setq sorted (vl-sort recs
                        (function
                          (lambda (a b / ba bb)
                            (setq ba (cdr a) bb (cdr b))
                            (if (equal (cadr ba) (cadr bb) 1e-6)
                                (< (car ba) (car bb))
                              (> (cadr ba) (cadr bb)))))))
  ;; 按底边 y 容差聚类成行
  (setq rows nil cur-row nil cur-y nil)
  (foreach rec sorted
    (setq box (cdr rec) y (cadr box))
    (if (or (null cur-row) (equal y cur-y tol))
        (progn
          (if (null cur-row) (setq cur-y y))
          (setq cur-row (cons rec cur-row)))
      (progn
        (setq rows (cons (reverse cur-row) rows))
        (setq cur-y y cur-row (list rec)))))
  (if cur-row (setq rows (cons (reverse cur-row) rows)))
  ;; rows 目前是自下而上，反转成自上而下；同行按 x 升序
  (setq out nil)
  (foreach row (reverse rows)
    (setq row (vl-sort row
                       (function
                         (lambda (a b / ba bb)
                           (setq ba (cdr a) bb (cdr b))
                           (< (car ba) (car bb))))))
    (setq out (append out row)))
  out)

(defun @plot:collect-frames (/ ss recs en pts)
  "收集 temp-frames 图层上的图框（标记后的矩形多段线），按左上角排序。"
  "list - ((四点表 . 外框) ...)；没有图框返回 nil"
  "(@plot:collect-frames)"
  (setq recs nil)
  (if (setq ss (ssget "x" '((0 . "LWPOLYLINE")
                            (90 . 4)
                            (70 . 1)
                            (8 . "temp-frames"))))
      (foreach en (pickset:to-list ss)
        (setq pts (@:get-rec-points en))
        (if (and pts (>= (length pts) 4))
            (setq recs (cons (cons pts (@plot:pts->box pts)) recs)))))
  (@plot:sort-frames (reverse recs)))

(defun @plot:safe-title (title / c)
  "把图名里不能出现在文件名中的字符替换为下划线。"
  "string - 可用于文件名的图名"
  "(@plot:safe-title \"a/b:c\") => \"a_b_c\""
  (foreach c '(92 47 60 62 58 63 33 124 42 34)
    (setq title (vl-string-translate (chr c) "_" title)))
  (vl-string-trim " " title))

(defun @plot:date-today (/ d)
  "当天日期字符串（YYYYMMDD），基于系统变量 CDATE。"
  "string - 8 位日期"
  "(@plot:date-today) => \"20261226\""
  (setq d (fix (getvar "CDATE")))
  (itoa d))

(defun @plot:as-int (val def / n)
  "把数字或数字字符串转为整数；无法转换时返回 def。"
  "integer"
  "(@plot:as-int \"3\" 1) => 3"
  (cond
    ((numberp val) (fix val))
    ((and (= 'str (type val)) (/= "" (vl-string-trim " " val)))
     (setq n (atoi val))
     (if (and (= n 0) (/= "0" (vl-string-trim " " val)))
         def
       n))
    (t def)))

(defun @plot:opt-val (opts key def / v)
  "读取 alist 选项，兼容字符串键与符号键；缺省返回 def。"
  "值"
  "(@plot:opt-val '(("seq-start" . 5)) \"seq-start\" 1) => 5"
  (if opts
      (progn
        (setq v (assoc key opts))
        (if (and (null v) (= 'str (type key)))
            (setq v (assoc (read key) opts)))
        (if v (cdr v) def))
    def))

(defun @plot:ctx-val (ctx key / v)
  "从模板上下文中取值，兼容字符串键与符号键。"
  "值或 nil"
  "(@plot:ctx-val '(("seq" . 3)) \"seq\") => 3"
  (if ctx
      (progn
        (setq v (assoc key ctx))
        (if (and (null v) (= 'str (type key)))
            (setq v (assoc (read key) ctx)))
        (if v (cdr v)))))

(defun @plot:pad-number (n width / s)
  "整数左侧补零到至少 width 位；超过位数不截断。"
  "string"
  "(@plot:pad-number 7 2) => \"07\""
  (setq s (itoa n))
  (while (< (strlen s) width)
    (setq s (strcat "0" s)))
  s)

(defun @plot:expand-template (tpl filename layout date seq title
                                  / out pos len lb rb token val)
  "展开文件名模板中的已知变量；未知变量原样保留（不做递归替换）。"
  "string - 展开后的字符串（未做非法字符处理）"
  "(@plot:expand-template \"[序号]-[图名]\" \"a\" \"Model\" \"20261226\" 1 \"平面\")"
  (setq out "" pos 0 len (strlen tpl))
  (while (< pos len)
    (setq lb (vl-string-search "[" tpl pos))
    (if (null lb)
        (progn
          (setq out (strcat out (substr tpl (1+ pos))))
          (setq pos len))
      (progn
        (if (> lb pos)
            (setq out (strcat out (substr tpl (1+ pos) (- lb pos)))))
        (setq rb (vl-string-search "]" tpl (1+ lb)))
        (if (null rb)
            (progn
              (setq out (strcat out (substr tpl (1+ lb))))
              (setq pos len))
          (progn
            (setq token (substr tpl (+ lb 2) (- rb lb 1)))
            (setq val (cond
                        ((= token "文件名") filename)
                        ((= token "布局名") layout)
                        ((= token "日期") date)
                        ((= token "序号") (itoa seq))
                        ((= token "序号两位") (@plot:pad-number seq 2))
                        ((= token "序号三位") (@plot:pad-number seq 3))
                        ((= token "图名") title)
                        (t nil)))
            (if val
                (setq out (strcat out val))
              ;; 未知变量原样保留
              (setq out (strcat out (substr tpl (1+ lb)
                                          (+ (- rb lb) 1)))))
            (setq pos (1+ rb)))))))
  out)

(defun @plot:format-filename (tpl ctx / filename layout date seq title out)
  "按模板生成 PDF 文件名（不含 .pdf）；支持变量：
[文件名] 当前 DWG 名、[布局名] 当前布局、[日期] YYYYMMDD、
[序号]、[序号两位]、[序号三位]、[图名]；未知变量原样保留，
非法文件名字符按 @plot:safe-title 替换，结果为空时回退默认模板。
ctx 为 alist（字符串键）：filename/layout/date/seq/title，缺省自动取当前环境。"
  "string - 可用于文件名的字符串（不含扩展名）"
  "(@plot:format-filename \"[文件名]-[日期]-[序号两位]\" nil)"
  (if (or (null tpl) (= "" (vl-string-trim " " tpl)))
      (setq tpl "[序号]-[图名]"))
  (setq filename (@plot:ctx-val ctx "filename")
        layout (@plot:ctx-val ctx "layout")
        date (@plot:ctx-val ctx "date")
        seq (@plot:ctx-val ctx "seq")
        title (@plot:ctx-val ctx "title"))
  (if (null filename)
      (setq filename (vl-filename-base (getvar "DWGNAME"))))
  (if (null layout) (setq layout (getvar "CTAB")))
  (if (or (null date) (/= 'str (type date)))
      (setq date (@plot:date-today)))
  (if (not (numberp seq)) (setq seq (@plot:as-int seq 1)))
  (if (or (null title) (/= 'str (type title))) (setq title ""))
  (setq out (@plot:safe-title
             (@plot:expand-template tpl filename layout date seq title)))
  (if (= "" out)
      (setq out (@plot:safe-title
                 (@plot:expand-template
                  "[序号]-[图名]" filename layout date seq title))))
  ;; 图名为空时去掉模板里给它预留的首尾连字符，保持默认输出“序号”
  (if (= "" title)
      (progn
        (while (and (> (strlen out) 0)
                    (= "-" (substr out (strlen out) 1)))
          (setq out (substr out 1 (1- (strlen out)))))
        (while (and (> (strlen out) 0) (= "-" (substr out 1 1)))
          (setq out (substr out 2)))))
  out)

(defun @plot:frame-title (box / res title)
  "取图框内最可能的图名（已做文件名安全处理）；没有图名返回空串。
box: 图框外框 (xmin ymin xmax ymax)。图名识别复用 at-pm，未安装时返回空串。"
  "string - 图名或 \"\""
  "(@plot:frame-title '(0 0 42000 29700))"
  (setq res nil)
  (if @pm:pickout-maptitle-first
      (setq res (vl-catch-all-apply
                 '@pm:pickout-maptitle-first
                 (list (list (list (car box) (cadr box))
                             (list (nth 2 box) (nth 3 box)))))))
  (if (vl-catch-all-error-p res) (setq res nil))
  (if res
      (progn
        (setq title (if (listp res) (car res) res))
        ;; 两个候选时 @pm:pickout-maptitle-first 返回 ((图名 . 概率) ...)
        (if (and title (/= 'str (type title)))
            (setq title (car title)))
        (if (= 'str (type title))
            (@plot:safe-title title)
          ""))
    ""))

(defun @plot:map-title (box / title)
  "取图框内最可能的图名，返回带前导连字符的 \"-图名\"；没有图名返回空串。
box: 图框外框 (xmin ymin xmax ymax)。图名识别复用 at-pm，未安装时返回空串。"
  "string - \"-图名\" 或 \"\""
  "(@plot:map-title '(0 0 42000 29700))"
  (setq title (@plot:frame-title box))
  (if (/= "" title) (strcat "-" title) ""))

(defun @plot:frame-paper (box / w h ft)
  "按图框外框识别图幅/横竖，识别失败才回退配置默认值。
返回 (图幅名 方向)，方向 L=横 P=竖。"
  "list - (图幅名 方向)"
  "(@plot:frame-paper '(0 0 42000 29700)) => (\"A3\" \"L\")"
  (setq w (- (nth 2 box) (car box))
        h (- (nth 3 box) (cadr box)))
  (setq ft (@plot:get-frame-type w h))
  (if ft
      (list (car ft) (cdr ft))
    (list (@:get-config '@plot:default-frame)
          (@:get-config '@plot:default-orient))))

(defun @plot:plot-frames-core (frames dir opts
                               / i start tpl fname layout date title stem
                                 pdf pdfs paper box res used cand n)
  "按图框逐个打印 PDF；支持文件名模板、起始序号与重名自动追加序号后缀。
frames: 图框表；dir: 已存在且以分隔符结尾的目录；
opts: alist，可含 filename-template / seq-start（缺省取包配置）。"
  "list - PDF 路径表；全部失败返回 nil"
  "(@plot:plot-frames-core frames dir '((\"seq-start\" . 5)))"
  (setq tpl (@plot:opt-val opts "filename-template" nil))
  (if (null tpl) (setq tpl (@plot:opt-val opts "template" nil)))
  (if (null tpl) (setq tpl (@:get-config '@plot:filename-template)))
  (if (or (null tpl) (/= 'str (type tpl))
          (= "" (vl-string-trim " " tpl)))
      (setq tpl nil))
  (setq start (@plot:as-int
               (@plot:opt-val opts "seq-start"
                              (@:get-config '@plot:seq-start))
               1))
  (setq fname (vl-filename-base (getvar "DWGNAME"))
        layout (getvar "CTAB")
        date (@plot:date-today))
  (setq i (1- start))
  (setq pdfs nil used nil)
  (setvar "cmdecho" 0)
  (foreach rec frames
    (setq i (1+ i))
    (setq box (cdr rec))
    (setq paper (@plot:frame-paper box))
    (setq title (@plot:frame-title box))
    (if tpl
        (setq stem (@plot:format-filename
                    tpl
                    (list (cons "filename" fname)
                          (cons "layout" layout)
                          (cons "date" date)
                          (cons "seq" i)
                          (cons "title" title))))
      ;; 未配置模板时保持原版「序号-图名.pdf」
      (setq stem (strcat (itoa i)
                         (if (/= "" title) (strcat "-" title) ""))))
    ;; 重名 PDF 自动追加序号后缀，避免覆盖已有输出
    (setq cand (strcat dir stem ".pdf") n 1)
    (while (or (findfile cand) (member (strcase cand) used))
      (setq n (1+ n))
      (setq cand (strcat dir stem "-" (itoa n) ".pdf")))
    (setq used (cons (strcase cand) used))
    (setq pdf cand)
    (setq res (vl-catch-all-apply
               'plot:to-pdf
               (list (car paper) (cadr paper)
                     (list (car box) (cadr box))
                     (list (nth 2 box) (nth 3 box))
                     pdf)))
    (if (vl-catch-all-error-p res)
        (princ (strcat "\n[at-plot] 打印出错: "
                       (vl-catch-all-error-message res))))
    (if (findfile pdf)
        (setq pdfs (cons pdf pdfs))
      (princ (strcat "\n[at-plot] 打印失败: " pdf))))
  (setvar "cmdecho" 1)
  (reverse pdfs))

(defun @plot:plot-frames (frames dir)
  "把图框逐个打印为 PDF，文件名按配置 @plot:filename-template 生成
（默认「序号-图名.pdf」），返回成功生成的路径表（按打印顺序）。
frames: (@plot:collect-frames) 的返回值；dir: 已存在且以分隔符结尾的目录。"
  "list - PDF 路径表；全部失败返回 nil"
  "(@plot:plot-frames (@plot:collect-frames) \"D:/out\")"
  (@plot:plot-frames-core frames dir nil))

(defun @plot:pdftk-exe (/ exe cands path)
  "查找 pdftk 可执行文件：优先 @lisp 的 bin 目录，其次系统 PATH。找不到返回 nil。"
  "string - pdftk 路径；找不到返回 nil"
  "(@plot:pdftk-exe)"
  (setq exe nil)
  (setq cands (list
               (if (boundp '@::*prefix*)
                   (strcat @::*prefix* "bin\\pdftk.exe"))
               (if (boundp '@::*prefix*)
                   (strcat @::*prefix* "bin/pdftk"))
               "bin\\pdftk.exe"
               "bin/pdftk"))
  (foreach path cands
    (if (and (null exe) path (findfile path))
        (setq exe (findfile path))))
  (if (null exe)
      (setq exe (system:which "pdftk")))
  exe)

(defun @plot:run-shell (cmdline / res)
  "执行命令行并立即返回（Windows 走 @lisp 的 shell-bg）。启动失败返回 nil。"
  "T 或 nil"
  "(@plot:run-shell \"pdftk a.pdf b.pdf cat output c.pdf\")"
  (if (null cmdline)
      nil
    (if (and (boundp '@::platform-is-linux-p) (@::platform-is-linux-p))
        nil
      (progn
        (if @::ensure-start-enabled (@::ensure-start-enabled))
        (setq res (vl-catch-all-apply '@::cmd (list "shell-bg" cmdline)))
        (not (vl-catch-all-error-p res))))))

(defun @plot:pdf-merge (files out-file / exe cmd n)
  "按 files 顺序用 pdftk 合并为 out-file。
成功返回 out-file；pdftk 不可用或合并失败返回 nil（调用方保留单独 PDF）。"
  "string - 合并后的 PDF 路径；失败返回 nil"
  "(@plot:pdf-merge (list \"D:/out/1.pdf\" \"D:/out/2.pdf\") \"D:/out/merge-all.pdf\")"
  (setq exe (@plot:pdftk-exe))
  (if (null exe)
      (progn
        (princ "\n[at-plot] 未找到 pdftk，跳过合并（PDF 已分别输出）。")
        nil)
    (progn
      (if (findfile out-file) (vl-file-delete out-file))
      (setq cmd (strcat "\"" exe "\""))
      (foreach f files
        (setq cmd (strcat cmd " \"" f "\"")))
      (setq cmd (strcat cmd " cat output \"" out-file "\""))
      (if (@plot:run-shell cmd)
          (progn
            ;; shell-bg 是后台执行，轮询等待输出文件（最多 60 秒）
            (setq n 0)
            (while (and (< n 120) (null (findfile out-file)))
              (sleep 0.5)
              (setq n (1+ n)))
            (if (findfile out-file)
                out-file
              (progn
                (princ "\n[at-plot] pdftk 合并未完成，已保留单独 PDF。")
                nil)))
        (progn
          (princ "\n[at-plot] 无法执行 pdftk，已保留单独 PDF。")
          nil)))))

(defun @plot:ai-plot-all-core (out-dir merge-p opts / frames dir pdfs merged)
  "AI 批打核心：无交互批量打印 temp-frames 图层上的全部图框，返回 PDF 路径。
out-dir: PDF 输出目录；nil 时用配置 @plot:export-path（不存在会自动创建）
merge-p: T 时按图框行/底边排序后用 pdftk 合并为一个 PDF
opts: alist，可含 filename-template / seq-start（缺省取包配置）"
  "string 或 list - 合并文件路径 / PDF 路径表；失败 nil"
  "(@plot:ai-plot-all-core \"D:/out\" T '((\"seq-start\" . 1)))"
  (setq frames (@plot:collect-frames))
  (if (null frames)
      (progn
        (princ "\n[at-plot] temp-frames 图层上没有图框，请先识别并标记图框。")
        nil)
    (progn
      (if (null out-dir)
          (setq out-dir (@:get-config '@plot:export-path)))
      (setq dir (@plot:ensure-dir out-dir))
      (if (null dir)
          (progn
            (princ "\n[at-plot] 无法创建输出目录，请检查 out-dir。")
            nil)
        (progn
          (setq pdfs (@plot:plot-frames-core frames dir opts))
          (if (null pdfs)
              (progn
                (princ "\n[at-plot] 没有生成任何 PDF。")
                nil)
            (progn
              (princ (strcat "\n[at-plot] 已输出 " (itoa (length pdfs))
                             " 个 PDF 到 " dir))
              (if merge-p
                  (progn
                    (setq merged
                          (@plot:pdf-merge pdfs (strcat dir "merge-all.pdf")))
                    (if merged
                        (progn
                          (princ (strcat "，已合并为 " merged "。"))
                          merged)
                      (progn
                        (princ "；合并未完成，返回单独 PDF 列表。")
                        pdfs)))
                pdfs))))))))

(defun @plot:ai-plot-all (out-dir merge-p)
  "AI 调用入口：无交互批量打印 temp-frames 图层上的全部图框，返回 PDF 路径。
out-dir: PDF 输出目录；nil 时用配置 @plot:export-path（不存在会自动创建）
merge-p: T 时按图框行/底边排序后用 pdftk 合并为一个 PDF
文件名模板与起始序号取 @plot:filename-template / @plot:seq-start；
如需单次覆盖可调用 @plot:ai-plot-all-opts。
返回: 合并成功返回合并文件路径；否则返回 PDF 路径表；没有图框或全部失败返回 nil
示例: (@plot:ai-plot-all \"D:/out\" T)"
  "string 或 list - 合并文件路径 / PDF 路径表；失败 nil"
  "(@plot:ai-plot-all \"D:/out\" T)"
  (@plot:ai-plot-all-core out-dir merge-p nil))

(defun @plot:ai-plot-all-opts (out-dir merge-p opts)
  "AI 调用入口（可覆盖选项）：同 @plot:ai-plot-all，opts 可传
filename-template / seq-start，单次覆盖包配置。"
  "string 或 list - 合并文件路径 / PDF 路径表；失败 nil"
  "(@plot:ai-plot-all-opts \"D:/out\" nil '((\"seq-start\" . 5) (\"filename-template\" . \"[文件名]-[序号两位]\")))"
  (@plot:ai-plot-all-core out-dir merge-p opts))

(defun @plot:plot-all (/ frames dir pdfs)
  "交互入口：打印 temp-frames 图层上已标记的图框（图幅/横竖自动识别）。
输出目录取配置 @plot:export-path，文件名「序号-图名.pdf」。"
  "nil"
  "(@plot:plot-all)"
  (@:help "打印标记的图框")
  (setq frames (@plot:collect-frames))
  (if (null frames)
      (princ "\n[at-plot] 未找到标记图框，请先执行 AI识别图框。")
    (progn
      (@:log "INFO" "打印标记的图框")
      (setq dir (@plot:ensure-dir (@:get-config '@plot:export-path)))
      (if (null dir)
          (princ "\n[at-plot] 打印输出路径无效，请检查配置 @plot:export-path。")
        (progn
          (setq pdfs (@plot:plot-frames frames dir))
          (princ (strcat "\n[at-plot] 已输出 "
                         (itoa (length pdfs))
                         " 个 PDF 到 "
                         dir))))))
  (princ))

(defun @plot:ai-plot-pdf (pt1 pt2 opts / file w h media)
  "薄封装：调用 base 的 plot:ai-pdf 参数化打印 PDF。
pt1/pt2: 窗口两个角点；opts: 同 plot:ai-pdf 的 alist（file 必填）。
未给 paper/media 时按窗口尺寸用 @plot:iso-media 映射 canonical 图幅名。
返回 PDF 路径；失败 nil。
示例: (@plot:ai-plot-pdf '(0 0) '(420 297)
        '((file . \"D:/out/a.pdf\") (scale . 1) (ctb . \"monochrome.ctb\")))"
  "string 或 nil"
  (setq file (cdr (assoc 'file opts)))
  (if (null file)
      (progn (princ "\n@plot:ai-plot-pdf: opts 缺少 file") nil)
      (progn
        (if (and (null (assoc 'paper opts)) (null (assoc 'media opts)))
            (progn
              (setq w (abs (- (car pt2) (car pt1)))
                    h (abs (- (cadr pt2) (cadr pt1))))
              (setq media (if @plot:iso-media
                              (@plot:iso-media w h)
                              (strcat "ANSER-ISO-" (itoa (fix w)) "x"
                                      (itoa (fix h)) "-MILLIMETERS")))
              (setq opts (append opts (list (cons 'media media))))))
        (plot:ai-pdf pt1 pt2 file opts))))

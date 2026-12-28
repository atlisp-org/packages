;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-plot / batch.lsp — 文件夹多图纸批打队列
;; 逐张打开 DWG → 识别图框 → 逐图输出 PDF → 汇总成功/跳过/失败。
;; 顺序执行，不做多进程、不做后台常驻；不改 @plot:plot-all / ai-plot-all 行为。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(@:add-menu "通用打印" "文件夹批打" "(@plot:plot-dir)")

;; ---- @lisp base 兼容层：老 base（无 perf/state）时安静降级 ----
(if (not (member (type @:perf-record) '(SUBR USUBR)))
  (defun @:perf-record (name ms) ms))
(if (not (member (type @:perf-now) '(SUBR USUBR)))
  (defun @:perf-now (/ ms)
    (setq ms (getvar "MILLISECS"))
    (if (numberp ms) ms (* 86400000.0 (getvar "date")))))
(if (not (member (type @:state-save) '(SUBR USUBR)))
  (defun @:state-save (names) nil))
(if (not (member (type @:state-restore) '(SUBR USUBR)))
  (defun @:state-restore (saved) t))
(if (not (member (type @:view-save) '(SUBR USUBR)))
  (defun @:view-save () nil))
(if (not (member (type @:view-restore) '(SUBR USUBR)))
  (defun @:view-restore (saved) t))
;; ---------------------------------------------------------------------------

(defun @plot:opt (opts key def / v)
  "读取 alist 选项，缺省返回 def。"
  "值"
  "示例: (@plot:opt '((\"merge\" . T)) \"merge\" nil)"
  (setq v (assoc key opts))
  (if v (cdr v) def))

(defun @plot:dir-files (dir pattern recurse / d res f sub)
  "取目录下匹配文件；recurse 为 T 时递归子目录。返回完整路径表。"
  "字符串表"
  "示例: (@plot:dir-files \"D:/dwg\" \"*.dwg\" T)"
  (setq d (@plot:dir-normalize dir) res nil)
  (foreach f (vl-directory-files d pattern 1)
    (setq res (append res (list (strcat d f)))))
  (if recurse
      (progn
        (foreach sub (vl-directory-files d nil -1)
          (if (not (member sub '("." "..")))
              (setq res (append res (@plot:dir-files (strcat d sub) pattern T)))))))
  res)

(defun @plot:skip-dwg-p (file)
  "跳过 $ 开头的临时文件与 0 字节 DWG。"
  "T / nil"
  "示例: (@plot:skip-dwg-p \"D:/a/$tmp.dwg\")"
  (or (zerop (vl-file-size file))
      (= "$" (substr (vl-filename-base file) 1 1))))

(defun @plot:open-doc (path / docs d t0)
  "只读打开 DWG，返回 VLA Document；失败 nil。"
  "VLA 对象或 nil"
  "示例: (@plot:open-doc \"D:/a.dwg\")"
  (setq t0 (@:perf-now))
  (setq docs (vla-get-Documents (vlax-get-acad-object)))
  (setq d (vl-catch-all-apply 'vla-Open (list docs path :vlax-true)))
  (@:perf-record "at-plot:open" (- (@:perf-now) t0))
  (if (vl-catch-all-error-p d) nil d))

(defun @plot:plot-doc-core-ex (doc path out-root mergep opts / sub pdfs t0)
  "在当前文档识别图框并打印（内部函数，调用方负责关闭）；opts 透传文件名模板等选项。"
  "PDF 路径表或 nil"
  "示例: (@plot:plot-doc-core-ex doc \"D:/a.dwg\" nil nil opts)"
  (vla-Activate doc)
  (setq t0 (@:perf-now))
  (@plot:frame-recognition)
  (@:perf-record "at-plot:frame-recognition" (- (@:perf-now) t0))
  (setq sub (@plot:ensure-dir (@plot:sub-dir path out-root)))
  (setq t0 (@:perf-now))
  (setq pdfs (@plot:ai-plot-all-opts sub mergep opts))
  (@:perf-record "at-plot:plot" (- (@:perf-now) t0))
  pdfs)

(defun @plot:plot-doc-core (doc path out-root mergep)
  "在当前文档识别图框并打印（兼容旧签名，内部函数，调用方负责关闭）。"
  "PDF 路径表或 nil"
  "示例: (@plot:plot-doc-core doc \"D:/a.dwg\" nil nil)"
  (@plot:plot-doc-core-ex doc path out-root mergep nil))

(defun @plot:sub-dir (path out-root)
  "每张图纸的输出子目录：<输出根目录\><DWG 名>-pdf。"
  "目录（无尾分隔符）"
  "示例: (@plot:sub-dir \"D:/a.dwg\" \"D:/out\")"
  (if out-root
      (strcat (@plot:dir-normalize out-root) (vl-filename-base path) "-pdf")
      (strcat (vl-filename-directory path) "\\" (vl-filename-base path) "-pdf")))

(defun @plot:plot-doc (path out-root opts / doc r res)
  "处理单个 DWG：打开、识别、打印、关闭；返回 PDF 路径表或 nil。"
  "PDF 路径表或 nil"
  "示例: (@plot:plot-doc \"D:/a.dwg\" nil '((\"merge\" . T)))"
  (setq doc (@plot:open-doc path))
  (if (null doc)
      (progn (princ (strcat "\n[at-plot] 无法打开: " path)) nil)
      (progn
        (setq r (vl-catch-all-apply '@plot:plot-doc-core-ex
                                    (list doc path out-root
                                          (@plot:opt opts "merge" nil)
                                          opts)))
        ;; 不关闭处理过的文档：ZWCAD 实测关闭最后一张会进入“无文档”状态。
        ;; 下一张用 vla-Open 替换；队列结束再恢复原图或新建空白图。
        (if (vl-catch-all-error-p r)
            (progn
              (princ (strcat "\n[at-plot] 处理失败: " path " - "
                             (vl-catch-all-error-message r)))
              nil)
            r))))

(defun @plot:open-names (/ docs res n)
  "当前已打开文档的完整路径（大写）。"
  "字符串表"
  "示例: (@plot:open-names)"
  (setq docs (vla-get-Documents (vlax-get-acad-object)) res nil)
  (vlax-for d docs
    (setq n (vl-catch-all-apply 'vla-get-FullName (list d)))
    (if (not (vl-catch-all-error-p n))
        (setq res (cons (strcase n) res))))
  res)

(defun @plot:ai-plot-dir (dir out-root opts
                          / files act acad oks fails skipped f name pdfs open
                          pattern recurse saved ss nent orig-path docs d2 t0 i total)
  "AI 入口：文件夹多图纸批打队列（顺序执行）。
dir: DWG 目录；out-root: 输出根目录（nil 用 @plot:export-path）；
opts: ((\"recurse\" . T) (\"merge\" . T) (\"pattern\" . \"*.dwg\")
       (\"filename-template\" . \"...\") (\"seq-start\" . 1))。
返回 ((成功 PDF...) (失败 (文件 . 原因)...) (跳过文件...))。"
  "list"
  "示例: (@plot:ai-plot-dir \"D:/dwg\" nil '((\"merge\" . T)))"
  (cond
    ((or (null dir) (not (vl-file-directory-p dir)))
     (princ "\n[at-plot] 文件夹不存在。")
     nil)
    (t
     (setq t0 (@:perf-now))
     (setq pattern (@plot:opt opts "pattern" "*.dwg")
           recurse (@plot:opt opts "recurse" nil))
     (if (null out-root) (setq out-root (@:get-config '@plot:export-path)))
     (setq acad (vlax-get-acad-object)
           docs (vla-get-Documents acad)
           act (vla-get-ActiveDocument acad)
           orig-path (vl-catch-all-apply 'vla-get-FullName (list act))
           saved (vl-catch-all-apply 'vla-get-Saved (list act))
           ss (ssget "X")
           nent (if ss (sslength ss) 0))
     (cond
       ((and (not (vl-catch-all-error-p saved)) (not saved) (> nent 0))
        (princ "\n[at-plot] 当前图纸有未保存修改，请先保存后再批打（避免关闭时弹窗）。")
        nil)
       (t
        (setq files (@plot:dir-files dir pattern recurse)
              open (@plot:open-names)
              oks nil fails nil skipped nil
              i 0 total (length files))
        (foreach f files
          (setq i (1+ i))
          (princ (strcat "\n[at-plot] (" (itoa i) "/" (itoa total) ") "
                         (vl-filename-base f)))
          (setq name (strcase f))
          (cond
            ((or (@plot:skip-dwg-p f) (member name open))
             (setq skipped (cons f skipped)))
            (t
             (setq pdfs (@plot:plot-doc f out-root opts))
             (if pdfs
                 (setq oks (append oks (if (listp pdfs) pdfs (list pdfs))))
                 (setq fails (cons (cons f "无图框或打印失败") fails))))))
        (if (and (not (vl-catch-all-error-p orig-path))
                 orig-path (findfile orig-path))
            (vl-catch-all-apply 'vla-Open (list docs orig-path :vlax-false))
            (progn
              (setq d2 (vl-catch-all-apply 'vla-get-ActiveDocument (list acad)))
              (if (vl-catch-all-error-p d2)
                  (vl-catch-all-apply 'vla-Add (list docs)))))
        (princ (strcat "\n[at-plot] 文件夹批打完成：成功 " (itoa (length oks))
                       " / 失败 " (itoa (length fails))
                       " / 跳过 " (itoa (length skipped)) "。"))
        (@:perf-record "at-plot:batch" (- (@:perf-now) t0))
        (list oks (reverse fails) (reverse skipped)))))))


(defun @plot:plot-dir (/ dir out-root kw1 kw2)
  "交互入口：选择文件夹，批量打印其中（或递归子目录）的 DWG。"
  "list"
  "示例: (@plot:plot-dir)"
  (setq dir (system:get-folder "请选择 DWG 文件夹"))
  (if (null dir)
      nil
      (progn
        (setq out-root (@:get-config '@plot:export-path))
        (initget "是 否")
        (setq kw1 (getkword (strcat "\n包含子文件夹? [是/否] <否>: ")))
        (initget "是 否")
        (setq kw2 (getkword "\n每张图合并为一个 PDF? [是/否] <否>: "))
        (@plot:ai-plot-dir dir out-root
                           (list (cons "recurse" (eq kw1 "是"))
                                 (cons "merge" (eq kw2 "是")))))))

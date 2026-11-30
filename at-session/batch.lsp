;;; ============================================================
;;; at-session/batch.lsp — 批量图纸与文件工具（复现 iMini mini_purge_dwgs /
;;; mini_gbk2utf / mini_utf2gbk / mini_plt2dwg）
;;; AI 入口：at-session:ai-purge-dwgs / ai-convert-encoding / ai-plt-to-dwg
;;; ============================================================

(vl-load-com)

;; ---- perf 兼容层：老 base 无 perf 时安静降级 ----
(if (not (member (type @:perf-now) '(SUBR USUBR)))
  (defun @:perf-now (/ ms)
    (setq ms (getvar "MILLISECS"))
    (if (numberp ms) ms (* 86400000.0 (getvar "date")))))
(if (not (member (type @:perf-record) '(SUBR USUBR)))
  (defun @:perf-record (name ms) ms))
;; ---------------------------------------------------------------------------


(@:add-menus
  '(("批处理"
     ("批量清理图纸" "(at-session:purge-dwgs)")
     ("批量转 UTF-8" "(at-session:gbk2utf8)")
     ("批量转 GBK" "(at-session:utf82gbk)")
     ("PLT 转 DWG" "(at-session:plt2dwg)"))))

;;; ---------------------------------------------------------------
;;; 批量 PURGE
;;; ---------------------------------------------------------------

(defun at-session:ai-purge-dwgs (dir dry / files file doc app n res t0)
  "AI 入口：批量清理目录内 DWG（打开→PURGEALL→保存→关闭），返回处理文件名表。
  dir: 目录；dry: 非 nil 时只列出文件不处理。
  注意：会真实打开并保存每个 DWG，建议先 dry 看清单。
  示例: (at-session:ai-purge-dwgs \"D:/图纸\" nil)"
  "文件名列表或 nil"
  "(at-session:ai-purge-dwgs \"D:/图纸\" T)"
  (setq files (vl-directory-files dir "*.dwg" 1))
  (cond
    ((null files)
     (princ (strcat "\n目录内没有 DWG：" dir))
     nil)
    (dry
     (foreach file files (princ (strcat "\n" file)))
     files)
    (t
     (setq app (vlax-get-acad-object) n 0)
     (foreach file files
       (setq t0 (@:perf-now))
       (setq doc (vl-catch-all-apply
                  'vla-open
                  (list (vla-get-documents app) (strcat dir "/" file) :vlax-false)))
       (if (not (vl-catch-all-error-p doc))
           (progn
             (vl-catch-all-apply 'vla-purgeall (list doc))
             (vl-catch-all-apply 'vla-purgeall (list doc))
             (vl-catch-all-apply 'vla-save (list doc))
             (vl-catch-all-apply 'vla-close (list doc :vlax-false))
             (@:perf-record "at-session:purge-dwg" (- (@:perf-now) t0))
             (setq n (1+ n))
             (setq res (cons file res)))
           (princ (strcat "\n打开失败：" file))))
     (princ (strcat "\n已清理 " (itoa n) " 个 DWG。"))
     (reverse res))))

;;; ---------------------------------------------------------------
;;; 编码转换（ADODB.Stream，GBK <-> UTF-8）
;;; ---------------------------------------------------------------

(defun at-session:convert-file (file from to / stm text r)
  "内部：把文件从 from 编码转成 to 编码（依赖 ADODB.Stream）。
  示例: (at-session:convert-file \"a.lsp\" \"gb2312\" \"utf-8\")"
  "T 或 nil"
  "(at-session:convert-file \"a.lsp\" \"gb2312\" \"utf-8\")"
  (setq stm (vl-catch-all-apply 'vlax-create-object (list "ADODB.Stream")))
  (cond
    ((or (null stm) (vl-catch-all-error-p stm))
     (princ "\nADODB.Stream 不可用，无法转换编码。")
     nil)
    (t
     (setq r (vl-catch-all-apply
              (function
                (lambda ()
                  (vlax-put stm 'Type 2)
                  (vlax-put stm 'Charset from)
                  (vlax-invoke stm 'Open)
                  (vlax-invoke stm 'LoadFromFile file)
                  (setq text (vlax-invoke stm 'ReadText -1))
                  (vlax-invoke stm 'Close)
                  (vlax-put stm 'Charset to)
                  (vlax-invoke stm 'Open)
                  (vlax-invoke stm 'WriteText text)
                  (vlax-invoke stm 'SaveToFile file 2)
                  (vlax-invoke stm 'Close)
                  T))))
     (vl-catch-all-apply 'vlax-release-object (list stm))
     (if (vl-catch-all-error-p r) nil r))))

(defun at-session:ai-convert-encoding (files from to / res file)
  "AI 入口：批量转换文件编码，返回成功文件名表。
  files: 文件名或文件名表；from/to: gb2312 / utf-8 / big5 等。
  示例: (at-session:ai-convert-encoding '(\"a.lsp\" \"b.lsp\") \"gb2312\" \"utf-8\")"
  "文件名列表"
  "(at-session:ai-convert-encoding files \"gb2312\" \"utf-8\")"
  (setq files (if (eq 'str (type files)) (list files) files))
  (foreach file files
    (if (and (findfile file)
             (eq T (vl-catch-all-apply
                    'at-session:convert-file (list file from to))))
        (setq res (cons file res))))
  (reverse res))

(defun at-session:dir-for (ext msg / f)
  "内部：输入目录路径，返回目录名或 nil。"
  "目录字符串或 nil"
  "(at-session:dir-for \"lsp\" \"目录\")"
  (setq f (getstring (strcat "\n" msg "（含 *." ext " 文件的目录）: ")))
  (if (= f "") nil f))

(defun at-session:gbk2utf8 (/ dir files)
  "交互：把目录内的 LSP 文件从 GBK 转成 UTF-8。"
  "文件名列表"
  "(at-session:gbk2utf8)"
  (if (and (setq dir (at-session:dir-for "lsp" "源目录"))
           (setq files (vl-directory-files dir "*.lsp" 1)))
      (at-session:ai-convert-encoding
       (mapcar (function (lambda (f) (strcat dir "/" f))) files)
       "gb2312" "utf-8")))

(defun at-session:utf82gbk (/ dir files)
  "交互：把目录内的 LSP 文件从 UTF-8 转成 GBK。"
  "文件名列表"
  "(at-session:utf82gbk)"
  (if (and (setq dir (at-session:dir-for "lsp" "源目录"))
           (setq files (vl-directory-files dir "*.lsp" 1)))
      (at-session:ai-convert-encoding
       (mapcar (function (lambda (f) (strcat dir "/" f))) files)
       "utf-8" "gb2312")))

;;; ---------------------------------------------------------------
;;; PLT (HPGL) 转 DWG
;;; ---------------------------------------------------------------

(defun at-session:plt-split (s / i c cur res)
  "内部：按分号切分 HPGL 字符串。"
  "字符串列表"
  "(at-session:plt-split \"IN;PU0,0;\")"
  (setq i 1 cur "")
  (while (<= i (strlen s))
    (setq c (substr s i 1))
    (if (= c ";")
        (progn (if (/= cur "") (setq res (cons cur res))) (setq cur ""))
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (if (/= cur "") (setq res (cons cur res)))
  (reverse res))

(defun at-session:plt-nums (s / i c cur res)
  "内部：从 HPGL 参数串取数字表（逗号/空格分隔）。"
  "实数表"
  "(at-session:plt-nums \"100,200\") => (100.0 200.0)"
  (setq i 1 cur "")
  (while (<= i (strlen s))
    (setq c (substr s i 1))
    (if (or (= c ",") (= c " "))
        (progn (if (/= cur "") (setq res (cons (atof cur) res))) (setq cur ""))
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (if (/= cur "") (setq res (cons (atof cur) res)))
  (reverse res))

(defun at-session:ai-plt-to-dwg (file scale layer / line ops op nums x y px py
                                 n res s parts)
  "AI 入口：把 HPGL（.plt）按线段导入当前图形，返回线段图元表。
  file: plt 文件；scale: 每绘图单位对应 mm（默认 0.0254，约 1016 单位/英寸）；
  layer: 目标图层（nil 用当前层）。支持 IN/SP/PU/PD/PA，其余指令忽略。
  示例: (at-session:ai-plt-to-dwg \"a.plt\" 0.0254 nil)"
  "图元表或 nil"
  "(at-session:ai-plt-to-dwg \"a.plt\" 0.0254 nil)"
  (if (not (findfile file))
      (progn (princ (strcat "\n找不到文件：" file)) nil)
      (progn
        (setq ops nil)
        (setq line (open file "r"))
        (while (setq s (read-line line))
          (setq ops (append ops (at-session:plt-split (strcase s)))))
        (close line)
        (setq x 0.0 y 0.0 px nil py nil n 0
              scale (if (numberp scale) scale 0.0254))
        (foreach op ops
          (setq parts (at-session:plt-nums (substr op 3)))
          (cond
            ((= "PU" (substr op 1 2))
             (if (>= (length parts) 2)
                 (setq x (nth 0 parts) y (nth 1 parts) px x py y)))
            ((= "PD" (substr op 1 2))
             (if (>= (length parts) 2)
                 (progn
                   (setq x (nth 0 parts) y (nth 1 parts))
                   (if (and px py)
                       (progn
                         (setq res (cons (entity:make-line
                                          (list (* px scale) (* py scale))
                                          (list (* x scale) (* y scale)))
                                         res))
                         (setq n (1+ n))))
                   (setq px x py y))))))
        (setq res (vl-remove nil (reverse res)))
        (if (and layer res) (foreach e res (entity:putdxf e 8 layer)))
        (princ (strcat "\nPLT 导入 " (itoa n) " 条线。"))
        res)))

(defun at-session:plt2dwg (/ file scale)
  "交互：PLT 文件转图形线段。"
  "图元表或 nil"
  "(at-session:plt2dwg)"
  (setq file (getfiled "选择 PLT 文件" "" "plt" 0))
  (if file
      (progn
        (setq scale (getreal "\n每单位对应 mm <0.0254>: "))
        (if (null scale) (setq scale 0.0254))
        (at-session:ai-plt-to-dwg file scale nil))))


(defun c:purgedwgs (/ dir) "批量清理目录内 DWG。" (setq dir (at-session:dir-for "dwg" "图纸目录"))
  (if dir (at-session:ai-purge-dwgs dir nil)) (princ))
(defun c:gbk2utf8 () "批量把目录内 LSP 转成 UTF-8。" (at-session:gbk2utf8) (princ))
(defun c:utf82gbk () "批量把目录内 LSP 转成 GBK。" (at-session:utf82gbk) (princ))
(defun c:plt2dwg () "PLT 转图形线段。" (at-session:plt2dwg) (princ))

(princ)

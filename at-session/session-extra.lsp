;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-session/session-extra.lsp — 文件工具2：打开当前目录 / 新建文件夹 / 按图层导出
;; AI 入口统一 at-session:ai-*，无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menus
 '(("文件工具2"
    ("打开当前目录" "(at-session:open-dir)")
    ("新建文件夹" "(at-session:make-folder)")
    ("按图层导出" "(at-session:export-by-layer-ui)"))))

;; ============ 字符串/路径工具 ============

(defun @session:split (s sep / res cur i n c)
  "按单字符分隔符拆分字符串。"
  "字符串表"
  "(@session:split \"a,b\" \",\") => (\"a\" \"b\")"
  (setq res nil cur "" i 1
        n (if (eq 'str (type s)) (strlen s) 0))
  (while (<= i n)
    (setq c (substr s i 1))
    (if (= c sep)
        (setq res (cons cur res) cur "")
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (reverse (cons cur res)))

(defun @session:sanitize (s / res i n c bad)
  "把图层名转成合法文件名（<>:\"/\\|?* 替换为下划线）。"
  "string"
  "(@session:sanitize \"A/B\") => \"A_B\""
  (setq res "" i 1
        n (if (eq 'str (type s)) (strlen s) 0)
        bad "<>:\"/\\|?*")
  (while (<= i n)
    (setq c (substr s i 1))
    (if (vl-string-search c bad)
        (setq res (strcat res "_"))
        (setq res (strcat res c)))
    (setq i (1+ i)))
  (if (= res "") "_" res))

(defun @session:join-path (dir file / d)
  "拼接目录与文件名（去掉目录末尾的 / 或 \\）。"
  "string"
  "(@session:join-path \"C:/tmp\" \"a.dwg\")"
  (setq d (if (eq 'str (type dir)) dir ""))
  (while (and (> (strlen d) 0)
              (member (substr d (strlen d) 1) (list "/" "\\")))
    (setq d (substr d 1 (1- (strlen d)))))
  (strcat d "/" file))

(defun @session:layer-names (/ d nm res)
  "当前图全部图层名表（不含 Defpoints）。"
  "字符串表"
  "(@session:layer-names)"
  (setq d (tblnext "LAYER" t) res nil)
  (while d
    (setq nm (cdr (assoc 2 d)))
    (if (and nm (/= (strcase nm) "DEFPOINTS"))
        (setq res (cons nm res)))
    (setq d (tblnext "LAYER")))
  (reverse res))

;; ============ 打开当前目录 ============

(defun at-session:ai-open-dir (path / p pf)
  "用资源管理器打开目录（AI 入口，无交互）。
   path: 目录路径，nil 时用当前图纸目录 (getvar \"DWGPREFIX\")；
   非 Windows 平台自动跳过 startapp，只返回路径。
   返回目录路径，目录为空返回 nil。
   示例: (at-session:ai-open-dir nil)"
  "string 或 nil"
  "(at-session:ai-open-dir nil)"
  (setq p (cond ((and (eq 'str (type path)) (/= path "")) path)
                (t (getvar "DWGPREFIX"))))
  (if (or (null p) (not (eq 'str (type p))) (= "" p))
      (progn (princ " at-session:ai-open-dir: 目录为空") nil)
      (progn
        (setq pf (getvar "PLATFORM"))
        (if (and (eq 'str (type pf)) (vl-string-search "Window" pf))
            (progn
              (startapp "explorer" p)
              (princ (strcat " 已打开目录 " p)))
            (princ (strcat " 非 Windows 平台，跳过打开 " p)))
        p)))

(defun at-session:open-dir (/ p)
  "打开当前目录：在资源管理器中打开当前图纸所在目录。
   返回 nil。"
  "nil"
  "(at-session:open-dir)"
  (setq p (at-session:ai-open-dir nil))
  (if (null p) (princ "\n当前图纸没有保存目录"))
  (princ))

;; ============ 新建文件夹 ============

(defun at-session:ai-make-folder (path)
  "新建文件夹（AI 入口，无交互）。
   path: 目录路径；已存在时直接视为成功。
   返回 T（目录存在）或 nil。
   示例: (at-session:ai-make-folder \"C:/tmp/newdir\")"
  "T 或 nil"
  "(at-session:ai-make-folder \"C:/tmp/newdir\")"
  (if (or (null path) (not (eq 'str (type path))) (= "" path))
      (progn (princ " at-session:ai-make-folder: 路径为空") nil)
      (progn
        (if (null (vl-file-directory-p path))
            (vl-catch-all-apply 'vl-mkdir (list path)))
        (if (vl-file-directory-p path)
            (progn (princ (strcat " 目录已就绪 " path)) t)
            (progn (princ (strcat " 创建目录失败 " path)) nil)))))

(defun at-session:make-folder (/ p)
  "新建文件夹：输入路径（回车用当前图纸目录下的“新文件夹”）。
   返回 nil。"
  "nil"
  "(at-session:make-folder)"
  (setq p (getstring t "\n新文件夹路径 (回车=当前目录/新文件夹): "))
  (if (= p "")
      (setq p (strcat (getvar "DWGPREFIX") "新文件夹")))
  (at-session:ai-make-folder p)
  (princ))

;; ============ 按图层导出 ============

(defun @session:wblock (doc file ss / sets ssobj objs arr ok)
  "用 VLA WBlock 把选择集写成 DWG（避免 -WBLOCK 在部分 CAD 上等输入）。"
  "T 或 nil"
  "(@session:wblock (vla-get-activedocument (vlax-get-acad-object)) \"C:/a.dwg\" (ssget))"
  (setq sets (vl-catch-all-apply 'vla-get-selectionsets (list doc)))
  (if (vl-catch-all-error-p sets)
      nil
      (progn
        (setq ssobj (vl-catch-all-apply 'vla-item (list sets "ATEXPORT")))
        (if (vl-catch-all-error-p ssobj)
            (setq ssobj (vla-add sets "ATEXPORT"))
            (vla-clear ssobj))
        (setq objs (mapcar 'vlax-ename->vla-object (pickset:to-list ss)))
        (if (null objs)
            nil
            (progn
              (setq arr (vlax-make-safearray vlax-vbObject
                                             (cons 0 (1- (length objs)))))
              (vlax-safearray-fill arr objs)
              (vla-additems ssobj arr)
              (setq ok (vl-catch-all-apply 'vla-wblock (list doc file ssobj)))
              (if (vl-catch-all-error-p ok) nil t))))))

(defun at-session:ai-export-by-layer (dir layers / lst res lay ss file oldfd doc)
  "按图层导出 DWG（AI 入口，无交互）。
   dir: 输出目录（须已存在）；layers: nil(全部图层)/层名/层名表。
   每个图层用 (ssget \"_X\" (list (cons 8 lay))) 组选择集，再用
   VLA WBlock 导出为 dir/<层名>.dwg（不弹命令提示）；
   文件名中的非法字符用 @session:sanitize 替换为下划线；空图层跳过。
   返回导出的图层名表，失败返回 nil。
   示例: (at-session:ai-export-by-layer \"C:/tmp/out\" nil)"
  "字符串表或 nil"
  "(at-session:ai-export-by-layer \"C:/tmp/out\" nil)"
  (cond
    ((or (null dir) (not (eq 'str (type dir))) (= "" dir))
     (princ " at-session:ai-export-by-layer: 目录为空") nil)
    ((not (vl-file-directory-p dir))
     (princ (strcat " at-session:ai-export-by-layer: 目录不存在 " dir)) nil)
    (t
     (setq lst (cond ((null layers) (@session:layer-names))
                     ((eq 'str (type layers)) (list layers))
                     ((listp layers) layers)
                     (t nil)))
     (if (null lst)
         (progn (princ " at-session:ai-export-by-layer: 没有可导出的图层") nil)
         (progn
           (setq res nil doc (vla-get-activedocument (vlax-get-acad-object)))
           (foreach lay lst
             (if (and (eq 'str (type lay)) (/= lay "")
                      (setq ss (ssget "_X" (list (cons 8 lay)))))
                 (progn
                   (setq file (@session:join-path
                               dir (strcat (@session:sanitize lay) ".dwg")))
                   (if (findfile file) (vl-file-delete file))
                   (@session:wblock doc file ss)
                   (if (findfile file) (setq res (cons lay res))))))
           (princ (strcat " 已导出 " (itoa (length res)) " 个图层"))
           (if res (reverse res) nil))))))

(defun at-session:export-by-layer-ui (/ dir lays)
  "按图层导出：输入目录和图层名，批量导出每个图层为独立 DWG。
   返回 nil。"
  "nil"
  "(at-session:export-by-layer-ui)"
  (setq dir (getstring t (strcat "\n导出目录 <" (getvar "DWGPREFIX") ">: ")))
  (if (= dir "") (setq dir (getvar "DWGPREFIX")))
  (setq lays (getstring t "\n图层名（逗号分隔，回车=全部）: "))
  (at-session:ai-export-by-layer
   dir (if (= lays "") nil (@session:split lays ",")))
  (princ))

(princ)

;; ============ 提文件名（补充） ============

(defun at-session:ai-file-name (/ n)
  "提文件名：返回当前图纸文件名（不含扩展名）。"
  "字符串"
  "(at-session:ai-file-name)"
  (setq n (getvar "DWGNAME"))
  (if (or (null n) (= n ""))
      nil
      (vl-filename-base n)))

(vl-load-com)
;; MTEXT 行内字体检查/修复 + 块内文字
;; MTEXT 可用 (反斜杠)f字体名|...; 覆盖样式字体，行内字体缺失同样导致 ?/方块，
;; 但不在 STYLE 表里，需单独扫描；块定义内的 MTEXT 一并扫描。
;; 判定: 文件/家族存在 -> 正常；带 .shx/.ttf/.ttc 扩展但找不到 -> inline-missing；
;;       无扩展且无法确认(自定义中文 TTF) -> inline-unverified(不自动改)。
;; 依赖: fonts:font-exists-p / fonts:diagnose-label(diagnose.lsp)、
;;       fonts:ttf-names(bigfont.lsp)、fonts:set-fonts 无需。

(@:add-menu "@lisp字体库" "行内字体检查" "(fonts:inline-check)")

(defun fonts:subst-all (new old str / pos start)
  "把 str 中所有 old 替换为 new（区分大小写）。"
  "替换后的字符串"
  "示例: (fonts:subst-all \"b\" \"a\" \"aXa\")=>\"bXb\""
  (if (or (null old) (= old ""))
      str
      (progn
        (setq start 0)
        (while (setq pos (vl-string-search old str start))
          (setq str (strcat (substr str 1 pos)
                            new
                            (substr str (+ pos 1 (strlen old)))))
          (setq start (+ pos (strlen new))))
        str)))

(defun fonts:inline-fonts (str / i n res ch start j bs)
  "提取 MTEXT 字符串中 反斜杠f/反斜杠F 字体代码指定的字体名（按出现顺序）。"
  "字体名列表"
  "示例: 传入含 (chr 92)+fArial|b0; 的字符串，返回 (Arial)"
  (setq i 1 n (strlen str) res nil bs (chr 92))
  (while (<= i n)
    (setq ch (substr str i 2))
    (if (= (strcase ch) (strcat bs "F"))
        (progn
          (setq start (+ i 2) j start)
          (while (and (<= j n)
                      (/= "|" (substr str j 1))
                      (/= ";" (substr str j 1)))
            (setq j (1+ j)))
          (if (> j start)
              (setq res (cons (substr str start (- j start)) res)))
          (setq i j))
      (setq i (1+ i))))
  (reverse res))

(defun fonts:fix-inline-str (str old new / bs)
  "把 MTEXT 字符串中 f/F 字体代码里的 old 替换为 new（保留竖线/分号分隔符）。"
  "替换后的字符串"
  "示例: (fonts:fix-inline-str s \"Arial\" \"宋体\")"
  (setq bs (chr 92))
  (foreach pr (list (list (strcat bs "f" new "|") (strcat bs "f" old "|"))
                    (list (strcat bs "f" new ";") (strcat bs "f" old ";"))
                    (list (strcat bs "F" new "|") (strcat bs "F" old "|"))
                    (list (strcat bs "F" new ";") (strcat bs "F" old ";")))
    (setq str (fonts:subst-all (car pr) (cadr pr) str)))
  str)

(defun fonts:has-font-ext-p (name / up)
  "判断字体名是否带 .shx/.ttf/.ttc 扩展名。"
  "T / nil"
  "示例: (fonts:has-font-ext-p \"foo.shx\")=>T"
  (setq up (strcase name))
  (if (or (vl-string-search ".SHX" up)
          (vl-string-search ".TTF" up)
          (vl-string-search ".TTC" up))
      T))

(defun fonts:ttf-installed-p (name / key found r)
  "判断 TTF 家族名是否已安装（白名单 + 注册表值名读取）。"
  "T / nil"
  "示例: (fonts:ttf-installed-p \"Arial\")=>T"
  (setq key (strcat "HKEY_LOCAL_MACHINE" (chr 92) "SOFTWARE" (chr 92)
                    "Microsoft" (chr 92) "Windows NT" (chr 92)
                    "CurrentVersion" (chr 92) "Fonts")
        found nil)
  (if (member (strcase name) (mapcar 'strcase (fonts:ttf-names)))
      (setq found T)
      (foreach suf '(" (TrueType)" " (OpenType)")
        (setq r (vl-catch-all-apply 'vl-registry-read
                                    (list key (strcat name suf))))
        (if (and (not (vl-catch-all-error-p r)) r)
            (setq found T))))
  found)

(defun fonts:inline-issue (name)
  "分类单个 MTEXT 行内字体状态：正常 nil / inline-missing / inline-unverified。"
  "类别字符串 或 nil"
  "示例: (fonts:inline-issue \"notexist.shx\")=>\"inline-missing\""
  (if (fonts:font-exists-p name)
      nil
      (if (fonts:ttf-installed-p name)
          nil
          (if (fonts:has-font-ext-p name)
              "inline-missing"
              "inline-unverified"))))

(defun fonts:ss-enames (ss / i n res)
  "选择集转 ename 列表。"
  "ename 列表"
  "示例: (fonts:ss-enames (ssget \"X\" '((0 . \"MTEXT\"))))"
  (setq res nil)
  (if ss
      (progn
        (setq i 0 n (sslength ss))
        (while (< i n)
          (setq res (cons (ssname ss i) res))
          (setq i (1+ i)))))
  (reverse res))

(defun fonts:block-mtexts (blk / e res d typ)
  "取块定义内的 MTEXT ename 列表（参数为块名）。"
  "ename 列表"
  "示例: (fonts:block-mtexts \"BLK1\")"
  (setq res nil e (tblobjname "block" blk))
  (if e
      (progn
        (setq e (entnext e))
        (while e
          (setq d (entget e)
                typ (if d (cdr (assoc 0 d))))
          (if (= "ENDBLK" typ)
              (setq e nil)
              (progn
                (if (= "MTEXT" typ) (setq res (cons e res)))
                (setq e (entnext e)))))))
  (reverse res))

(defun fonts:all-mtexts (in-blocks / res blk name)
  "取全图 MTEXT ename；in-blocks 为 T 时含块定义内 MTEXT（跳过 * 匿名/布局块）。"
  "ename 列表"
  "示例: (fonts:all-mtexts T)"
  (setq res (fonts:ss-enames (ssget "X" '((0 . "MTEXT")))))
  (if in-blocks
      (progn
        (setq blk (tblnext "block" T))
        (while blk
          (setq name (cdr (assoc 2 blk)))
          (if (and name (/= "*" (substr name 1 1)))
              (setq res (append (fonts:block-mtexts name) res)))
          (setq blk (tblnext "block")))))
  res)

(defun fonts:inline-mtext-issues (e label / d str res f cat seen)
  "检查单个 MTEXT 的行内字体，返回 ((类别 label inline 字体名) ...)。"
  "问题记录列表 或 nil"
  "示例: (fonts:inline-mtext-issues ename \"1A2B\")"
  (setq res nil seen nil)
  (if (setq d (entget e))
      (progn
        (setq str (cdr (assoc 1 d)))
        (foreach f (fonts:inline-fonts str)
          (if (null (member (strcase f) seen))
              (progn
                (setq seen (cons (strcase f) seen))
                (if (setq cat (fonts:inline-issue f))
                    (setq res (cons (list cat label "inline" f) res))))))))
  (reverse res))

(defun fonts:set-text-string (e newstr / obj r)
  "用 VLA 设置 TEXT/MTEXT 的 TextString（避免长字符串 entmod 限制）。"
  "T / nil"
  "示例: (fonts:set-text-string ename \"新内容\")"
  (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list e)))
  (if (not (vl-catch-all-error-p obj))
      (progn
        (setq r (vl-catch-all-apply 'vla-put-TextString (list obj newstr)))
        (not (vl-catch-all-error-p r)))))

(defun fonts:collect-inline-issues (in-blocks / res e p)
  "扫描全图（含块定义）MTEXT 行内字体问题。"
  "问题记录列表 或 nil"
  "示例: (fonts:collect-inline-issues T)"
  (setq res nil)
  (foreach e (fonts:all-mtexts in-blocks)
    (foreach p (fonts:inline-mtext-issues e (cdr (assoc 5 (entget e))))
      (setq res (cons p res))))
  (reverse res))

(defun fonts:regen (/ doc)
  "重生成图形（块定义内文字修改后刷新显示）。"
  "nil"
  "示例: (fonts:regen)"
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (vl-catch-all-apply 'vla-Regen (list doc 1))
  (princ))

(defun fonts:ai-inline-check (/ res)
  "AI 入口：检查 MTEXT 行内字体（无交互），返回问题记录列表。"
  "问题记录列表 或 nil"
  "示例: (fonts:ai-inline-check)"
  (setq res (fonts:collect-inline-issues T))
  (if res
      (princ (strcat "\nfonts:ai-inline-check: 发现 "
                     (itoa (length res)) " 处行内字体问题。")))
  res)

(defun fonts:inline-check (/ res r)
  "交互：检查并显示 MTEXT 行内字体问题。"
  "nil（需要列表请用 fonts:ai-inline-check）"
  "示例: 运行 fonts:inline-check"
  (setq res (fonts:collect-inline-issues T))
  (if (null res)
      (princ "\n行内字体检查通过：未发现问题。")
      (progn
        (princ (strcat "\n行内字体检查：共 " (itoa (length res)) " 处。"))
        (foreach r res
          (princ (strcat "\n  [" (fonts:diagnose-label (car r)) "] "
                         (cadr r) " = " (nth 3 r))))
        (princ "\n可用 (fonts:inline-fix) 替换（默认仅修确定的缺失项）。")))
  (princ))

(defun fonts:ai-fix-inline (new-font mode / res e d str newstr old cat)
  "AI 入口：替换 MTEXT 行内缺失字体（无交互）。
  new-font: 替换字体（缺省 宋体）；mode: missing(仅确定缺失，缺省) / all(含待确认)。"
  "修复的实体句柄列表 或 nil"
  "示例: (fonts:ai-fix-inline \"宋体\" \"missing\")"
  (if (or (null new-font) (= new-font "")) (setq new-font "宋体"))
  (if (null mode) (setq mode "missing"))
  (setq res nil)
  (foreach e (fonts:all-mtexts T)
    (setq d (entget e)
          str (cdr (assoc 1 d))
          newstr str)
    (foreach old (fonts:inline-fonts str)
      (setq cat (fonts:inline-issue old))
      (if (and cat (or (= mode "all") (= cat "inline-missing")))
          (setq newstr (fonts:fix-inline-str newstr old new-font))))
    (if (/= newstr str)
        (if (fonts:set-text-string e newstr)
            (setq res (cons (cdr (assoc 5 d)) res)))))
  (if res (fonts:regen))
  (reverse res))

(defun fonts:inline-fix (/ f m res in-undo)
  "交互：替换 MTEXT 行内缺失字体。"
  "修复的实体句柄列表；失败 nil"
  "示例: 运行 fonts:inline-fix 后输入替换字体（默认 宋体）与范围"
  (setq in-undo nil)
  (defun *error* (msg)
    "出错处理：若已开启 UNDO 组则结束，并输出错误信息。"
    (if in-undo (command "_.UNDO" "End"))
    (princ (strcat "\nfonts:inline-fix: " (if msg msg "未知错误")))
    nil)
  (cond
    ((null (setq f (getstring t "\n替换字体<宋体>:")))
     (setq *error* nil)
     (princ))
    (t
     (if (= f "") (setq f "宋体"))
     (if (setq m (getstring t "\n范围 missing=仅确定缺失 / all=含待确认 <missing>:"))
         (progn
           (if (= m "") (setq m "missing"))
           (setq in-undo T)
           (command "_.UNDO" "Begin")
           (setq res (fonts:ai-fix-inline f m))
           (command "_.UNDO" "End")
           (setq in-undo nil
                 *error* nil)
           (if res
               (princ (strcat "\n已修复 " (itoa (length res)) " 处行内字体。"))
               (princ "\n无可修复项。"))
           res)
         (progn
           (setq *error* nil)
           (princ))))))

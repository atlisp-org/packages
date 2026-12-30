;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; mini-text 杂项命令：输出文字到粘贴板 text2clipboard、
;; 词库输入 text-lib、多文件查找替换 find
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; ============ 输出文字到粘贴板 ============

(defun @text:ai-text2clipboard (ents sep / infos s s2)
  "输出文字到粘贴板（AI 入口，无交互）。
  把每个文字的内容按顺序用分隔符拼接后写入系统粘贴板。
  ents: 文字图元 ename 列表；sep: 分隔符 (nil=换行)。
  返回拼接后的字符串，失败返回 nil。"
  "string 或 nil"
  "示例: (@text:ai-text2clipboard (pickset:to-list (ssget '((0 . \"TEXT,MTEXT\")))) \"\\n\")"
  (if (null ents)
      (progn (princ "@text:ai-text2clipboard: ents 为空") nil)
      (progn
        (setq infos (@text:ents-to-infos ents))
        (if (null infos)
            (progn (princ "@text:ai-text2clipboard: 无有效文字") nil)
            (progn
              (if (null sep) (setq sep "\n"))
              (setq s (cdr (assoc 'content (car infos))))
              (foreach s2 (cdr infos)
                (setq s (strcat s sep (cdr (assoc 'content s2)))))
              (if (vl-catch-all-error-p
                   (vl-catch-all-apply 'clipboard:setdata (list s)))
                  (progn
                    (princ "@text:ai-text2clipboard: 写入粘贴板失败")
                    nil)
                  (progn
                    (princ (strcat "\n已输出 " (itoa (length infos))
                                   " 个文字到粘贴板"))
                    s)))))))

(defun @text:text2clipboard (/ ss sep)
  "输出文字到粘贴板：把选中文字内容按顺序拼接后写入系统粘贴板。
  返回 nil。"
  "nil"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,INSERT"))))
      (progn
        (setq sep (getstring "\n分隔符 (回车=换行): "))
        (if (@text:ai-text2clipboard (pickset:to-list ss)
                                          (if (= "" sep) nil sep))
            (princ "\n完成。")
            (princ "\n输出失败。"))
      )
      (princ "\n未选择文字，命令取消。"))
  (princ))

;; ============ 词库输入 ============

(defun @text:word-lib-path (name)
  "取包内置词库文件路径（存在时返回完整路径）。
  name: 文件名（如 floor.txt）。
  返回 string 或 nil。"
  "string 或 nil"
  (if (boundp '@::*prefix*)
      (findfile (strcat @::*prefix* "packages/at-text/" name))
      (findfile (strcat "packages/at-text/" name))))

(defun @text:strip-line (s)
  "清理词库行：去掉 \r 和首尾空白。
  返回 string，空行返回 nil。"
  "string 或 nil"
  (if s
      (progn
        (setq s (@text:trim (vl-string-translate "\r" "" s)))
        (if (/= "" s) s nil))
      nil))

(defun @text:load-word-lib (file / contents res w)
  "读取词库文件（UTF-8，一行一词）。
  返回词列表，文件不可读返回 nil。"
  "list 或 nil"
  (if (setq contents (@::get-file-contents file))
      (progn
        (setq res nil)
        (foreach w (@::string-to-list contents "\n")
          (if (setq w (@text:strip-line w))
              (setq res (cons w res))))
        (reverse res))
      nil))

(defun @text:ai-text-lib (word pt style height / st ent)
  "词库输入（AI 入口，无交互）：用指定词插入单行文字。
  word: 词内容；pt: 插入点 (x y z)；
  style: 文字样式 (nil=当前 textstyle)；height: 字高 (nil=2.5)。
  返回插入的 TEXT ename，失败返回 nil。
  示例: (@text:ai-text-lib \"办公室\" '(0 0 0) nil 2.5)"
  "ename 或 nil"
  "(@text:ai-text-lib \"办公室\" '(0 0 0) nil 2.5)"
  (if (and word pt (/= "" (@text:str word)))
      (progn
        (setq st (if (and style (/= "" (@text:str style)))
                     (@text:str style)
                     (getvar "textstyle")))
        (if (setq ent (entity:make-text (@text:str word) pt
                                         (if (and (numberp height)
                                                  (> height 0))
                                             (float height) 2.5)
                                         0 1 0 "LB"))
            (progn
              (entmod (append (entget ent)
                              (list (cons 7 st)
                                    (cons 8 (getvar "clayer")))))
              (entupd ent)
              (princ (strcat "\n已插入: " (@text:str word)))
              ent)
            nil)
      (progn (princ "@text:ai-text-lib: 缺少词或插入点") nil))))

(defun @text:text-lib (/ name file words w i n pt)
  "词库输入：从词库选词，在指定点插入文字。
  内置词库：floor（楼层名称）、room（房间名称），
  也可输入外部词库文件路径（UTF-8，一行一词）。
  返回 nil。"
  "nil"
  (setq name (getstring "\n词库 (floor/room 或词库文件路径，回车取消): "))
  (if (/= "" name)
      (progn
        (cond
          ((wcmatch (strcase name) "*FLOOR*")
           (setq file (@text:word-lib-path "floor.txt")))
          ((wcmatch (strcase name) "*ROOM*")
           (setq file (@text:word-lib-path "room.txt")))
          (t
           (setq file (findfile name))))
        (if file
            (progn
              (setq words (@text:load-word-lib file))
              (if (null words)
                  (princ (strcat "\n词库无有效词条: " file))
                  (progn
                    (princ (strcat "\n词表 (共 " (itoa (length words)) " 词):"))
                    (setq i 1)
                    (foreach w words
                      (princ (strcat "\n  " (itoa i) ". " w))
                      (setq i (1+ i)))
                    (if (and (setq n (getint (strcat "\n词编号 <1-"
                                                     (itoa (length words))
                                                     ">: ")))
                             (> n 0) (<= n (length words)))
                        (if (setq pt (getpoint "\n插入点: "))
                            (@text:ai-text-lib (nth (1- n) words) pt nil nil)
                            (princ "\n取消。"))
                        (princ "\n编号无效。"))))
              )
            (princ (strcat "\n词库文件不存在: " name))))
      (princ "\n取消。"))
  (princ))

;; ============ 多文件查找替换 ============

(defun @text:find-in-doc (doc findstr repl / counts)
  "在指定文档中查找替换文字（TEXT/MTEXT/ATTRIB）。
  doc: VLA 文档对象；findstr: 查找串；repl: 替换串 (空=删除)。
  返回替换的文字数量；无匹配返回 0。"
  "number"
  (if (and doc findstr (/= "" findstr))
      (progn
        (setq counts
              (@text:find-multi-in-doc
               doc (list (cons findstr (if repl repl ""))) nil))
        (if counts (@text:counts-total counts) 0))
      0))

(defun @text:ai-find (findstr repl files / res)
  "多文件查找替换（AI 入口，无交互，仅处理当前活动图纸）。
  findstr: 查找串（区分大小写，不能为空）；repl: 替换串 (nil/空=删除)；
  files: 文件名过滤列表（不区分大小写，支持通配符，匹配完整路径），
  nil=当前图纸；当前图纸不在过滤列表时返回 nil。
  返回 (文件名 . 替换数量) 列表，无匹配返回 nil。
  其他已打开图纸需切换为当前图纸后分别执行。
  示例: (@text:ai-find \"甲\" \"A\" nil)"
  "list 或 nil"
  "(@text:ai-find \"甲\" \"A\" nil)"
  (if (or (null findstr) (= "" findstr))
      (progn (princ "@text:ai-find: 查找串不能为空") nil)
      (progn
        (setq res (@text:ai-find-multi
                   (list (cons findstr (if repl repl ""))) files nil))
        (if res
            (mapcar
             (function
              (lambda (x)
                (cons (car x) (@text:counts-total (cadr x)))))
             res)
            nil))))

(defun @text:find (/ findstr repl f)
  "多文件查找替换：在当前打开的图纸中批量查找替换文字内容。
  返回 nil。"
  "nil"
  (if (setq findstr (getstring "\n查找串: "))
      (progn
        (setq repl (getstring "\n替换串 (回车删除): "))
        (setq f (getstring "\n文件过滤 (回车=全部打开图纸，如 *.dwg): "))
        (if (@text:ai-find findstr (if (= "" repl) nil repl)
                                (if (= "" f) nil (list f)))
            (princ "\n完成，明细见上方输出。")
            (princ "\n未找到。"))
      )
      (princ "\n取消。"))
  (princ))

;; ============ 多字符串查找替换 ============

(defun @text:replace-pairs (str pairs / res counts i n found p old new)
  "多组查找替换：单遍扫描，按最先出现的匹配替换，替换后跳过替换文本。
  str: 原字符串（区分大小写）；pairs: ((\"旧\" . \"新\") ...)，空查找串忽略。
  返回 (新字符串 . 计数表)，计数表为 ((\"旧\" . 次数) ...)；
  str 为空或 pairs 无效时返回 (原串 . nil)。"
  "(string . list)"
  "示例: (@text:replace-pairs \"甲乙\" '((\"甲\" . \"A\") (\"乙\" . \"B\")))
         => (\"AB\" ((\"甲\" . 1) (\"乙\" . 1)))"
  (if (or (null str) (= "" str) (null pairs))
      (list (if str str "") nil)
      (progn
        (setq counts nil)
        (foreach p pairs
          (setq old (@text:str (car p)))
          (if (/= "" old)
              (setq counts (cons (cons old 0) counts))))
        (setq counts (reverse counts))
        (if (null counts)
            (list str nil)
            (progn
              (setq res "" i 1 n (strlen str) found nil)
              (while (<= i n)
                (setq found nil)
                (foreach p pairs
                  (if (null found)
                      (progn
                        (setq old (@text:str (car p)))
                        (if (and (/= "" old)
                                 (<= (+ i (strlen old) -1) n)
                                 (= old (substr str i (strlen old))))
                            (setq found p)))))
                (if found
                    (progn
                      (setq old (@text:str (car found)))
                      (setq res (strcat res (@text:str (cdr found))))
                      (setq counts
                            (mapcar
                             (function
                              (lambda (x)
                                (if (= (car x) old)
                                    (cons old (1+ (cdr x)))
                                    x)))
                             counts))
                      (setq i (+ i (strlen old))))
                    (progn
                      (setq res (strcat res (substr str i 1)))
                      (setq i (1+ i)))))
              (cons res counts))))))

(defun @text:counts-total (counts / n x)
  "统计替换计数表中的总次数。
  返回整数。"
  "integer"
  "示例: (@text:counts-total '((\"A\" . 2) (\"B\" . 1))) => 3"
  (setq n 0)
  (foreach x counts
    (setq n (+ n (cdr x))))
  n)

(defun @text:merge-counts (a b / res x)
  "合并两个替换计数表（键相同则次数相加）。
  返回新的计数表。"
  "list"
  "示例: (@text:merge-counts '((\"A\" . 1)) '((\"A\" . 2))) => ((\"A\" . 3))"
  (setq res a)
  (foreach x b
    (setq res
          (mapcar
           (function
            (lambda (y)
              (if (= (car y) (car x))
                  (cons (car y) (+ (cdr y) (cdr x)))
                  y)))
           res)))
  res)

(defun @text:find-multi-in-doc (doc pairs dry-run / ss n i e content r new counts)
  "在当前活动文档中执行多组查找替换（TEXT/MTEXT/ATTRIB）。
  doc: 活动文档对象（仅用于确认文档有效）；pairs: 查找替换对；
  dry-run: T 只统计不修改。
  返回计数表，无匹配返回 nil。"
  "list 或 nil"
  "示例: (@text:find-multi-in-doc (vla-get-activedocument (vlax-get-acad-object))
          '((\"A\" . \"B\")) t)"
  (if (and doc pairs)
      (progn
        (if (not dry-run) (command "_.UNDO" "Begin"))
        (setq counts nil)
        (if (setq ss (ssget "X" '((0 . "TEXT,MTEXT,ATTRIB,TCH_TEXT"))))
            (progn
              (setq n (sslength ss) i 0)
              (while (< i n)
                (setq e (ssname ss i))
                (if (setq content (@text:entity-content e))
                    (progn
                      (setq r (@text:replace-pairs content pairs))
                      (setq new (car r))
                      (if (/= new content)
                          (progn
                            (if (null counts)
                                (setq counts (cdr r))
                                (setq counts (@text:merge-counts counts (cdr r))))
                            (if (not dry-run) (@text:set-content e new))))))
                (setq i (1+ i)))))
        (if (not dry-run) (command "_.UNDO" "End"))
        (if (and counts (> (@text:counts-total counts) 0)) counts nil))
      nil))

(defun @text:ai-find-multi (pairs files dry-run / d name n res clean f matched)
  "多组查找替换（AI 入口，无交互，仅处理当前活动图纸）。
  pairs: ((\"旧\" . \"新\") ...)，一次执行多组映射，按最先出现的匹配替换，
  替换后跳过替换文本，防止级联；files: 文件名过滤列表（不区分大小写，
  支持通配符，匹配完整路径），nil=当前图纸；dry-run: T 只统计不修改。
  CAD 的文档切换在脚本中无法同步完成，因此只处理当前图纸；其他已打开
  图纸需切换后分别执行。
  返回 ((文件名 ((\"旧\" . 次数) ...)) ...)，无匹配返回 nil。"
  "list 或 nil"
  "示例: (@text:ai-find-multi '((\"甲\" . \"A\") (\"乙\" . \"B\")) nil nil)"
  (setq clean nil)
  (foreach p pairs
    (if (and p (/= "" (@text:str (car p))))
        (setq clean (cons p clean))))
  (setq clean (reverse clean))
  (if (null clean)
      (progn (princ "@text:ai-find-multi: 没有有效的查找替换对") nil)
      (progn
        (setq d (vla-get-activedocument (vlax-get-acad-object)))
        (setq name (@text:str (vla-get-fullname d)))
        (setq matched (or (null files) nil))
        (if (null files)
            (setq matched t)
            (foreach f files
              (if (and (not matched)
                       (wcmatch (strcase name) (strcase (@text:str f))))
                  (setq matched t))))
        (if (not matched)
            (progn
              (princ "\n当前图纸不在文件过滤列表中。")
              nil)
            (if (setq n (@text:find-multi-in-doc d clean dry-run))
                (progn
                  (princ (strcat "\n" (vl-filename-base name) ": "
                                 (itoa (@text:counts-total n))
                                 (if dry-run " 处匹配（预演，未修改）"
                                     " 处已替换")))
                  (foreach p n
                    (if (> (cdr p) 0)
                        (princ (strcat "\n  " (car p) " -> "
                                       (itoa (cdr p)) " 处"))))
                  (setq res (list (cons (vl-filename-base name) n))))
                (progn
                  (princ "\n未找到匹配的文字。")
                  nil))))))

(defun @text:parse-pair-line (line / s p old new)
  "解析一行查找替换映射：\"查找=替换\" 或 \"查找<TAB>替换\"。
  空行、# 或 ; 开头的注释、无分隔符的行返回 nil。"
  "(string . string) 或 nil"
  "示例: (@text:parse-pair-line \"甲=A\") => (\"甲\" . \"A\")"
  (if line
      (progn
        (setq s (@text:trim (vl-string-translate "\r" "" line)))
        (if (or (= "" s)
                (= "#" (substr s 1 1))
                (= ";" (substr s 1 1)))
            nil
            (progn
              (setq p (vl-string-search "=" s))
              (if (null p) (setq p (vl-string-search "\t" s)))
              (if p
                  (progn
                    (setq old (substr s 1 p))
                    (setq new (substr s (+ p 2)))
                    (if (/= "" old) (cons old new) nil))
                  nil))))
      nil))

(defun @text:load-pair-file (file / contents res line p)
  "读取 UTF-8 映射文件（每行 查找=替换 或 查找<TAB>替换）。
  返回 pairs 列表，文件不可读返回 nil。"
  "list 或 nil"
  "示例: (@text:load-pair-file \"d:/pairs.txt\")"
  (if (setq contents (@::get-file-contents file))
      (progn
        (setq res nil)
        (foreach line (@::string-to-list contents "\n")
          (if (setq p (@text:parse-pair-line line))
              (setq res (cons p res))))
        (reverse res))
      nil))

(defun @text:find-multi (/ file pairs line p dry)
  "多字符串查找替换：从映射文件或命令行输入多组 查找=替换，一次执行。
  映射文件每行 \"查找=替换\" 或 \"查找<TAB>替换\"，跳过空行和 #/; 注释。
  执行前询问是否只预演。返回 nil。"
  "nil"
  (setq file (getfiled "选择映射文件 (取消则手工输入)" (getvar "dwgprefix")
                       "文本文件 (*.txt;*.csv)|*.txt;*.csv|所有文件 (*.*)|*.*||" 0))
  (if file
      (setq pairs (@text:load-pair-file file))
      (progn
        (setq pairs nil)
        (setq line (getstring t "\n查找=替换 (回车结束): "))
        (while (and line (/= "" line))
          (if (setq p (@text:parse-pair-line line))
              (setq pairs (append pairs (list p))))
          (setq line (getstring t "\n查找=替换 (回车结束): ")))))
  (if pairs
      (progn
        (setq dry (= "Y" (getkword "\n只预演? [是(Y)/否(N)] <N>: ")))
        (if (@text:ai-find-multi pairs nil dry)
            (princ "\n完成，明细见上方输出。")
            (princ "\n未找到。")))
      (princ "\n没有有效的查找替换对。"))
  (princ))

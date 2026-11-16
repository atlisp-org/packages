;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This file was created by @lisp DEV-tools
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; define a first config item  'pdftk:first for package pdftk 's configitem first 
(@:define-config 'pdftk:stamp "D:\\Design\\standard\\stamp.pdf" "用于加为戳记的pdf文件")
(@:define-config 'pdftk:background "D:\\Design\\standard\\background.pdf" "用于作为水印的pdf文件。被加水印的PDF文件须为透明背景。")
(@:define-config 'pdftk:pre-folder "D:\\" "选择pdf文件路径时，最后一次操作的文件位置。")
(if (null (findfile (@:get-config 'pdftk:stamp)))
    (@::mkdir (@::path (vl-filename-directory(@:get-config 'pdftk:stamp)))))
;; (@:get-config 'pdftk:first) 
;; (@:set-config 'pdftk:first  "New Value")
;; Add menu in @lisp panel
(@::add-menus '("PDF相关"
	       ("PDF设置" "(pdftk:setup)" )
	       ("合并PDF" "(pdftk:menu-merge)" )
	       ("有序合并PDF" "(pdftk:menu-merge-files)" )
	       ("按页提取PDF" "(pdftk:menu-extract)" )
	       ("旋转PDF页面" "(pdftk:menu-rotate)" )
	       ("拆分PDF" "(pdftk:menu-burst)" )
	       ("PDF加戳记" "(pdftk:menu-stamp)" )
	       ("批量加戳记" "(pdftk:menu-batch-stamp)" )
	       ("PDF加水印" "(pdftk:menu-background)")
	       ("批量加水印" "(pdftk:menu-batch-background)")
	       ("解密PDF" "(pdftk:menu-decrypt)" )
	       ("加密PDF" "(pdftk:menu-encrypt)" )
	       ))
(or @:enable-start
    (@:check-pgp)
    (@:patch-pgp) 
    )
(defun pdftk:setup (/ res)
  "pdf tools"
  (setq res 
	(ui:input "配置信息"
		  (mapcar '(lambda (x) (list (strcase (vl-symbol-name (car x)) T)(cadr x)(cddr x)))
			  (vl-remove-if '(lambda (x) (not (wcmatch (vl-symbol-name (car x)) "PDFTK:*")))
					(if @:*config.db*
					    @:*config.db* (@:load-config))))))
  (foreach res% res
   	   (@:set-config (read (car res%)) (cdr res%)))
  )
(defun pdftk:download (/ app)
  (setq app "bin\\pdftk.exe")
  (if (null (findfile (strcat @:*prefix* "bin\\iconv.exe")))
      (@::down-and-unzip "archives/iconv.zip" "bin"))
  (if (null (findfile (strcat @:*prefix* app)))
      ;; 下载压缩包
      (@::down-and-unzip "archives/pdftk.zip" "bin"))
  (if (null (findfile "packages\\pdftk\\background.pdf"))
      (@::down-pkg-file (@:uri)"pdftk/background.pdf" "stable"))
  (if (null (findfile "packages\\pdftk\\stamp.pdf"))
      (@::down-pkg-file (@:uri)"pdftk/stamp.pdf" "stable"))
  )

(defun pdftk:menu-merge (/ folder)
  (@::prompt "合并选择的文件夹下的所有pdf,到父级目录，并打开该目录。")
  (if (setq folder (system:get-folder "请选择要合并的PDF文件夹"))
      (progn
	(@:set-config 'pdftk:pre-folder (system:dir folder))
	(pdftk:merge folder)
	(system:explorer (strcat folder "\\..\\" )))))
(defun pdftk:merge (folder / app files filetmp filename-bk fp-bookmark file-bk file-bk-utf8)
  "将参数folder 文件夹下的 pdf 文件合并成一个文件。合并后的文件名为 `文件夹-merge-all.pdf' "
  ""
  "(pdftk:merge \"D:\\Output\\A项目\")"
  (setq app "bin\\pdftk.exe")
  (pdftk:download)
  (if (and (findfile app)
	   folder
	   (vl-directory-files folder "*.pdf" 1))
      (progn
	;;(@:patch-pgp-shell)
	(setq files "*.pdf")
	(setq filetmp "merge-tmp.pdf")
	(setq filename-bk "merge-all.pdf")
	(setvar "cmdecho" 0)
	;;创建标签文件。
	(setq fp-bookmark (open (strcat folder "\\bk.txt")"w"))
	(setq i 0)
	(foreach bk% (vl-directory-files folder "*.pdf" 1)
		 (write-line "BookmarkBegin" fp-bookmark)
		 (write-line (strcat "BookmarkTitle: "
				     (vl-filename-base bk%))
			     fp-bookmark)
		 (write-line "BookmarkLevel: 1" fp-bookmark)
		 (write-line (strcat "BookmarkPageNumber: "
				     (itoa (setq i (1+ i))))
			     fp-bookmark))
	(close fp-bookmark)
	;; 转码
	(setq file-bk (strcat folder "\\bk.txt"))
	(setq file-bk-utf8 (strcat folder "\\bk-utf8.txt"))
	(command "shell-bg"
		 (strcat  @:*prefix* "bin\\iconv.exe -f gb2312 -t utf-8 \""
			  file-bk "\" >> \"" file-bk-utf8  "\""
			  ))
	;;(sleep 3)
	(print folder)

	(command "start-bg"
		 (strcat " /D \"" folder "\""
			 " /MIN /B  "
			 @:*prefix* app  " "
			 files " "
			 "output " filetmp
			 ))
	(while (null (findfile (strcat folder "\\" filetmp)))
	  (sleep 1))
	(if (findfile (strcat folder "\\" filetmp))
	    (progn
	      (command "start-bg"
		       (strcat  " /D \"" folder "\""
				" /MIN /B  "
				@:*prefix* app  " "
				filetmp " "
				"update_info_utf8 "
				" bk-utf8.txt "
				" output \"..\\"
				(vl-filename-base folder) "-" filename-bk "\" "
				))
	      (setq i 0)
	      (while (null (findfile (strcat folder "\\..\\"
					     (vl-filename-base folder)
					     "-" filename-bk))))
		(sleep 1))
	    )
	
	(if (findfile file-bk)(vl-file-delete file-bk))
	(if (findfile file-blk-utf8)(vl-file-delete file-bk-utf8))
	(if (findfile (strcat folder "\\" filetmp))
	    (vl-file-delete (strcat folder "\\" filetmp)))
	
	(setvar "cmdecho" 1)
	(if (findfile  (strcat folder "\\..\\"))
	    (system:explorer (strcat folder "\\..\\" )))
	)
    (cond
     ((not (findfile app))
      (princ "合并PDF没有正确执行！没有发现 pdftk.exe")
      )
     (t
      (princ "合并PDF没有正确执行！")
     )
    ))
  (princ)
  )

(defun pdftk:menu-burst (/ pdf-file)
  (@::prompt "拆分选择的 pdf 文件，并打开文件所在目录。")
  (if (setq pdf-file  (getfiled "请选择要拆分的PDF文件" (@:get-config 'pdftk:pre-folder) "pdf" 8))
      (progn
	(@:set-config 'pdftk:pre-folder (system:dir (vl-filename-directory pdf-file )))
	(pdftk:burst pdf-file)
	(system:explorer (vl-filename-directory pdf-file)))))
(defun pdftk:burst (pdf-filename / app )
  "拆分 pdf 文件为单页文件"
  (setq app "bin\\pdftk.exe")
  (pdftk:download)
  (if (and (findfile app)
	   (= 'str (type-of pdf-filename))
	   (findfile pdf-filename))
      (progn
	(setvar "cmdecho" 0)
	(command
	 "start-bg"
	 (strcat " /D \"" (vl-filename-directory pdf-filename) "\""
		 " /MIN /B  "
		 @:*prefix* app
		 " \"" pdf-filename "\" "
		 "burst " 
		 ))
	(setvar "cmdecho" 1)
	))
  (princ)
  )

(defun pdftk:menu-encrypt (/ filename pw permission permissions)
  (@::prompt "选择一个 pdf 文件,设置所有者密码和用户密码，并打开文件所在目录。")
  (setq permission '(("Printing"  nil "高质量打印")
		     ("DegradedPrinting" nil "低质量打印")
		     ("ModifyContents" nil "编辑内容,同时允许 Assembly.")
		     ("Assembly" nil "组装")
		     ("CopyContents" nil "复制内容，同时允许 ScreenReaders")
		     ("ScreenReaders" nil "屏幕阅读器")
		     ("ModifyAnnotations" nil "编辑注释，同时允许 FillIn")
		     ("FillIn" nil "?填充?")
		     ("AllFeatures" nil "以上所有.")))

  (if (setq filename (getfiled "请选择要加密的PDF文件" (@:get-config 'pdftk:pre-folder) "pdf" 8))
      (progn
	(@:set-config 'pdftk:pre-folder (system:dir (vl-filename-directory filename )))
	(setq pw (ui:input "请输入密码用于加密PDF:"
			   '(("所有者密码:" "" "请输入所有者密码" T)
			     ("所有者密码2:" "" "再次输入以确认" T)
			     ("用户密码:"  "" "请输入使用者密码" T)
			     ("用户密码2:" "" "再次输入以确认" T))))
	(setq permissions
	      (mapcar '(lambda (x) (car (string:to-list x ": ")))
		      (ui:select-multi "请选择用户权限:" (mapcar '(lambda (x) (strcat (car x) ": " (last x))) permission))))
	(if (null permissions)
	    (setq permissions '("")))
	
	(while (and pw
		    (or 
		     (not (eq (cdr (assoc "所有者密码:" pw))(cdr (assoc "所有者密码2:" pw))))
		     (not (eq (cdr (assoc "用户密码:" pw))(cdr (assoc "用户密码2:" pw))))))
	  (alert "请注意所有者或用户的两次输入必须相同。所有者和用户的密码可以不同。")
	  (setq pw (ui:input "请输入密码用于加密PDF:"
			     '(("所有者密码:" "" "请输入所有者密码" T)
			       ("所有者密码2:" "" "再次输入以确认" T)
			       ("用户密码:"  "" "请输入使用者密码" T)
			       ("用户密码2:" "" "再次输入以确认" T))))
	  )
	(if pw
	    (progn
	      (pdftk:encrypt filename (cdr (assoc "所有者密码:" pw)) (cdr (assoc "用户密码:" pw)) permissions)
	      (system:explorer (vl-filename-directory filename)))
	  ))))

(defun pdftk:encrypt (filename owner-pw user-pw permissions / app)
  "为 pdf 文件设置密码及用户权限。"
  ;; 可执行文件路径
  (setq app "bin\\pdftk.exe")
  (pdftk:download)
  ;;(setq files (vl-directory-files (system:get-folder) "*.pdf"))
  (if (= 'str (type permissions))
      (setq permissions (list permissions)))
  (if (findfile app)
      (progn
	(setvar "cmdecho" 0)
	(command "start-bg"
		 (strcat " /D \"" (vl-filename-directory filename) "\""
			 " /MIN /B  "
			 @:*prefix* app  " \""
			 filename "\" "
			 "output \""
			 (strcat (vl-filename-directory filename) "\\"
				 (vl-filename-base filename) "-加密.pdf\" ")
			 "owner_pw \"" owner-pw  "\" "
			 "user_pw \"" user-pw "\" "
			 "allow " (string:from-lst permissions " ") " "
			 ))
	(setvar "cmdecho" 1)
	))
  (princ)
  )

(defun pdftk:menu-decrypt (/ pdf-file)
  (@::prompt "选择一个 pdf 文件,去除所有者密码，并打开文件所在目录。")
  (if (setq pdf-file (getfiled "请选择要解密的PDF文件" (@:get-config 'pdftk:pre-folder) "pdf" 8))
      (progn
	(@:set-config 'pdftk:pre-folder (system:dir (vl-filename-directory pdf-file )))
	(pdftk:decrypt
	 pdf-file
	 (cdr (assoc "所有者密码:"
		     (ui:input "请输入密码用于解密PDF:"
			       '(("所有者密码:" "" "请输入所有者密码" T))))))
	(system:explorer (vl-filename-directory filename))
	)))

(defun pdftk:decrypt (filename owner-pw / app )
  ;; 可执行文件路径
  (setq app "bin\\pdftk.exe")
  (pdftk:download)
  (if (and (findfile app)
	   owner-pw)
      (progn
	(setvar "cmdecho" 0)
	(command "start-bg"
		 (strcat " /D \"" (vl-filename-directory filename) "\""
			 " /MIN /B  "
			 @:*prefix* app  " \""
			 filename "\" "
			 "input_pw \"" owner-pw"\" "
			 "output \""
			 (strcat (vl-filename-directory filename) "\\"
				 (vl-filename-base filename) "-解密.pdf\" ")
			 ))
	(setvar "cmdecho" 1)
	))
  (princ)
  )
(defun pdftk:menu-stamp (/ filename)
  (@::prompt "选择一个文件，给该文件加上戳记，戳记文件在pdf设置中进行设置。")
  (if (setq filename (getfiled "请选择要加戳记的PDF文件" (@:get-config 'pdftk:pre-folder) "pdf" 8))
      (progn
	(@:set-config  'pdftk:pre-folder(system:dir (vl-filename-directory filename)))
	(pdftk:stamp filename)
	(system:explorer (vl-filename-directory filename)))))
(defun pdftk:ai-batch-stamp (folder / files ok fail f full out)
  "AI 入口：给 folder 下所有 PDF 加戳记（顺序执行）。
跳过 *-stamp.pdf / *-background.pdf；返回 ((成功...) (失败 (文件 . 原因)...))。"
  "((成功...) (失败...))"
  "示例: (pdftk:ai-batch-stamp \"D:/PDF\")"
  (if (not (and (= (type folder) 'STR) (findfile folder)))
      (progn (princ "\npdftk:ai-batch-stamp: 文件夹不存在。") nil)
      (progn
        (setq files (vl-directory-files folder "*.pdf" 1))
        (setq ok nil fail nil)
        (foreach f files
          (setq full (strcat (system:dir folder) f))
          (if (or (pdftk:ends-with f "-stamp.pdf")
                  (pdftk:ends-with f "-background.pdf")
                  (not (> (vl-file-size full) 0)))
              nil
              (progn
                (setq out (pdftk:stamp-to full nil))
                (if out
                    (setq ok (cons out ok))
                    (setq fail (cons (cons full "处理失败或超时") fail))))))
        (princ (strcat "\n批量戳记：成功 " (itoa (length ok))
                       " 个，失败 " (itoa (length fail)) " 个。"))
        (list (reverse ok) (reverse fail)))))

(defun pdftk:menu-batch-stamp (/ pathname res oks fails)
  (@::prompt "选择一个文件夹，给该文件夹下的pdf文件加上戳记，戳记文件在pdf设置中进行设置。")
  (if (setq pathname (system:get-folder "请选择要加戳记的PDF文件夹"))
      (progn
        (@:set-config 'pdftk:pre-folder (system:dir pathname))
        (setq res (pdftk:ai-batch-stamp pathname))
        (setq oks (car res) fails (cadr res))
        (princ (strcat "\n戳记完成：成功 " (itoa (length oks))
                       " 个，失败 " (itoa (length fails)) " 个。"))
        (foreach f fails
          (princ (strcat "\n  失败: " (car f) " - " (cdr f))))
        (if oks (system:explorer (system:dir pathname)))
        res)))


(defun pdftk:stamp-to (filename out-file / app stamp out cmd)
  "给单个 PDF 加戳记并同步等待输出；返回输出路径，失败 nil。"
  "输出路径或 nil"
  "示例: (pdftk:stamp-to \"D:/a.pdf\" nil)"
  (setq app "bin\\pdftk.exe")
  (pdftk:download)
  (setq stamp (@:get-config 'pdftk:stamp))
  (if (null (findfile stamp))
      (progn
        (vl-file-copy (strcat (@:package-path "pdftk") "stamp.pdf") stamp)
        (sleep 2)))
  (cond
    ((not (pdftk:tools-ok))
     (princ "\npdftk:stamp-to: 没有找到 pdftk.exe。") nil)
    ((not (pdftk:pdf-file-p filename))
     (princ "\npdftk:stamp-to: 输入不是有效的 PDF 文件。") nil)
    ((or (null stamp) (= stamp "") (not (findfile stamp)))
     (princ "\npdftk:stamp-to: 没有可用的戳记文件，请先在 PDF设置 中配置。") nil)
    (T
     (if (null out-file)
         (setq out-file (strcat (vl-filename-directory filename) "\\"
                               (vl-filename-base filename) "-stamp.pdf")))
     (if (or (not (pdftk:pdf-path-p out-file))
             (equal (strcase out-file) (strcase filename)))
         (progn (princ "\npdftk:stamp-to: 输出路径不合法。") nil)
         (progn
           (if (findfile out-file) (vl-file-delete out-file))
           (setq cmd (strcat "\"" filename "\" stamp \"" stamp "\""
                             " output \"" out-file "\""))
           (pdftk:run-wait cmd out-file 120))))))

(defun pdftk:stamp (filename / out)
  "给单个 PDF 加戳记，返回输出路径；失败 nil。"
  "输出路径或 nil"
  "示例: (pdftk:stamp \"D:/a.pdf\")"
  (setq out (pdftk:stamp-to filename nil))
  out)


(defun pdftk:menu-background (/ filename)
  (@::prompt "选择一个文件，给该文件加上水印，水印文件在pdf设置中进行设置。所选的 pdf 文件必须为透明背景才有效果。")
  (if (setq filename  (getfiled "请选择要加水印的PDF文件" (@:get-config 'pdftk:pre-folder) "pdf" 8))
      (progn
	(@:set-config  'pdftk:pre-folder (system:dir (vl-filename-directory filename)))
	(pdftk:background filename)
	(system:explorer (vl-filename-directory filename))
	)))
(defun pdftk:menu-batch-background (/ filename)
  (@::prompt "选择一个文件夹，给该文件夹下的pdf文件加上水印，水印文件在pdf设置中进行设置。所选的 pdf 文件必须为透明背景才有效果。")
  (if (setq pathname (system:get-folder "请选择要加水印的PDF文件夹"))
      (progn
	(@:set-config  'pdftk:pre-folder (system:dir pathname))
	(setq pdfs (vl-directory-files pathname "*.pdf"))
	(foreach
	 pdf% pdfs
	 (if (null (wcmatch (strcase pdf% t) "*-background.pdf"))
	     (pdftk:background (strcat (system:dir pathname) pdf%))))
	(system:explorer (system:dir pathname))
	)))

(defun pdftk:background (filename / app)
  ;; 可执行文件路径
  (setq app "bin\\pdftk.exe")
  (pdftk:download)
  (if (null (findfile (@:get-config 'pdftk:background)))
      (progn
	(vl-file-copy (strcat (@:package-path "pdftk") "background.pdf")
		      (@:get-config 'pdftk:background))
	(sleep 2)
	))
  ;;(setq files (vl-directory-files (system:get-folder) "*.pdf"))
  (if (and (findfile app)
	   filename)
      (progn
	;;(setq folder (system:get-folder "请选择要合并的PDF文件夹"))
	;;(setq files (strcat folder  "\\*.pdf"))
	(if (/= "" (@:get-config 'pdftk:background))
	    (progn
	      (setvar "cmdecho" 0)
	      (command "start-bg"
		       (strcat " /D \"" (vl-filename-directory filename) "\""
			       " /MIN /B  "
			       @:*prefix* app  " \""
			       filename "\" "
			       "background \""(@:get-config 'pdftk:background)"\" "
			       "output \""
			       (strcat (vl-filename-directory filename) "\\"
				       (vl-filename-base filename) "-background.pdf\" ")
			       ))
	      (setvar "cmdecho" 1)
	      ))
	))
  (princ)
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 页面操作：旋转 / 按页提取 / 有序合并（0.2.11）
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun pdftk:ends-with (s suffix / n m)
  "字符串 s 是否以 suffix 结尾（大小写不敏感）。"
  "T / nil"
  "示例: (pdftk:ends-with \"a-stamp.pdf\" \"-stamp.pdf\") => T"
  (if (and (= (type s) 'STR) (= (type suffix) 'STR)
           (>= (strlen s) (strlen suffix)))
      (progn
        (setq n (strlen s) m (strlen suffix))
        (= (strcase (substr s (1+ (- n m)))) (strcase suffix)))
      nil))

(defun pdftk:pdf-magic-p (path / fp s c i)
  "文件头是否为 %PDF（快速排除改名/损坏文件，避免 pdftk 白等 120 秒）。"
  "T / nil"
  "示例: (pdftk:pdf-magic-p \"D:/a.pdf\")"
  (setq fp (vl-catch-all-apply 'open (list path "r")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      nil
      (progn
        (setq s "" i 0)
        (while (and (< i 4) (setq c (read-char fp)))
          (setq s (strcat s (chr c)) i (1+ i)))
        (close fp)
        (= s "%PDF"))))

(defun pdftk:pdf-file-p (path)
  "路径存在、是 .pdf、不含双引号且文件头为 %PDF 时返回 T。"
  "T / nil"
  "示例: (pdftk:pdf-file-p \"D:/a.pdf\")"
  (and (= (type path) 'STR)
       (findfile path)
       (pdftk:ends-with path ".pdf")
       (null (vl-string-search "\"" path))
       (pdftk:pdf-magic-p path)))

(defun pdftk:pdf-path-p (path)
  "输出路径预检：字符串、.pdf 结尾、不含双引号（不要求文件已存在）。"
  "T / nil"
  "示例: (pdftk:pdf-path-p \"D:/out.pdf\")"
  (and (= (type path) 'STR)
       (> (strlen path) 4)
       (pdftk:ends-with path ".pdf")
       (null (vl-string-search "\"" path))))

(defun pdftk:digits-p (s / n i ch ok)
  "字符串是否全为数字。"
  "T / nil"
  "示例: (pdftk:digits-p \"12\") => T"
  (if (not (= (type s) 'STR))
      nil
      (progn
        (setq n (strlen s) i 1 ok (> n 0))
        (while (and ok (<= i n))
          (setq ch (substr s i 1))
          (if (not (member ch '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9")))
              (setq ok nil))
          (setq i (1+ i)))
        ok)))

(defun pdftk:num-or-end-p (s)
  "页码项是否为数字或 end。"
  "T / nil"
  "示例: (pdftk:num-or-end-p \"end\") => T"
  (or (= (strcase s T) "end") (pdftk:digits-p s)))

(defun pdftk:page-token-p (tok / pos)
  "单个页码范围（如 1、3-5、end、2-end）是否合法。"
  "T / nil"
  "示例: (pdftk:page-token-p \"2-end\") => T"
  (setq pos (vl-string-search "-" tok))
  (cond
    ((null pos) (pdftk:num-or-end-p tok))
    (T (and (pdftk:num-or-end-p (substr tok 1 pos))
            (pdftk:num-or-end-p (substr tok (+ pos 2)))))))

(defun pdftk:page-spec-p (spec / toks ok)
  "页码范围是否合法：只允许数字、-、, 与 end，拒绝空格/引号/; & | > < % $ 等。
非法时返回 nil 并打印原因；调用方必须先用它校验，再拼命令行。"
  "T / nil"
  "示例: (pdftk:page-spec-p \"1-3,5,8-end\") => T"
  (if (or (not (= (type spec) 'STR)) (= spec ""))
      (progn (princ "\npdftk: 页码范围为空。") nil)
      (progn
        (setq toks (string:split spec ",") ok (> (length toks) 0))
        (foreach tk toks
          (if (not (pdftk:page-token-p tk)) (setq ok nil)))
        (if (not ok)
            (progn
              (princ (strcat "\npdftk: 页码范围不合法：" spec
                             "（只允许数字、-、, 与 end）"))
              nil)
            T))))

(defun pdftk:spec-plus-dir (spec dir / toks)
  "给页码范围的每一项加上方向词，如 1-3,5 + east → 1-3east 5east。"
  "字符串"
  "示例: (pdftk:spec-plus-dir \"1-3,5\" \"east\") => \"1-3east 5east\""
  (setq toks (mapcar (function (lambda (s) (strcat s dir)))
                     (string:split spec ",")))
  (string:from-lst toks " "))

(defun pdftk:unique-pdf (path / dir base i cand)
  "输出文件已存在时追加 -1、-2，不覆盖。"
  "新路径"
  "示例: (pdftk:unique-pdf \"D:/a.pdf\")"
  (if (null (findfile path))
      path
      (progn
        (setq dir (vl-filename-directory path)
              base (vl-filename-base path)
              i 1)
        (while (findfile (strcat dir "\\" base "-" (itoa i) ".pdf"))
          (setq i (1+ i)))
        (strcat dir "\\" base "-" (itoa i) ".pdf"))))

(defun pdftk:out-path (pdf suffix / dir base)
  "默认输出路径：同目录 <原名><suffix>.pdf，重名自动加序号。"
  "路径"
  "示例: (pdftk:out-path \"D:/a.pdf\" \"-rot90\")"
  (setq dir (vl-filename-directory pdf)
        base (vl-filename-base pdf))
  (pdftk:unique-pdf (strcat dir "\\" base suffix ".pdf")))

(defun pdftk:run-wait (args out-file timeout / n res exe)
  "启动 pdftk 并轮询等待输出文件生成；超时删除残留并返回 nil。
优先 startapp（同步拿到进程号），不可用时回退 start-bg。"
  "输出路径或 nil"
  "示例: (pdftk:run-wait \"\"D:/a.pdf\" burst output \"D:/a-%d.pdf\"\" \"D:/a-1.pdf\" 120)"
  (setq exe (strcat @:*prefix* "bin\\pdftk.exe"))
  (if startapp
      (setq res (vl-catch-all-apply 'startapp (list exe args)))
      (setq res (vl-catch-all-apply
                 'command
                 (list "start-bg" (strcat " /MIN /B  " exe " " args)))))
  (if (vl-catch-all-error-p res)
      (progn
        (princ (strcat "\npdftk: 启动失败 - " (vl-catch-all-error-message res)))
        nil)
      (progn
        (setq n 0)
        (while (and (< n timeout)
                    (not (and (findfile out-file) (> (vl-file-size out-file) 0))))
          (sleep 1)
          (setq n (1+ n)))
        (if (and (findfile out-file) (> (vl-file-size out-file) 0))
            out-file
            (progn
              (if (findfile out-file) (vl-file-delete out-file))
              (princ (strcat "\npdftk: 超时或未生成输出 - " out-file))
              nil)))))

(defun pdftk:tools-ok ( / app n)
  "确保 pdftk.exe 存在（需要时下载，解压是异步的，最多等 20 秒）。"
  "T / nil"
  "示例: (pdftk:tools-ok)"
  (setq app "bin\\pdftk.exe")
  (pdftk:download)
  (setq n 0)
  (while (and (< n 20) (null (findfile (strcat @:*prefix* app))))
    (sleep 1)
    (setq n (1+ n)))
  (if (findfile (strcat @:*prefix* app)) T nil))

(defun pdftk:rotate (pdf pages angle out-file / app dirw out cmd)
  "旋转 PDF 指定页面。angle 只接受 90/180/270；pages 缺省 1-end。
输出已存在时自动追加 -1、-2；返回输出路径，失败 nil。"
  "输出路径或 nil"
  "示例: (pdftk:rotate \"D:/a.pdf\" \"1-3,5\" 90 nil)"
  (cond
    ((not (pdftk:pdf-file-p pdf))
     (princ "\npdftk:rotate: 输入不是有效的 PDF 文件。") nil)
    ((not (pdftk:tools-ok))
     (princ "\npdftk:rotate: 没有找到 pdftk.exe。") nil)
    (T
     (if (or (null pages) (= pages "")) (setq pages "1-end"))
     (setq dirw (cdr (assoc angle '((90 . "east") (180 . "south") (270 . "west")))))
     (cond
       ((null dirw)
        (princ "\npdftk:rotate: 角度只支持 90/180/270。") nil)
       ((not (pdftk:page-spec-p pages)) nil)
       (T
        (if (null out-file)
            (setq out-file (pdftk:out-path pdf (strcat "-rot" (itoa angle)))))
        (if (or (not (pdftk:pdf-path-p out-file))
                (equal (strcase out-file) (strcase pdf)))
            (progn (princ "\npdftk:rotate: 输出路径不合法。") nil)
            (progn
              (if (findfile out-file) (vl-file-delete out-file))
              (setq cmd (strcat "\"" pdf "\" rotate "
                                (pdftk:spec-plus-dir pages dirw)
                                " output \"" out-file "\""))
              (pdftk:run-wait cmd out-file 120))))))))

(defun pdftk:extract (pdf pages out-file / app out cmd)
  "按页码范围提取 PDF 页面；pages 缺省 1-end。
返回输出路径，失败 nil。"
  "输出路径或 nil"
  "示例: (pdftk:extract \"D:/a.pdf\" \"2-4\" nil)"
  (cond
    ((not (pdftk:pdf-file-p pdf))
     (princ "\npdftk:extract: 输入不是有效的 PDF 文件。") nil)
    ((not (pdftk:tools-ok))
     (princ "\npdftk:extract: 没有找到 pdftk.exe。") nil)
    (T
     (if (or (null pages) (= pages "")) (setq pages "1-end"))
     (if (not (pdftk:page-spec-p pages))
         nil
         (progn
           (if (null out-file) (setq out-file (pdftk:out-path pdf "-pages")))
           (if (or (not (pdftk:pdf-path-p out-file))
                   (equal (strcase out-file) (strcase pdf)))
               (progn (princ "\npdftk:extract: 输出路径不合法。") nil)
               (progn
                 (if (findfile out-file) (vl-file-delete out-file))
                 (setq cmd (strcat "\"" pdf "\" cat " pages
                                   " output \"" out-file "\""))
                 (pdftk:run-wait cmd out-file 120))))))))

(defun pdftk:merge-files (files out-file / bad dir cmd f)
  "按 files 的给定顺序合并 PDF。
files 为完整路径列表；out-file 缺省为首文件目录下 merge-all.pdf。
返回输出路径，失败 nil。"
  "输出路径或 nil"
  "示例: (pdftk:merge-files '(\"D:/a.pdf\" \"D:/b.pdf\") nil)"
  (setq bad nil)
  (foreach f files
    (if (not (pdftk:pdf-file-p f)) (setq bad T)))
  (cond
    ((or (null files) bad)
     (princ "\npdftk:merge-files: 文件列表为空或含无效 PDF。") nil)
    ((not (pdftk:tools-ok))
     (princ "\npdftk:merge-files: 没有找到 pdftk.exe。") nil)
    (T
     (if (null out-file)
         (setq out-file (pdftk:unique-pdf
                         (strcat (vl-filename-directory (car files))
                                 "\\merge-all.pdf"))))
     (if (not (pdftk:pdf-path-p out-file))
         (progn (princ "\npdftk:merge-files: 输出路径不合法。") nil)
         (progn
           (if (findfile out-file) (vl-file-delete out-file))
           (setq dir (vl-filename-directory (car files)))
           (setq cmd "")
           (foreach f files
             (setq cmd (strcat cmd "\"" f "\" ")))
           (setq cmd (strcat cmd "cat output \"" out-file "\""))
           (pdftk:run-wait cmd out-file 180))))))

(defun pdftk:menu-rotate ( / f pages ang out)
  "交互：选择 PDF、页码与角度后旋转。"
  "输出路径或 nil"
  "示例: (pdftk:menu-rotate)"
  (setq f (getfiled "请选择要旋转的PDF文件" (@:get-config 'pdftk:pre-folder) "pdf" 8))
  (if (null f)
      nil
      (progn
        (@:set-config 'pdftk:pre-folder (system:dir (vl-filename-directory f)))
        (setq pages (getstring T "\n页码范围 <1-end>: "))
        (if (= pages "") (setq pages "1-end"))
        (initget 1 "90 180 270")
        (setq ang (getint "\n旋转角度 [90/180/270]: "))
        (setq out (pdftk:rotate f pages ang nil))
        (if out (system:explorer (vl-filename-directory out)))
        out)))

(defun pdftk:menu-extract ( / f pages out)
  "交互：选择 PDF 与页码范围后提取。"
  "输出路径或 nil"
  "示例: (pdftk:menu-extract)"
  (setq f (getfiled "请选择要提取页面的PDF文件" (@:get-config 'pdftk:pre-folder) "pdf" 8))
  (if (null f)
      nil
      (progn
        (@:set-config 'pdftk:pre-folder (system:dir (vl-filename-directory f)))
        (setq pages (getstring T "\n页码范围 <1-end>: "))
        (if (= pages "") (setq pages "1-end"))
        (setq out (pdftk:extract f pages nil))
        (if out (system:explorer (vl-filename-directory out)))
        out)))

(defun pdftk:menu-merge-files ( / f files out)
  "交互：逐个选择 PDF（空回车结束），按选择顺序合并。"
  "输出路径或 nil"
  "示例: (pdftk:menu-merge-files)"
  (setq files nil)
  (while (setq f (getfiled "选择要合并的PDF（空回车结束）"
                           (@:get-config 'pdftk:pre-folder) "pdf" 8))
    (setq files (cons f files))
    (@:set-config 'pdftk:pre-folder (system:dir (vl-filename-directory f))))
  (if (null files)
      nil
      (progn
        (setq files (reverse files))
        (setq out (pdftk:merge-files files nil))
        (if out (system:explorer (vl-filename-directory out)))
        out)))

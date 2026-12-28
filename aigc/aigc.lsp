(in-package :autolisp)
(@:add-menus
 '("AIGC"
   ("生成内容" "(aigc:gen-content)")
   ("图纸审查" "(aigc:check-drawing)")
   ("模型管理" "(aigc:models)")
   ("提示词模板" "(aigc:prompts)")
   ("生成历史" "(aigc:history)")
   ("本地部署" "(aigc:Local-deployment)")
   ("下载模型" "(aigc:pull-models)")
   ))
(@:define-config 'aigc:current-model "qwen2.5:1.5b" "当前使用的 Ollama 模型")
(@:define-config 'aigc:prompt-review
  "你是一名建筑与结构施工图审查专家。请依据现行国家/行业标准审查用户提供的图纸信息，指出引用标准是否过期、图纸深度不足和可能漏项，使用 markdown 输出审查意见。"
  "图纸审查系统提示词模板")
(@:define-config 'aigc:prompt-summary
  "请根据用户提供的图纸或图块信息编写简洁的设计说明/图纸摘要，说明图元构成、工程量与设计要点，使用 markdown 输出。"
  "图纸摘要系统提示词模板")
(@:define-config 'aigc:prompt-translate
  "请将用户输入在中文与英文之间准确互译，保留专业术语和格式，只输出译文。"
  "翻译系统提示词模板")
(@:define-config 'aigc:prompt-gen
  "请根据以下要求生成内容，直接输出结果正文，使用 markdown 格式："
  "内容生成系统提示词模板")
(@:define-config 'aigc:history-file "" "生成历史 JSON 文件路径；为空时使用包目录下 history.json")
(@:define-config 'aigc:history-max 50 "生成历史最多保留条数")
(@:define-config 'aigc:history-show 10 "历史面板默认显示最近条数")
(if (null aigc:*models*)
    (setq aigc:*models*
	  (list "gemma3:1b"
		"gemma3:4b"
		"deepseek-r1:1.5b"
		"deepseek-r1:7b"
		"qwen2.5:0.5b"
		"qwen2.5:1.5b"
		"qwen2.5:3b"
		"qwen2.5:7b"
		"qwen2.5-coder:0.5b"
		"qwen2.5-coder:1.5b"
		"qwen2.5-coder:3b"
		"qwen2.5-coder:7b"
		"opencoder:1.5b"
		"starcoder2:3b"
		"starcoder2:7b"
		"codegemma:2b"
		"codegemma:7b"
		)))
(defun aigc:gen-content (/ req str-req req-box fontsize ent-mtext response prompt)
  (@:help "选择一个文本，根据文本的条件和要求生成内容（测试版）")
  (@:prompt "请选择一个文本:")
  (if 
    (and 
      (setq req (car (pickset:to-list (ssget ":S" '((0 . "*text"))))))
      (setq str-req (text:remove-fmt (text:get-mtext req))))
   
    (progn 
      (@:load-module 'aibot)
      (setq req-box (entity:getbox req 0))
      (setq fontsize (entity:getdxf req 40))

      (setq ent-mtext (entity:make-mtext 
                        "{\\C2;正在生成内容 .... }"
                        (polar 
                          (car req-box)
                          (* 1.5 pi)
                          fontsize)
                        fontsize
                        (* fontsize 40)
                        (* fontsize 40 3)))
      (entity:putdxf ent-mtext 62 3)
      (redraw ent-mtext)
      (setq prompt (aigc:ai-build-prompt "gen" str-req))
      (if (setq response (@:aigc prompt))
        (progn 
          (aigc:ai-history-add str-req response "gen")
          (setq response (text:from-markdown response))
          (vla-put-textstring (e2o ent-mtext) response))
        (progn 
          (@:prompt "生成内容被 中断。")
          (entdel ent-mtext))))
    )
  (princ))
(defun aigc:Local-deployment ()
  (@::help '("将LLM大语言模型部署到本地电脑上"
	     "因需要下载1G左右的安装包，首次运行需耐心等待."))
  (if (member "ollama.exe"(sys:list-process-name))
      (@::prompt"本地Ollama已在运行中。")
      (if (findfile (strcat (getenv "userprofile")"\\OllamaSetup.exe"))
	  (if (> (vl-file-size (strcat (getenv "userprofile")"\\OllamaSetup.exe"))
		 1e9)
	      (progn
		(@::prompt "安装Ollama")
		(startapp (strcat (getenv "userprofile")"\\OllamaSetup.exe"))
		)
	      (@::prompt "正在下载，请等下载完成后再试"))
	  (progn
	    (@::prompt "本地没有运行Ollama。开始下载，您可以进行其它工作，等下载完成后安装使用。")
	    ;;(@::cmd "shell" "winget install ollama.ollama"))
	    (@::down-by-powershell
	     "https://ollama.com/download/OllamaSetup.exe"
	     (strcat (getenv "userprofile")"\\OllamaSetup.exe")
	     (@::timestamp))
	    )))
  (princ)
  )
(defun aigc:pull-models (/ model)
  (@::help '("下载LLM 大语言模型"))
  (if (member "ollama.exe"(sys:list-process-name))
      (progn
	(foreach model
		 (ui:select-multi "请选择要下载的模型"
				  aigc:*models*)
		 (@::cmd "shell" (strcat "ollama pull " model))))
      (if (ui:confirm "本地没有运行Ollama,是否部署?")
	  (aigc:Local-deployment))
      ))
      
(defun aigc:check-drawing ()
  (@::prompt '("审查图纸中是否有不合规的地方，以及图纸分析"
	       "如：引用标准是否过期"
	       "如：图纸深度，是否有漏项的内容"
	       ))
  (@::prompt  "   本功能正在开发中")
  (princ)
  )

;;; ------------------------------------------------------------
;;; F5 提示词模板
;;; ------------------------------------------------------------
(defun aigc:prompt-sym (task / tsk)
  "把任务名/别名映射到提示词配置符号，未知任务返回 nil。"
  "符号或 nil"
  "(aigc:prompt-sym \"review\")"
  (setq tsk (strcase (if (stringp task) (vl-string-trim " \t" task) "")))
  (cond
    ((or (= tsk "REVIEW") (= tsk "审查")) 'aigc:prompt-review)
    ((or (= tsk "SUMMARY") (= tsk "摘要")) 'aigc:prompt-summary)
    ((or (= tsk "TRANSLATE") (= tsk "翻译")) 'aigc:prompt-translate)
    ((or (= tsk "GEN") (= tsk "GENERATE") (= tsk "生成")) 'aigc:prompt-gen)
    (t nil)))

(defun aigc:ai-prompt-template (task / sym val)
  "读取指定任务（review/summary/translate/gen，或其别名）的系统提示词模板；未知任务返回 nil。"
  "字符串或 nil"
  "(aigc:ai-prompt-template \"review\")"
  (setq sym (aigc:prompt-sym task))
  (if sym
      (progn
        (setq val (@:get-config sym))
        (if (stringp val) val ""))
      nil))

(defun aigc:ai-set-prompt-template (task template)
  "写入指定任务的系统提示词模板到配置，成功返回模板内容，失败返回 nil。"
  "字符串或 nil"
  "(aigc:ai-set-prompt-template \"summary\" \"请生成设计说明\")"
  (if (and (aigc:prompt-sym task) (stringp template) (> (strlen template) 0))
      (progn
        (@:set-config (aigc:prompt-sym task) template)
        template)
      nil))

(defun aigc:ai-build-prompt (task text / base tpl)
  "按任务读取系统提示词模板并与用户输入拼接，返回最终提示词。"
  "字符串"
  "(aigc:ai-build-prompt \"translate\" \"Hello\")"
  (setq base (if (stringp text) text ""))
  (setq tpl (aigc:ai-prompt-template task))
  (if (and (stringp tpl) (> (strlen tpl) 0))
      (if (> (strlen base) 0)
          (strcat tpl "\n" base)
          tpl)
      base))

(defun aigc:prompts (/ tasks tsk cur new)
  (@:prompt '("提示词模板管理：按任务查看/编辑系统提示词，AI 调用时自动拼接"))
  (setq tasks '("review" "summary" "translate" "gen"))
  (foreach tsk tasks
    (princ (strcat "\n[" tsk "] "
                   (aigc:preview (aigc:str-or (aigc:ai-prompt-template tsk) "") 100))))
  (setq tsk (ui:select "选择要编辑的提示词模板" tasks))
  (if tsk
      (progn
        (setq cur (aigc:str-or (aigc:ai-prompt-template tsk) ""))
        (setq new (getstring T (strcat "\n[" tsk "] 当前模板:\n" cur
                                       "\n输入新模板 <回车保持不变>: ")))
        (if (and (stringp new) (> (strlen new) 0))
            (progn
              (aigc:ai-set-prompt-template tsk new)
              (@::prompt "提示词模板已更新。"))
            (@::prompt "未修改提示词模板。"))))
  (princ))

(defun aigc:ai-ask (task text / prompt response)
  "无交互调用 AI：按任务拼接提示词模板后请求 @:aigc，自动记录历史，返回响应文本或 nil。"
  "字符串或 nil"
  "(aigc:ai-ask \"translate\" \"Hello\")"
  (if (and (stringp text) (> (strlen text) 0))
      (progn
        (if (null @:aigc) (@:load-module 'aibot))
        (setq prompt (aigc:ai-build-prompt task text))
        (setq response (@:aigc prompt))
        (if (and (stringp response) (> (strlen response) 0))
            (progn
              (aigc:ai-history-add text response (if (stringp task) task "gen"))
              response)
            nil))
      nil))

;;; ------------------------------------------------------------
;;; F6 生成历史（JSON）
;;; ------------------------------------------------------------
(defun aigc:str-or (v default)
  "若 v 为非空字符串返回 v，否则返回 default。"
  "字符串"
  "(aigc:str-or nil \"x\")"
  (if (and (stringp v) (> (strlen v) 0)) v default))

(defun aigc:preview (s n / s)
  "返回字符串单行预览，超过 n 个字符时截断并加省略号。"
  "字符串"
  "(aigc:preview \"a\\nb\" 10)"
  (if (not (stringp s)) (setq s ""))
  (setq s (vl-string-subst " " "\n" s))
  (setq s (vl-string-subst " " "\r" s))
  (if (> (strlen s) n) (strcat (substr s 1 n) "...") s))

(defun aigc:json-escape (s / i c n out)
  "转义 JSON 字符串（不含外层引号），保留中文 UTF-8。"
  "字符串"
  "(aigc:json-escape \"a\\\"b\")"
  (setq s (if (stringp s) s "")
        i 1
        out "")
  (while (<= i (strlen s))
    (setq c (substr s i 1)
          n (ascii c))
    (cond
      ((= c "\"") (setq out (strcat out "\\\"")))
      ((= c "\\") (setq out (strcat out "\\\\")))
      ((= n 8) (setq out (strcat out "\\b")))
      ((= n 9) (setq out (strcat out "\\t")))
      ((= n 10) (setq out (strcat out "\\n")))
      ((= n 12) (setq out (strcat out "\\f")))
      ((= n 13) (setq out (strcat out "\\r")))
      (t (setq out (strcat out c))))
    (setq i (1+ i)))
  out)

(defun aigc:json-alist-p (v / ok)
  "判断列表是否为字符串键关联表（可编码为 JSON 对象）。"
  "T 或 nil"
  "(aigc:json-alist-p '((\"a\" . 1)))"
  (if (null v)
      nil
      (progn
        (setq ok T)
        (foreach p v
          (if (not (and (vl-consp p) (stringp (car p))))
              (setq ok nil)))
        ok)))

(defun aigc:json-value (v / out p)
  "递归把 AutoLISP 值编码为 JSON 字符串（字符串键关联表/列表/数字/字符串/布尔）。"
  "字符串"
  "(aigc:json-value '((\"a\" . 1)))"
  (cond
    ((null v) "null")
    ((eq v 'T) "true")
    ((numberp v)
     (if (= v (fix v)) (itoa (fix v)) (rtos v 2 8)))
    ((stringp v) (strcat "\"" (aigc:json-escape v) "\""))
    ((listp v)
     (if (aigc:json-alist-p v)
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out
                               (if (= out "") "" ",")
                               "\"" (aigc:json-escape (car p)) "\":"
                               (aigc:json-value (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out
                               (if (= out "") "" ",")
                               (aigc:json-value x))))
           (strcat "[" out "]"))))
    (t (strcat "\"" (aigc:json-escape (vl-princ-to-string v)) "\""))))

(defun aigc:json-decode (str / res)
  "使用 json:* 解析 JSON 字符串为 Lisp 列表；失败返回 nil。"
  "list 或 nil"
  "(aigc:json-decode \"[{\\\"a\\\":1}]\")"
  (if (and (stringp str) (> (strlen str) 0))
      (progn
        (if (null json:parse) (vl-catch-all-apply 'require (list 'json:*)))
        (if json:parse
            (progn
              (setq res (vl-catch-all-apply 'json:parse (list str)))
              (if (vl-catch-all-error-p res) nil res))
            nil))
      nil))

(defun aigc:history-path (/ p)
  "当前生成历史 JSON 文件路径（配置为空时取包目录 history.json）。"
  "字符串"
  "(aigc:history-path)"
  (setq p (@:get-config 'aigc:history-file))
  (if (and (stringp p) (> (strlen p) 0))
      p
      (strcat (@:package-path "aigc") "history.json")))

(defun aigc:history-max (/ n)
  "生成历史最多保留条数（未配置或非法时为 50）。"
  "整数"
  "(aigc:history-max)"
  (setq n (@:get-config 'aigc:history-max))
  (if (and (numberp n) (> n 0)) (fix n) 50))

(defun aigc:history-show (/ n)
  "历史面板默认显示条数（未配置或非法时为 10）。"
  "整数"
  "(aigc:history-show)"
  (setq n (@:get-config 'aigc:history-show))
  (if (and (numberp n) (> n 0)) (fix n) 10))

(defun aigc:read-file (path / fp line lines)
  "读取文本文件内容，不存在或打开失败返回 nil。"
  "字符串或 nil"
  "(aigc:read-file \"d:/tmp/a.json\")"
  (if (and (stringp path) (findfile path))
      (progn
        (setq fp (vl-catch-all-apply 'open (list path "r")))
        (if (not (vl-catch-all-error-p fp))
            (progn
              (while (setq line (read-line fp))
                (setq lines (cons line lines)))
              (close fp)
              (if lines (apply 'strcat (reverse lines)) nil))
            nil))
      nil))

(defun aigc:write-file (path data / fp)
  "以 UTF-8 写入文本文件（不支持编码参数时回退默认编码），成功返回路径。"
  "字符串或 nil"
  "(aigc:write-file \"d:/tmp/a.json\" \"{}\")"
  (if (and (stringp path) data)
      (progn
        (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
        (if (or (null fp) (vl-catch-all-error-p fp))
            (setq fp (vl-catch-all-apply 'open (list path "w"))))
        (if (or (null fp) (vl-catch-all-error-p fp))
            nil
            (progn
              (write-line data fp)
              (close fp)
              path)))
      nil))

(defun aigc:history-entry-p (x)
  "判断 x 是否为一条合法的历史记录关联表。"
  "T 或 nil"
  "(aigc:history-entry-p '((\"time\" . \"1\") (\"result\" . \"x\")))"
  (if (listp x)
      (if (and (assoc "time" x) (assoc "result" x)) T nil)
      nil))

(defun aigc:history-load (/ path text data)
  "读取历史 JSON 文件并返回记录列表（最新在前），无记录返回 nil。"
  "list 或 nil"
  "(aigc:history-load)"
  (setq path (aigc:history-path))
  (setq text (aigc:read-file path))
  (if (and (stringp text) (> (strlen (vl-string-trim " \t\r\n" text)) 0))
      (progn
        (setq data (aigc:json-decode text))
        (if (listp data)
            (vl-remove-if-not 'aigc:history-entry-p data)
            nil))
      nil))

(defun aigc:history-save (entries / path json)
  "把历史记录列表写入历史 JSON 文件，成功返回路径。"
  "字符串或 nil"
  "(aigc:history-save nil)"
  (setq path (aigc:history-path))
  (if path
      (progn
        (setq json (aigc:json-value (if (listp entries) entries nil)))
        (aigc:write-file path json))
      nil))

(defun aigc:ai-history-add (prompt result task / entries entry limit)
  "无交互记录一条生成结果到历史 JSON（按时间倒序，超过上限自动截断），成功返回记录 alist。"
  "alist 或 nil"
  "(aigc:ai-history-add \"写一段说明\" \"生成结果\" \"gen\")"
  (if (and (stringp result) (> (strlen result) 0))
      (progn
        (if (not (stringp prompt)) (setq prompt ""))
        (if (not (stringp task)) (setq task "gen"))
        (if (= (strlen task) 0) (setq task "gen"))
        (setq entry (list (cons "time" (@::timestamp))
                          (cons "task" task)
                          (cons "prompt" prompt)
                          (cons "result" result)))
        (setq entries (cons entry (aigc:history-load)))
        (setq limit (aigc:history-max))
        (while (> (length entries) limit)
          (setq entries (reverse (cdr (reverse entries)))))
        (if (aigc:history-save entries) entry nil))
      nil))

(defun aigc:ai-history (n / entries limit)
  "无交互读取最近 N 条生成历史（最新在前），返回记录 alist 列表；无记录返回 nil。"
  "list 或 nil"
  "(aigc:ai-history 5)"
  (setq entries (aigc:history-load))
  (if entries
      (progn
        (setq limit (if (and (numberp n) (> n 0)) (fix n) (length entries)))
        (while (> (length entries) limit)
          (setq entries (reverse (cdr (reverse entries)))))
        entries)
      nil))

(defun aigc:make-result-mtext (text pt / fs mtext)
  "在 pt 处以 MTEXT 插入 markdown 结果文本，返回 ename 或 nil。"
  "ename 或 nil"
  "(aigc:make-result-mtext \"**结果**\" '(0 0 0))"
  (if (and (stringp text) pt)
      (progn
        (if (null text:from-markdown)
            (vl-catch-all-apply 'require (list 'text:*)))
        (setq fs (getvar "TEXTSIZE"))
        (if (not (and (numberp fs) (> fs 0))) (setq fs 2.5))
        (if text:from-markdown (setq text (text:from-markdown text)))
        (setq mtext (entity:make-mtext text pt fs (* fs 40) (* fs 40 3)))
        (if mtext
            (progn
              (entity:putdxf mtext 62 3)
              (redraw mtext)
              mtext)
            nil))
      nil))

(defun aigc:ai-history-insert (index pt / entries entry result)
  "无交互把第 index 条（1 起，最新为 1）历史结果以 MTEXT 插入到 pt，返回 ename 或 nil。"
  "ename 或 nil"
  "(aigc:ai-history-insert 1 '(0 0 0))"
  (setq entries (aigc:history-load))
  (if (and entries (numberp index) (>= index 1) (<= index (length entries)) pt)
      (progn
        (setq entry (nth (1- (fix index)) entries))
        (setq result (cdr (assoc "result" entry)))
        (if (stringp result)
            (aigc:make-result-mtext result pt)
            nil))
      nil))

(defun aigc:history (/ entries n i e idx pt res)
  (@:prompt '("生成结果历史" "输入序号可把对应结果重新插入到图纸（markdown 渲染为 MTEXT）"))
  (setq entries (aigc:history-load))
  (if (null entries)
      (@::prompt "暂无生成历史记录。")
      (progn
        (setq n (min (length entries) (aigc:history-show)))
        (setq i 1)
        (foreach e entries
          (if (<= i n)
              (progn
                (princ
                 (strcat "\n" (itoa i) ". ["
                         (aigc:str-or (cdr (assoc "time" e)) "") "] "
                         (aigc:str-or (cdr (assoc "task" e)) "gen") " | "
                         (aigc:preview (aigc:str-or (cdr (assoc "result" e)) "") 40)))
                (setq i (1+ i)))))
        (setq idx (getstring "\n输入序号重新插入 <回车退出>: "))
        (if (and (stringp idx) (/= idx ""))
            (progn
              (setq pt (getpoint "\n指定插入位置: "))
              (if pt
                  (if (setq res (aigc:ai-history-insert (atoi idx) pt))
                      (@::prompt (strcat "已插入历史结果序号 " idx))
                      (@::prompt "序号无效或插入失败。")))))))
  (princ))

;;; ------------------------------------------------------------
;;; F4 模型管理
;;; ------------------------------------------------------------
(defun aigc:ollama-running-p (/ procs res)
  "判断本地 Ollama 进程是否运行。"
  "T 或 nil"
  "(aigc:ollama-running-p)"
  (setq res (vl-catch-all-apply 'sys:list-process-name nil))
  (if (vl-catch-all-error-p res)
      nil
      (if (member "ollama.exe" res) T nil)))

(defun aigc:ollama-query (subcmd / tmp out)
  "执行 ollama 子命令（list/ps）并把标准输出读回字符串，失败返回 nil。"
  "字符串或 nil"
  "(aigc:ollama-query \"list\")"
  (setq tmp (vl-filename-mktemp "aigc-ollama" nil ".txt"))
  (if (null tmp)
      (if (getenv "temp")
          (setq tmp (strcat (getenv "temp") "\\aigc-ollama-" (@::timestamp) ".txt"))
          (setq tmp (strcat (@:package-path "aigc") "ollama.tmp"))))
  (if tmp
      (progn
        (if (findfile tmp) (vl-file-delete tmp))
        (@::cmd "shell" (strcat "cmd /c ollama " subcmd " > \"" tmp "\" 2>&1"))
        (setq out (aigc:read-file tmp))
        (if (findfile tmp) (vl-file-delete tmp))
        out)
      nil))

(defun aigc:first-token (line / i c out done)
  "返回一行文本按空白分隔的第一个词。"
  "字符串"
  "(aigc:first-token \"qwen2.5:1.5b  abc  1GB\")"
  (setq i 1
        out ""
        done nil)
  (while (and (<= i (strlen line)) (not done))
    (setq c (substr line i 1))
    (if (or (= c " ") (= c "\t") (= c "\r"))
        (if (> (strlen out) 0) (setq done T))
        (setq out (strcat out c)))
    (setq i (1+ i)))
  out)

(defun aigc:parse-model-names (text / res line name)
  "从 ollama list/ps 的输出文本中解析模型名列表。"
  "list 或 nil"
  "(aigc:parse-model-names \"NAME ID\\nqwen2.5:1.5b abc\")"
  (if (stringp text)
      (progn
        (foreach line (string:to-list text "\n")
          (setq name (aigc:first-token line))
          (if (and (> (strlen name) 0)
                   (/= (strcase name) "NAME")
                   (null (member name res)))
              (setq res (append res (list name)))))
        (if res res nil))
      nil))

(defun aigc:ai-current-model (/ m)
  "返回当前配置的 Ollama 模型名，未配置时返回默认模型 qwen2.5:1.5b。"
  "字符串"
  "(aigc:ai-current-model)"
  (setq m (@:get-config 'aigc:current-model))
  (if (and (stringp m) (> (strlen m) 0)) m "qwen2.5:1.5b"))

(defun aigc:ai-set-model (model)
  "设置当前 Ollama 模型（写入配置 aigc:current-model），成功返回模型名，失败返回 nil。"
  "字符串或 nil"
  "(aigc:ai-set-model \"qwen2.5:3b\")"
  (if (and (stringp model) (> (strlen model) 0))
      (progn
        (@:set-config 'aigc:current-model model)
        model)
      nil))

(defun aigc:model-size-b (model / p s i c out done)
  "从模型名中提取参数量（如 qwen2.5:1.5b -> 1.5），无法解析返回 nil。"
  "实数或 nil"
  "(aigc:model-size-b \"qwen2.5:1.5b\")"
  (if (stringp model)
      (progn
        (setq p (vl-string-search ":" model))
        (setq s (if p (substr model (+ p 2)) model))
        (setq i 1
              out ""
              done nil)
        (while (and (<= i (strlen s)) (not done))
          (setq c (substr s i 1))
          (if (or (and (>= (ascii c) 48) (<= (ascii c) 57)) (= c "."))
              (setq out (strcat out c))
              (if (> (strlen out) 0) (setq done T))))
        (if (> (strlen out) 0) (atof out) nil))
      nil))

(defun aigc:ai-model-hint (model / size)
  "根据模型名中的参数量返回显存/速度提示；model 为 nil 时使用当前模型。"
  "字符串"
  "(aigc:ai-model-hint \"qwen2.5:1.5b\")"
  (if (not (stringp model)) (setq model (aigc:ai-current-model)))
  (setq size (aigc:model-size-b model))
  (cond
    ((null size) "未知模型规模：可运行 ollama ps 查看实际显存占用")
    ((<= size 2.0) "小模型：约需 2-4GB 显存，速度快，适合摘要/翻译/简单问答")
    ((<= size 4.0) "中小模型：约需 4-6GB 显存，速度较快，适合一般生成")
    ((<= size 8.0) "中等模型：约需 6-10GB 显存，速度中等，适合审查/长文本")
    (t "大模型：约需 10GB+ 显存，速度较慢，请确认本机显存足够")))

(defun aigc:ai-list-models (/ text)
  "查询本地已下载的 Ollama 模型名列表（ollama list）；未运行或无模型返回 nil。"
  "list 或 nil"
  "(aigc:ai-list-models)"
  (if (aigc:ollama-running-p)
      (progn
        (setq text (aigc:ollama-query "list"))
        (aigc:parse-model-names text))
      nil))

(defun aigc:ai-running-models (/ text)
  "查询当前已加载的 Ollama 模型名列表（ollama ps）；未运行或无模型返回 nil。"
  "list 或 nil"
  "(aigc:ai-running-models)"
  (if (aigc:ollama-running-p)
      (progn
        (setq text (aigc:ollama-query "ps"))
        (aigc:parse-model-names text))
      nil))

(defun aigc:models (/ running installed ps current choices choice m)
  (@:prompt '("模型管理：查看 Ollama 本地模型与运行状态，切换当前模型"))
  (setq current (aigc:ai-current-model))
  (setq running (aigc:ollama-running-p))
  (princ (strcat "\n当前模型: " current))
  (princ (strcat "\n显存/速度提示: " (aigc:ai-model-hint current)))
  (if running
      (progn
        (setq installed (aigc:ai-list-models))
        (setq ps (aigc:ai-running-models))
        (princ "\nOllama 状态: 运行中")
        (if installed
            (progn
              (princ "\n本地已下载模型:")
              (foreach m installed
                (princ (strcat "\n  " (if (= m current) "* " "  ") m))))
            (princ "\n本地暂无已下载模型（可先运行下载模型）。"))
        (if ps
            (progn
              (princ "\n当前已加载模型:")
              (foreach m ps (princ (strcat "\n  " m))))
            (princ "\n当前无已加载模型。")))
      (princ "\nOllama 状态: 未运行（请先执行本地部署）。"))
  (setq choices (if (and running installed) installed aigc:*models*))
  (if choices
      (progn
        (setq choice (ui:select "选择要设为当前模型的模型" choices))
        (if choice
            (progn
              (aigc:ai-set-model choice)
              (princ (strcat "\n当前模型已切换为: " choice))
              (princ (strcat "\n" (aigc:ai-model-hint choice)))))))
  (princ))

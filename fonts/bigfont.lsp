;; 大字体检测
;; 检测文字样式中"主字体为 SHX 但未设置大字体"的问题（中文会显示为 ?）。
;; 典型场景：默认样式 Standard 主字体为 txt(SHX)、未配大字体，中文全部缺字。
;; DXF 组码（AutoCAD 官方标准，2006~2026 各版本一致）：
;;   组码 3 = 主字体(primary font)、组码 4 = 大字体(bigfont，空=无)。
;; 依赖：fonts:collect-styles（font-list.lsp）、fonts:set-fonts（style.lsp）。

(@:add-menu "@lisp字体库" "检测缺少大字体" "(fonts:bigfont-check)")
(@:add-menu "@lisp字体库" "设置缺少的大字体" "(fonts:fix-bigfont)")

(defun fonts:ttf-names ()
  "常见 TTF 字体显示名清单（主字体为这些时无需大字体，避免误报）。"
  "(字符串 ...)"
  "示例: (fonts:ttf-names)"
  '("宋体" "仿宋" "仿宋_GB2312" "楷体" "楷体_GB2312" "黑体" "微软雅黑"
    "等线" "DengXian" "Times New Roman" "Arial" "Arial Black" "Courier New"
    "Tahoma" "Verdana"))

(defun fonts:fonts-dir (/ wd)
  "返回系统 TTF 字体目录（WINDIR\\Fonts）；无法确定时用 C:\\Windows\\Fonts。"
  "路径字符串"
  "示例: (fonts:fonts-dir)"
  (if (setq wd (getenv "WINDIR"))
      (strcat wd "/Fonts")
      "c:/windows/Fonts"))

(defun fonts:font-type (name)
  "根据主字体名判断字体类型。
  返回 \"shx\"(SHX 字体) / \"ttf\"(TTF 字体) / \"unknown\"(无法确定)。
  判定顺序：.shx 后缀=>shx；.ttf 后缀=>ttf；常见 TTF 显示名=>ttf；
  支持路径可找到 name.shx=>shx；系统字体目录可找到 name.ttf=>ttf；否则 unknown。"
  "\"shx\" / \"ttf\" / \"unknown\""
  "示例: (fonts:font-type \"txt\")=>\"shx\"；(fonts:font-type \"宋体\")=>\"ttf\""
  (if (or (null name) (= name ""))
      "unknown"
      (cond
        ((vl-string-search ".SHX" (strcase name)) "shx")
        ((vl-string-search ".TTF" (strcase name)) "ttf")
        ((member (strcase name) (mapcar 'strcase (fonts:ttf-names))) "ttf")
        ((findfile (strcat name ".shx")) "shx")
        ((findfile (strcat (fonts:fonts-dir) "/" name ".ttf")) "ttf")
        (t "unknown"))))

(defun fonts:bigfont-issue (s / primary big ftype)
  "检测单个样式元组 (名称 主字体 大字体) 是否缺少大字体。
  返回问题类型字符串或 nil：
  \"shx-no-bigfont\" = 主字体为 SHX 且未设大字体（中文缺字，确定问题）；
  \"unknown-no-bigfont\" = 主字体类型无法确定且未设大字体（需人工确认）；
  nil = 无问题（TTF 主字体，或已设大字体，或主字体为空）。"
  "\"shx-no-bigfont\" / \"unknown-no-bigfont\" / nil"
  "示例: (fonts:bigfont-issue '(\"Standard\" \"txt\" \"\"))=>\"shx-no-bigfont\""
  (setq primary (cadr s)
        big (caddr s))
  (if (and big (/= big ""))
      nil
      (if (or (null primary) (= primary ""))
          nil
          (progn
            (setq ftype (fonts:font-type primary))
            (cond
              ((= ftype "shx") "shx-no-bigfont")
              ((= ftype "ttf") nil)
              (t "unknown-no-bigfont"))))))

(defun fonts:collect-bigfont-issues (/ res s issue)
  "扫描当前图所有文字样式，检测缺少大字体设置的样式。
  返回 ((样式名 主字体 大字体 问题类型) ...)；无问题返回 nil。
  问题类型: \"shx-no-bigfont\"(确定) / \"unknown-no-bigfont\"(需确认)。"
  "((样式名 主字体 大字体 问题类型) ...) 或 nil"
  "示例: (fonts:collect-bigfont-issues)"
  (setq res nil)
  (foreach s (fonts:collect-styles)
    (if (setq issue (fonts:bigfont-issue s))
        (setq res (cons (list (car s) (cadr s) (caddr s) issue) res))))
  (reverse res))

(defun fonts:issue-label (type)
  "问题类型转可读标签。"
  "字符串"
  "示例: (fonts:issue-label \"shx-no-bigfont\")=>\"SHX 未设大字体\""
  (cond
    ((= type "shx-no-bigfont") "SHX 未设大字体")
    ((= type "unknown-no-bigfont") "主字体类型未知，请确认")
    (t (if type type ""))))

(defun fonts:ai-bigfont-check (/ res)
  "AI 入口：检测缺少大字体设置的文字样式（无交互，不弹窗）。
  返回 ((样式名 主字体 大字体 问题类型) ...)；无问题返回 nil。
  问题类型: \"shx-no-bigfont\"(SHX 主字体未设大字体，确定) /
  \"unknown-no-bigfont\"(主字体类型无法确定，需确认)。"
  "((样式名 主字体 大字体 问题类型) ...) 或 nil"
  "示例: (fonts:ai-bigfont-check)"
  (setq res (fonts:collect-bigfont-issues))
  (if res
      (princ (strcat "\nfonts:ai-bigfont-check: 检测到 " (itoa (length res))
                     " 个样式缺少大字体设置。")))
  res)

(defun fonts:bigfont-check (/ res r)
  "交互：检测并显示缺少大字体设置的文字样式（仅显示，返回 nil）。"
  "nil（需要列表请用 fonts:ai-bigfont-check）"
  "示例: 运行 fonts:bigfont-check"
  (setq res (fonts:collect-bigfont-issues))
  (if (null res)
      (princ "\n所有文字样式正常（TTF 主字体或已设大字体）。")
      (progn
        (princ (strcat "\n检测到 " (itoa (length res)) " 个样式缺少大字体设置："))
        (foreach r res
          (princ (strcat "\n  " (car r)
                         " | 主:" (if (cadr r) (cadr r) "")
                         " | 大:" (if (caddr r) (caddr r) "(空)")
                         " | " (fonts:issue-label (nth 3 r)))))
        res))
  (princ))

(defun fonts:ai-fix-bigfont (big-font / doc ts res r name obj ok)
  "AI 入口：为缺少大字体（SHX 主字体未设大字体）的样式设置大字体（无交互）。
  big-font: 大字体文件名（如 \"hztxt.shx\"）。仅处理确定问题(shx-no-bigfont)。
  返回成功修复的样式名列表；无则 nil。"
  "样式名列表 或 nil"
  "示例: (fonts:ai-fix-bigfont \"hztxt.shx\")"
  (cond
    ((or (null big-font) (= big-font ""))
     (princ "fonts:ai-fix-bigfont: 大字体参数缺失。")
     nil)
    (t
     (vl-load-com)
     (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
           ts (vla-get-TextStyles doc)
           res nil)
     (foreach r (fonts:collect-bigfont-issues)
       (if (= (nth 3 r) "shx-no-bigfont")
           (progn
             (setq name (car r)
                   obj (vl-catch-all-apply 'vla-item (list ts name)))
             (if (not (vl-catch-all-error-p obj))
                 (progn
                   (setq ok (vl-catch-all-apply
                              'fonts:set-fonts (list obj (cadr r) big-font)))
                   (if (not (vl-catch-all-error-p ok))
                       (setq res (cons name res))))))))
     (if res
         (princ (strcat "\nfonts:ai-fix-bigfont: 已为 " (itoa (length res))
                        " 个样式设置大字体 " big-font "。")))
     (reverse res))))

(defun fonts:fix-bigfont (/ big-font res in-undo)
  "交互：为缺少大字体（SHX 主字体未设大字体）的样式设置大字体。"
  "修复的样式名列表；失败 nil"
  "示例: 运行 fonts:fix-bigfont 后输入大字体名（默认 hztxt.shx）"
  (setq in-undo nil)
  (defun *error* (msg)
    "出错处理：若已开启 UNDO 组则结束，并输出错误信息。"
    (if in-undo (command "_.UNDO" "End"))
    (princ (strcat "\nfonts:fix-bigfont: " (if msg msg "未知错误")))
    nil)
  (if (setq big-font (getstring t "\n大字体文件名<hztxt.shx>:"))
      (progn
        (if (= big-font "") (setq big-font "hztxt.shx"))
        (setq in-undo T)
        (command "_.UNDO" "Begin")
        (setq res (fonts:ai-fix-bigfont big-font))
        (command "_.UNDO" "End")
        (setq in-undo nil
              *error* nil)
        res)
    (progn
      (setq *error* nil)
      (princ))))

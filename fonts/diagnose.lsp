;; 字体体检
;; 打开图纸后一次性诊断字体问题，定位中文显示为 ?/方块的原因：
;;   empty      主字体为空
;;   missing    字体文件缺失（SHX 在支持路径找不到 / TTF 在系统字体目录找不到）
;;   no-bigfont 主字体为 SHX 但未设大字体（中文缺字，典型如 Standard 用 txt）
;;   unverified 字体类型无法确认（可能是自定义 TTF/SHX，未必是错误）
;; DXF 组码：组码 3 = 主字体(primary)、组码 4 = 大字体(bigfont)。
;; 依赖：fonts:collect-styles（font-list.lsp）、fonts:font-type / fonts:fonts-dir /
;;       fonts:ttf-names（bigfont.lsp）、fonts:set-fonts（style.lsp）。

(@:add-menu "@lisp字体库" "字体体检" "(fonts:diagnose-ui)")
(@:add-menu "@lisp字体库" "一键修复字体" "(fonts:auto-fix)")

(defun fonts:font-exists-p (name / up)
  "判断字体文件是否真实存在（用于缺字体检测）。
  SHX 在支持路径或带扩展名可找到；TTF/TTC 在系统字体目录或为常见 TTF 名。
  空名返回 nil。"
  "T / nil"
  "示例: (fonts:font-exists-p \"txt\")=>T"
  (if (or (null name) (= name ""))
      nil
      (progn
        (setq up (strcase name))
        (cond
          ((vl-string-search ".SHX" up) (if (findfile name) T))
          ((vl-string-search ".TTF" up)
           (if (or (findfile name) (findfile (strcat (fonts:fonts-dir) "/" name))) T))
          ((vl-string-search ".TTC" up)
           (if (or (findfile name) (findfile (strcat (fonts:fonts-dir) "/" name))) T))
          ((member up (mapcar 'strcase (fonts:ttf-names))) T)
          ((findfile (strcat name ".shx")) T)
          ((findfile (strcat name ".ttf")) T)
          ((findfile (strcat (fonts:fonts-dir) "/" name ".ttf")) T)
          ((findfile (strcat (fonts:fonts-dir) "/" name ".ttc")) T)
          (t nil)))))

(defun fonts:style-problems (s / name primary big ptype res)
  "分类单个样式 (名称 主字体 大字体) 的字体问题。
  返回 ((类别 样式名 角色 字体名) ...)；无问题 nil。
  类别: empty/missing/no-bigfont/unverified，角色: primary/bigfont。"
  "((类别 样式名 角色 字体名) ...) 或 nil"
  "示例: (fonts:style-problems '(\"Standard\" \"txt\" \"\"))"
  (setq name (car s)
        primary (cadr s)
        big (caddr s)
        res nil)
  (cond
    ((or (null primary) (= primary ""))
     (setq res (cons (list "empty" name "primary" "") res)))
    (t
     (setq ptype (fonts:font-type primary))
     (cond
       ((= ptype "unknown")
        (setq res (cons (list "unverified" name "primary" primary) res)))
       ((not (fonts:font-exists-p primary))
        (setq res (cons (list "missing" name "primary" primary) res)))
       ((and (= ptype "shx") (or (null big) (= big "")))
        (setq res (cons (list "no-bigfont" name "primary" primary) res))))))
  (if (and big (/= big ""))
      (progn
        (setq ptype (fonts:font-type big))
        (cond
          ((= ptype "unknown")
           (setq res (cons (list "unverified" name "bigfont" big) res)))
          ((not (fonts:font-exists-p big))
           (setq res (cons (list "missing" name "bigfont" big) res))))))
  (reverse res))

(defun fonts:diagnose (/ res s p)
  "体检当前图字体，返回全部问题清单。
  类别: empty(主字体为空) / missing(字体文件缺失) / no-bigfont(SHX 无大字体) /
  unverified(类型无法确认，可能是自定义 TTF/SHX，未必是错误)。"
  "((类别 样式名 角色 字体名) ...) 或 nil"
  "示例: (fonts:diagnose)"
  (setq res nil)
  (foreach s (fonts:collect-styles)
    (foreach p (fonts:style-problems s)
      (setq res (cons p res))))
  (reverse res))

(defun fonts:diagnose-label (cat)
  "问题类别转可读标签。"
  "字符串"
  "示例: (fonts:diagnose-label \"no-bigfont\")=>\"SHX 无大字体\""
  (cond
    ((= cat "empty") "主字体为空")
    ((= cat "missing") "字体文件缺失")
    ((= cat "no-bigfont") "SHX 无大字体")
    ((= cat "unverified") "类型待确认")
    (t (if cat cat ""))))

(defun fonts:ai-diagnose (/ res)
  "AI 入口：字体体检（无交互，不弹窗），返回 ((类别 样式名 角色 字体名) ...)。
  无问题返回 nil。类别见 fonts:diagnose。"
  "((类别 样式名 角色 字体名) ...) 或 nil"
  "示例: (fonts:ai-diagnose)"
  (setq res (fonts:diagnose))
  (if res
      (princ (strcat "\nfonts:ai-diagnose: 发现 " (itoa (length res)) " 处字体问题。")))
  res)

(defun fonts:diagnose-ui (/ res r)
  "交互：字体体检并分类显示结果（仅显示，返回 nil）。"
  "nil（需要列表请用 fonts:ai-diagnose）"
  "示例: 运行 fonts:diagnose-ui"
  (setq res (fonts:diagnose))
  (if (null res)
      (princ "\n字体体检通过：未发现问题。")
      (progn
        (princ (strcat "\n字体体检：共 " (itoa (length res)) " 处问题。"))
        (foreach r res
          (princ (strcat "\n  [" (fonts:diagnose-label (car r)) "] "
                         (cadr r) " | " (caddr r) "=" (nth 3 r))))
        (princ "\n可用 (fonts:auto-fix) 一键修复（不会改动\"类型待确认\"项）。")))
  (princ))

(defun fonts:ai-auto-fix (shx-eng shx-chn / ts res s probs name newp newb ptype
                          cat role obj ok)
  "AI 入口：按体检结果自动修复字体（无交互）。
  shx-eng: 主字体回退（缺省 \"tssdeng.shx\"）；shx-chn: 大字体回退（缺省 \"hztxt.shx\"）。
  处理 empty/missing/no-bigfont；unverified 不动。返回修复的样式名列表。"
  "样式名列表 或 nil"
  "示例: (fonts:ai-auto-fix \"tssdeng.shx\" \"hztxt.shx\")"
  (if (or (null shx-eng) (= shx-eng "")) (setq shx-eng "tssdeng.shx"))
  (if (or (null shx-chn) (= shx-chn "")) (setq shx-chn "hztxt.shx"))
  (vl-load-com)
  (setq ts (vla-get-TextStyles (vla-get-ActiveDocument (vlax-get-acad-object)))
        res nil)
  (foreach s (fonts:collect-styles)
    (setq probs (vl-remove-if (function (lambda (p) (= (car p) "unverified")))
                               (fonts:style-problems s)))
    (if probs
        (progn
          (setq name (car s)
                newp (cadr s)
                newb (caddr s))
          (foreach p probs
            (setq cat (car p)
                  role (caddr p))
            (cond
              ((= cat "empty") (setq newp shx-eng newb shx-chn))
              ((= cat "missing")
               (if (= role "primary") (setq newp shx-eng) (setq newb shx-chn)))
              ((= cat "no-bigfont") (setq newb shx-chn))))
          (setq ptype (fonts:font-type newp))
          (if (= ptype "ttf")
              (setq newb nil)
            (if (and (= ptype "shx") (or (null newb) (= newb "")))
                (setq newb shx-chn)))
          (setq obj (vl-catch-all-apply 'vla-item (list ts name)))
          (if (not (vl-catch-all-error-p obj))
              (progn
                (setq ok (vl-catch-all-apply 'fonts:set-fonts
                                             (list obj newp
                                                   (if (or (null newb) (= newb ""))
                                                       nil newb))))
                (if (not (vl-catch-all-error-p ok))
                    (setq res (cons name res))))))))
  (if res
      (princ (strcat "\nfonts:ai-auto-fix: 已修复 " (itoa (length res))
                     " 个样式（主字体 " shx-eng " / 大字体 " shx-chn "）。")))
  (reverse res))

(defun fonts:auto-fix (/ eng chn res in-undo)
  "交互：按字体体检结果一键修复（缺文件/缺大字体/空主字体）。"
  "修复的样式名列表；失败 nil"
  "示例: 运行 fonts:auto-fix 后按提示输入默认字体（回车用 tssdeng.shx/hztxt.shx）"
  (setq in-undo nil)
  (defun *error* (msg)
    "出错处理：若已开启 UNDO 组则结束，并输出错误信息。"
    (if in-undo (command "_.UNDO" "End"))
    (princ (strcat "\nfonts:auto-fix: " (if msg msg "未知错误")))
    nil)
  (if (setq eng (getstring t "\n主字体回退<tssdeng.shx>:"))
      (progn
        (if (= eng "") (setq eng "tssdeng.shx"))
        (if (setq chn (getstring t "\n大字体回退<hztxt.shx>:"))
            (progn
              (if (= chn "") (setq chn "hztxt.shx"))
              (setq in-undo T)
              (command "_.UNDO" "Begin")
              (setq res (fonts:ai-auto-fix eng chn))
              (command "_.UNDO" "End")
              (setq in-undo nil
                    *error* nil)
              res)
          (progn (setq *error* nil) (princ))))
    (progn
      (setq *error* nil)
      (princ))))

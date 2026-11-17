;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; fonts / unify.lsp — 字体统一（可预览 / 可回退）
;; 与 fonts:merge 的区别：目标字体可控、支持只处理缺失字体、支持 dry-run、
;; 返回变更清单、一次 UNDO 回退。不重写 fonts:merge。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(@:add-menu "@lisp字体库" "字体统一" "(fonts:unify)")

(defun fonts:ttf-alias (name / n)
  "常见中文 TTF 字体名 → Windows 字体文件名。"
  "文件名或 nil"
  "示例: (fonts:ttf-alias \"仿宋\") => \"simfang.ttf\""
  (setq n (strcase name T))
  (cond
    ((= n "仿宋") "simfang.ttf")
    ((or (= n "宋体") (= n "新宋体")) "simsun.ttc")
    ((= n "黑体") "simhei.ttf")
    ((= n "楷体") "simkai.ttf")
    ((= n "隶书") "simli.ttf")
    ((= n "幼圆") "simyou.ttf")
    (t nil)))

(defun fonts:font-present-p (name / win alias)
  "字体文件是否存在：先查支持路径，再查 Windows Fonts；中文 TTF 名走别名表。"
  "T / nil"
  "示例: (fonts:font-present-p \"tssdeng.shx\")"
  (cond
    ((or (null name) (= name "")) T)
    ((findfile name) T)
    ((findfile (strcat name ".shx")) T)
    ((findfile (strcat name ".ttf")) T)
    ((findfile (strcat name ".ttc")) T)
    (t
     (setq win (getenv "windir")
           alias (fonts:ttf-alias name))
     (if win
       (cond
         ((findfile (strcat win "\\Fonts\\" name)) T)
         ((findfile (strcat win "\\Fonts\\" name ".ttf")) T)
         ((findfile (strcat win "\\Fonts\\" name ".ttc")) T)
         ((findfile (strcat win "\\Fonts\\" name ".TTF")) T)
         ((and alias (findfile (strcat win "\\Fonts\\" alias))) T)
         (t nil))
       nil))))

(defun fonts:style-skip-p (name)
  "跳过匿名样式（* 开头）与外部参照样式（含 |）。"
  "T / nil"
  "示例: (fonts:style-skip-p \"*T1\") => T"
  (or (= "*" (substr name 1 1))
      (not (null (vl-string-search "|" name)))))

(defun fonts:style-fonts (name / e)
  "返回样式的 (主字体 . 大字体) 字符串。"
  "点对"
  "示例: (fonts:style-fonts \"Standard\")"
  (setq e (tblobjname "STYLE" name))
  (if e
    (cons (if (entity:getdxf e 3) (entity:getdxf e 3) "")
          (if (entity:getdxf e 4) (entity:getdxf e 4) ""))
    (cons "" "")))

(defun fonts:style-missing-p (name / fs)
  "样式当前主字体或大字体文件缺失时返回 T。"
  "T / nil"
  "示例: (fonts:style-missing-p \"Standard\")"
  (setq fs (fonts:style-fonts name))
  (or (and (/= (car fs) "") (not (fonts:font-present-p (car fs))))
      (and (/= (cdr fs) "") (not (fonts:font-present-p (cdr fs))))))

(defun fonts:target-shx-p (target)
  "目标是否为 SHX 组合（含 .shx 或逗号）。"
  "T / nil"
  "示例: (fonts:target-shx-p \"tssdeng.shx,hztxt.shx\") => T"
  (or (not (null (vl-string-search "," target)))
      (not (null (vl-string-search ".shx" (strcase target T))))))

(defun fonts:target-file (target)
  "TTF 目标对应的文件名（用于判断是否已统一）。"
  "字符串或 nil"
  "示例: (fonts:target-file \"仿宋\") => \"simfang.ttf\""
  (setq target (fonts:ttf-alias target))
  (cond
    ((null target) nil)
    ((vl-filename-extension target) target)
    (t (strcat target ".ttf"))))

(defun fonts:set-shx (name f3 f4 / e d)
  "用 entmod 直写组码 3/4 设置 SHX 主/大字体（跨 CAD 可靠）。
保留样式名、字高、宽度、倾斜。"
  "T / nil"
  "示例: (fonts:set-shx \"Standard\" \"tssdeng.shx\" \"hztxt.shx\")"
  (setq e (tblobjname "STYLE" name))
  (if (null e)
    nil
    (progn
      (setq d (entget e))
      (setq d (subst (cons 3 f3) (assoc 3 d) d))
      (if (assoc 4 d)
        (setq d (subst (cons 4 f4) (assoc 4 d) d))
        (setq d (append d (list (cons 4 f4)))))
      (if (entmod d) T nil))))

(defun fonts:set-ttf (name target / e obj r)
  "用 VLA 设置 TTF 字体族，并清空大字体槽。"
  "T / nil"
  "示例: (fonts:set-ttf \"Standard\" \"仿宋\")"
  (setq e (tblobjname "STYLE" name))
  (if (null e)
    nil
    (progn
      (setq obj (vlax-ename->vla-object e))
      (setq r (vl-catch-all-apply 'vla-setFont
                                  (list obj target :vlax-false :vlax-false 134 2)))
      (if (vl-catch-all-error-p r)
        nil
        (progn
          (if (and (assoc 4 (entget e)) (/= "" (entity:getdxf e 4)))
            (entmod (subst (cons 4 "") (assoc 4 (entget e)) (entget e))))
          T)))))

(defun fonts:ai-unify (target mode dry-run
                       / st name old f3 f4 changes r newtxt
                       shx f3new f4new tfile same cur parts)
  "AI 入口：统一文字样式字体。
target: TTF 名（如 \"仿宋\"）或 SHX 组合（如 \"tssdeng.shx,hztxt.shx\"）
mode:   \"missing\" 只处理字体文件缺失的样式；\"all\" 全部统一
dry-run: T 只返回变更清单，不改图。
返回 ((样式名 旧字体 新字体) ...)；无变更返回 nil。"
  "变更清单或 nil"
  "示例: (fonts:ai-unify \"仿宋\" \"missing\" T)"
  (setq shx (fonts:target-shx-p target)
        tfile (if shx nil (fonts:target-file target))
        parts (if shx (string:split target ",") nil)
        f3new (if shx (car parts) nil)
        f4new (if (and shx (cadr parts)) (cadr parts) "")
        changes nil
        cur (getvar "TEXTSTYLE")
        st (tblnext "STYLE" t))
  (while st
    (setq name (cdr (assoc 2 st)))
    (if (and name (not (fonts:style-skip-p name)))
        (progn
          (setq f3 (if (cdr (assoc 3 st)) (cdr (assoc 3 st)) "")
                f4 (if (cdr (assoc 4 st)) (cdr (assoc 4 st)) "")
                old (if (= f4 "") f3 (strcat f3 "," f4))
                same nil)
          (if (or (= mode "all") (fonts:style-missing-p name))
              (progn
                (if shx
                    (setq same (and (= (strcase f3) (strcase f3new))
                                    (= (strcase f4) (strcase f4new))))
                    (setq same (and tfile (= (strcase f3) (strcase tfile)))))
                (if (not same)
                    (progn
                      (setq newtxt (if shx
                                       (if (= f4new "") f3new (strcat f3new "," f4new))
                                       target))
                      (if dry-run
                          (setq r T)
                          (setq r (if shx
                                    (fonts:set-shx name f3new f4new)
                                    (fonts:set-ttf name target))))
                      (if r
                          (setq changes (cons (list name old newtxt) changes)))))))))
    (setq st (tblnext "STYLE")))
  (setq changes (reverse changes))
  (if (null changes)
      (progn (princ "\nfonts:ai-unify: 没有需要修改的样式。") nil)
      (progn
        (if (not dry-run)
            (progn
              (if (not (equal cur (getvar "TEXTSTYLE")))
                  (setvar "TEXTSTYLE" cur))
              (command "_.REGEN")))
        (princ (strcat "\nfonts:ai-unify: "
                       (if dry-run "将要修改 " "已修改 ")
                       (itoa (length changes)) " 个样式。"))
        changes)))

(defun fonts:unify (/ target mode res n ok)
  "交互入口：字体统一（先预览，确认后执行，一次 U 可回退）。"
  "变更清单或 nil"
  "示例: (fonts:unify)"
  (setq target (getstring T "\n目标字体（TTF 名或 SHX 组合，如 仿宋 / tssdeng.shx,hztxt.shx）<仿宋>: "))
  (if (= target "") (setq target "仿宋"))
  (initget "全部 仅缺失")
  (setq mode (getkword "\n范围 [全部/仅缺失] <仅缺失>: "))
  (setq mode (if (= mode "全部") "all" "missing"))
  (setq res (fonts:ai-unify target mode T))
  (cond
    ((null res) nil)
    (t
     (setq n (length res))
     (foreach r res
       (princ (strcat "\n  " (car r) ": " (cadr r) " → " (caddr r))))
     (initget "是 否")
     (setq ok (getkword (strcat "\n确认修改 " (itoa n) " 个样式? [是/否] <否>: ")))
     (if (eq ok "是")
         (progn
           (command "_.UNDO" "Begin")
           (setq res (fonts:ai-unify target mode nil))
           (command "_.UNDO" "End")
           res)
         (progn (princ "\n已取消，图面未修改。") nil)))))

;;; DWG 文件批量重命名：按前缀 + 序号 + 后缀重命名目录内全部 DWG。
;;; 支持试运行（只返回计划、不改文件）与冲突检测。
;;; 命令: C:RENAMEDWGS
(@:add-menu "会话管理" "DWG批量重命名" "(at-session:rename-dwgs)")

(defun at-session:dwg-files (dir / files res f ext)
  "内部：返回目录下的 DWG 文件名列表（按文件名排序）。"
  "字符串列表"
  "(at-session:dwg-files \"D:/work\")"
  (setq files (vl-directory-files dir nil 1)
        res nil)
  (foreach f files
    (setq ext (vl-filename-extension f))
    (if (and ext (= ".DWG" (strcase ext)))
        (setq res (cons f res))))
  (vl-sort res (function (lambda (a b) (< (strcase a) (strcase b))))))

(defun at-session:ai-rename-dwgs
  (dir prefix suffix start step dry-run / files i f new old pairs skipped)
  "AI 入口：批量重命名目录内的 DWG 文件，返回 (旧名 . 新名) 列表。
   dir: 目录（必须存在）。
   prefix/suffix: 新文件名前缀/后缀（不含序号），nil 视为空串。
   start: 起始序号，缺省 1；step: 序号步长，缺省 1。
   dry-run: 为 T 时只返回计划，不实际改名。
   新文件名 = 前缀 + 序号 + 后缀 + \".dwg\"。
   目标文件已存在时跳过该文件（避免覆盖）。
   示例: (at-session:ai-rename-dwgs \"D:/work\" \"图纸\" \"\" 1 1 nil)"
  "点对表列表"
  "(at-session:ai-rename-dwgs \"D:/work\" \"图纸\" \"\" 1 1 t)"
  (cond
    ((or (not (stringp dir)) (not (vl-file-directory-p dir)))
     (princ "at-session: 批量重命名 - 目录不存在")
     nil)
    (t
     (if (not (vl-string-search (substr dir (strlen dir)) "/\\"))
         (setq dir (strcat dir "/")))
     (setq files (at-session:dwg-files dir))
     (if (null files)
         (progn
           (princ "at-session: 批量重命名 - 目录内没有 DWG 文件")
           nil)
         (progn
           (setq prefix (if (stringp prefix) prefix "")
                 suffix (if (stringp suffix) suffix "")
                 i (if (numberp start) (fix start) 1)
                 step (if (numberp step) (fix step) 1))
           (if (= step 0) (setq step 1))
           (setq pairs nil skipped 0)
           (foreach f files
             (setq new (strcat prefix (itoa i) suffix ".dwg"))
             (setq old (strcat dir f))
             (cond
               ((= (strcase f) (strcase new))
                (setq pairs (cons (cons f new) pairs)))
               ((findfile (strcat dir new))
                (setq skipped (1+ skipped)))
               ((and (not dry-run)
                     (not (vl-file-rename old (strcat dir new))))
                (setq skipped (1+ skipped)))
               (t
                (setq pairs (cons (cons f new) pairs))))
             (setq i (+ i step)))
           (if (> skipped 0)
               (princ (strcat "\nat-session: 批量重命名 - 跳过 "
                              (itoa skipped) " 个冲突文件。")))
           (reverse pairs))))))

(defun at-session:rename-dwgs
  (/ dir prefix suffix start step dry s)
  "交互入口：批量重命名目录内 DWG 文件。"
  "点对表列表"
  "(at-session:rename-dwgs)"
  (setq dir (getstring T "\nDWG 所在目录: "))
  (if (or (= dir "") (not (vl-file-directory-p dir)))
      (progn (princ "\n目录不存在。") nil)
      (progn
        (setq prefix (getstring T "\n文件名前缀: "))
        (setq suffix (getstring T "\n文件名后缀 <空>: "))
        (setq start (getint "\n起始序号 <1>: "))
        (setq step (getint "\n序号步长 <1>: "))
        (setq dry (getstring T "\n只预览不修改? [Y/N] <N>: "))
        (setq s (at-session:ai-rename-dwgs
                 dir prefix suffix
                 (if start start 1) (if step step 1)
                 (= "Y" (strcase (substr dry 1 1)))))
        (foreach p s
          (princ (strcat "\n" (car p) "  ->  " (cdr p))))
        s)))

(defun c:renamedwgs ()
  "命令入口：DWG 批量重命名。"
  (at-session:rename-dwgs)
  (princ))

(princ)

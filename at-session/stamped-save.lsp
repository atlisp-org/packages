;;; 时间戳另存：原文件名后追加 [YYYYMMDD-HHMM] 并另存
;;; 若文件名已带该格式的时间戳，会先去掉旧时间再写入新时间。
;;; 命令: C:SAVEWITHTIME
(@:add-menu "会话管理" "时间戳另存" "(at-session:save-timestamped)")

(defun at-session:minute-stamp (/ s)
  "内部：当前时间戳字符串 YYYYMMDD-HHMM。"
  "字符串"
  "(at-session:minute-stamp)"
  (setq s (rtos (getvar "CDATE") 2 6))
  (strcat (substr s 1 8) "-" (substr s 10 4)))

(defun at-session:strip-stamp (base / pos)
  "内部：去掉文件名末尾的 [YYYYMMDD-HHMM] 时间戳。"
  "字符串"
  "(at-session:strip-stamp \"方案[20261117-1430]\") => \"方案\""
  (setq pos (vl-string-search "[" base))
  (if (and pos (= (- (strlen base) pos) 15))
      (substr base 1 pos)
      base))

(defun at-session:ai-save-timestamped (dir / prefix name base stamp file n doc r)
  "AI 入口：把当前图形另存为带时间戳的新文件，返回新文件全路径；失败返回 nil。
   dir: 目标目录，nil 表示当前图纸目录。
   文件名格式：<原名>[YYYYMMDD-HHMM].dwg；原名已有同样式时间戳时先剔除。
   当前图形必须已保存过（DWGTITLED=1）。
   示例: (at-session:ai-save-timestamped nil)"
  "文件全路径或 nil"
  "(at-session:ai-save-timestamped \"D:/archive\")"
  (cond
    ((/= 1 (getvar "DWGTITLED"))
     (princ "at-session: 当前图形尚未保存，无法时间戳另存")
     nil)
    (t
     (setq prefix (getvar "DWGPREFIX")
           name (getvar "DWGNAME")
           base (at-session:strip-stamp (vl-filename-base name))
           stamp (at-session:minute-stamp))
     (setq dir (if (and (stringp dir) (/= dir "")) dir prefix))
     (if (not (vl-string-search (substr dir (strlen dir)) "/\\"))
         (setq dir (strcat dir "/")))
     (if (not (vl-file-directory-p dir))
         (vl-mkdir dir))
     (if (not (vl-file-directory-p dir))
         (progn
           (princ "at-session: 目标目录不存在且无法创建")
           nil)
         (progn
           (setq file (strcat dir base "[" stamp "].dwg"))
           (setq n 1)
           (while (and (findfile file) (< n 100))
             (setq file (strcat dir base "[" stamp "]-" (itoa n) ".dwg"))
             (setq n (1+ n)))
           (setq doc (vla-get-activedocument (vlax-get-acad-object)))
           (setq r (vl-catch-all-apply 'vla-SaveAs (list doc file)))
           (cond
             ((vl-catch-all-error-p r)
              (princ (strcat "at-session: 时间戳另存失败 - "
                             (vl-catch-all-error-message r)))
              nil)
             ((findfile file) file)
             (t nil)))))))

(defun at-session:save-timestamped (/ dir file)
  "交互入口：时间戳另存到指定目录（回车使用当前图纸目录）。"
  "文件全路径或 nil"
  "(at-session:save-timestamped)"
  (setq dir (getstring T "\n另存目录 <当前目录>: "))
  (setq file (at-session:ai-save-timestamped
              (if (= dir "") nil dir)))
  (if file (princ (strcat "\n已另存: " file)))
  file)

(defun c:savewithtime ()
  "命令入口：时间戳另存。"
  (at-session:save-timestamped)
  (princ))

(princ)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-digital/batch.lsp — 目录批量 DWG→JSON 导出
;; 当前图纸直接导出；外部 DWG 尝试 AccoreConsole（无环境时明确记入 failed）。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@digital:batch-max 200 "目录批量导出单次最多文件数")

(defun at-digital:--dir-p (dir / r)
  "目录是否存在（不抛错）。"
  "T 或 nil"
  "(at-digital:--dir-p \"d:/tmp\")"
  (setq r (vl-catch-all-apply 'vl-file-directory-p (list dir)))
  (if (and (not (vl-catch-all-error-p r)) r) T nil))

(defun at-digital:--join (dir name / s)
  "拼接目录与文件名，自动补分隔符。"
  "字符串"
  "(at-digital:--join \"d:/tmp\" \"a.json\")"
  (setq s (if (stringp dir) dir ""))
  (if (and (> (strlen s) 0)
           (not (member (substr s (strlen s) 1) '("/" "\\"))))
      (setq s (strcat s "/")))
  (strcat s name))

(defun at-digital:--find-accoreconsole (/ p d root)
  "查找 AutoCAD AccoreConsole.exe；找不到返回 nil。"
  "文件路径或 nil"
  "(at-digital:--find-accoreconsole)"
  (setq p (findfile "C:/Program Files/Autodesk/AutoCAD 2024/accoreconsole.exe"))
  (if (null p)
      (foreach d '("2025" "2024" "2023" "2022" "2021" "2020" "2019" "2018")
        (if (null p)
            (setq p (findfile
                     (strcat "C:/Program Files/Autodesk/AutoCAD " d
                             "/accoreconsole.exe"))))))
  (if (null p)
      (foreach root '("C:/Program Files/Autodesk" "C:/Program Files (x86)/Autodesk")
        (if (null p)
            (foreach d (vl-directory-files root "AutoCAD*" 1)
              (if (null p)
                  (setq p (findfile (strcat root "/" d "/accoreconsole.exe"))))))))
  p)

(defun at-digital:--external-export (exe dwg out opts / scr fp root lines r sh cmd ok)
  "用 AccoreConsole 对单个外部 DWG 执行深度导出；成功返回输出路径，失败 nil。"
  "字符串或 nil"
  "(at-digital:--external-export \"C:/.../accoreconsole.exe\" \"d:/a.dwg\" \"d:/a.json\" nil)"
  (setq root nil)
  (if (findfile "w:/atlisp/packages/at-digital/digital.lsp")
      (setq root "w:/atlisp/packages/at-digital"))
  (if (null root)
      nil
      (progn
        (setq scr (vl-filename-mktemp "atdigital" (getvar "TEMPPREFIX") ".scr"))
        (setq fp (open scr "w"))
        (if (null fp)
            nil
            (progn
              (write-line
               (strcat "(load \"" root "/digital.lsp\")") fp)
              (write-line
               (strcat "(load \"" root "/extract.lsp\")") fp)
              (write-line
               (strcat "(load \"" root "/quality.lsp\")") fp)
              (write-line
               (strcat "(at-digital:ai-export-rich nil \""
                       (vl-string-translate "\\" "/" out)
                       "\" nil)") fp)
              (write-line "_.QUIT" fp)
              (close fp)
              (setq sh (vl-catch-all-apply 'vlax-create-object
                                           (list "WScript.Shell")))
              (if (vl-catch-all-error-p sh)
                  nil
                  (progn
                    (setq cmd (strcat "\"" exe "\" /i \"" dwg
                                      "\" /s \"" scr "\""))
                    (setq r (vl-catch-all-apply 'vlax-invoke
                                                (list sh 'Run cmd 0 T)))
                    (vlax-release-object sh)
                    (if (findfile scr) (vl-file-delete scr))
                    (setq ok (and (not (vl-catch-all-error-p r))
                                  (= r 0)
                                  (findfile out)))
                    (if ok out nil))))))))

(defun at-digital:--write-index (path data / enc fp json)
  "写批处理索引 JSON。"
  "字符串或 nil"
  "(at-digital:--write-index \"d:/out/index.json\" '((\"ok\" . 0)))"
  (setq enc (at-digital:json-encoder)
        json (apply enc (list data))
        fp (at-digital:open-write path))
  (if fp
      (progn (write-line json fp) (close fp) path)
      nil))

(defun at-digital:ai-export-dir (dir out-dir opts / files maxn cur out all failed
                                 ok skipped f base outfile full exe)
  "AI 入口：目录批量导出 DWG 为深度抽取 JSON，返回结果 alist；失败返回 nil。
   dir: 输入目录（*.dwg）；out-dir: 输出目录；opts 透传 ai-extract。
   return: ((\"ok\" . n) (\"failed\" . ((\"file\" . p) (\"error\" . msg) ...))
            (\"skipped\" . (...)) (\"manifest\" . path/nil))"
  "alist 或 nil"
  "(at-digital:ai-export-dir \"d:/in\" \"d:/out\" nil)"
  (if (or (null dir) (not (stringp dir)) (= dir "")
          (null out-dir) (not (stringp out-dir)) (= out-dir ""))
      (progn (princ "\nat-digital:ai-export-dir: 目录参数无效。") nil)
      (if (not (at-digital:--dir-p dir))
          (progn (princ (strcat "\nat-digital:ai-export-dir: 目录不存在 " dir)) nil)
          (progn
            (if (not (at-digital:--dir-p out-dir))
                (vl-mkdir out-dir))
            (setq files nil)
            (foreach f (vl-directory-files dir nil 1)
              (if (= ".DWG" (strcase (if (vl-filename-extension f)
                                          (vl-filename-extension f) "")))
                  (setq files (cons f files))))
            (setq files (reverse files)
                  maxn (@:get-config '@digital:batch-max))
            (if (or (null maxn) (not (numberp maxn)) (<= maxn 0))
                (setq maxn 200))
            (if (> (length files) maxn)
                (progn
                  (princ (strcat "\nat-digital:ai-export-dir: 文件数超过上限 "
                                 (itoa maxn)))
                  nil)
                (progn
                  (setq ok 0 failed nil skipped nil
                        exe (at-digital:--find-accoreconsole)
                        cur (strcase (findfile
                                      (strcat (getvar "DWGPREFIX")
                                              (getvar "DWGNAME")))))
                  (foreach f files
                    (setq full (strcat dir "/" f)
                          full (if (findfile full) (findfile full) full)
                          base (vl-filename-base f)
                          outfile (at-digital:--join out-dir (strcat base ".json")))
                    (if (equal (strcase full) cur)
                        (if (at-digital:ai-export-rich nil outfile opts)
                            (setq ok (1+ ok))
                            (setq failed (cons (list (cons "file" full)
                                                     (cons "error" "current export failed"))
                                               failed)))
                        (if (null exe)
                            (setq failed
                                  (cons (list (cons "file" full)
                                              (cons "error" "accoreconsole not found"))
                                        failed))
                            (if (at-digital:--external-export exe full outfile opts)
                                (setq ok (1+ ok))
                                (setq failed
                                      (cons (list (cons "file" full)
                                                  (cons "error" "accoreconsole export failed"))
                                            failed))))))
                  (setq all (list (cons "created" (at-digital:timestamp))
                                  (cons "dir" dir)
                                  (cons "ok" ok)
                                  (cons "failed" (reverse failed))
                                  (cons "skipped" (reverse skipped))))
                  (setq out (at-digital:--write-index
                             (at-digital:--join out-dir "index.json") all))
                  (list (cons "ok" ok)
                        (cons "failed" (reverse failed))
                        (cons "skipped" (reverse skipped))
                        (cons "manifest" out))))))))

(defun at-digital:batch-export (/ dir out res)
  "交互入口：输入目录，批量导出深度抽取 JSON。"
  "alist 或 nil"
  "(at-digital:batch-export)"
  (setq dir (getstring T "\n输入 DWG 目录: "))
  (if (or (null dir) (= dir ""))
      (progn (princ "\n已取消。") nil)
      (progn
        (setq out (getstring T "\n输入输出目录: "))
        (if (or (null out) (= out ""))
            (progn (princ "\n已取消。") nil)
            (progn
              (setq res (at-digital:ai-export-dir dir out nil))
              (if res
                  (princ (strcat "\n批量导出完成：成功 "
                                 (itoa (cdr (assoc "ok" res)))
                                 "，失败 " (itoa (length (cdr (assoc "failed" res))))
                                 "，索引 " (if (cdr (assoc "manifest" res))
                                               (cdr (assoc "manifest" res)) ""))))
              res)))))

(princ)

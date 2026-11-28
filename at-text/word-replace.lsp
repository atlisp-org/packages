;; word-replace.lsp — 词典替换（词库映射 → 图中文字批量替换，支持天正 TCH_TEXT）
(vl-load-com)

(defun @text:word-map-load (file / fp line pos old new res)
  "读取词典文件，格式「旧=新」或「旧<TAB>新」；跳过空行与 #/; 注释。"
  "点对表或 nil"
  "(@text:word-map-load \"dict.txt\")"
  (if (and file (findfile file))
      (progn
        (setq fp (open file "r"))
        (if fp
            (progn
              (while (setq line (read-line fp))
                (setq line (vl-string-trim " \t\r" line))
                (if (and (/= "" line)
                         (/= "#" (substr line 1 1))
                         (/= ";" (substr line 1 1)))
                    (progn
                      (setq old nil new nil)
                      (if (setq pos (vl-string-search "\t" line))
                          (setq old (substr line 1 pos)
                                new (substr line (+ pos 2)))
                          (if (setq pos (vl-string-search "=" line))
                              (setq old (substr line 1 pos)
                                    new (substr line (+ pos 2)))))
                      (if (and old new
                               (/= "" (vl-string-trim " \t" old)))
                          (setq res (cons (cons (vl-string-trim " \t" old)
                                                (vl-string-trim " \t\r" new))
                                          res))))))
              (close fp)
              (if res (reverse res)))))
      nil))

(defun @text:ai-word-replace (pairs ents dry-run
                              / lst e content r new counts skipped n i)
  "AI 入口：按词典映射批量替换文字（TEXT/MTEXT/ATTRIB/TCH_TEXT）。
pairs: ((\"旧\" . \"新\") ...)；ents: nil=全图，选择集或 ename 列表；
dry-run: T 只统计不修改。返回 (计数表 skipped表)，失败 nil。"
  "list 或 nil"
  "(@text:ai-word-replace pairs nil t)"
  (if (null pairs)
      (progn (princ "\n词典映射为空。") nil)
      (progn
        (cond
          ((null ents)
           (setq lst (pickset:to-list
                       (ssget "_X" '((0 . "TEXT,MTEXT,ATTRIB,TCH_TEXT"))))))
          ((= 'pickset (type ents)) (setq lst (pickset:to-list ents)))
          ((listp ents) (setq lst ents))
          (t (setq lst nil)))
        (if (not dry-run) (command "_.UNDO" "Begin"))
        (setq counts nil skipped nil)
        (foreach e lst
          (if (setq content (@text:entity-content e))
              (progn
                (setq r (@text:replace-pairs content pairs)
                      new (car r))
                (if (/= new content)
                    (progn
                      (if (null counts)
                          (setq counts (cdr r))
                          (setq counts (@text:merge-counts counts (cdr r))))
                      (if (and (not dry-run)
                               (not (@text:set-content e new)))
                          (setq skipped (cons e skipped))))))))
        (if (not dry-run) (command "_.UNDO" "End"))
        (princ (strcat "\n词典替换：命中 " (itoa (@text:counts-total counts))
                       " 处，跳过 " (itoa (length skipped)) " 个。"))
        (list counts skipped))))

(defun @text:word-replace
  (/ file pairs scope ents dry res)
  "交互入口：选择词典 → 全图/选区 → 预演 → 执行替换。"
  "计数表或 nil"
  "(@text:word-replace)"
  (@:prompt "词典替换：词典文件每行「旧=新」或「旧<TAB>新」，支持天正文字。")
  (setq file (getfiled "选择词典文件" (@text:word-dir) "txt" 0))
  (if (null file)
      (progn (princ "\n未选择词典。") nil)
      (progn
        (setq pairs (@text:word-map-load file))
        (if (null pairs)
            (progn (princ "\n词典没有有效词条。") nil)
            (progn
              (initget "All Select")
              (setq scope (getkword "\n范围 [全图(A)/选区(S)] <全图>: "))
              (if (= scope "Select")
                  (setq ents (ssget '((0 . "TEXT,MTEXT,ATTRIB,TCH_TEXT"))))
                  (setq ents nil))
              (setq res (@text:ai-word-replace pairs ents t))
              (if (null res)
                  nil
                  (progn
                    (initget "Yes No")
                    (setq dry (getkword "\n预演完成，执行替换? [是(Y)/否(N)] <否>: "))
                    (if (= dry "Yes")
                        (progn
                          (setq res (@text:ai-word-replace pairs ents nil))
                          (car res))
                        (progn
                          (princ "\n已取消（仅预演）。")
                          (car res))))))))))

(defun c:word-replace ()
  "命令入口：词典替换。"
  (@text:word-replace)
  (princ))

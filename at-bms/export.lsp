;;; at-bms/export.lsp — atlisp.bms.v1 JSON 导出 / 规则文件导入导出

(defun at-bms:--write (path text / fp)
  "写 UTF-8 文件，返回路径或 nil。"
  "字符串或 nil"
  "(at-bms:--write \"d:/tmp/bms.json\" \"{}\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil
      (progn (write-line text fp) (close fp) path)))

(defun at-bms:ai-export (path opts / points ledger scenes energy rec)
  "AI 入口：导出 atlisp.bms.v1 JSON（points/ledger/scenes/energy/summary）。
path 输出路径；opts 同 ai-point-list/ai-scene-matrix（可传 file/rooms/rules）。
返回路径或 nil。"
  "字符串或 nil"
  "(at-bms:ai-export \"d:/out/bms.json\" nil)"
  (cond
    ((or (null path) (not (stringp path)) (= path ""))
     (princ "\nat-bms:ai-export: 路径无效。") nil)
    (t
     (setq points (at-bms:ai-point-list nil opts)
           ledger (cdr (assoc "rows" (at-bms:ai-device-ledger nil opts)))
           energy (at-bms:ai-energy-points nil opts)
           scenes (at-bms:ai-scene-matrix opts))
     (setq rec (list (cons "schema" "atlisp.bms.v1")
                     (cons "generated" (at-bms:--ts))
                     (cons "drawing" (getvar "DWGNAME"))
                     (cons "points" (if points points '()))
                     (cons "ledger" (if ledger ledger '()))
                     (cons "scenes" (if scenes (cdr (assoc "rows" scenes)) '()))
                     (cons "energy" (if energy energy '()))
                     (cons "summary" (list (cons "points" (length points))
                                           (cons "devices" (length points))
                                           (cons "ledger_rows" (length ledger))
                                           (cons "scenes" (if scenes (length (cdr (assoc "scenes" scenes))) 0))
                                           (cons "energy" (length energy))))))
     (at-bms:--write path (at-bms:--json rec)))))

(defun at-bms:--opt-file-write (path rows / fp row)
  "写规则 CSV：每行 类型,模式1|模式2...。"
  "字符串或 nil"
  "(at-bms:--opt-file-write \"d:/out/bms-rules.csv\" (at-bms:--rules))"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (progn (princ (strcat "\nat-bms: 无法写入 " path)) nil)
      (progn
        (write-line "type,patterns" fp)
        (foreach r rows
          (setq row (car r))
          (foreach p (cdr r)
            (setq row (strcat row (if (= row (car r)) "" "|") p)))
          (write-line row fp))
        (close fp)
        path)))

(defun at-bms:ai-export-rules (path / rows)
  "AI 入口：导出当前设备块类型规则为 CSV，返回路径或 nil。"
  "字符串或 nil"
  "(at-bms:ai-export-rules \"d:/out/bms-rules.csv\")"
  (if (or (null path) (not (stringp path)) (= path ""))
      (progn (princ "\nat-bms:ai-export-rules: 路径无效。") nil)
      (at-bms:--opt-file-write path (at-bms:--rules))))

(defun at-bms:ai-import-rules (path / fp line strs pats res first)
  "AI 入口：从 CSV（type,patterns）读取设备块规则表，返回规则表或 nil。
模式以 | 分隔。"
  "list 或 nil"
  "(at-bms:ai-import-rules \"d:/out/bms-rules.csv\")"
  (if (or (null path) (not (findfile path)))
      (progn (princ (strcat "\nat-bms:ai-import-rules: 文件不存在 " (if path path ""))) nil)
      (progn
        (setq fp (vl-catch-all-apply 'open (list (findfile path) "r" "utf8")) res nil first T)
        (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list (findfile path) "r"))))
        (while (setq line (read-line fp))
          (if (and (stringp line) (/= "" (vl-string-trim " \t\r\n" line)))
              (if first
                  (setq first nil)
                  (progn
                    (setq strs (at-bms:--split-csv line))
                    (setq pats nil)
                    (foreach p (at-bms:--split-pipe (nth 1 strs))
                      (setq pats (cons p pats)))
                    (if (and (car strs) pats)
                        (setq res (cons (cons (car strs) (reverse pats)) res)))))))
        (close fp)
        (if res (reverse res) nil))))

(defun at-bms:--split-pipe (s / out cur i n c)
  "按 | 拆分字符串。"
  "字符串列表"
  "(at-bms:--split-pipe \"LIGHT*|灯*\")"
  (setq out nil cur "" i 1 n (strlen (if s s "")))
  (while (<= i n)
    (setq c (substr s i 1))
    (if (= c "|")
        (setq out (cons (vl-string-trim " \t" cur) out) cur "")
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (setq out (cons (vl-string-trim " \t" cur) out))
  (reverse out))

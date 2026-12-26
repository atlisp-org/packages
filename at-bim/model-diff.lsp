;;; at-bim/model-diff.lsp — 模型差异比对（atlisp.bim-diff.v1）
;;; 输入为 at-bim:ai-export-json 导出的 at-bim/1 JSON；依赖 json-in.lsp 的解析器。

(defun at-bim:--diff-opt (opts key default / p)
  "读取字符串键选项。"
  "任意值"
  "(at-bim:--diff-opt '((\"id-field\" . \"id\")) \"id-field\" \"id\")"
  (setq p (if (listp opts) (assoc key opts) nil))
  (if p (cdr p) default))

(defun at-bim:--diff-read (path / fp line out)
  "读文件文本（utf8 优先），失败返回 nil。"
  "字符串或 nil"
  "(at-bim:--diff-read \"d:/out/a.json\")"
  (if (or (null path) (not (findfile path))) nil
      (progn
        (setq fp (vl-catch-all-apply 'open (list (findfile path) "r" "utf8")))
        (if (or (null fp) (vl-catch-all-error-p fp))
            (setq fp (vl-catch-all-apply 'open (list (findfile path) "r"))))
        (if (or (null fp) (vl-catch-all-error-p fp)) nil
            (progn
              (setq out "")
              (while (setq line (read-line fp))
                (setq out (strcat out line "\n")))
              (close fp) out)))))

(defun at-bim:--diff-elems (path / txt obj els)
  "解析模型 JSON 文件并返回 elements 列表；失败 nil。"
  "list 或 nil"
  "(at-bim:--diff-elems \"d:/out/model.json\")"
  (setq txt (at-bim:--diff-read path))
  (if (null txt) nil
      (progn
        (setq obj (vl-catch-all-apply 'at-bim:json-parse (list txt)))
        (if (or (null obj) (vl-catch-all-error-p obj)) nil
            (progn
              (setq els (cdr (assoc "elements" obj)))
              (if (listp els) els nil))))))

(defun at-bim:--diff-by-id (els / out map)
  "元素列表按 id 建索引 alist (id . elem)。"
  "list"
  "(at-bim:--diff-by-id nil)"
  (setq out nil)
  (foreach el els
    (setq map (cdr (assoc "id" el)))
    (if (and map (null (assoc map out)))
        (setq out (cons (cons map el) out))))
  (reverse out))

(defun at-bim:--diff-changed-fields (a b / out)
  "比较两个元素 alist，返回变化字段名列表（含 params/pset/progress/level/class/type）。"
  "list"
  "(at-bim:--diff-changed-fields nil nil)"
  (setq out nil)
  (foreach f '("class" "type" "level" "params" "pset" "progress" "openings")
    (if (not (equal (cdr (assoc f a)) (cdr (assoc f b))))
        (setq out (cons f out))))
  (reverse out))

(defun at-bim:ai-model-diff (file1 file2 opts / els1 els2 map1 map2 added removed changed id e1 e2 chg fld)
  "AI 入口：比对两个 BIM 模型 JSON（at-bim:ai-export-json 导出）。
file1=基准模型，file2=新模型；opts 字符串键：ignore-fields（保留）。
返回 alist（schema atlisp.bim-diff.v1）：
((\"schema\" . \"atlisp.bim-diff.v1\") (\"summary\" . ((\"added\" . n) (\"removed\" . n)
(\"changed\" . n) (\"unchanged\" . n))) (\"added\" . (...)) (\"removed\" . (...))
(\"changed\" . ((\"id\" . id) (\"class\" . ...) (\"fields\" . (...)) ...)) ...)。
文件缺失/解析失败返回 nil+princ。"
  "alist 或 nil"
  "(at-bim:ai-model-diff \"a.json\" \"b.json\" nil)"
  (setq els1 (at-bim:--diff-elems file1)
        els2 (at-bim:--diff-elems file2))
  (if (or (null els1) (null els2))
      (progn (princ (strcat "\nat-bim:ai-model-diff: 模型文件缺失或解析失败 "
                             (if (null els1) (if file1 file1 "") "") " / "
                             (if (null els2) (if file2 file2 "") ""))) nil)
      (progn
        (setq map1 (at-bim:--diff-by-id els1)
              map2 (at-bim:--diff-by-id els2)
              added nil removed nil changed nil unchanged 0)
        (foreach pair map2
          (setq id (car pair) e2 (cdr pair) e1 (cdr (assoc id map1)))
          (if (null e1)
              (setq added (cons (list (cons "id" id)
                                      (cons "class" (cdr (assoc "class" e2)))
                                      (cons "type" (cdr (assoc "type" e2)))
                                      (cons "level" (cdr (assoc "level" e2))))
                                added))
              (progn
                (setq chg (at-bim:--diff-changed-fields e1 e2))
                (if chg
                    (setq changed (cons (list (cons "id" id)
                                              (cons "class" (cdr (assoc "class" e2)))
                                              (cons "type" (cdr (assoc "type" e2)))
                                              (cons "level" (cdr (assoc "level" e2)))
                                              (cons "fields" chg))
                                        changed))
                    (setq unchanged (1+ unchanged))))))
        (foreach pair map1
          (if (null (assoc (car pair) map2))
              (setq removed (cons (list (cons "id" (car pair))
                                        (cons "class" (cdr (assoc "class" (cdr pair))))
                                        (cons "type" (cdr (assoc "type" (cdr pair))))
                                        (cons "level" (cdr (assoc "level" (cdr pair)))))
                                  removed))))
        (list (cons "schema" "atlisp.bim-diff.v1")
              (cons "file1" file1)
              (cons "file2" file2)
              (cons "summary" (list (cons "added" (length added))
                                    (cons "removed" (length removed))
                                    (cons "changed" (length changed))
                                    (cons "unchanged" unchanged)))
              (cons "added" (reverse added))
              (cons "removed" (reverse removed))
              (cons "changed" (reverse changed))))))

(defun at-bim:ai-model-diff-json (file1 file2 opts / res)
  "AI 入口：模型差异比对并返回 JSON 字符串；失败返回 nil。"
  "字符串或 nil"
  "(at-bim:ai-model-diff-json \"a.json\" \"b.json\" nil)"
  (setq res (at-bim:ai-model-diff file1 file2 opts))
  (if res (at-bim:json-enc res) nil))

(defun at-bim:ai-model-diff-export (file1 file2 path / json fp)
  "AI 入口：模型差异比对结果写入 JSON 文件，返回路径或 nil。"
  "字符串或 nil"
  "(at-bim:ai-model-diff-export \"a.json\" \"b.json\" \"diff.json\")"
  (setq json (at-bim:ai-model-diff-json file1 file2 nil))
  (if (null json) nil
      (progn
        (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
        (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "w"))))
        (if (or (null fp) (vl-catch-all-error-p fp)) nil
            (progn (write-line json fp) (close fp) path)))))

(@:add-menu "BIM" "模型差异比对" "(at-bim:ai-model-diff-json \"\" \"\" nil)")

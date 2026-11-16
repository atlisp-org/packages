;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @图库 (at-library) — 本地图库分页浏览与批量预览插入
;; 关键字过滤 → 分页 → 按序号/范围多选 → 单条预览 → 一次给基点批量插入。
;; 纯 AutoLISP 命令行流程，不做 DCL/.NET/WebView2，不改 local-browse/local-preview。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "@图库" "本地图库：分页浏览" "(at-library:local-browse-paged)")

(defun at-library:pick-num-p (s / i ok)
  "字符串是否为正整数。"
  "T / nil"
  "(at-library:pick-num-p \"12\") => T"
  (if (or (not (= (type s) 'STR)) (= s ""))
      nil
      (progn
        (setq i 1 ok T)
        (while (and ok (<= i (strlen s)))
          (if (not (member (substr s i 1)
                           '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9")))
              (setq ok nil))
          (setq i (1+ i)))
        ok)))

(defun at-library:pick-parse (s / toks res pos a b i tk)
  "把 \"1,3-5,7\" 解析成序号表；非法项忽略。"
  "整数表"
  "(at-library:pick-parse \"1,3-5\") => (1 3 4 5)"
  (setq res nil)
  (if (and (= (type s) 'STR) (/= s ""))
      (progn
        (setq toks (string:split s ","))
        (foreach tk toks
          (setq tk (vl-string-trim " " tk))
          (setq pos (vl-string-search "-" tk))
          (cond
            ((and pos
                  (at-library:pick-num-p (substr tk 1 pos))
                  (at-library:pick-num-p (substr tk (+ pos 2))))
             (setq a (atoi (substr tk 1 pos))
                   b (atoi (substr tk (+ pos 2))))
             (if (> a b)
                 (progn (setq i a) (setq a b) (setq b i)))
             (while (<= a b)
               (if (> a 0) (setq res (append res (list a))))
               (setq a (1+ a))))
            ((at-library:pick-num-p tk)
             (if (> (atoi tk) 0)
                 (setq res (append res (list (atoi tk))))))
            (t nil))))
      (setq res nil))
  res)

(defun at-library:pick-page (rows page size / start i res)
  "取 rows 第 page 页（每页 size 条）。"
  "条目列表"
  "(at-library:pick-page rows 1 20)"
  (setq start (* (1- page) size)
        i 0
        res nil)
  (foreach it rows
    (if (and (>= i start) (< i (+ start size)))
        (setq res (append res (list it))))
    (setq i (1+ i)))
  res)

(defun at-library:show-page (page rows labels size / offset i)
  "打印当前页，返回本页第一个条目的全局序号。"
  "整数"
  "(at-library:show-page 1 rows labels 20)"
  (setq offset (* (1- page) size)
        i 0)
  (foreach it (at-library:pick-page rows page size)
    (setq i (1+ i))
    (princ (strcat "\n  " (itoa (+ offset i)) ". "
                   (cdr (assoc it labels)))))
  (+ offset 1))

(defun at-library:local-browse-paged
  (/ roots kw rows page size pages total labels page-rows offset s cmd
     picks picks-add n item view pv refs pt)
  "本地图库分页浏览：关键字过滤、翻页、按序号/范围多选、单条预览、批量插入。
返回插入的块参照表；放弃返回 nil。"
  "ename 列表或 nil"
  "示例: (at-library:local-browse-paged)"
  (setq roots (at-library:local-roots-list))
  (if (null roots)
      (progn
        (princ "\nat-library: 未配置本地图库根目录，请先执行 at-library:local-set-roots。")
        nil)
      (progn
        (setq kw (getstring T "\n关键字（空 = 全部）: ")
              rows (at-library:local-search-multi kw 2000 roots)
              size 20
              page 1
              picks nil)
        (if (null rows)
            (progn (princ "\n没有匹配的图库条目。") nil)
            (progn
              (setq labels (at-library:local-labels rows roots)
                    total (length rows)
                    pages (max 1 (/ (+ total size -1) size)))
              (while
                (progn
                  (if (> page pages) (setq page pages))
                  (if (< page 1) (setq page 1))
                  (princ (strcat "\n\n第 " (itoa page) "/" (itoa pages)
                                 " 页，共 " (itoa total) " 条；已选 "
                                 (itoa (length picks)) " 条"))
                  (setq offset (at-library:show-page page rows labels size))
                  (princ "\n[数字/范围] 加入  [N/P] 翻页  [K] 关键字  [R] 清空  [V n] 预览  [I] 插入  [回车] 结束")
                  (setq s (getstring T "\n操作: "))
                  (setq cmd (strcase (vl-string-trim " " s) T))
                  (cond
                    ((= cmd "") nil)
                    ((= cmd "n") (if (< page pages) (setq page (1+ page))) T)
                    ((= cmd "p") (if (> page 1) (setq page (1- page))) T)
                    ((= cmd "k")
                     (setq kw (getstring T "\n新关键字（空 = 全部）: ")
                           rows (at-library:local-search-multi kw 2000 roots)
                           total (length rows)
                           pages (max 1 (/ (+ total size -1) size))
                           labels (at-library:local-labels rows roots)
                           page 1
                           picks nil)
                     (if (null rows) (princ "\n没有匹配的图库条目。"))
                     T)
                    ((= cmd "r") (setq picks nil) T)
                    ((= cmd "i")
                     (if (null picks)
                         (progn (princ "\n还没有选择条目。") T)
                         (progn
                           (setq pt (getpoint "\n指定插入基点: "))
                           (if (null pt)
                               (progn (princ "\n已取消插入。") T)
                               (progn
                                 (setq refs (at-library:local-insert-items picks pt nil))
                                 (princ (strcat "\n已插入 " (itoa (length refs)) " 个符号。"))
                                 nil)))))
                    ((= (substr cmd 1 1) "v")
                     (setq n (atoi (vl-string-trim " " (substr s 2))))
                     (setq page-rows (at-library:pick-page rows page size))
                     (if (or (< n 1) (> n (length page-rows)))
                         (progn (princ "\n预览序号超出本页范围。") T)
                         (progn
                           (setq item (nth (1- n) page-rows))
                           (setq view (at-library:preview-view-save))
                           (setq pv (at-library:ai-local-preview
                                     (cdr (assoc "file" item)) '(0 0)
                                     (cdr (assoc "root" item)) 1.0 0.0))
                           (if pv
                               (progn
                                 (princ "\n预览中：Enter 保留 / N 删除")
                                 (setq s (getstring T ""))
                                 (if (member (strcase s) '("N"))
                                     (at-library:preview-discard (car pv) view)
                                     (at-library:preview-keep (car pv))))
                               (princ "\n预览失败。"))
                           T)))
                    (t
                     (setq picks-add (at-library:pick-parse s))
                     (if (null picks-add)
                         (progn (princ "\n无法识别的输入。") T)
                         (progn
                           (foreach n picks-add
                             (setq item (nth (1- n) rows))
                             (if (and item (<= n total))
                                 (setq picks (append picks (list item)))))
                           (princ (strcat "\n已选 " (itoa (length picks)) " 条。"))
                           T)))))
              (if refs refs nil)))))))

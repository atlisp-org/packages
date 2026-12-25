;;; at-bms/scene.lsp — 场景联动矩阵（CSV/行数据）

(defun at-bms:--split-csv (line / out cur i n c)
  "简单 CSV 拆行（逗号分隔，去首尾空白；不处理带逗号引号字段）。"
  "字符串列表"
  "(at-bms:--split-csv \"回家,门锁开门,L1-LIGHT-01,ON\")"
  (setq out nil cur "" i 1 n (strlen line))
  (while (<= i n)
    (setq c (substr line i 1))
    (if (= c ",")
        (setq out (cons (vl-string-trim " \t\r\n" cur) out) cur "")
        (setq cur (strcat cur c)))
    (setq i (1+ i)))
  (setq out (cons (vl-string-trim " \t\r\n" cur) out))
  (reverse out))

(defun at-bms:--read-scene-file (path / fp line rows strs first)
  "读取场景 CSV 文件为行列表（跳过表头）。"
  "list 或 nil"
  "(at-bms:--read-scene-file \"d:/tmp/scene.csv\")"
  (setq fp (vl-catch-all-apply 'open (list path "r" "utf8")) rows nil first T)
  (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "r"))))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (progn (princ (strcat "\nat-bms: 场景文件不存在 " path)) nil)
      (progn
        (while (setq line (read-line fp))
          (if (and (stringp line) (/= (vl-string-trim " \t\r\n" line) ""))
              (progn
                (setq strs (at-bms:--split-csv line))
                (if first
                    (setq first nil)
                    (if (>= (length strs) 4)
                        (setq rows (cons (list (nth 0 strs) (nth 1 strs) (nth 2 strs)
                                               (nth 3 strs) (if (nth 4 strs) (nth 4 strs) ""))
                                         rows)))))))
        (close fp)
        (reverse rows))))

(defun at-bms:ai-scene-matrix (opts / file rows raw scenes matrix row s hit)
  "AI 入口：读取场景 CSV / opts rows 并生成场景联动矩阵。
opts 字符串键：file（CSV 路径，缺省 @bms:scene-file）或 rows（(场景 触发 设备 动作 备注) 列表）。
返回 ((\"scenes\" . (场景名...)) (\"rows\" . (((\"scene\" . ...)...)...))
      (\"matrix\" . ((场景 . ((设备 动作)...))...)) (\"sql\" . nil))；空/文件不存在返回 nil+princ。"
  "alist 或 nil"
  "(at-bms:ai-scene-matrix '((\"rows\" . ((\"回家\" \"门锁\" \"L1-LIGHT-01\" \"ON\" \"\")))))"
  (setq file (at-bms:--opt opts "file" nil))
  (if (null file) (setq file (at-bms:--opt opts "scene-file" nil)))
  (if (and (null file) (boundp '@:get-config)) (setq file (@:get-config '@bms:scene-file)))
  (setq raw (at-bms:--opt opts "rows" nil))
  (cond
    (raw
     (setq rows (mapcar '(lambda (x)
                           (list (nth 0 x) (nth 1 x) (nth 2 x) (nth 3 x)
                                 (if (nth 4 x) (nth 4 x) "")))
                        raw)))
    ((and (stringp file) (/= file "") (findfile file))
     (setq rows (at-bms:--read-scene-file (findfile file))))
    (t (setq rows nil)))
  (if (or (null rows) (= (length rows) 0))
      (progn (princ "\nat-bms:ai-scene-matrix: 场景数据为空或文件不存在。") nil)
      (progn
        (setq scenes nil matrix nil)
        (foreach r rows
          (setq s (nth 0 r))
          (if (not (member s scenes)) (setq scenes (cons s scenes)))
          (setq hit (assoc s matrix))
          (if hit
              (setq matrix (subst (cons s (append (cdr hit) (list (list (nth 2 r) (nth 3 r))))) hit matrix))
              (setq matrix (cons (cons s (list (list (nth 2 r) (nth 3 r)))) matrix))))
        (setq rows (mapcar '(lambda (r)
                              (list (cons "scene" (nth 0 r))
                                    (cons "trigger" (nth 1 r))
                                    (cons "device" (nth 2 r))
                                    (cons "action" (nth 3 r))
                                    (cons "remark" (nth 4 r))))
                            rows))
        (list (cons "scenes" (reverse scenes))
              (cons "rows" rows)
              (cons "matrix" (reverse matrix))
              (cons "sql" nil)))))

(defun at-bms:scene-matrix (/ r)
  "命令入口：打印场景联动矩阵。"
  "alist 或 nil"
  "(at-bms:scene-matrix)"
  (setq r (at-bms:ai-scene-matrix nil))
  (if r
      (progn
        (princ (strcat "\n===== 场景矩阵（" (itoa (length (cdr (assoc "scenes" r)))) " 场景 / "
                       (itoa (length (cdr (assoc "rows" r)))) " 行）====="))
        (foreach row (cdr (assoc "rows" r))
          (princ (strcat "\n[" (cdr (assoc "scene" row)) "] "
                         (cdr (assoc "device" row)) " -> " (cdr (assoc "action" row))
                         (if (/= "" (cdr (assoc "remark" row)))
                             (strcat "  ;" (cdr (assoc "remark" row))) "")))))
      (princ "\n无场景数据。"))
  (princ)
  r)

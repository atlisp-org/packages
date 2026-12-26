;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim/progress.lsp — 构件进度/4D 元数据（phase/status/percent/start/end）
;; 数据存构件 LData 的 PROGRESS 子 alist；导出到 JSON/IFC PSet。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@bim:progress-statuses "未开始;进行中;完成"
                 "构件进度允许状态，分号分隔")
(@:add-menu "BIM" "进度设置" "(at-bim:progress-set)")
(@:add-menu "BIM" "进度汇总" "(at-bim:progress-report)")

(defun at-bim:--prog-split (s sep / res cur pos n)
  "按分隔字符串拆分。"
  "字符串列表"
  "(at-bim:--prog-split \"a;b\" \";\")"
  (setq s (if (stringp s) s "")
        n (strlen sep)
        res nil)
  (if (= n 0)
      (list s)
      (progn
        (while (setq pos (vl-string-search sep s))
          (setq cur (substr s 1 pos))
          (if (/= cur "") (setq res (cons cur res)))
          (setq s (substr s (+ pos n 1))))
        (if (/= s "") (setq res (cons s res)))
        (reverse res))))

(defun at-bim:--prog-statuses (/ cfg res)
  "允许的进度状态列表。"
  "字符串列表"
  "(at-bim:--prog-statuses)"
  (setq cfg (@:get-config '@bim:progress-statuses))
  (if (or (null cfg) (= cfg ""))
      (setq cfg "未开始;进行中;完成"))
  (foreach x (at-bim:--prog-split cfg ";")
    (setq res (cons x res)))
  (reverse res))

(defun at-bim:--prog-opt (fields key / p)
  "读取 fields 字符串键（大小写不敏感）。"
  "list（是否找到）或 nil"
  "(at-bim:--prog-opt '(("status" . \"完成\")) \"status\")"
  (setq p (if (listp fields) (assoc key fields) nil))
  (if (or p (null fields))
      (if p (list (list 'found T) (cons 'val (cdr p))) nil)
      ;; 兼容大写键
      (if (assoc (strcase key) fields)
          (list (list 'found T) (cons 'val (cdr (assoc (strcase key) fields))))
          nil)))

(defun at-bim:--prog-ents (sel / ents i r)
  "解析 sel：nil=全图构件/选择集/ename/ename 列表/构件 ID 字符串 → ename 列表。"
  "ename 列表"
  "(at-bim:--prog-ents nil)"
  (cond
    ((null sel) (setq ents (at-bim:elems nil)))
    ((eq 'str (type sel))
     (setq ents nil)
     (foreach e (at-bim:elems nil)
       (if (equal (cdr (assoc "ID" (at-bim:get-data e))) sel)
           (setq ents (cons e ents))))
     (setq ents (reverse ents)))
    ((eq 'ename (type sel)) (setq ents (list sel)))
    ((eq 'pickset (type sel))
     (setq i 0 r nil)
     (while (< i (sslength sel))
       (setq r (cons (ssname sel i) r) i (1+ i)))
     (setq ents (reverse r)))
    ((listp sel) (setq ents sel))
    (t (setq ents nil)))
  ents)

(defun at-bim:--prog-values (data / pr)
  "取构件 PROGRESS alist（默认值补齐）。"
  "alist"
  "(at-bim:--prog-values (at-bim:get-data (car (entsel))))"
  (setq pr (cdr (assoc "PROGRESS" data)))
  (list (cons "phase" (if (assoc "phase" pr) (cdr (assoc "phase" pr)) ""))
        (cons "status" (if (assoc "status" pr) (cdr (assoc "status" pr)) "未开始"))
        (cons "percent" (if (assoc "percent" pr) (cdr (assoc "percent" pr)) 0.0))
        (cons "start" (if (assoc "start" pr) (cdr (assoc "start" pr)) ""))
        (cons "end" (if (assoc "end" pr) (cdr (assoc "end" pr)) ""))))

(defun at-bim:--prog-row (e data / v)
  "构件进度输出行。"
  "alist"
  "(at-bim:--prog-row (car (entsel)) nil)"
  (setq v (at-bim:--prog-values data))
  (list (cons "id" (cdr (assoc "ID" data)))
        (cons "handle" (cdr (assoc 5 (entget e))))
        (cons "phase" (cdr (assoc "phase" v)))
        (cons "status" (cdr (assoc "status" v)))
        (cons "percent" (cdr (assoc "percent" v)))
        (cons "start" (cdr (assoc "start" v)))
        (cons "end" (cdr (assoc "end" v)))))

(defun at-bim:ai-progress-set (sel fields / ents n e data pr p pct st ok)
  "AI 入口：设置构件进度字段（phase/status/percent/start/end）。
   sel: nil=全图/选择集/ename/ename 列表/构件 ID；fields 字符串键 alist。
   percent 0~100 钳制；status 须在 @bim:progress-statuses 内（否则整体返回 nil）。"
  "整数（更新数量）或 nil"
  "(at-bim:ai-progress-set (car (entlast)) '((\"status\" . \"进行中\") (\"percent\" . 50)))"
  (if (or (null fields) (not (listp fields)))
      (progn (princ "\nat-bim:ai-progress-set: fields 无效。") nil)
      (progn
        ;; 先校验状态
        (setq p (at-bim:--prog-opt fields "status"))
        (if p
            (progn
              (setq st (cdr (assoc 'val p)))
              (if (not (member st (at-bim:--prog-statuses)))
                  (setq ok nil)
                  (setq ok T)))
            (setq ok T))
        (if (not ok)
            (progn (princ (strcat "\nat-bim:ai-progress-set: 非法状态 "
                                  (vl-princ-to-string st))) nil)
            (progn
              (setq ents (at-bim:--prog-ents sel)
                    n 0)
              (foreach e ents
                (setq data (at-bim:get-data e))
                (if data
                    (progn
                      (setq pr (at-bim:--prog-values data))
                      ;; 逐键更新
                      (if (setq p (at-bim:--prog-opt fields "phase"))
                          (setq pr (subst (cons "phase" (cdr (assoc 'val p))) (assoc "phase" pr) pr)))
                      (if (setq p (at-bim:--prog-opt fields "status"))
                          (setq pr (subst (cons "status" (cdr (assoc 'val p))) (assoc "status" pr) pr)))
                      (if (setq p (at-bim:--prog-opt fields "percent"))
                          (progn
                            (setq pct (cdr (assoc 'val p)))
                            (if (stringp pct) (setq pct (atof pct)))
                            (if (not (numberp pct)) (setq pct 0.0))
                            (if (< pct 0.0) (setq pct 0.0))
                            (if (> pct 100.0) (setq pct 100.0))
                            (setq pr (subst (cons "percent" (float pct)) (assoc "percent" pr) pr))))
                      (if (setq p (at-bim:--prog-opt fields "start"))
                          (setq pr (subst (cons "start" (if (stringp (cdr (assoc 'val p))) (cdr (assoc 'val p)) "")) (assoc "start" pr) pr)))
                      (if (setq p (at-bim:--prog-opt fields "end"))
                          (setq pr (subst (cons "end" (if (stringp (cdr (assoc 'val p))) (cdr (assoc 'val p)) "")) (assoc "end" pr) pr)))
                      (setq data (cons (cons "PROGRESS" pr)
                                       (vl-remove-if (function (lambda (x) (equal (car x) "PROGRESS"))) data)))
                      (if (at-bim:set-data e data) (setq n (1+ n))))))
              n)))))

(defun at-bim:ai-progress-get (sel / ents rows e data)
  "AI 入口：读取构件进度；单 ename/ID 返回单行 alist，其余返回行列表。"
  "alist 或 alist 列表"
  "(at-bim:ai-progress-get nil)"
  (setq ents (at-bim:--prog-ents sel)
        rows nil)
  (foreach e ents
    (setq data (at-bim:get-data e))
    (if data (setq rows (cons (at-bim:--prog-row e data) rows))))
  (setq rows (reverse rows))
  (if (or (eq 'ename (type sel)) (eq 'str (type sel)))
      (if rows (car rows) nil)
      rows))

(defun at-bim:ai-progress-list (phase status / ents rows e data v)
  "AI 入口：按 phase/status 过滤列出构件进度行（nil=不限）。"
  "alist 列表"
  "(at-bim:ai-progress-list nil \"完成\")"
  (setq ents (at-bim:elems nil)
        rows nil)
  (foreach e ents
    (setq data (at-bim:get-data e))
    (if data
        (progn
          (setq v (at-bim:--prog-values data))
          (if (and (or (null phase) (= phase ""))
                   (or (null status) (= status ""))
                   nil) nil nil)
          (if (and (or (null phase) (= phase "") (equal phase (cdr (assoc "phase" v))))
                   (or (null status) (= status "") (equal status (cdr (assoc "status" v)))))
              (setq rows (cons (at-bim:--prog-row e data) rows))))))
  (if rows (reverse rows) nil))

(defun at-bim:--prog-add-stat (tbl key percent / hit)
  "统计行累加（count/percent-sum）。"
  "alist"
  "(at-bim:--prog-add-stat nil \"A\" 10.0)"
  (if (setq hit (assoc key tbl))
      (subst (cons key (list (1+ (nth 0 (cdr hit)))
                             (+ (nth 1 (cdr hit)) percent)))
             hit tbl)
      (cons (cons key (list 1 percent)) tbl)))

(defun at-bim:ai-progress-report ( / ents e data v phase status pct total
                                   byphase bystatus rows out)
  "AI 入口：进度汇总（总数/按阶段/按状态/平均百分比）。"
  "alist"
  "(at-bim:ai-progress-report)"
  (setq ents (at-bim:elems nil)
        total 0
        byphase nil
        bystatus nil)
  (foreach e ents
    (setq data (at-bim:get-data e))
    (if data
        (progn
          (setq v (at-bim:--prog-values data)
                phase (cdr (assoc "phase" v))
                status (cdr (assoc "status" v))
                pct (cdr (assoc "percent" v)))
          (if (not (numberp pct)) (setq pct 0.0))
          (setq total (1+ total)
                byphase (at-bim:--prog-add-stat byphase (if (= phase "") "(未分阶段)" phase) pct)
                bystatus (at-bim:--prog-add-stat bystatus status pct)))))
  (setq rows nil)
  (foreach p (reverse byphase)
    (setq rows (cons (list (cons "phase" (car p))
                           (cons "count" (nth 0 (cdr p)))
                           (cons "avg-percent" (/ (nth 1 (cdr p)) (max 1 (nth 0 (cdr p))))))
                     rows)))
  (setq out nil)
  (foreach p (reverse bystatus)
    (setq out (cons (list (cons "status" (car p))
                          (cons "count" (nth 0 (cdr p)))
                          (cons "avg-percent" (/ (nth 1 (cdr p)) (max 1 (nth 0 (cdr p))))))
                    out)))
  (list (cons "total" total)
        (cons "by-phase" (reverse rows))
        (cons "by-status" (reverse out))))

(defun at-bim:progress-set (/ sel fields e)
  "交互：选择 BIM 构件并输入进度字段（phase/status/percent/start/end）。"
  "整数或 nil"
  "(at-bim:progress-set)"
  (setq sel (ssget '((0 . "*"))))
  (if (null sel)
      (progn (princ "\n未选择构件。") nil)
      (progn
        (setq fields nil)
        (setq e (getstring T "\n阶段 phase（回车跳过）: "))
        (if (/= e "") (setq fields (cons (cons "phase" e) fields)))
        (setq e (getstring T (strcat "\n状态 [" (string:from-list (at-bim:--prog-statuses) "/") "]（回车跳过）: ")))
        (if (/= e "") (setq fields (cons (cons "status" e) fields)))
        (setq e (getreal "\n完成百分比 0~100（回车跳过）: "))
        (if (numberp e) (setq fields (cons (cons "percent" e) fields)))
        (if fields
            (at-bim:ai-progress-set sel fields)
            (progn (princ "\n未输入进度字段。") nil)))))

(defun at-bim:progress-report (/ res)
  "交互：打印进度汇总。"
  "alist"
  "(at-bim:progress-report)"
  (setq res (at-bim:ai-progress-report))
  (princ (strcat "\n[BIM 进度] 构件 " (itoa (cdr (assoc "total" res))) " 个"))
  (foreach p (cdr (assoc "by-status" res))
    (princ (strcat "\n  " (cdr (assoc "status" p)) "：" (itoa (cdr (assoc "count" p)))
                   " 个，平均 " (rtos (cdr (assoc "avg-percent" p)) 2 1) "%")))
  res)

(princ)

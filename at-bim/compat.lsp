;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / compat.lsp — 多 CAD 兼容性自测（AutoCAD / GStarCAD / BricsCAD / ZWCAD）
;; 无交互入口 at-bim:ai-compat：在当前图形内跑核心链路并自动清理，便于把
;; 各平台结果回填 PLAN.md §7.1 CAD 矩阵。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "兼容性自测" "(princ (at-bim:ai-compat))")

(defvar '*at-bim:compat-version* "1" "兼容性自测报告格式版本")

(defun at-bim:compat-platform (/ p v)
  "识别当前 CAD 平台（小写）：autocad/zwcad/gstarcad/bricscad，兜底读 product/PROGRAM。"
  "字符串"
  "示例: (at-bim:compat-platform) => \"gstarcad\""
  (setq p "")
  (cond
    ((and (boundp 'is-bricscad) is-bricscad) (setq p "bricscad"))
    ((and (boundp 'is-gstarcad) is-gstarcad) (setq p "gstarcad"))
    ((and (boundp 'is-gcad) is-gcad) (setq p "gstarcad"))
    ((and (boundp 'is-zwcad) is-zwcad) (setq p "zwcad"))
    ((and (boundp 'is-autocad) is-autocad) (setq p "autocad")))
  (if (= p "")
      (progn
        (setq v (vl-catch-all-apply 'getvar (list "product")))
        (if (vl-catch-all-error-p v) (setq v nil))
        (if (or (null v) (= v ""))
            (progn
              (setq v (vl-catch-all-apply 'getvar (list "PROGRAM")))
              (if (vl-catch-all-error-p v) (setq v nil))))
        (if (or (null v) (= v ""))
            (setq p "unknown")
            (setq p (strcase v T)))))
  p)

(defun at-bim:compat-cad-id (/ p v)
  "读取当前 CAD 的 PROGRAM/ACADVER 标识串，失败用 ? 占位。"
  "字符串"
  "示例: (at-bim:compat-cad-id)"
  (setq p (vl-catch-all-apply 'getvar (list "PROGRAM")))
  (if (vl-catch-all-error-p p) (setq p nil))
  (setq v (vl-catch-all-apply 'getvar (list "ACADVER")))
  (if (vl-catch-all-error-p v) (setq v nil))
  (strcat (if p p "?") " " (if v v "?")))

(defun at-bim:compat-call (fn args / r)
  "安全调用函数：正常返回 (结果 . nil)，异常返回 (nil . 错误消息)。"
  "cons"
  "示例: (at-bim:compat-call 'at-bim:probe nil)"
  (setq r (vl-catch-all-apply fn args))
  (if (vl-catch-all-error-p r)
      (cons nil (vl-catch-all-error-message r))
      (cons r nil)))

(defun at-bim:compat-near-p (a b tol)
  "数值 a 与 b 在容差 tol 内返回 T，否则 nil。"
  "T / nil"
  "示例: (at-bim:compat-near-p 3.6 3.6001 0.001) => T"
  (and (numberp a) (numberp b) (<= (abs (- (float a) (float b))) tol)))

(defun at-bim:compat-vol (en / v)
  "取实体体积（mm³）；失败返回 nil。"
  "实数或 nil"
  "示例: (at-bim:compat-vol (entlast))"
  (if (null en)
      nil
      (progn
        (setq v (vl-catch-all-apply 'vla-get-Volume (list (at-bim:->obj en))))
        (if (vl-catch-all-error-p v) nil v))))

(defun at-bim:compat-temp (ext / dir p)
  "生成临时文件路径（优先 vl-filename-mktemp，失败退回 TEMPPREFIX）。"
  "字符串"
  "示例: (at-bim:compat-temp \"json\")"
  (setq dir (vl-catch-all-apply 'getvar (list "TEMPPREFIX")))
  (if (or (vl-catch-all-error-p dir) (null dir)) (setq dir ""))
  (setq p (vl-catch-all-apply
            'vl-filename-mktemp
            (list "atbim-compat" (if (= dir "") nil dir) (strcat "." ext))))
  (if (or (vl-catch-all-error-p p) (null p))
      (setq p (strcat dir "atbim-compat." ext)))
  p)

(defun at-bim:compat-handles (/ e h out)
  "返回当前图形全部图元的句柄表，用于自测后清理。"
  "字符串列表"
  "示例: (at-bim:compat-handles)"
  (setq e (entnext)
        out nil)
  (while e
    (setq h (cdr (assoc 5 (entget e))))
    (if h (setq out (cons h out)))
    (setq e (entnext e)))
  out)

(defun at-bim:compat-cleanup (old / e ne h n)
  "删除快照 old 之后新建的图元，返回删除数量。"
  "整数"
  "示例: (at-bim:compat-cleanup old-handles)"
  (setq e (entnext)
        n 0)
  (while e
    (setq h (cdr (assoc 5 (entget e)))
          ne (entnext e))
    (if (and h (not (member h old)))
        (progn
          (vl-catch-all-apply 'entdel (list e))
          (setq n (1+ n))))
    (setq e ne))
  n)

(defun at-bim:compat-proj-restore (old)
  "恢复自测前的项目 LData；old 为 nil 时删除项目键。"
  "nil"
  "示例: (at-bim:compat-proj-restore old-proj)"
  (if old
      (vl-catch-all-apply 'vlax-ldata-put
                          (list (namedobjdict) *at-bim:proj-key* old))
      (vl-catch-all-apply 'vlax-ldata-delete
                          (list (namedobjdict) *at-bim:proj-key*)))
  (princ))

(defun at-bim:compat-checks (jpath ipath
                             / checks cr col w opn vol jp obj ires nimp rep s)
  "执行核心链路检查（不清理），返回 (检查名 . 是否通过) 列表。"
  "list"
  "示例: (at-bim:compat-checks jpath ipath)"
  (setq checks nil)
  ;; 1. 能力探测 + 布尔操作码
  (setq cr (at-bim:compat-call 'at-bim:probe nil))
  (setq checks
        (cons (cons "probe"
                    (and (car cr)
                         *at-bim:bool-map*
                         (= (length *at-bim:bool-map*) 3)))
              checks))
  ;; 2. 柱（vla-AddBox 快路径）400×400×3000 = 0.48 m³
  (setq cr (at-bim:compat-call 'at-bim:ai-column
                               (list '(1000.0 1000.0) "RECT"
                                     400.0 400.0 3000.0 0.0 nil)))
  (setq col (car cr))
  (setq vol (at-bim:compat-vol col))
  (setq checks
        (cons (cons "column"
                    (and col
                         (at-bim:compat-near-p vol 480000000.0 100000.0)
                         (equal (at-bim:class-of col) 2)))
              checks))
  ;; 3. 墙（region + extrude）6000×200×3000 = 3.6 m³
  (setq cr (at-bim:compat-call 'at-bim:ai-wall
                               (list '((0.0 0.0) (6000.0 0.0))
                                     200.0 3000.0 0.0 nil)))
  (setq w (car cr))
  (setq vol (at-bim:compat-vol w))
  (setq checks
        (cons (cons "wall"
                    (and w
                         (at-bim:compat-near-p vol 3600000000.0 1000000.0)
                         (equal (at-bim:class-of w) 1)))
              checks))
  ;; 4. 开洞（vla-Boolean 差集）→ 3.6 - 0.42 = 3.18 m³
  (setq opn (if w
                (car (at-bim:compat-call
                       'at-bim:ai-opening
                       (list w '(3000.0 0.0) 1000.0 2100.0 0.0 "DOOR")))))
  (setq vol (at-bim:compat-vol w))
  (setq checks
        (cons (cons "opening"
                    (and opn
                         (stringp opn)
                         (at-bim:compat-near-p vol 3180000000.0 1000000.0)
                         (equal (length (at-bim:wall-openings w)) 1)))
              checks))
  ;; 5. JSON 导出 → 解析校验；再导入验证往返（清理阶段统一删除）
  (setq jp (car (at-bim:compat-call 'at-bim:ai-export-json (list jpath))))
  (setq obj nil)
  (if (and jp (findfile jpath))
      (progn
        (setq obj (vl-catch-all-apply
                    'at-bim:json-parse
                    (list (at-bim:join (at-bim:read-lines jpath) "\n"))))
        (if (vl-catch-all-error-p obj) (setq obj nil))))
  (setq checks
        (cons (cons "json-out"
                    (and (listp obj)
                         (equal (cdr (assoc "format" obj)) "at-bim/1")
                         (>= (length (cdr (assoc "elements" obj))) 2)))
              checks))
  (setq ires (car (at-bim:compat-call 'at-bim:ai-import-json (list jpath))))
  (setq nimp 0)
  (if (and (stringp ires)
           (not (vl-string-search "FAIL" ires))
           (vl-string-search "imported=" ires))
      (setq nimp (atoi (substr ires (+ (vl-string-search "imported=" ires) 10)))))
  (setq checks
        (cons (cons "json-in" (and (>= nimp 2) jp))
              checks))
  ;; 6. IFC 导出（含头/尾/纯 ASCII/引用完整性校验）
  (setq rep (car (at-bim:compat-call 'at-bim:ai-export-ifc (list ipath))))
  (setq checks
        (cons (cons "ifc"
                    (and (stringp rep)
                         (findfile ipath)
                         (vl-string-search "header=OK" rep)
                         (vl-string-search "footer=OK" rep)
                         (vl-string-search "ascii=OK" rep)
                         (vl-string-search "dangling=0" rep)))
              checks))
  ;; 7. 明细表汇总
  (setq s (car (at-bim:compat-call 'at-bim:ai-schedule nil)))
  (setq checks
        (cons (cons "schedule"
                    (and (stringp s)
                         (vl-string-search "WALL" s)
                         (vl-string-search "COLUMN" s)))
              checks))
  ;; 8. 三维协同导入最小切片（材质映射 + 空间平立剖）
  (setq cr (at-bim:compat-call 'at-bim:interop-checks nil))
  (if (and (car cr) (listp (car cr)))
      (setq checks (append checks (car cr)))
      (setq checks (append checks (list (cons "interop" nil)))))
  (reverse checks))

(defun at-bim:ai-compat (/ old-env old-ents old-proj old-count jpath ipath
                         body checks leftover msg npass nfail errmsg c)
  "AI 调用入口：在当前图形内执行多 CAD 兼容性自测并返回单行报告。
覆盖能力探测、柱/墙/开洞、JSON 导出与导入、IFC 导出校验、明细表；
测试后自动恢复系统变量/项目 LData，删除新建图元与临时文件。
建议在空图形中运行；返回值可直接写入文件，回填 PLAN.md §7.1 CAD 矩阵。"
  "string"
  "示例: (at-bim:ai-compat)"
  (setq old-env (at-bim:env-save)
        old-ents (at-bim:compat-handles)
        old-proj (at-bim:proj-all)
        old-count (length (at-bim:elems nil))
        jpath (at-bim:compat-temp "json")
        ipath (at-bim:compat-temp "ifc"))
  (setq body (vl-catch-all-apply 'at-bim:compat-checks (list jpath ipath)))
  (if (vl-catch-all-error-p body)
      (setq errmsg (vl-catch-all-error-message body)
            checks (list (cons "checks" nil)))
      (setq checks body))
  (vl-catch-all-apply 'at-bim:compat-cleanup (list old-ents))
  (at-bim:env-restore old-env)
  (at-bim:compat-proj-restore old-proj)
  (if (findfile jpath)
      (vl-file-delete jpath))
  (if (findfile ipath)
      (vl-file-delete ipath))
  (setq leftover (- (length (at-bim:elems nil)) old-count))
  (setq checks
        (append checks
                (list (cons "cleanup"
                            (and (zerop leftover)
                                 (null (findfile jpath))
                                 (null (findfile ipath)))))))
  (setq msg ""
        npass 0
        nfail 0)
  (foreach c checks
    (if (cdr c)
        (setq npass (1+ npass))
        (setq nfail (1+ nfail)))
    (setq msg (strcat msg (if (= msg "") "" " ")
                      (car c) "=" (if (cdr c) "OK" "FAIL"))))
  (strcat "compat=" *at-bim:compat-version*
          " platform=" (at-bim:compat-platform)
          " cad=" (at-bim:compat-cad-id)
          " pass=" (itoa npass) " fail=" (itoa nfail)
          " | " msg
          (if errmsg (strcat " | error=" errmsg) "")))

(princ)

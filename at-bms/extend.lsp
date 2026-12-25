;;; at-bms/extend.lsp — 点位校验 / 场景出表 / 交付片段（B4）

(defun at-bms:ai-validation (ss opts / points rows seen id issues bycode c p hit devtype)
  "AI 入口：点位数据质量校验。
检查：BMS-ID-DUP（设备编号重复）、BMS-NO-ROOM（点位无房间归属）、
BMS-NO-PROTOCOL（有类型无协议，含未知类型）、BMS-UNKNOWN-TYPE（未知设备类型）。
返回 alist（schema atlisp.bms-validation.v1）。"
  "alist"
  "(at-bms:ai-validation nil nil)"
  (setq points (at-bms:ai-point-list ss (cons (cons "include-unmatched" T) opts))
        issues nil seen nil)
  (foreach p points
    (setq id (cdr (assoc "id" p))
          devtype (cdr (assoc "type" p))
          room (cdr (assoc "room" p))
          c (cdr (assoc "protocol" p)))
    (if (and id (assoc id seen))
        (setq issues (cons (list (cons "code" "BMS-ID-DUP") (cons "id" id)
                                 (cons "reason" "设备编号重复")) issues)))
    (if (and id (null (assoc id seen))) (setq seen (cons (cons id T) seen)))
    (if (or (null room) (= room ""))
        (setq issues (cons (list (cons "code" "BMS-NO-ROOM") (cons "id" id)
                                 (cons "reason" "点位无房间归属")) issues)))
    (if (or (null c) (= c "") (member devtype '("未知")))
        (setq issues (cons (list (cons "code" "BMS-NO-PROTOCOL") (cons "id" id)
                                 (cons "reason" "缺协议或未知设备类型")) issues)))
    (if (member devtype '("未知"))
        (setq issues (cons (list (cons "code" "BMS-UNKNOWN-TYPE") (cons "id" id)
                                 (cons "reason" "未知设备类型")) issues))))
  (setq bycode nil)
  (foreach it issues
    (setq c (cdr (assoc "code" it)))
    (setq hit (assoc c bycode))
    (setq bycode (if hit (subst (cons c (1+ (cdr hit))) hit bycode)
                     (cons (cons c 1) bycode))))
  (list (cons "schema" "atlisp.bms-validation.v1")
        (cons "total" (length points))
        (cons "violations" issues)
        (cons "summary" (list (cons "total" (length issues))
                              (cons "by_code" (reverse bycode))))))

(defun at-bms:ai-scene-table (opts pt / sc rows matrix header data ent)
  "AI 入口：场景矩阵输出到 CAD 表格（优先 at-stat:make-table，失败回退文字行）。
opts 同 ai-scene-matrix；pt 插入点（默认 '(0 0 0)）。
返回表格/文字图元 ename，失败 nil。"
  "ename 或 nil"
  "(at-bms:ai-scene-table (list (cons \"file\" \"scene.csv\")) '(0 0 0))"
  (setq sc (at-bms:ai-scene-matrix opts))
  (if (null sc) nil
      (progn
        (setq header '("场景" "触发条件" "设备编号" "动作" "备注")
              data nil)
        (foreach r (cdr (assoc "rows" sc))
          (setq data (cons (list (cdr (assoc "scene" r))
                                 (cdr (assoc "trigger" r))
                                 (cdr (assoc "device" r))
                                 (cdr (assoc "action" r))
                                 (cdr (assoc "remark" r)))
                           data)))
        (setq data (reverse data))
        (if (null at-stat:make-table)
            (vl-catch-all-apply 'require (list 'at-stat:*)))
        (setq ent (if at-stat:make-table
                      (vl-catch-all-apply 'at-stat:make-table
                                          (list "智能建筑场景联动矩阵" header data (if pt pt (list 0 0 0))))
                      nil))
        (if (or (null ent) (vl-catch-all-error-p ent))
            (progn
              (at-bms:--ensure-layer-at *at-bms:layer-table* 7)
              (setq ent (at-bms:--draw-table-text "智能建筑场景联动矩阵" header data (if pt pt (list 0 0 0))))
              (if ent ent nil))
            ent))))

(defun at-bms:--ensure-layer-at (name color)
  "确保图层存在。"
  "字符串"
  "(at-bms:--ensure-layer-at \"BMS-TABLE\" 7)"
  (if (null (tblsearch "LAYER" name))
      (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                     '(100 . "AcDbLayerTableRecord") (cons 2 name)
                     '(70 . 0) (cons 62 color) '(6 . "Continuous"))))
  name)

(defun at-bms:--draw-table-text (title header data pt / x y h e first out row)
  "回退绘制：文字表格（返回最后图元 ename）。"
  "ename 或 nil"
  "(at-bms:--draw-table-text \"T\" '(\"a\") nil '(0 0 0))"
  (setq x (car pt) y (cadr pt) h 250.0 first T out nil)
  (foreach row (cons header data)
    (setq e (entmakex (list '(0 . "TEXT") (cons 8 *at-bms:layer-table*)
                            (cons 10 (list x y 0.0)) (cons 40 h)
                            (cons 1 (strcat (if first (strcat title " | ") "")
                                            (at-bms:--join-row row))))))
    (setq out (cons e out) first nil
          y (- y (* h 1.6))))
  (car out))

(defun at-bms:--join-row (row / out)
  "行拼接。"
  "字符串"
  "(at-bms:--join-row '(\"a\" \"b\"))"
  (setq out "")
  (foreach x row
    (setq out (if (= out "") (vl-princ-to-string x)
                 (strcat out " | " (vl-princ-to-string x)))))
  out)

(defun at-bms:ai-handover-fragment (path opts)
  "AI 入口：生成交付包 bms.json 片段（与 ai-export 相同，便于 at-digital include-bms 调用），
返回路径或 nil。"
  "字符串或 nil"
  "(at-bms:ai-handover-fragment \"d:/out/bms.json\" nil)"
  (at-bms:ai-export path opts))

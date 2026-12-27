;; test.lsp — at-arch 纯逻辑自测（不绘图）
(setq at-arch:*test-pass* 0
      at-arch:*test-fail* 0
      at-arch:*test-fails* nil)

(defun at-arch:test-check (name cond)
  (if cond
      (progn (setq at-arch:*test-pass* (1+ at-arch:*test-pass*)) T)
      (progn
        (setq at-arch:*test-fail* (1+ at-arch:*test-fail*)
              at-arch:*test-fails* (cons name at-arch:*test-fails*))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun at-arch:test-near (name got exp tol)
  (at-arch:test-check name
    (and (numberp got) (<= (abs (- got exp)) tol))))

(defun at-arch:test-run (/ p xs pieces lens pair cell r rows g row)
  (setq at-arch:*test-pass* 0
        at-arch:*test-fail* 0
        at-arch:*test-fails* nil)
  (princ "\n=== at-arch 纯逻辑自测 ===")

  (setq cell (at-arch:room-pad 5 2))
  (at-arch:test-check "room-pad 5 2" (= "05" cell))
  (setq pair (at-arch:room-name-by-rule "prefix" "办公室" 3 "1" 2))
  (at-arch:test-check "prefix 规则名称" (= "办公室03" (car pair)))
  (at-arch:test-check "prefix 规则编号" (= "03" (cdr pair)))
  (setq pair (at-arch:room-name-by-rule "floor" "" 7 "3" 2))
  (at-arch:test-check "floor 规则名称" (= "3-07" (car pair)))
  (at-arch:test-check "floor 规则编号" (= "3-07" (cdr pair)))
  (setq pair (at-arch:room-name-by-rule "floor" "办公室" 7 "3" 2))
  (at-arch:test-check "floor 前缀名称" (= "办公室07" (car pair)))
  (at-arch:test-check "floor 前缀编号" (= "3-07" (cdr pair)))
  (at-arch:test-check "未知规则返回 nil"
    (null (at-arch:room-name-by-rule "bad" "x" 1 "1" 2)))

  ;; R1 房间数据访问层
  (at-arch:test-check "space-info 非图元返回 nil"
    (null (at-arch:space-info nil)))
  (at-arch:test-check "space-info 非 ename 返回 nil"
    (null (at-arch:space-info "x")))
  (at-arch:test-check "space-get 无效图元返回 nil"
    (null (at-arch:space-get nil 1)))
  (at-arch:test-near "space-area-value 数字字符串"
    (at-arch:space-area-value "3.5") 3.5 1e-9)
  (at-arch:test-check "space-area-value 空串 -> nil"
    (null (at-arch:space-area-value "")))
  (at-arch:test-check "space-area-value nil -> nil"
    (null (at-arch:space-area-value nil)))

  (setq p (at-arch:hole-points '(0 0) 900 240 "RECT" 0.0))
  (at-arch:test-check "hole-points 4 点" (= 4 (length p)))
  (at-arch:test-near "hole-points 右上 X" (car (car p)) 450.0 1e-9)
  (at-arch:test-near "hole-points 右上 Y" (cadr (car p)) 120.0 1e-9)
  (at-arch:test-check "hole-points CIRCLE= nil"
    (null (at-arch:hole-points '(0 0) 600 240 "CIRCLE" 0.0)))

  (setq xs (mapcar 'car p))
  (at-arch:test-near "hole-points 宽" (- (apply 'max xs) (apply 'min xs)) 900.0 1e-9)

  (setq pieces (at-arch:split-poly
                 '((0 0) (6000 0))
                 '(1350 -500) '(1350 500)
                 '(2250 -500) '(2250 500)))
  (at-arch:test-check "split-poly 2 段" (= 2 (length pieces)))
  (setq lens (mapcar (function (lambda (r) (distance (car r) (car (reverse r))))) pieces))
  (at-arch:test-near "split-poly 短段" (apply 'min lens) 1350.0 1e-6)
  (at-arch:test-near "split-poly 长段" (apply 'max lens) 3750.0 1e-6)

  ;; R1.4 采光系数估算
  (at-arch:test-near "daylight-coefficient 3/15"
    (at-arch:daylight-coefficient 3.0 15.0) 3.36 1e-9)
  (at-arch:test-check "daylight-coefficient 地面为 0 -> nil"
    (null (at-arch:daylight-coefficient 3.0 0.0)))
  (at-arch:test-near "daylight-limit 办公室"
    (at-arch:daylight-limit "办公室") 2.0 1e-9)
  (at-arch:test-near "daylight-limit 走廊"
    (at-arch:daylight-limit "走廊") 0.5 1e-9)
  (at-arch:test-check "daylight-limit 未匹配 -> nil"
    (null (at-arch:daylight-limit "设备机房")))
  (setq r (at-arch:daylight-room-result "办公室" 3.0 15.0))
  (at-arch:test-check "daylight-room-result 合规"
    (and (= "合规" (cdr (assoc "verdict" r)))
         (cdr (assoc "ok" r))))
  (setq r (at-arch:daylight-room-result "办公室" 1.0 15.0))
  (at-arch:test-check "daylight-room-result 不合规"
    (and (= "不合规" (cdr (assoc "verdict" r)))
         (not (cdr (assoc "ok" r)))))

  ;; F2 面积汇总报告
  (at-arch:test-check "floor-label 从编号 3-07 取层"
    (= "3" (at-arch:floor-label "办公室03" "3-07" 0.0)))
  (at-arch:test-check "floor-label 从名称 3层 取层"
    (= "3" (at-arch:floor-label "3层办公室" "" 0.0)))
  (at-arch:test-check "floor-label 优先 Z"
    (= "3.6" (at-arch:floor-label "3层办公室" "3-07" 3.6)))
  (at-arch:test-check "floor-label 无层信息"
    (= "未分层" (at-arch:floor-label "办公室" "" 0.0)))
  (setq rows (at-arch:area-group
               '(("1" "办公室" 10.0) ("1" "办公室" 5.0)
                 ("2" "会议室" 20.0) ("1" "走廊" 7.0))))
  (at-arch:test-check "area-group 3 组" (= 3 (length rows)))
  (setq g nil)
  (foreach row rows
    (if (and (= "1" (car row)) (= "办公室" (cadr row)))
        (setq g row)))
  (at-arch:test-check "area-group 合计数量" (= 2 (caddr g)))
  (at-arch:test-near "area-group 合计面积" (cadddr g) 15.0 1e-9)
  (at-arch:test-check "area-group 按层排序" (= "1" (car (car rows))))
  (at-arch:test-check "csv-cell 逗号转义"
    (= "\"a,b\"" (at-arch:csv-cell "a,b")))
  (at-arch:test-check "csv-cell 引号转义"
    (= "\"a\"\"b\"" (at-arch:csv-cell "a\"b")))
  (setq r (at-arch:area-report-csv-rows
            (list (cons "rows" nil) (cons "total" 0.0))))
  (at-arch:test-check "area-report-csv-rows 空数据仅表头"
    (and (= 1 (length r)) (= "楼层" (car (car r)))))

  ;; F3 窗地比报告
  (at-arch:test-near "w/ua-limit 办公室"
    (at-arch:w/ua-limit "办公室") 0.2 1e-9)
  (at-arch:test-check "w/ua-limit 未匹配"
    (null (at-arch:w/ua-limit "设备机房")))
  (setq r (at-arch:w/ua-result "01" "办公室" 3.0 10.0))
  (at-arch:test-near "w/ua-result 窗地比" (cdr (assoc "ratio" r)) 0.3 1e-9)
  (at-arch:test-check "w/ua-result 合规"
    (and (cdr (assoc "ok" r))
         (= "合规" (cdr (assoc "verdict" r)))))
  (setq r (at-arch:w/ua-result "02" "办公室" 1.0 10.0))
  (at-arch:test-check "w/ua-result 不合规"
    (and (null (cdr (assoc "ok" r)))
         (= "不合规" (cdr (assoc "verdict" r)))))
  (setq rows (at-arch:w/space-bad-results (list r)))
  (at-arch:test-check "w/space-bad-results 筛选" (= 1 (length rows)))
  (setq rows (at-arch:w/space-csv-rows (list r)))
  (at-arch:test-check "w/space-csv-rows 表头+行"
    (and (= 2 (length rows)) (= "房间编号" (car (car rows)))))

  (princ (strcat "\n结果: " (itoa at-arch:*test-pass*) " 通过 / "
                 (itoa at-arch:*test-fail*) " 失败"))
  (zerop at-arch:*test-fail*))

(princ "\n;; at-arch tests loaded. Run (at-arch:test-run).\n")

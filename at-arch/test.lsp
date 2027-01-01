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

(defun at-arch:test-run (/ p xs pieces lens pair cell r rows g row reg ua ua-orig
                          m m2 m3 bad d actual dw am ff dd)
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

  ;; I1 插入参数化：车位图块名归一化
  (at-arch:test-check "parking-dwgname nil -> 车位"
    (= "车位" (at-arch:parking-dwgname nil)))
  (at-arch:test-check "parking-dwgname 空串 -> 车位"
    (= "车位" (at-arch:parking-dwgname "")))
  (at-arch:test-check "parking-dwgname 保留指定名"
    (= "机械车位" (at-arch:parking-dwgname "机械车位")))

  ;; I2 下载轮询：已存在立即返回，缺失且超时 0 立即返回 nil
  (at-arch:test-check "wait-file 非法路径 -> nil"
    (null (at-arch:wait-file nil 0 0.1)))
  (at-arch:test-check "wait-file 空串 -> nil"
    (null (at-arch:wait-file "" 0 0.1)))
  (at-arch:test-check "wait-file 缺失且 timeout=0 -> nil"
    (null (at-arch:wait-file "packages/at-arch/__no_such_file__.dwg" 0 0.1)))
  (at-arch:test-check "wait-file 已存在立即返回"
    (and (findfile "packages/at-arch/lib.lsp")
         (= (findfile "packages/at-arch/lib.lsp")
            (at-arch:wait-file "packages/at-arch/lib.lsp" 5 0.1))))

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

  ;; R1.2 节能限值校核（GB55015 / 河北75% / 天津DB29-1）
  (foreach reg '("gb55015" "hebei" "tianjin")
    (at-arch:test-check (strcat reg " 限值结构有效")
      (at-arch:energy-limits-valid-p (at-arch:energy-limits-for reg))))
  (at-arch:test-near "gb55015 3层体形系数" (at-arch:energy-shape-limit 3 "gb55015") 0.57 1e-9)
  (at-arch:test-near "gb55015 4层体形系数" (at-arch:energy-shape-limit 4 "gb55015") 0.33 1e-9)
  (at-arch:test-near "gb55015 南向窗墙比" (at-arch:energy-wwr-limit "南" "gb55015") 0.50 1e-9)
  (at-arch:test-near "gb55015 北向窗墙比" (at-arch:energy-wwr-limit "北" "gb55015") 0.30 1e-9)
  (at-arch:test-near "gb55015 东向窗墙比" (at-arch:energy-wwr-limit "东" "gb55015") 0.35 1e-9)
  (at-arch:test-near "gb55015 西向窗墙比" (at-arch:energy-wwr-limit "西" "gb55015") 0.35 1e-9)
  (at-arch:test-near "hebei 3层体形系数" (at-arch:energy-shape-limit 3 "hebei") 0.57 1e-9)
  (at-arch:test-near "hebei 4层体形系数" (at-arch:energy-shape-limit 4 "hebei") 0.33 1e-9)
  (at-arch:test-near "hebei 南向窗墙比" (at-arch:energy-wwr-limit "南" "hebei") 0.50 1e-9)
  (at-arch:test-near "tianjin 3层体形系数" (at-arch:energy-shape-limit 3 "tianjin") 0.52 1e-9)
  (at-arch:test-near "tianjin 8层体形系数" (at-arch:energy-shape-limit 8 "tianjin") 0.33 1e-9)
  (at-arch:test-near "tianjin 9层体形系数" (at-arch:energy-shape-limit 9 "tianjin") 0.30 1e-9)
  (at-arch:test-near "tianjin 14层体形系数" (at-arch:energy-shape-limit 14 "tianjin") 0.26 1e-9)
  (at-arch:test-near "tianjin 南向窗墙比" (at-arch:energy-wwr-limit "南" "tianjin") 0.70 1e-9)
  (at-arch:test-check "hebei 南 0.50 不超限"
    (null (at-arch:energy-wwr-violations '(("南" . 0.50)) "hebei")))
  (at-arch:test-check "hebei 南 0.51 超限"
    (= 1 (length (at-arch:energy-wwr-violations '(("南" . 0.51)) "hebei"))))
  (setq r (at-arch:ai-shape-check 200.0 30.0 3.0 3 "gb55015"))
  (at-arch:test-check "gb55015 3层体形系数合规"
    (and (cdr (assoc "shape-ok" r)) (null (cdr (assoc "violations" r)))))
  (setq r (at-arch:ai-shape-check 200.0 30.0 3.0 4 "gb55015"))
  (at-arch:test-check "gb55015 4层体形系数超限"
    (and (null (cdr (assoc "shape-ok" r)))
         (= 1 (length (cdr (assoc "violations" r))))))

  ;; I4 门窗统计表改用 table:make
  (setq rows (at-arch:door-window-matrix '(("C1" . 2) ("M1" . 1))))
  (at-arch:test-check "door-window-matrix 数据+总计行"
    (and (= 3 (length rows))
         (equal '("1" "C1" "2") (car rows))
         (equal '("" "总计" "3") (car (reverse rows)))))
  (at-arch:test-check "door-window-matrix 空统计返回 nil"
    (null (at-arch:door-window-matrix nil)))
  (at-arch:test-check "door-window-table 空统计返回 nil"
    (null (at-arch:door-window-table nil '(0 0 0))))
  (at-arch:test-check "ai-door-window-table 无门窗返回 nil"
    (null (at-arch:ai-door-window-table '() '(0 0 0))))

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

  ;; I3 窗地比标准表配置化
  (setq ua (at-arch:w/ua-parse "办公*=1/5;走廊=1/10"))
  (at-arch:test-check "w/ua-parse 2 项" (= 2 (length ua)))
  (at-arch:test-near "w/ua-parse 分数" (cdr (assoc "办公*" ua)) 0.2 1e-9)
  (at-arch:test-near "w/ua-parse 换行/冒号"
    (cdr (car (at-arch:w/ua-parse "卧室=1/7\n走廊:0.1")))
    (/ 1.0 7.0) 1e-9)
  (setq ua (at-arch:w/ua-parse "空项;坏=abc;好=0.2"))
  (at-arch:test-check "w/ua-parse 跳过无效项"
    (and (= 1 (length ua)) (= "好" (car (car ua)))))
  (at-arch:test-check "w/ua-parse 全无效返回 nil"
    (null (at-arch:w/ua-parse "坏=0")))
  (setq ua (at-arch:w/ua-format '(("办公*" . 0.2))))
  (at-arch:test-check "w/ua-format 序列化"
    (= 1 (length (at-arch:w/ua-parse ua))))
  (setq ua-orig (@::get-config '@arch:w/ua))
  (setq ua (at-arch:w/ua-set "办公*=1/4;走廊=1/12"))
  (at-arch:test-check "w/ua-set 替换 2 项" (= 2 (length ua)))
  (at-arch:test-near "w/ua-set 后办公室限值"
    (at-arch:w/ua-limit "办公室") 0.25 1e-9)
  (at-arch:test-check "w/ua-set 后 0.3 合规"
    (at-arch:check-w/ua "办公室" 0.3))
  (at-arch:test-check "w/ua-set 后 0.2 不合规"
    (not (at-arch:check-w/ua "办公室" 0.2)))
  (setq r (at-arch:w/ua-result "01" "办公室" 3.0 10.0))
  (at-arch:test-near "w/ua-result 限值随配置变化"
    (cdr (assoc "limit" r)) 0.25 1e-9)
  (at-arch:test-check "w/ua-set 无效返回 nil"
    (null (at-arch:w/ua-set "坏=0")))
  (at-arch:test-near "w/ua-set 无效保持旧表"
    (at-arch:w/ua-limit "办公室") 0.25 1e-9)
  (at-arch:w/ua-set ua-orig)
  (at-arch:test-near "w/ua-set 恢复原表"
    (at-arch:w/ua-limit "办公室") 0.2 1e-9)
  (setq at-arch:w/ua (list (cons "办公*" 0.5)))
  (at-arch:test-near "旧全局 at-arch:w/ua 覆盖兼容"
    (at-arch:w/ua-limit "办公室") 0.5 1e-9)
  (at-arch:w/ua-set ua-orig)


  ;; CD-P1-2 表格单一模型：无静默截断、回读对齐与差异检测
  (setq m (at-arch:table-model-build
           "material" "mat-1" "材料表"
           (list "名称" "规格" "数量")
           (list (list "C30" "P6" "12") (list "HRB400" "Φ20" "3.5"))
           "material-facts" "A-101" 1))
  (at-arch:test-check "table-model 构造有效"
    (at-arch:table-model-valid-p m))
  (at-arch:test-check "table-model 行列数"
    (and (= 2 (cdr (assoc "row_count" m)))
         (= 3 (cdr (assoc "col_count" m)))
         (= 2 (cdr (assoc "source_count" m)))
         (null (cdr (assoc "truncated" m)))))
  (setq m2 (at-arch:table-model-build
            "notes" "n-1" "说明"
            (list "项目")
            (list (list "a" "extra1" "extra2"))
            nil nil 1))
  (at-arch:test-check "table-model 超宽行补表头不截断"
    (and (= 3 (cdr (assoc "col_count" m2)))
         (= 3 (length (cdr (assoc "headers" m2))))
         (= 3 (length (car (cdr (assoc "rows" m2)))))
         (= "extra2" (nth 2 (car (cdr (assoc "rows" m2)))))))
  (setq bad (subst (cons "truncated" T) (assoc "truncated" m) m))
  (at-arch:test-check "table-model 检出 truncated"
    (member "truncated" (at-arch:table-model-validate bad)))
  (setq bad (subst (cons "rows" (list (car (cdr (assoc "rows" m)))))
                   (assoc "rows" m)
                   (subst (cons "row_count" 1) (assoc "row_count" m) m)))
  (at-arch:test-check "table-model 检出丢行/静默截断"
    (and (member "row-count" (at-arch:table-model-validate bad))
         (member "silent-truncation" (at-arch:table-model-validate bad))))
  (setq m3 (at-arch:table-model-build
            "material" "mat-1" "材料表"
            (list "名称" "规格" "数量")
            (list (list "C30" "P6" "12") (list "HRB400" "Φ20" "4.0"))
            "material-facts" "A-101" 1))
  (at-arch:test-check "table-model 内容变化哈希变化"
    (not (equal (cdr (assoc "hash" m)) (cdr (assoc "hash" m3)))))
  (at-arch:test-check "table-model-table-args 输出三点"
    (equal (list "材料表" (list "名称" "规格" "数量")
                 (list (list "C30" "P6" "12") (list "HRB400" "Φ20" "3.5")))
           (at-arch:table-model-table-args m)))
  (setq d (at-arch:table-model-diff m m))
  (at-arch:test-check "table-model-diff 一致"
    (cdr (assoc "ok" d)))
  (setq d (at-arch:table-model-diff m m3))
  (at-arch:test-check "table-model-diff 检出单元格差异"
    (and (null (cdr (assoc "ok" d)))
         (= 1 (length (cdr (assoc "cell_diffs" d))))))
  (setq actual (list (cons "title" "材料表")
                     (cons "headers" (list "名称" "规格" "数量"))
                     (cons "rows" (list (list "C30" "P6" "12")))))
  (setq d (at-arch:table-model-diff m actual))
  (at-arch:test-check "table-model-diff 检出缺失行"
    (and (null (cdr (assoc "ok" d)))
         (equal (list 1) (cdr (assoc "missing_rows" d)))))
  (setq dw (at-arch:door-window-model '(("M1" . 2) ("C1" . 1)) "dw-1" "A-101"))
  (at-arch:test-check "door-window-model 3 行 3 列"
    (and dw (= 3 (cdr (assoc "row_count" dw)))
         (= 3 (cdr (assoc "col_count" dw)))
         (= "dw-1" (cdr (assoc "key" dw)))))
  (setq am (at-arch:area-report-model
            (list (cons "rows" (list (list "1" "办公室" 2 30.0)))
                  (cons "total" 30.0))
            nil nil))
  (at-arch:test-check "area-report-model 2 行 4 列"
    (and am (= 2 (cdr (assoc "row_count" am)))
         (= 4 (cdr (assoc "col_count" am)))))
  (at-arch:test-check "table-model 空 headers 返回 nil"
    (null (at-arch:table-model-build "x" "k" "t" nil nil nil nil 1)))
  (setq m (at-arch:table-model-build "load" "l-1" "负荷表"
            (list "回路" "功率")
            (list (list "WL1" 3.5)) nil nil 1))
  (at-arch:test-check "table-model 格式化数字单元格"
    (and m (= "3.5" (cadr (car (cdr (assoc "rows" m)))))))

  ;; CD-P0-4A 建筑平面组合：门窗表统计与尺寸链纯逻辑
  (setq rows (at-arch:plan-dw-stats
              (list (list (cons "code" "M1021") (cons "width" 1000)
                          (cons "height" 2100))
                    (list (cons "code" "M1021") (cons "width" 1000)
                          (cons "height" 2100)))
              (list (list (cons "code" "C1515") (cons "width" 1500)
                          (cons "height" 1500)))))
  (at-arch:test-check "plan-dw-stats 2 种门窗"
    (= 2 (length rows)))
  (at-arch:test-check "plan-dw-stats 合并同型号计数"
    (equal (list "M1021" "1000" "2100" "2")
           (assoc "M1021" (mapcar '(lambda (r) (cons (car r) r)) rows))))
  (at-arch:test-check "plan-dw-stats 空输入返回 nil"
    (null (at-arch:plan-dw-stats nil nil)))
  (setq dims (list (list (cons "key" "X1") (cons "measured" 3600))
                   (list (cons "key" "X2") (cons "measured" 3600))
                   (list (cons "key" "总长") (cons "measured" 7200))))
  (setq chain (at-arch:plan-dim-chain dims nil))
  (at-arch:test-near "plan-dim-chain X 链求和" (cdr (assoc "sum-x" chain)) 7200 1e-9)
  (at-arch:test-check "plan-dim-chain 一致"
    (car (at-arch:plan-dim-consistent dims nil)))
  (setq dims (list (list (cons "key" "X1") (cons "measured" 3600))
                   (list (cons "key" "X2") (cons "measured" 3000))
                   (list (cons "key" "总长") (cons "measured" 7200))))
  (at-arch:test-check "plan-dim-chain 不一致检出"
    (null (car (at-arch:plan-dim-consistent dims nil))))

  ;; DV-P1-2 回读 facts 置信度/来源覆盖/差异明细纯逻辑
  (setq ff (list
            (cons "schema" "atlisp.drawing-facts.v1")
            (cons "summary" (list (cons "room_count" 1)))
            (cons "rooms" (list (list (cons "id" "R1") (cons "name" "办公室")
                                      (cons "handle" "H1"))))
            (cons "source_links" (list (list (cons "handle" "H1")
                                             (cons "source" '("P" "A-101")))))))
  (setq ff (at-arch:plan-enrich-facts ff 0.7))
  (at-arch:test-near "plan-enrich-facts 置信度"
    (cdr (assoc "confidence" (car (cdr (assoc "rooms" ff))))) 1.0 1e-9)
  (at-arch:test-near "plan-enrich-facts 来源覆盖"
    (cdr (assoc "source_coverage" ff)) 1.0 1e-9)
  (at-arch:test-check "plan-enrich-facts 无复核项"
    (null (cdr (assoc "review_items" ff))))
  (setq ff (list
            (cons "rooms" (list (list (cons "id" "R1") (cons "name" "办公室")
                                      (cons "handle" "H1"))))
            (cons "source_links" (list (list (cons "handle" "H1")
                                             (cons "source" '("" "")))))))
  (setq ff (at-arch:plan-enrich-facts ff 0.7))
  (at-arch:test-check "plan-enrich-facts 缺来源进入复核"
    (and (= 1 (length (cdr (assoc "review_items" ff))))
         (= "missing-source-link"
            (cdr (assoc "reason" (car (cdr (assoc "review_items" ff))))))))
  (setq dd (at-arch:plan-check
            (list (cons "rooms" (list (list (cons "id" "R1") (cons "name" "办公室"))))
                  (cons "doors" (list (list (cons "code" "M1021") (cons "width" 900)))))
            (list (cons "rooms" (list (list (cons "id" "R1") (cons "name" "办公室")
                                            (cons "handle" "H1")
                                            (cons "confidence" 1.0)
                                            (cons "source_handles" '("H1")))))
                  (cons "doors" (list (list (cons "code" "M1021") (cons "width" 1000)
                                            (cons "height" 2100)
                                            (cons "handle" "D1")
                                            (cons "confidence" 1.0)
                                            (cons "source_handles" '("D1")))))
                  (cons "source_links" (list (list (cons "handle" "H1")
                                                   (cons "source" '("P" "A-101")))
                                             (list (cons "handle" "D1")
                                                   (cons "source" '("P" "A-101"))))))
            0.9 0.7))
  (at-arch:test-check "plan-check 输出属性不符明细"
    (and (null (cdr (assoc "ok" dd)))
         (= 1 (length (cdr (assoc "diffs" dd))))
         (= "attribute" (cdr (assoc "status" (car (cdr (assoc "diffs" dd))))))
         (= "D1" (cdr (assoc "handle" (car (cdr (assoc "diffs" dd))))))))
  (at-arch:test-check "plan-check 保留旧字段"
    (and (assoc "recall" dd) (assoc "precision" dd)
         (assoc "metrics" dd) (assoc "mismatches" dd)
         (numberp (cdr (assoc "source_coverage" dd)))))

  (princ (strcat "\n结果: " (itoa at-arch:*test-pass*) " 通过 / "
                 (itoa at-arch:*test-fail*) " 失败"))
  (zerop at-arch:*test-fail*))

(princ "\n;; at-arch tests loaded. Run (at-arch:test-run).\n")

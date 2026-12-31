;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-elec/test.lsp — EQ-P1-5 设备表（IMV）标准化离线自测
;; 用法（CAD 中先加载 elec-imv.lsp，再加载本文件）:
;;   (load "at-elec/elec-imv.lsp")
;;   (load "at-elec/test.lsp")
;;   (@elec:test-imv)
;; 返回 (("pass" . n) ("fail" . n) ("fails" . (...)))；
;; 临时文件写在系统临时目录并在测试结束删除。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq @elec:test-pass 0
      @elec:test-fail 0
      @elec:test-fails nil)

(defun @elec:test-check (name ok)
  "内部：记录一条断言结果。"
  "T 或 nil"
  "(@elec:test-check \"case\" T)"
  (if ok
      (progn (setq @elec:test-pass (1+ @elec:test-pass)) T)
    (progn
      (setq @elec:test-fail (1+ @elec:test-fail)
            @elec:test-fails (cons name @elec:test-fails))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun @elec:test-issue-p (res code / hit)
  "内部：结果问题清单是否包含指定 code。"
  "T 或 nil"
  "(@elec:test-issue-p res \"DUPLICATE_TAG\")"
  (setq hit nil)
  (foreach iss (@elec:imv-aget res "issues" nil)
    (if (= (@elec:imv-aget iss "code" "") code) (setq hit T)))
  hit)

(defun @elec:test-row-tags (res / out)
  "内部：提取结果 rows 的位号列表。"
  "字符串列表"
  "(@elec:test-row-tags res)"
  (setq out nil)
  (foreach r (@elec:imv-aget res "rows" nil)
    (setq out (cons (@elec:imv-aget r "位号" "") out)))
  (reverse out))

(defun @elec:test-imv (/ tags d res buf tmp tmpjson res2)
  "运行设备表（IMV）标准化与位号区间展开自测。"
  "alist"
  "(@elec:test-imv)"
  (setq @elec:test-pass 0
        @elec:test-fail 0
        @elec:test-fails nil)
  (princ "\n=== EQ-P1-5 IMV 设备表标准化自测 ===")

  ;; 1) 位号区间展开
  (setq tags (@elec:ai-imv-expand-tags "M01-M07"))
  (@elec:test-check "M01-M07 展开 7 个" (= (length tags) 7))
  (@elec:test-check "M01-M07 首尾" (and (= (car tags) "M01")
                                        (= (car (reverse tags)) "M07")))
  (setq tags (@elec:ai-imv-expand-tags "QF1-QF5"))
  (@elec:test-check "QF1-QF5 展开 5 个" (= (length tags) 5))
  (@elec:test-check "QF1-QF5 首尾" (and (= (car tags) "QF1")
                                         (= (car (reverse tags)) "QF5")))
  (setq tags (@elec:ai-imv-expand-tags "M1-M10"))
  (@elec:test-check "M1-M10 补齐宽度 10 个" (and (= (length tags) 10)
                                                  (= (car tags) "M01")
                                                  (= (car (reverse tags)) "M10")))
  (setq tags (@elec:ai-imv-expand-tags "M01-03"))
  (@elec:test-check "M01-03 简写展开" (and (= (length tags) 3)
                                           (= (car (reverse tags)) "M03")))
  (setq d (@elec:imv-expand-tags-detail "M05-M01"))
  (@elec:test-check "倒置区间保留原 token 并报 BAD_RANGE"
    (and (= (length (@elec:imv-aget d "tags" nil)) 1)
         (= (car (@elec:imv-aget d "tags" nil)) "M05-M01")
         (= (@elec:imv-aget (car (@elec:imv-aget d "errors" nil)) "code" "") "BAD_RANGE")))

  ;; 2) 中英表头别名归一 + 区间 + 单位换算
  (setq res (@elec:ai-imv-normalize
             (strcat "代号,设备名称,规格型号,额定功率,控制方式,安全分类\n"
                     "M01-M03,电动机,YE3-90S-4,1.1kW,直接启动,普通\n")))
  (@elec:test-check "中文别名解析 status=ok" (= (@elec:imv-aget res "status" "") "ok"))
  (@elec:test-check "中文别名区间展开 3 行" (= (@elec:imv-aget res "row_count" 0) 3))
  (@elec:test-check "中文别名区间 valid_rows=3" (= (@elec:imv-aget res "valid_rows" 0) 3))
  (@elec:test-check "中文别名行位号 M01..M03"
    (equal (@elec:test-row-tags res) '("M01" "M02" "M03")))
  (@elec:test-check "功率单位 kW 换算为 W"
    (= (cdr (assoc "功率" (car (@elec:imv-aget res "rows" nil)))) 1100.0))
  (@elec:test-check "别名列归一（名称/型号/控制方式/安全分类）"
    (and (= (@elec:imv-aget (car (@elec:imv-aget res "rows" nil)) "名称" "") "电动机")
         (= (@elec:imv-aget (car (@elec:imv-aget res "rows" nil)) "型号" "") "YE3-90S-4")
         (= (@elec:imv-aget (car (@elec:imv-aget res "rows" nil)) "控制方式" "") "直接启动")))
  (@elec:test-check "正常夹具无 error 问题"
    (not (@elec:test-issue-p res "BAD_POWER")))

  ;; 3) TSV 英文表头
  (setq res (@elec:ai-imv-normalize
             (strcat "Tag\tName\tModel\tPower (W)\tControl Mode\tSafety Category\tQty\n"
                     "M01-M02\tFan\tFV-100\t250\tAuto\tSIL1\t1\n"
                     "QF1-QF2\tBreaker\tNM1-63\t0\tManual\tSIL2\t1\n")))
  (@elec:test-check "TSV 识别 format=tsv" (= (@elec:imv-aget res "format" "") "tsv"))
  (@elec:test-check "TSV 英文别名共 4 行" (= (@elec:imv-aget res "row_count" 0) 4))
  (@elec:test-check "TSV 位号顺序"
    (equal (@elec:test-row-tags res) '("M01" "M02" "QF1" "QF2")))

  ;; 4) 问题清单：重号/缺控制方式/缺功率/安全分类模糊/功率非法
  (setq res (@elec:ai-imv-normalize
             (strcat "位号,名称,型号,功率,控制方式,安全分类\n"
                     "M01-M03,灯,LED-40,40,手动,普通\n"
                     "M02,插座,5孔,100,,普通\n"
                     "QF1,断路器,NM1-63,,手动,普通\n"
                     "KA1,继电器,MY2NJ,5,自动,待定\n"
                     "KA2,继电器,MY2NJ,abc,自动,普通\n")))
  (@elec:test-check "问题夹具不丢行（7 行）" (= (@elec:imv-aget res "row_count" 0) 7))
  (@elec:test-check "问题夹具输入行 5" (= (@elec:imv-aget res "input_rows" 0) 5))
  (@elec:test-check "检出重号 DUPLICATE_TAG" (@elec:test-issue-p res "DUPLICATE_TAG"))
  (@elec:test-check "检出缺控制方式 MISSING_CONTROL" (@elec:test-issue-p res "MISSING_CONTROL"))
  (@elec:test-check "检出缺功率 MISSING_POWER" (@elec:test-issue-p res "MISSING_POWER"))
  (@elec:test-check "检出安全分类模糊 AMBIGUOUS_SAFETY" (@elec:test-issue-p res "AMBIGUOUS_SAFETY"))
  (@elec:test-check "检出功率非法 BAD_POWER" (@elec:test-issue-p res "BAD_POWER"))

  ;; 5) 缺列
  (setq res (@elec:ai-imv-normalize
             (strcat "位号,名称,功率,安全分类\n"
                     "M01,灯,40,普通\nM02,插座,100,普通\n")))
  (@elec:test-check "缺必需列 status=error" (= (@elec:imv-aget res "status" "") "error"))
  (@elec:test-check "缺必需列 error 码 MISSING_COLUMNS"
    (= (@elec:imv-aget (@elec:imv-aget res "error" nil) "code" "") "MISSING_COLUMNS"))
  (@elec:test-check "缺列报 MISSING_COLUMN" (@elec:test-issue-p res "MISSING_COLUMN"))
  (@elec:test-check "缺列仍保留数据行（不截断）" (= (@elec:imv-aget res "row_count" 0) 2))

  ;; 6) 非法行：引号逗号、少列、多列均保留并报 MALFORMED_ROW
  (setq res (@elec:ai-imv-normalize
             (strcat "位号,名称,型号,功率,控制方式,安全分类\n"
                     "M01,\"配电柜,主进线\",GGD,0,手动,普通\n"
                     "M02,灯\n"
                     "M03,插座,5孔,100,手动,普通,多余列\n")))
  (@elec:test-check "非法行不丢行（3 行）" (= (@elec:imv-aget res "row_count" 0) 3))
  (@elec:test-check "引号内逗号保留"
    (= (@elec:imv-aget (car (@elec:imv-aget res "rows" nil)) "名称" "") "配电柜,主进线"))
  (@elec:test-check "少列/多列报 MALFORMED_ROW" (@elec:test-issue-p res "MALFORMED_ROW"))
  (@elec:test-check "多列多余单元格保留"
    (stringp (cdr (assoc "列7" (caddr (@elec:imv-aget res "rows" nil))))))

  ;; 7) 空文件 / 坏格式结构化错误
  (setq res (@elec:ai-imv-normalize "   \r\n  "))
  (@elec:test-check "空文本 status=error"
    (and (= (@elec:imv-aget res "status" "") "error")
         (= (@elec:imv-aget (@elec:imv-aget res "error" nil) "code" "") "EMPTY_FILE")))
  (setq res (@elec:ai-imv-normalize
             (strcat "位号,名称,功率,控制方式\nM01,\"未闭合,40,手动\n")))
  (@elec:test-check "未闭合引号结构化错误 MALFORMED_CSV"
    (and (= (@elec:imv-aget res "status" "") "error")
         (= (@elec:imv-aget (@elec:imv-aget res "error" nil) "code" "") "MALFORMED_CSV")))

  ;; 7b) UTF-8 BOM 表头
  (setq res (@elec:ai-imv-normalize
             (strcat (chr 65279) "代号,设备名称,功率,控制方式\nM01,灯,40,手动\n")))
  (@elec:test-check "UTF-8 BOM 表头可识别"
    (and (= (@elec:imv-aget res "status" "") "ok")
         (= (@elec:imv-aget (car (@elec:imv-aget res "rows" nil)) "位号" "") "M01")))

  ;; 8) JSON 输出与文件解析
  (setq res (@elec:ai-imv-normalize
             (strcat "位号,名称,功率,控制方式\nM01-M02,灯,40,手动\n")))
  (setq buf (@elec:ai-imv-json res))
  (@elec:test-check "JSON 非空字符串"
    (and (stringp buf) (> (strlen buf) 10)))
  (@elec:test-check "JSON 包含 status/row_count/rows"
    (and (vl-string-search "\"status\":\"ok\"" buf)
         (vl-string-search "\"row_count\":2" buf)
         (vl-string-search "\"rows\":[" buf)))
  (setq tmp (strcat (vl-filename-mktemp "imvtest") ".csv")
        tmpjson (strcat (vl-filename-mktemp "imvjson") ".json"))
  (@elec:imv-write-text tmp (strcat "位号,名称,功率,控制方式\nM01-M02,灯,40,手动\n"))
  (setq res2 (@elec:ai-imv-file tmp tmpjson))
  (@elec:test-check "文件解析 UTF-8 中文成功"
    (and (= (@elec:imv-aget res2 "status" "") "ok")
         (= (@elec:imv-aget res2 "row_count" 0) 2)
         (= (@elec:imv-aget res2 "json_file" "") tmpjson)))
  (@elec:test-check "JSON 文件已写出且非空"
    (and (findfile tmpjson)
         (> (vl-file-size tmpjson) 10)))
  (setq res2 (@elec:ai-imv-file (strcat tmp ".missing") nil))
  (@elec:test-check "不存在文件结构化错误 FILE_NOT_FOUND"
    (and (= (@elec:imv-aget res2 "status" "") "error")
         (= (@elec:imv-aget (@elec:imv-aget res2 "error" nil) "code" "") "FILE_NOT_FOUND")))
  (vl-file-delete tmp)
  (vl-file-delete tmpjson)

  (list (cons "pass" @elec:test-pass)
        (cons "fail" @elec:test-fail)
        (cons "fails" (reverse @elec:test-fails))))


(defun @elec:test-outcomes (res / out step)
  "内部：提取状态机结果每步 code 列表。"
  "字符串列表"
  "(@elec:test-outcomes res)"
  (setq out nil)
  (foreach step (@elec:interlock-aget res "steps" nil)
    (setq out (append out (list (@elec:interlock-aget step "code" "")))))
  out)

(defun @elec:test-interlock (/ res st fails)
  "运行电气联锁离线状态机（EQ-P2-1）自测，覆盖正常/异常/边界/非法输入。"
  "alist"
  "(@elec:test-interlock)"
  (setq @elec:test-pass 0
        @elec:test-fail 0
        @elec:test-fails nil)
  (princ "\n=== EQ-P2-1 电气联锁离线状态机自测 ===")

  ;; 正常：启停 + 换向延时后反转
  (setq res (@elec:interlock-simulate
             nil '("forward" "stop" (("action" . "tick") ("ms" . 250)) "reverse")))
  (@elec:test-check "正常启停换向 status=ok"
    (= (@elec:interlock-aget res "status" "") "ok"))
  (@elec:test-check "正常启停换向 outcomes"
    (equal (@elec:test-outcomes res) '("OK" "OK" "OK" "OK")))
  (setq st (@elec:interlock-aget res "final" nil))
  (@elec:test-check "正常换向后反转吸合正转断开"
    (and (@elec:interlock-aget st "motor_rev" nil)
         (not (@elec:interlock-aget st "motor_fwd" nil))
         (not (@elec:interlock-aget st "trip" nil))))

  ;; 异常：急停立即断开并锁存，释放未复位禁止启动
  (setq res (@elec:interlock-simulate
             nil '("forward" "estop" "forward" "estop_release" "forward")))
  (@elec:test-check "急停锁存 outcomes"
    (equal (@elec:test-outcomes res)
           '("OK" "ESTOP_TRIP" "DENIED_TRIP" "ESTOP_RELEASE" "DENIED_TRIP")))
  (setq st (@elec:interlock-aget res "final" nil))
  (@elec:test-check "急停后电机停止且 trip/锁存为真"
    (and (not (@elec:interlock-aget st "motor_fwd" nil))
         (@elec:interlock-aget st "trip" nil)
         (@elec:interlock-aget st "estop_latched" nil)))

  ;; 异常：急停按钮未释放复位被拒，释放后复位成功
  (setq res (@elec:interlock-simulate
             nil '("estop" "reset" "estop_release" "reset" "forward")))
  (@elec:test-check "急停未释放复位被拒"
    (equal (@elec:test-outcomes res)
           '("ESTOP_TRIP" "ESTOP_PRESSED" "ESTOP_RELEASE" "RESET_OK" "OK")))
  (@elec:test-check "急停释放复位后正转恢复"
    (@elec:interlock-aget (@elec:interlock-aget res "final" nil) "motor_fwd" nil))

  ;; 异常：漏保跳闸锁存，故障消除前禁止复位
  (setq res (@elec:interlock-simulate
             nil '("forward" "leakage_trip" "reset" "leakage_clear"
                   "forward" "reset" "forward")))
  (@elec:test-check "漏保跳闸锁存 outcomes"
    (equal (@elec:test-outcomes res)
           '("OK" "LEAKAGE_TRIP" "LEAKAGE_ACTIVE" "LEAKAGE_CLEAR"
             "DENIED_TRIP" "RESET_OK" "OK")))

  ;; 异常：超温锁存，温度恢复后仍需复位
  (setq res (@elec:interlock-simulate
             nil '("forward" "overtemp" "overtemp_clear" "forward" "reset" "forward")))
  (@elec:test-check "超温锁存 outcomes"
    (equal (@elec:test-outcomes res)
           '("OK" "OVERTEMP_TRIP" "OVERTEMP_CLEAR" "DENIED_TRIP" "RESET_OK" "OK")))

  ;; 异常：正反转互锁，反向运行中禁止直接正转
  (setq res (@elec:interlock-simulate nil '("forward" "reverse")))
  (@elec:test-check "正反转互锁拒绝直接换向"
    (equal (@elec:test-outcomes res) '("OK" "INTERLOCK_REVERSAL")))
  (setq st (@elec:interlock-aget res "final" nil))
  (@elec:test-check "互锁后正转保持、反转未吸合"
    (and (@elec:interlock-aget st "motor_fwd" nil)
         (not (@elec:interlock-aget st "motor_rev" nil))))

  ;; 边界：换向延时恰好 200ms 允许，199ms 拒绝后再补 1ms 允许
  (setq res (@elec:interlock-simulate
             nil (list "forward" "stop" '(("action" . "tick") ("ms" . 200)) "reverse")))
  (@elec:test-check "换向延时恰好 200ms 允许"
    (equal (@elec:test-outcomes res) '("OK" "OK" "OK" "OK")))
  (setq res (@elec:interlock-simulate
             nil (list "forward" "stop" '(("action" . "tick") ("ms" . 199))
                       "reverse" '(("action" . "tick") ("ms" . 1)) "reverse")))
  (@elec:test-check "换向延时 199ms 拒绝、补齐 200ms 允许"
    (equal (@elec:test-outcomes res)
           '("OK" "OK" "OK" "INTERLOCK_DELAY" "OK" "OK")))

  ;; 边界：超温锁存可配置关闭
  (setq res (@elec:interlock-simulate
             '(("overtemp_latch" . nil))
             '("overtemp" "overtemp_clear" "forward")))
  (@elec:test-check "overtemp_latch=false 恢复即清故障"
    (and (equal (@elec:test-outcomes res) '("OVERTEMP_TRIP" "OVERTEMP_CLEAR" "OK"))
         (not (@elec:interlock-aget (@elec:interlock-aget res "final" nil) "trip" nil))))

  ;; 非法输入返回结构化错误
  (setq res (@elec:interlock-simulate nil '("bogus")))
  (@elec:test-check "未知动作返回 UNKNOWN_ACTION"
    (and (= (@elec:interlock-aget res "status" "") "error")
         (= (@elec:interlock-aget (@elec:interlock-aget res "error" nil) "code" "")
            "UNKNOWN_ACTION")))
  (setq res (@elec:interlock-simulate '(("x" . 1)) nil))
  (@elec:test-check "未知规则返回 UNKNOWN_RULE"
    (and (= (@elec:interlock-aget res "status" "") "error")
         (= (@elec:interlock-aget (@elec:interlock-aget res "error" nil) "code" "")
            "UNKNOWN_RULE")))
  (setq res (@elec:interlock-simulate
             nil (list '(("action" . "tick") ("ms" . -1)))))
  (@elec:test-check "负数 tick 返回 BAD_ACTION_VALUE"
    (and (= (@elec:interlock-aget res "status" "") "error")
         (= (@elec:interlock-aget (@elec:interlock-aget res "error" nil) "code" "")
            "BAD_ACTION_VALUE")))

  ;; 内置夹具批量自测
  (setq fails (@elec:ai-interlock-selftest))
  (@elec:test-check "内置夹具自测 0 失败"
    (and (= (@elec:interlock-aget fails "fail" -1) 0)
         (= (@elec:interlock-aget fails "pass" 0)
            (@elec:interlock-aget fails "case_count" -1))))

  (list (cons "pass" @elec:test-pass)
        (cons "fail" @elec:test-fail)
        (cons "fails" (reverse @elec:test-fails))))

(princ)

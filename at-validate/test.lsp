;; at-validate/test.lsp — 语义事实复核纯逻辑自测（不绘图、不点选）
;; 用法（CAD 中 / MCP eval_lisp）:
;;   (load "at-validate/test.lsp")
;;   (at-validate:test-run)
;; 返回值：T 全部通过 / nil 有失败。

(setq at-validate:*test-pass* 0
      at-validate:*test-fail* 0
      at-validate:*test-fails* nil)

(defun at-validate:test-check (name cond)
  (if cond
      (progn (setq at-validate:*test-pass* (1+ at-validate:*test-pass*)) T)
      (progn
        (setq at-validate:*test-fail* (1+ at-validate:*test-fail*)
              at-validate:*test-fails* (cons name at-validate:*test-fails*))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun at-validate:test-rule-count (res rule / n it)
  "统计 issues 中指定 rule_id 数量。"
  "整数"
  "(at-validate:test-rule-count res \"FACT-X\")"
  (setq n 0)
  (foreach it (at-validate:--fact-get res "issues" nil)
    (if (= rule (at-validate:--fact-get it "rule_id" ""))
        (setq n (1+ n))))
  n)

(defun at-validate:test-all-fields (res / ok it)
  "检查每条 issue 均含六个标准字段。"
  "T 或 nil"
  "(at-validate:test-all-fields res)"
  (setq ok T)
  (foreach it (at-validate:--fact-get res "issues" nil)
    (foreach k '("rule_id" "severity" "message" "evidence" "confidence" "suggestion")
      (if (null (at-validate:--fact-get it k "MISSING"))
          (setq ok nil))))
  (if ok T nil))

(defun at-validate:test-run (/ facts res total issues sem opt)
  (setq at-validate:*test-pass* 0
        at-validate:*test-fail* 0
        at-validate:*test-fails* nil)
  (princ "\n=== at-validate 语义事实复核自测 ===")

  ;; 1) 混合问题（drawing-facts 顶层字段）
  (setq facts
        (list
         (cons "rooms"
               (list
                (list (cons "id" "R1") (cons "name" "办公室")
                      (cons "handle" "A1") (cons "confidence" 0.95))
                (list (cons "id" "R2") (cons "name" "办公室")
                      (cons "handle" "A2") (cons "confidence" 0.4))
                (list (cons "id" "R3") (cons "name" "")
                      (cons "handle" "A3") (cons "confidence" 0.9))))
         (cons "doors"
               (list
                (list (cons "handle" "D1") (cons "type" "M1021")
                      (cons "room" "办公室") (cons "width" 1000)
                      (cons "width_source" "attribute") (cons "confidence" 0.9))
                (list (cons "handle" "D2") (cons "type" "M1021")
                      (cons "room" "") (cons "width" nil)
                      (cons "confidence" 0.85))
                (list (cons "handle" "D3") (cons "type" "M1021")
                      (cons "room" "不存在房间") (cons "width" 900)
                      (cons "width_source" "block_name")
                      (cons "confidence" 0.8))))
         (cons "windows"
               (list
                (list (cons "handle" "W1") (cons "type" "C1515")
                      (cons "room" "办公室") (cons "width" 1500)
                      (cons "width_source" "attribute") (cons "confidence" 0.9))
                (list (cons "handle" "W2") (cons "type" "C1515")
                      (cons "room" "办公室") (cons "width" 1500)
                      (cons "width_source" "block_name")
                      (cons "confidence" 0.6))))
         (cons "grids"
               (list
                (list (cons "name" "1") (cons "handle" "G1")
                      (cons "confidence" 0.95))
                (list (cons "name" "1") (cons "handle" "G2")
                      (cons "confidence" 0.9))
                (list (cons "name" "") (cons "handle" "G3")
                      (cons "confidence" 0.9))))
         (cons "review_items"
               (list
                (list (cons "path" "rooms[2]") (cons "kind" "room")
                      (cons "handle" "A3") (cons "reason" "room-name-missing")
                      (cons "confidence" 0.6)
                      (cons "suggestion" "补充房间名称"))))))
  (setq res (at-validate:ai-review-facts facts nil))
  (at-validate:test-check "结果含 schema" (= "atlisp.facts-review.v1"
                                           (at-validate:--fact-get res "schema" "")))
  (at-validate:test-check "标准字段齐全" (at-validate:test-all-fields res))
  (at-validate:test-check "空房名 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-ROOM-NAME-EMPTY")))
  (at-validate:test-check "重名房 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-ROOM-NAME-DUPLICATE")))
  (at-validate:test-check "门未关联 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-DOOR-ROOM-MISSING")))
  (at-validate:test-check "门未知房间 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-DOOR-ROOM-UNKNOWN")))
  (at-validate:test-check "门宽缺失 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-DOOR-WIDTH-MISSING")))
  (at-validate:test-check "门宽含混 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-DOOR-WIDTH-AMBIGUOUS")))
  (at-validate:test-check "窗宽含混 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-WINDOW-WIDTH-AMBIGUOUS")))
  (at-validate:test-check "窗未关联 0 条"
    (= 0 (at-validate:test-rule-count res "FACT-WINDOW-ROOM-MISSING")))
  (at-validate:test-check "轴网缺号 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-GRID-NAME-MISSING")))
  (at-validate:test-check "轴网重号 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-GRID-NAME-DUPLICATE")))
  ;; 低置信：R2 0.4、W2 0.6 = 2 条
  (at-validate:test-check "低置信 2 条"
    (= 2 (at-validate:test-rule-count res "FACT-CONFIDENCE-LOW")))
  (at-validate:test-check "review_items 转换 1 条"
    (= 1 (at-validate:test-rule-count res "FACT-REVIEW-ITEM")))
  (setq total (at-validate:--fact-get (at-validate:--fact-get res "summary" nil)
                                      "total" -1))
  (at-validate:test-check "summary.total 等于 issues 长度"
    (= total (length (at-validate:--fact-get res "issues" nil))))
  (at-validate:test-check "summary 含 counts"
    (= 3 (at-validate:--fact-get
          (at-validate:--fact-get (at-validate:--fact-get res "summary" nil)
                                  "counts" nil)
          "rooms" -1)))

  ;; 2) at-digital semantics 嵌套 + 符号键
  (setq sem (list (cons "semantics"
                        (list (cons "rooms" (list '((name . "客厅")
                                                    (confidence . 0.8))))
                              (cons "grids" nil)
                              (cons "review_items"
                                    (list '((kind . "grid")
                                            (reason . "grid-name-missing")
                                            (confidence . 0.55))))))))
  (setq res (at-validate:ai-review-facts sem nil))
  (at-validate:test-check "semantics 嵌套读取 rooms"
    (= 1 (at-validate:--fact-get
          (at-validate:--fact-get (at-validate:--fact-get res "summary" nil)
                                  "counts" nil)
          "rooms" -1)))
  (at-validate:test-check "semantics review_items 转换"
    (= 1 (at-validate:test-rule-count res "FACT-REVIEW-ITEM")))

  ;; 3) 干净数据无问题
  (setq facts
        (list
         (cons "rooms" (list (list (cons "name" "办公室") (cons "confidence" 0.95))))
         (cons "doors" (list (list (cons "room" "办公室") (cons "width" 1000)
                                   (cons "width_source" "attribute")
                                   (cons "confidence" 0.9))))
         (cons "windows" nil)
         (cons "grids" (list (list (cons "name" "1") (cons "confidence" 0.95))))))
  (setq res (at-validate:ai-review-facts facts nil))
  (at-validate:test-check "干净数据 0 问题"
    (= 0 (length (at-validate:--fact-get res "issues" nil))))
  (at-validate:test-check "干净数据 summary.total=0"
    (= 0 (at-validate:--fact-get (at-validate:--fact-get res "summary" nil)
                                 "total" -1)))

  ;; 4) 阈值可配置（数值 opts）
  (setq res (at-validate:ai-review-facts facts 0.99))
  (at-validate:test-check "阈值 0.99 命中低置信 3 条"
    (= 3 (at-validate:test-rule-count res "FACT-CONFIDENCE-LOW")))
  (setq opt (list (cons "threshold" 0.2)))
  (setq res (at-validate:ai-review-facts facts opt))
  (at-validate:test-check "阈值 0.2 不报低置信"
    (= 0 (at-validate:test-rule-count res "FACT-CONFIDENCE-LOW")))

  ;; 5) 空输入返回 nil
  (at-validate:test-check "nil 输入返回 nil"
    (null (at-validate:ai-review-facts nil nil)))
  (at-validate:test-check "非 alist 输入返回 nil"
    (null (at-validate:ai-review-facts "bad" nil)))

  ;; 6) 可选合并治理检查（显式规则不依赖图纸内容；失败时允许跳过）
  (setq res (at-validate:ai-review-facts
             facts
             (list (cons "include-governance" T)
                   (cons "governance-opts"
                         (list (cons "rules"
                                     (list (list (cons "type" "layer-pattern")
                                                 (cons "patterns" (list "*"))))))))))
  (at-validate:test-check "合并治理标记为 T"
    (if (at-validate:--fact-get (at-validate:--fact-get res "summary" nil)
                               "governance_merged" nil) T nil))
  (at-validate:test-check "合并不破坏原 issues"
    (= 0 (at-validate:test-rule-count res "FACT-CONFIDENCE-LOW")))

  (princ (strcat "\n结果: " (itoa at-validate:*test-pass*) " 通过 / "
                 (itoa at-validate:*test-fail*) " 失败"))
  (if (> at-validate:*test-fail* 0)
      (foreach x (reverse at-validate:*test-fails*)
        (princ (strcat "\n失败项: " x))))
  (princ)
  (zerop at-validate:*test-fail*))

(princ "\n;; at-validate test loaded. Run (at-validate:test-run).\n")

;; at-wire/test.lsp — 纯逻辑自测（不依赖 CAD 图元/交互）
;; 用法（CAD 中，先安装/加载 at-wire 包）:
;;   (load "at-wire/test.lsp")
;;   (at-wire:test-run)
;;
;; 返回值：T 全部通过 / nil 有失败。

(setq at-wire:*test-pass* 0
      at-wire:*test-fail* 0
      at-wire:*test-fails* nil)

(defun at-wire:test-check (name cond)
  "内部：记录一条断言结果。"
  "T 或 nil"
  "(at-wire:test-check \"示例\" T)"
  (if cond
      (progn (setq at-wire:*test-pass* (1+ at-wire:*test-pass*)) T)
    (progn
      (setq at-wire:*test-fail* (1+ at-wire:*test-fail*)
            at-wire:*test-fails* (cons name at-wire:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun at-wire:test-near (name got exp tol)
  "内部：数值近似断言。"
  "T 或 nil"
  "(at-wire:test-near \"长度\" 12.5 12.5 1e-9)"
  (at-wire:test-check name
                      (and (numberp got)
                           (<= (abs (- got exp)) tol))))

(defun at-wire:test-run (/ attrs issues rows groups ok res rows2 rows3 r lr lr2
                           recs problems wire-map ntoks edges segs parsed tpl table flt)
  "运行 at-wire 纯逻辑自测，返回 T 表示全部通过。"
  "T 或 nil"
  "(at-wire:test-run)"
  (setq at-wire:*test-pass* 0
        at-wire:*test-fail* 0
        at-wire:*test-fails* nil)
  (princ "\n=== at-wire 纯逻辑自测 ===")

  ;; 字符串/数字工具
  (at-wire:test-check "trim" (equal "A" (at-wire:trim "  A \t")))
  (at-wire:test-check "norm-token" (equal "A1" (at-wire:norm-token " a1 ")))
  (at-wire:test-near "parse-number 字符串"
                     (at-wire:parse-number "12.5" 0.0) 12.5 1e-9)
  (at-wire:test-near "parse-number 空串默认"
                     (at-wire:parse-number "" 7.0) 7.0 1e-9)
  (at-wire:test-check "str-split"
                      (equal '("a" "b" "c") (at-wire:str-split "a,b,c" ",")))

  ;; 通配/块名分类
  (at-wire:test-check "glob 中文前缀"
                      (at-wire:glob-p "节点长度1" "节点长度*"))
  (at-wire:test-check "glob 电线"
                      (at-wire:glob-p "电线-01" "电线*"))
  (at-wire:test-check "glob 不匹配"
                      (not (at-wire:glob-p "连接器" "电线*")))
  (at-wire:test-check "glob ?"
                      (at-wire:glob-p "A1" "A?"))
  (at-wire:test-check "type 节点长度"
                      (equal "节点长度" (at-wire:type-from-name "节点长度")))
  (at-wire:test-check "type 节点长度1"
                      (equal "节点长度" (at-wire:type-from-name "节点长度1")))
  (at-wire:test-check "type 分支点"
                      (equal "分支点" (at-wire:type-from-name "分支点")))
  (at-wire:test-check "type 短路点"
                      (equal "短路点" (at-wire:type-from-name "短路点")))
  (at-wire:test-check "type 虚拟连接器"
                      (equal "虚拟连接器" (at-wire:type-from-name "虚拟连接器")))
  (at-wire:test-check "type 连接器"
                      (equal "连接器" (at-wire:type-from-name "连接器")))
  (at-wire:test-check "type 护套"
                      (equal "护套" (at-wire:type-from-name "护套")))
  (at-wire:test-check "type 附件"
                      (equal "附件" (at-wire:type-from-name "附件1")))
  (at-wire:test-check "type 管"
                      (equal "管" (at-wire:type-from-name "管")))
  (at-wire:test-check "type 定位点"
                      (equal "定位点" (at-wire:type-from-name "定位点A")))
  (at-wire:test-check "type 物料"
                      (equal "物料" (at-wire:type-from-name "物料表")))
  (at-wire:test-check "type 图框"
                      (equal "图框" (at-wire:type-from-name "图框A3")))
  (at-wire:test-check "type 其他"
                      (equal "其他" (at-wire:type-from-name "未知块名")))

  ;; 属性别名
  (setq attrs '(("端点1" . "A")
                ("端点2" . "B")
                ("长度" . "12.5")
                ("位置号" . "J1")
                ("线号2" . "W-01")
                ("孔数" . "3")
                ("颜色" . "红")))
  (at-wire:test-check "别名 E1 -> 端点1"
                      (equal "A" (at-wire:attr-by-tag attrs "E1")))
  (at-wire:test-check "别名 小写 e1"
                      (equal "A" (at-wire:attr-by-tag attrs "e1")))
  (at-wire:test-check "别名 E2 -> 端点2"
                      (equal "B" (at-wire:attr-by-tag attrs "E2")))
  (at-wire:test-check "别名 L -> 长度"
                      (equal "12.5" (at-wire:attr-by-tag attrs "L")))
  (at-wire:test-check "别名 位置 -> 位置号"
                      (equal "J1" (at-wire:attr-by-tag attrs "位置")))
  (at-wire:test-check "别名 线号 -> 线号2"
                      (equal "W-01" (at-wire:attr-by-tag attrs "线号")))
  (at-wire:test-check "别名 孔位 -> 孔数"
                      (equal "3" (at-wire:attr-by-tag attrs "孔位")))
  (at-wire:test-check "精确标签 颜色"
                      (equal "红" (at-wire:attr-by-tag attrs "颜色")))
  (at-wire:test-check "缺失属性返回 nil"
                      (null (at-wire:attr-by-tag attrs "供应商")))
  (at-wire:test-check "alias-list 线号1"
                      (at-wire:member-ci "线号2" (at-wire:alias-list "线号1")))
  (at-wire:test-check "tag-matches 端点1/E1"
                      (at-wire:tag-matches-p "端点1" "E1"))
  (at-wire:test-check "tag-matches 端点1/E2 不匹配"
                      (not (at-wire:tag-matches-p "端点1" "E2")))
  (at-wire:test-check "tag-matches 精确"
                      (at-wire:tag-matches-p "颜色" "颜色"))

  ;; 属性校验规则
  (at-wire:test-check "短路点必填齐全"
                      (null (at-wire:validate-attrs
                             "短路点" '(("E1" . "A") ("E2" . "B")))))
  (setq issues (at-wire:validate-attrs "短路点" '(("E1" . "A"))))
  (at-wire:test-check "短路点缺 E2"
                      (and (= 1 (length issues))
                           (equal "missing" (caar issues))))
  (at-wire:test-check "节点长度齐全"
                      (null (at-wire:validate-attrs
                             "节点长度"
                             '(("E1" . "A") ("E2" . "B") ("L" . "12")))))
  (setq issues (at-wire:validate-attrs
                "节点长度" '(("E1" . "A") ("E2" . "B") ("L" . ""))))
  (at-wire:test-check "节点长度 L 空值"
                      (and (= 1 (length issues))
                           (equal "empty" (caar issues))))
  (setq issues (at-wire:validate-attrs
                "节点长度" '(("E1" . "A") ("E2" . "B") ("L" . "-5"))))
  (at-wire:test-check "节点长度 L 非正数"
                      (and (= 1 (length issues))
                           (equal "bad-length" (caar issues))))
  (setq issues (at-wire:validate-attrs "电线" '(("位置" . "J1"))))
  (at-wire:test-check "电线缺线号"
                      (and (= 1 (length issues))
                           (equal "missing" (caar issues))))
  (setq issues (at-wire:validate-attrs
                "连接器" '(("位置" . "J1") ("名称" . "A\nB"))))
  (at-wire:test-check "非法字符"
                      (and (= 1 (length issues))
                           (equal "illegal" (caar issues))))
  (at-wire:test-check "未配置类型的对象不校验必填"
                      (null (at-wire:validate-attrs "其他" nil)))

  ;; 物料行 / 分组 / CSV / 目录
  (setq rows '((("编码" . "W-01") ("名称" . "连接器"))
               (("编码" . "W-01") ("名称" . "连接器"))
               (("编码" . "W-02") ("名称" . "电线"))))
  (setq groups (at-wire:group-counts rows "编码"))
  (at-wire:test-check "group-counts 2 组" (= 2 (length groups)))
  (at-wire:test-check "group-counts 计数"
                      (and (= 2 (cdr (assoc "W-01" groups)))
                           (= 1 (cdr (assoc "W-02" groups)))))
  (at-wire:test-check "row-field 缺失返回空串"
                      (equal "" (at-wire:row-field rows "供应商")))
  (at-wire:test-check "csv-split 引号"
                      (equal '("a" "b,c" "d")
                             (at-wire:csv-split "a,\"b,c\",d")))
  (setq rows (at-wire:catalog-match
              "w-01" '( (("编码" . "W-01") ("型号" . "X") ("供应商" . "示例厂")) )))
  (at-wire:test-check "catalog-match 大小写不敏感"
                      (and rows
                           (equal "示例厂" (at-wire:row-field rows "供应商"))))

  ;; 路径文本
  (at-wire:test-check "path-str"
                      (equal "A -> B" (at-wire:path-str '("A" "B"))))

  ;; 新增基础工具
  (at-wire:test-check "list-join"
                      (equal "a,b" (at-wire:list-join '("a" "b") ",")))
  (at-wire:test-check "alist-get-ci"
                      (= 10 (at-wire:alist-get-ci '(("Width" . 10)) "width" 0)))
  (at-wire:test-check "split-tokens"
                      (equal '("a" "b" "c") (at-wire:split-tokens "a,b; c")))
  (at-wire:test-check "num-str"
                      (equal "12.5" (at-wire:num-str 12.5)))
  (at-wire:test-check "false-like 否"
                      (at-wire:false-like-p "否"))
  (at-wire:test-check "truthy 是"
                      (at-wire:truthy-p "是"))
  (at-wire:test-near "round-num"
                     (at-wire:round-num 1.2345 2) 1.23 1e-9)
  (at-wire:test-check "attr-exact"
                      (equal "W1" (at-wire:attr-exact
                                   '(("线号1" . "W1") ("线号2" . "W2")) '("线号1"))))

  ;; 护套参数化规格
  (setq res (at-wire:ai-housing-spec 2 3))
  (at-wire:test-check "housing 2x3"
                      (and (cdr (assoc "ok" res))
                           (= 6 (cdr (assoc "holes" res)))
                           (= 6 (length (cdr (assoc "positions" res))))))
  (setq res (at-wire:ai-housing-spec 2 '(2 3)))
  (at-wire:test-check "housing 混合孔数"
                      (and (cdr (assoc "ok" res))
                           (= 5 (cdr (assoc "holes" res)))
                           (equal '(2 3) (cdr (assoc "per-row" res)))))
  (setq res (at-wire:ai-housing-spec 2 '(2)))
  (at-wire:test-check "housing 单元素列表复制"
                      (and (cdr (assoc "ok" res))
                           (= 4 (cdr (assoc "holes" res)))))
  (setq res (at-wire:ai-housing-spec 0 3))
  (at-wire:test-check "housing 非法排数"
                      (and (null (cdr (assoc "ok" res)))
                           (/= "" (cdr (assoc "error" res)))))
  (setq res (at-wire:ai-housing-spec 2 '(2 3 4)))
  (at-wire:test-check "housing 列表长度不匹配"
                      (null (cdr (assoc "ok" res))))

  ;; BOM 规则引擎
  (setq rows
        (list (list (cons "类型" "连接器") (cons "编码" "C1") (cons "名称" "连接器1")
                    (cons "数量" "1") (cons "规格" "X"))
              (list (cons "类型" "虚拟连接器") (cons "编码" "V1") (cons "名称" "虚拟1")
                    (cons "位置" "JC2") (cons "数量" "1"))
              (list (cons "类型" "连接器") (cons "编码" "C2") (cons "名称" "连接器2")
                    (cons "位置" "JC2") (cons "级联" "JC2") (cons "数量" "1"))
              (list (cons "类型" "附件") (cons "编码" "A1") (cons "名称" "端子")
                    (cons "数量" "1"))
              (list (cons "类型" "电线") (cons "编码" "W1") (cons "名称" "电线1")
                    (cons "数量" "2") (cons "长度" "100"))
              (list (cons "类型" "电线") (cons "编码" "W2") (cons "名称" "电线2")
                    (cons "数量" "1") (cons "长度" "50"))))
  (setq r (at-wire:apply-bom-rules
           rows '((("rule" . "exclude-virtual-connector")))))
  (at-wire:test-check "规则 exclude-virtual-connector"
                      (and (= 5 (length r))
                           (null (assoc "V1" (mapcar (function (lambda (x) (cons (at-wire:row-field x "编码") x))) r)))))
  (setq r (at-wire:apply-bom-rules
           rows '((("rule" . "exclude-terminal-seal-accessory")))))
  (at-wire:test-check "规则 exclude-terminal-seal-accessory"
                      (= 5 (length r)))
  (setq r (at-wire:apply-bom-rules
           rows '((("rule" . "exclude-ids") ("ids" . "C1,W2")))))
  (at-wire:test-check "规则 exclude-ids"
                      (= 4 (length r)))
  (setq rows2 (list (list (cons "类型" "电线") (cons "编码" "W1")
                          (cons "父编码" "C1"))
                    (list (cons "类型" "连接器") (cons "编码" "C1"))))
  (setq r (at-wire:apply-bom-rules
           rows2 '((("rule" . "exclude-parent-code")))))
  (at-wire:test-check "规则 exclude-parent-code"
                      (and (= 1 (length r))
                           (equal "C1" (at-wire:row-field (car r) "编码"))))
  (setq rows2 (list (list (cons "类型" "小总成") (cons "编码" "SA1"))
                    (list (cons "类型" "电线") (cons "编码" "W1") (cons "小总成" "SA1"))
                    (list (cons "类型" "电线") (cons "编码" "W2") (cons "父编码" "SA1"))
                    (list (cons "类型" "电线") (cons "编码" "W3"))))
  (setq r (at-wire:apply-bom-rules
           rows2 '((("rule" . "exclude-small-assembly")))))
  (at-wire:test-check "规则 exclude-small-assembly"
                      (and (= 1 (length r))
                           (equal "W3" (at-wire:row-field (car r) "编码"))))
  (setq rows2 (list (list (cons "类型" "电线") (cons "编码" "W1")
                          (cons "数量" "2"))))
  (setq r (at-wire:apply-bom-rules
           rows2 '((("rule" . "unit-qty") ("factor" . 3)))))
  (at-wire:test-check "规则 unit-qty"
                      (equal "6" (at-wire:row-field (car r) "数量")))
  (setq rows2 (list (list (cons "类型" "电线") (cons "编码" "W1")
                          (cons "数量" "2") (cons "单件用量" "4"))))
  (setq r (at-wire:apply-bom-rules
           rows2 '((("rule" . "unit-usage")))))
  (at-wire:test-check "规则 unit-usage"
                      (equal "8" (at-wire:row-field (car r) "数量")))
  (setq r (at-wire:apply-bom-rules
           rows2 '((("rule" . "add-supplier")
                    ("map" . (("W1" . "厂A")))))))
  (at-wire:test-check "规则 add-supplier"
                      (equal "厂A" (at-wire:row-field (car r) "供应商")))
  (setq r (at-wire:apply-bom-rules
           rows '((("rule" . "exclude-virtual-connector"))
                  (("rule" . "exclude-terminal-seal-accessory")))))
  (setq r (at-wire:aggregate-bom-rows r '("编码" "规格" "型号" "单位")))
  (at-wire:test-check "aggregate 分组行数"
                      (= 4 (length r)))
  ;; BOM 规则配置化：字符串/CSV 描述完整规则
  (setq parsed (at-wire:bom-rules-parse
                "exclude-virtual-connector,exclude-terminal-seal-accessory"))
  (at-wire:test-check "规则解析 规则名列表"
                      (and (= 2 (length parsed))
                           (equal "exclude-virtual-connector"
                                  (at-wire:rule-type (car parsed)))
                           (equal "exclude-terminal-seal-accessory"
                                  (at-wire:rule-type (cadr parsed)))))
  (setq parsed (at-wire:bom-rules-parse
                "rule=exclude-ids;ids=C1,W2;fields=编码,名称|rule=unit-qty;factor=3"))
  (at-wire:test-check "规则解析 内联字符串"
                      (and (= 2 (length parsed))
                           (equal "exclude-ids" (at-wire:rule-type (car parsed)))
                           (equal '("C1" "W2")
                                  (at-wire:rule-list (car parsed) "ids" nil))
                           (equal "exclude-ids" (at-wire:rule-type (car parsed)))
                           (equal "unit-qty" (at-wire:rule-type (cadr parsed)))))
  (setq r (at-wire:apply-bom-rules
           rows (at-wire:bom-rules-parse
                 "rule=exclude-ids;ids=C1,W2;fields=编码,名称")))
  (at-wire:test-check "规则解析 内联应用"
                      (= 4 (length r)))
  (setq rows3 (list (list (cons "类型" "电线") (cons "编码" "W1")
                          (cons "数量" "2"))))
  (setq r (at-wire:apply-bom-rules
           rows3 (at-wire:bom-rules-parse "rule=unit-qty;factor=3")))
  (at-wire:test-check "规则解析 内联选项应用"
                      (equal "6" (at-wire:row-field (car r) "数量")))
  (setq parsed (at-wire:bom-rules-parse
                "rule,key,value\nexclude-ids,ids,C1;W2\nexclude-ids,fields,编码;名称\nunit-qty,factor,3"))
  (at-wire:test-check "规则解析 CSV 长表"
                      (and (= 2 (length parsed))
                           (equal '("C1" "W2")
                                  (at-wire:rule-list (car parsed) "ids" nil))
                           (equal '("编码" "名称")
                                  (at-wire:rule-list (car parsed) "fields" nil))
                           (equal "3" (at-wire:rule-opt (cadr parsed) "factor" nil))))
  (setq parsed (at-wire:bom-rules-parse
                "rule,types,ids,fields\nunit-qty,电线,,\nexclude-ids,,W1;W2,编码"))
  (at-wire:test-check "规则解析 CSV 宽表"
                      (and (= 2 (length parsed))
                           (equal '("电线")
                                  (at-wire:rule-list (car parsed) "types" nil))
                           (equal '("W1" "W2")
                                  (at-wire:rule-list (cadr parsed) "ids" nil))
                           (equal '("编码")
                                  (at-wire:rule-list (cadr parsed) "fields" nil))))
  (setq parsed (at-wire:bom-rules-parse
                "rule,key,value\nadd-supplier,map,W1:厂A;W2:厂B"))
  (setq r (at-wire:apply-bom-rules rows parsed))
  (at-wire:test-check "规则解析 map 选项"
                      (and (= 1 (length parsed))
                           (equal "厂A"
                                  (at-wire:row-field
                                   (cdr (assoc "W1"
                                               (mapcar (function (lambda (x)
                                                                   (cons (at-wire:row-field x "编码") x)))
                                                       r)))
                                   "供应商"))))
  (setq parsed (at-wire:bom-rules-parse
                "rule=set-field;field=单位;value=米;field-map=type=类型"))
  (at-wire:test-check "规则解析 field-map 选项"
                      (equal "类型" (at-wire:rule-field (car parsed) "type" "默认")))
  (setq parsed (at-wire:ai-bom-rules "exclude-ids;ids=C1"))
  (at-wire:test-check "ai-bom-rules 字符串描述"
                      (and (= 1 (length parsed))
                           (equal "exclude-ids" (at-wire:rule-type (car parsed)))
                           (equal '("C1")
                                  (at-wire:rule-list (car parsed) "ids" nil))))
  ;; 用同编码两行验证求和
  (setq rows2 (list (list (cons "编码" . "W1") (cons "名称" . "电线")
                          (cons "规格" . "0.5") (cons "数量" . "2")
                          (cons "长度" . "100"))
                    (list (cons "编码" . "W1") (cons "名称" . "电线")
                          (cons "规格" . "0.5") (cons "数量" . "1")
                          (cons "长度" . "50"))))
  (setq r (at-wire:aggregate-bom-rows rows2 '("编码" "规格" "型号" "单位")))
  (at-wire:test-check "aggregate 同编码合并"
                      (and (= 1 (length r))
                           (equal "3" (at-wire:row-field (car r) "数量"))
                           (equal "150" (at-wire:row-field (car r) "线长"))))

  ;; 电线长度
  (setq lr (at-wire:wire-length-row
            '(("线号" . "W1") ("L" . "100") ("左端余量" . "10")
              ("右端余量" . "5") ("比例余量" . "2")) nil))
  (at-wire:test-near "线长 原始" (cdr (assoc "原始长度" lr)) 100.0 1e-9)
  (at-wire:test-near "线长 比例余量" (cdr (assoc "比例余量" lr)) 2.0 1e-9)
  (at-wire:test-near "线长 总长" (cdr (assoc "总长" lr)) 117.0 1e-9)
  (at-wire:test-near "线长 裁线" (cdr (assoc "裁线长度" lr)) 117.0 1e-9)
  (setq lr (at-wire:wire-length-row
            '(("L" . "100") ("左端余量" . "10") ("允许" . "否")) nil))
  (at-wire:test-near "线长 不允许余量按0" (cdr (assoc "总长" lr)) 100.0 1e-9)
  (setq lr (at-wire:wire-length-row
            '(("L" . "100") ("裁线模式" . "不裁线")) nil))
  (at-wire:test-near "线长 不裁线" (cdr (assoc "裁线长度" lr)) 0.0 1e-9)
  (setq lr (at-wire:wire-length-row
            '(("L" . "100") ("比例余量" . "0.1"))
            '(("ratio-mode" . "multiplier") ("twist-factor" . 1.1))))
  (at-wire:test-near "线长 倍率/绞合" (cdr (assoc "总长" lr)) 110.0 1e-9)
  (at-wire:test-near "线长 绞后" (cdr (assoc "绞后长度" lr)) 121.0 1e-9)

  ;; 线号分析
  (at-wire:test-check "wn-value-tokens"
                      (equal '("W1" "W2")
                             (at-wire:wn-value-tokens "W1/W2" "/")))
  (at-wire:test-check "wn-value-tokens 自定义分隔"
                      (equal '("W1" "W2")
                             (at-wire:wn-value-tokens "W1;W2" ";")))
  (setq recs
        (list (list (cons "type" "电线") (cons "handle" "1")
                    (cons "left" "W1") (cons "right" "W2")
                    (cons "numbers" '("W1" "W2")) (cons "split" nil)
                    (cons "twisted" nil) (cons "shielded" nil)
                    (cons "short" nil) (cons "raw" "W1") (cons "ent" nil))
              (list (cons "type" "电线") (cons "handle" "2")
                    (cons "left" "W1") (cons "right" "W3")
                    (cons "numbers" '("W1" "W3")) (cons "split" nil)
                    (cons "twisted" T) (cons "shielded" nil)
                    (cons "short" nil) (cons "raw" "W1") (cons "ent" nil))
              (list (cons "type" "电线") (cons "handle" "3")
                    (cons "left" "") (cons "right" "")
                    (cons "numbers" '("W9" "W10")) (cons "split" T)
                    (cons "twisted" nil) (cons "shielded" nil)
                    (cons "short" nil) (cons "raw" "W9/W10") (cons "ent" nil))
              (list (cons "type" "连接器") (cons "handle" "4")
                    (cons "left" "") (cons "right" "")
                    (cons "numbers" nil) (cons "split" nil)
                    (cons "twisted" nil) (cons "shielded" nil)
                    (cons "short" nil) (cons "raw" "") (cons "ent" nil))
              (list (cons "type" "短路点") (cons "handle" "5")
                    (cons "left" "W4") (cons "right" "W5")
                    (cons "numbers" '("W4" "W5")) (cons "split" nil)
                    (cons "twisted" nil) (cons "shielded" nil)
                    (cons "short" T) (cons "raw" "W5") (cons "ent" nil))))
  (setq res (at-wire:wn-analyze-records recs nil))
  (at-wire:test-check "线号 pairs=3"
                      (= 3 (length (cdr (assoc "pairs" res)))))
  (at-wire:test-check "线号 duplicates W1"
                      (and (= 1 (length (cdr (assoc "duplicates" res))))
                           (equal "W1"
                                  (cdr (assoc "wire"
                                              (car (cdr (assoc "duplicates" res))))))))
  (at-wire:test-check "线号 missing=1"
                      (= 1 (length (cdr (assoc "missing" res)))))
  (at-wire:test-check "线号 splits=1"
                      (= 1 (length (cdr (assoc "splits" res)))))
  (at-wire:test-check "线号 short 含 W4"
                      (and (member "W4" (cdr (assoc "short" res)))
                           (member "W5" (cdr (assoc "short" res)))))
  (at-wire:test-check "线号 twisted 含 W1"
                      (member "W1" (cdr (assoc "twisted" res))))

  ;; 短路点问题
  (setq rows (list
              (list (cons "序号" "1") (cons "线号" "W1") (cons "线径" "0.5")
                    (cons "对应端子" "T1") (cons "handle" "h1"))
              (list (cons "序号" "2") (cons "线号" "W2") (cons "线径" "0.75")
                    (cons "对应端子" "") (cons "handle" "h2"))
              (list (cons "序号" "1") (cons "线号" "") (cons "线径" "0.5")
                    (cons "对应端子" "T3") (cons "handle" "h3"))
              (list (cons "序号" "3") (cons "线号" "W3") (cons "线径" "0.5")
                    (cons "对应端子" "T4") (cons "handle" "h4"))))
  (setq wire-map (list (list (cons "wire" "W1") (cons "dia" "0.5"))
                       (list (cons "wire" "W2") (cons "dia" "0.75"))
                       (list (cons "wire" "W3") (cons "dia" "1.0"))))
  (setq problems (at-wire:short-point-analyze rows wire-map nil))
  (at-wire:test-check "短路点问题数=4"
                      (= 4 (length problems)))
  (at-wire:test-check "短路点 缺端子"
                      (member "missing-terminal"
                              (mapcar (function (lambda (x) (cdr (assoc "code" x))))
                                      problems)))
  (at-wire:test-check "短路点 线径不匹配"
                      (member "diameter-mismatch"
                              (mapcar (function (lambda (x) (cdr (assoc "code" x))))
                                      problems)))
  (at-wire:test-check "短路点 缺线号"
                      (member "missing-wire"
                              (mapcar (function (lambda (x) (cdr (assoc "code" x))))
                                      problems)))
  (at-wire:test-check "短路点 序号重复"
                      (member "duplicate-sn"
                              (mapcar (function (lambda (x) (cdr (assoc "code" x))))
                                      problems)))

  ;; 属性补全计划（已有空值改值 / 缺失新增）
  (setq rows (at-wire:autofill-plan
              '(("编码" . "C1") ("供应商" . "") ("L" . "100"))
              '(("编码" . "C1") ("名称" . "连接器") ("规格" . "M1")
                ("供应商" . "示例厂") ("长度" . "120") ("数量" . "1"))))
  (at-wire:test-check "autofill-plan 已有空值改值"
                      (equal '(("供应商" . "示例厂"))
                             (cdr (assoc "set" rows))))
  (at-wire:test-check "autofill-plan 缺失新增（已有 L 不长新增长度）"
                      (and (equal '(("名称" . "连接器")
                                    ("规格" . "M1")
                                    ("数量" . "1"))
                                  (cdr (assoc "add" rows)))
                           (null (assoc "长度" (cdr (assoc "add" rows))))))
  (setq rows (at-wire:autofill-plan nil '(("编码" . "") ("颜色" . "红"))))
  (at-wire:test-check "autofill-plan 空目录值忽略"
                      (and (null (cdr (assoc "set" rows)))
                           (equal '(("颜色" . "红"))
                                  (cdr (assoc "add" rows)))))

  ;; 适配字段
  (at-wire:test-check "adapter-field-tags 适配孔径"
                      (member "孔径" (at-wire:adapter-field-tags "适配孔径")))
  (at-wire:test-check "adapter-code 编码优先"
                      (equal "C9"
                             (at-wire:adapter-code
                              '(("编码" . "C9") ("型号" . "M1")))))

  ;; 路径高亮/校验定位纯逻辑（不依赖 CAD 图元）
  (setq attrs '(("E1" . " a ") ("E2" . "b")))
  (at-wire:test-check "endpoints-from-attrs"
                      (equal '("a" "b")
                             (at-wire:endpoints-from-attrs attrs)))
  (setq edges (at-wire:block-edges "节点长度" attrs))
  (at-wire:test-check "block-edges 节点长度"
                      (equal '(("A" "B")) edges))
  (setq edges (at-wire:block-edges
               "分支点" '(("E1" . "A") ("E2" . "B") ("E3" . "C"))))
  (at-wire:test-check "block-edges 分支点"
                      (and (= 2 (length edges))
                           (member '("A" "B") edges)
                           (member '("A" "C") edges)))
  (setq edges (at-wire:block-edges
               "连接器" '(("位置" . "J1") ("E1" . "A"))))
  (at-wire:test-check "block-edges 连接器"
                      (equal '(("J1" "A")) edges))
  (setq segs (at-wire:path-segments '("a" " B " "c")))
  (at-wire:test-check "path-segments"
                      (equal '(("A" "B") ("B" "C")) segs))
  (at-wire:test-check "path 反向匹配"
                      (at-wire:path-entity-match-p
                       "节点长度" attrs '("B" "A")))
  (at-wire:test-check "path 不匹配无关图元"
                      (not (at-wire:path-entity-match-p
                            "节点长度" attrs '("A" "C"))))
  (at-wire:test-check "path 单节点匹配"
                      (at-wire:path-entity-match-p
                       "连接器" '(("位置" . "J1")) '("J1")))
  (at-wire:test-check "block-path-label"
                      (equal "A-B"
                             (at-wire:block-path-label
                              "节点长度" attrs '("A" "B"))))
  (at-wire:test-check "point3 归一化"
                      (equal '(1.0 2.0 0.0) (at-wire:point3 '(1 2))))
  (setq res (at-wire:ai-locate-issues nil nil))
  (at-wire:test-check "locate-issues 空列表"
                      (and (null (cdr (assoc "ok" res)))
                           (= 0 (cdr (assoc "count" res)))))

  ;; 物料表模板 / CSV 导出
  (setq tpl (at-wire:bom-template-parse "title=采购BOM,编码=料号,名称,数量"))
  (at-wire:test-check "模板 title"
                      (equal "采购BOM" (cdr (assoc "title" tpl))))
  (at-wire:test-check "模板 列重命名"
                      (equal '(("编码" . "料号") ("名称" . "名称") ("数量" . "数量"))
                             (cdr (assoc "columns" tpl))))
  (setq table (at-wire:bom-rows->table
               (list (list (cons "编码" "C-01") (cons "名称" "连接器")
                           (cons "数量" "2") (cons "供应商" "示例厂")))
               tpl))
  (at-wire:test-check "模板 二维表表头"
                      (equal '("料号" "名称" "数量") (car table)))
  (at-wire:test-check "模板 二维表行"
                      (equal '("C-01" "连接器" "2") (cadr table)))
  (setq tpl (at-wire:bom-template-parse
             '(("title" . "默认") ("columns" . ("编码" ("名称" . "品名") "数量")))))
  (at-wire:test-check "模板 alist 解析"
                      (equal '("编码" "品名" "数量") (cdr (assoc "header" tpl))))
  (at-wire:test-check "CSV 单元格转义"
                      (equal "a，b”c d"
                             (at-wire:csv-cell "a,b\"c\nd")))

  ;; 扫描范围白名单（图层/块名）
  (setq flt (at-wire:scan-filter-parse
             "layer=线束*,WIRE-?;block=连接器*,节点长度*"))
  (at-wire:test-check "scan-filter 解析图层"
                      (equal '("线束*" "WIRE-?")
                             (cdr (assoc "layer" flt))))
  (at-wire:test-check "scan-filter 解析块名"
                      (equal '("连接器*" "节点长度*")
                             (cdr (assoc "block" flt))))
  (at-wire:test-check "scan-filter 空配置无过滤"
                      (null (at-wire:scan-filter-parse "")))
  (at-wire:test-check "scan-filter 同时命中"
                      (at-wire:scan-filter-match-p
                       "线束-1" "连接器A"
                       "layer=线束*,WIRE-?;block=连接器*,节点长度*"))
  (at-wire:test-check "scan-filter 图层不命中"
                      (not (at-wire:scan-filter-match-p
                            "其他层" "连接器A"
                            "layer=线束*;block=连接器*")))
  (at-wire:test-check "scan-filter 块名不命中"
                      (not (at-wire:scan-filter-match-p
                            "线束-1" "电线1"
                            "layer=线束*;block=连接器*")))
  (at-wire:test-check "scan-filter 仅块名"
                      (and (at-wire:scan-filter-match-p
                            "任意层" "节点长度2" "block=节点长度*")
                           (not (at-wire:scan-filter-match-p
                                 "任意层" "连接器A" "block=节点长度*"))))
  (at-wire:test-check "scan-filter 非 INSERT 块名不匹配"
                      (not (at-wire:scan-filter-match-p
                            "线束-1" nil "block=连接器*")))
  (at-wire:test-check "scan-filter 中文键与 alist"
                      (at-wire:scan-filter-match-p
                       "WIRE-1" "连接器A"
                       '(("图层" . "wire-*") ("块名" . ("连接器*")))))
  (at-wire:test-check "scan-filter 无过滤谓词恒真"
                      (at-wire:scan-filter-match-p "任意层" "任意块" nil))
  (setq flt (at-wire:scan-filter-parse "layer=线束*|block=连接器*"))
  (at-wire:test-check "scan-filter 竖线分隔并解析后复用"
                      (at-wire:scan-filter-match-p
                       "线束-2" "连接器B" flt))

  (setq ok (zerop at-wire:*test-fail*))
  (princ (strcat "\n结果: " (itoa at-wire:*test-pass*) " 通过 / "
                 (itoa at-wire:*test-fail*) " 失败"))
  (if (not ok)
      (progn (princ "\n失败项: ")
             (foreach x (reverse at-wire:*test-fails*)
               (princ (strcat x " ")))))
  (princ)
  ok)

(princ "\n;; at-wire tests loaded. Run (at-wire:test-run).\n")

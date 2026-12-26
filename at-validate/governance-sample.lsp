;;; ============================================================
;;; governance-sample.lsp — 图纸治理规则示例（复制到项目后按需修改）
;;; 用法：把 @validate:governance-rules-file 配置为本文件路径，或
;;;       (at-validate:ai-governance-check (list (cons "rules" "governance-sample.lsp")))
;;; 说明：数值/模式仅作示例，不冒充现行规范强条；本文件是数据文件。
;;; ============================================================
(list
 ;; 图层命名 + 必需图层
 '(("type" . "layer-pattern")
   ("patterns" . ("0" "A-*" "DIM-*" "TEXT-*" "TK-*" "*"))
   ("required" . ("0")))
 ;; 块名/图库：允许清单 + 可选 at-library 图库/标准节点
 '(("type" . "block-library")
   ("patterns" . ("*"))
   ("allow" . ("A-*" "D-*" "TK-*" "BLK-*" "PC-*"))
   ("use-library" . T))
 ;; 标注样式 + DIMSCALE
 '(("type" . "dim-style")
   ("styles" . ("Standard" "DIM-*"))
   ("scale" . 1))
 ;; 图签必填字段/版次/日期
 '(("type" . "title-version")
   ("patterns" . ("*图框*" "TK-*"))
   ("required" . ("工程名称" "图号" "版次" "日期"))
   ("version-chars" . "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz-_.")
   ("date-min" . 8) ("date-max" . 10))
 ;; 文字必须在允许图层
 '(("type" . "entity-in-layer")
   ("types" . ("TEXT" "MTEXT"))
   ("layers" . ("A-*" "TEXT-*" "0" "*"))))

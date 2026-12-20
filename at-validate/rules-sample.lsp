;;; ============================================================
;;; rules-sample.lsp — 图审规则示例（复制到项目后按需修改）
;;; 用法：把 @validate:rules-file 配置为本文件路径，或直接
;;;       (at-validate:ai-check (at-validate:rules-load "rules-sample.lsp"))
;;; 说明：注释、类型清单见 at-validate/rules.lsp 文件头。
;;; 注意：本文件是数据文件（末表达式返回规则表），不要在其中定义命令。
;;; ============================================================
(list
 ;; 文字字高：小于 2.5 或大于 10 视为不符合（0 = 不检查该端）
 '(("type" . "text-height") ("min" . 2.5) ("max" . 10.0) ("layers" . ("*")))
 ;; 图层白名单：出现清单外图层即提示
 '(("type" . "layer-whitelist")
   ("layers" . ("0" "DEFPOINTS" "A-*" "DIM-*" "TEXT*" "PUB-*")))
 ;; 线宽：期望 0.25mm（按 100 倍组码比较，容差 1）
 '(("type" . "lineweight") ("value" . 0.25))
 ;; 必需图层：缺层提示（支持通配符）
 '(("type" . "required-layers") ("layers" . ("A-WALL" "A-WINDOW" "A-DOOR")))
 ;; 禁用块名：命中即提示（对应「限制/禁止使用材料设备目录」）
 '(("type" . "block-name") ("mode" . "deny")
   ("patterns" . ("*禁用*" "*淘汰*" "*禁止*")))
 ;; 禁用词：文字中出现即提示
 '(("type" . "forbidden-text") ("words" . ("待定" "待补充" "详见")))
 ;; 图框/标题栏：必需属性非空、格式校验（tag min max 字符集，0=不限制）
 ;; 可在项目 fig 目录按实际图框块名与属性标签修改
 '(("type" . "title-block")
   ("patterns" . ("*图框*" "TK-*" "A0-*" "A1-*" "A2-*" "A3-*"))
   ("required" . ("图号" "工程名称"))
   ("format" . (("图号" 6 40 "0123456789-.ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")
                ("工程名称" 2 80 "")))))

;; ---- 关系型规则示例（需加载 relation.lsp；全部不匹配实际块时无违规）----
;; '(("type" . "attribute-required")
;;   ("patterns" . ("M-*")) ("required" . ("编号" "型号")))
;; '(("type" . "attribute-unique")
;;   ("patterns" . ("M-*")) ("tags" . ("编号")))
;; '(("type" . "attribute-format")
;;   ("patterns" . ("M-*")) ("tag" . "编号")
;;   ("min" . 4) ("max" . 12) ("chars" . "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ-"))
;; '(("type" . "attribute-ref")
;;   ("source-patterns" . ("M-*")) ("source-tag" . "回路号")
;;   ("target-patterns" . ("WL-*")) ("target-tag" . "编号"))

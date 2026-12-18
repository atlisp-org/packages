;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; fonts / rebar.lsp — 钢筋符号转换（TSSD/探索者代码 ↔ Unicode）
;;
;; TSSD 字体（Tssdchn/Tssdeng 等）用 %%130~%%133 编码钢筋符号；切换到标准
;; TTF 字体后这些代码显示为缺字，需转成 Unicode 竖线字符 ⌰⌱⌲⌳
;; (U+2330~2333)；切回 TSSD/SHX 字体时反向转换。与 fonts:unify 配合：
;; 先统一样式字体，再转换文字内容。
;;
;; 原始脚本来源：raw/fonttools/wt探索者字体换.lsp、xmwt改tssd的钢筋符号.lsp。
;; 原始实现的问题（未照抄）：
;;   - (CAI-STRING-SBUST "%%130" "" s) 一类「空串 pattern」行是死代码/死循环风险
;;   - "F/f → %%132"、"%%145 删除" 属破坏性替换，未收录
;;   - 未处理 MTEXT 的 \U+2330 转义形式与 3 位 hex 补零
;; 映射表若与特定字体不符，重定义 fonts:rebar-table 即可调整。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)
(if (null string:subst-all) (require 'string:*))

(@:add-menu "@lisp字体库" "钢筋符号转换" "(fonts:rebar-conv)")

(defun fonts:rebar-table (/)
  "钢筋符号转换表：((代码 字符) ...)。
  前四项为 TSSD/探索者钢筋代码 %%130~%%133 ↔ Unicode 竖线字符
  (U+2330~2333)；后三项为常用控制码 %%c(直径)/%%d(度)/%%p(正负)。"
  "((代码 字符) ...)"
  "示例: (fonts:rebar-table)"
  (list
   (list "%%130" (chr 9008))  ;; ⌰ U+2330
   (list "%%131" (chr 9009))  ;; ⌱ U+2331
   (list "%%132" (chr 9010))  ;; ⌲ U+2332
   (list "%%133" (chr 9011))  ;; ⌳ U+2333
   (list "%%c"   (chr 8960))  ;; ⌀ U+2300
   (list "%%d"   (chr 176))   ;; ° U+00B0
   (list "%%p"   (chr 177)))) ;; ± U+00B1

(defun fonts:rebar-scope-p (pair scope)
  "判断转换表条目是否在范围内。
 scope \"rebar\"：仅 %%130~%%133；\"all\"：全部条目。"
  "T / nil"
  "示例: (fonts:rebar-scope-p (list \"%%130\" \"x\") \"rebar\")"
  (if (= scope "all")
      T
      (not (null (vl-string-search "%%13" (car pair))))))

(defun fonts:rebar-hex (n / res digits)
  "整数 → 4 位大写 hex 字符串（不足补零）。"
  "字符串"
  "示例: (fonts:rebar-hex 177) => \"00B1\""
  (setq digits "0123456789ABCDEF"
        res "")
  (while (> n 0)
    (setq res (strcat (substr digits (1+ (rem n 16)) 1) res)
          n (/ n 16)))
  (while (< (strlen res) 4) (setq res (strcat "0" res)))
  res)

(defun fonts:rebar-escape (ch)
  "字符 → MTEXT \\U+hhhh 转义（4 位 hex，不足补零）。"
  "字符串"
  "示例: (fonts:rebar-escape \"±\") => \"\\U+00B1\""
  (strcat "\\U+" (fonts:rebar-hex (car (vl-string->list ch)))))

(defun fonts:rebar-conv-str (str direction scope / res pair code ch)
  "字符串内钢筋代码双向转换（纯函数，不触碰实体）。
 direction: \"utf\" 代码→Unicode 字符（%%130→⌰，转 TTF 字体用）；
            \"shx\" Unicode 字符→代码（⌰→%%130，转 TSSD/SHX 字体用，
            同时处理 MTEXT \\U+2330 转义形式）。
 scope: \"rebar\" 仅转 %%130~%%133；\"all\" 连同 %%c/%%d/%%p 一起转。"
  "转换后的字符串（空串原样返回）"
  "示例: (fonts:rebar-conv-str \"%%130%%c25\" \"utf\" \"all\")"
  (if (or (null str) (= str ""))
      str
      (progn
        (setq res str)
        (foreach pair (fonts:rebar-table)
          (if (fonts:rebar-scope-p pair scope)
              (progn
                (setq code (car pair)
                      ch (cadr pair))
                (if (= direction "shx")
                    (progn
                      (setq res (string:subst-all code (fonts:rebar-escape ch) res))
                      (setq res (string:subst-all code ch res)))
                  (setq res (string:subst-all ch code res)))))
        res))))

(defun fonts:ss-to-ents (ss / n lst)
  "ssget 选择集 → 实体名列表（按选择顺序）。"
  "ename 列表；选择集为 nil 返回 nil"
  "示例: (fonts:ss-to-ents (ssget \"x\" '((0 . \"TEXT\"))))"
  (if (null ss)
      nil
      (progn
        (setq n 0)
        (while (< n (sslength ss))
          (setq lst (cons (ssname ss n) lst)
                n (1+ n)))
        (reverse lst))))

(defun fonts:rebar-conv-ents (ents direction scope dry-run / res e d old new r)
  "对实体列表（TEXT/MTEXT/ATTRIB/ATTDEF）应用钢筋转换。
  只重写组码 1，不动其它属性；dry-run 为 T 时只统计不修改。"
  "变更清单 ((ename 旧内容 新内容) ...)；无变更返回 nil"
  "示例: (fonts:rebar-conv-ents (fonts:ss-to-ents ss) \"utf\" \"rebar\" T)"
  (foreach e ents
    (if e
        (progn
          (setq d (entget e))
          (if (member (cdr (assoc 0 d)) '("TEXT" "MTEXT" "ATTRIB" "ATTDEF"))
              (progn
                (setq old (cdr (assoc 1 d)))
                (if old
                    (progn
                      (setq new (fonts:rebar-conv-str old direction scope))
                      (if (/= new old)
                          (progn
                            (if dry-run
                                (setq res (cons (list e old new) res))
                                (progn
                                  (setq r (vl-catch-all-apply 'entmod
                                                               (list (subst (cons 1 new)
                                                                            (assoc 1 d)
                                                                            d))))
                                  (if (and (not (vl-catch-all-error-p r)) r)
                                      (progn
                                        (vl-catch-all-apply 'entupd (list e))
                                        (setq res (cons (list e old new) res)))))))))))))))
  (reverse res))

(defun fonts:ai-rebar-conv (direction scope dry-run / ss res)
  "AI 入口：批量转换当前图纸顶层文字的钢筋符号（无交互）。
 direction: \"utf\"（%% 代码→Unicode 字符，统一字体到 TTF 后用）/
            \"shx\"（Unicode 字符→%% 代码，改用 TSSD/SHX 字体用）
 scope: \"rebar\" 仅 %%130~%%133；\"all\" 连同 %%c/%%d/%%p
 dry-run: T 只预览不修改。
 块内文字（INSERT 定义内）不处理。
 返回 ((ename 旧内容 新内容) ...)；无变更返回 nil。"
  "变更清单或 nil"
  "示例: (fonts:ai-rebar-conv \"utf\" \"rebar\" T)"
  (cond
    ((not (member direction '("utf" "shx")))
     (progn (princ "fonts:ai-rebar-conv: direction 应为 \"utf\" 或 \"shx\"。") nil))
    ((not (member scope '("rebar" "all")))
     (progn (princ "fonts:ai-rebar-conv: scope 应为 \"rebar\" 或 \"all\"。") nil))
    (t
     (setq ss (ssget "x" '((0 . "TEXT,MTEXT,ATTRIB,ATTDEF"))))
     (if (null ss)
         (progn (princ "fonts:ai-rebar-conv: 图纸中没有文字实体。") nil)
         (progn
           (setq res (fonts:rebar-conv-ents (fonts:ss-to-ents ss)
                                             direction scope dry-run))
           (if (null res)
               (progn (princ "fonts:ai-rebar-conv: 没有可转换的钢筋代码。") nil)
               (progn
                 (princ (strcat "\nfonts:ai-rebar-conv: "
                                (if dry-run "将要转换 " "已转换 ")
                                (itoa (length res)) " 个文字。"))
                 res)))))))

(defun fonts:rebar-conv (/ direction scope ss res ok n r)
  "交互入口：钢筋符号转换（先预览，确认后执行，一次 U 可回退）。"
  "变更清单或 nil"
  "示例: 运行 fonts:rebar-conv"
  (initget "转Unicode 转SHX代码")
  (setq direction (getkword "\n转换方向 [转Unicode/转SHX代码] <转Unicode>: "))
  (setq direction (if (= direction "转SHX代码") "shx" "utf"))
  (initget "钢筋 全部")
  (setq scope (getkword "\n范围 [钢筋/全部] <钢筋>: "))
  (setq scope (if (= scope "全部") "all" "rebar"))
  (princ "\n选择文字（可 Ctrl+A 全选）:")
  (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB,ATTDEF"))))
  (if (null ss)
      (progn (princ " 未选择，取消。") nil)
      (progn
        (setq res (fonts:rebar-conv-ents (fonts:ss-to-ents ss) direction scope T))
        (cond
          ((null res)
           (progn (princ "\n没有可转换的钢筋代码，图面未修改。") nil))
          (t
           (princ (strcat "\n将转换 " (itoa (length res)) " 个文字，前 3 条:"))
           (setq n 0)
           (foreach r res
             (if (< n 3)
                 (progn
                   (princ (strcat "\n  " (cadr r) " → " (caddr r)))
                   (setq n (1+ n)))))
           (initget "是 否")
           (setq ok (getkword (strcat "\n确认转换 " (itoa (length res))
                                      " 个文字? [是/否] <否>: ")))
           (if (= ok "是")
               (progn
                 (command "_.UNDO" "Begin")
                 (setq res (fonts:rebar-conv-ents (fonts:ss-to-ents ss)
                                                  direction scope nil))
                 (command "_.UNDO" "End")
                 res)
               (progn (princ "\n已取消，图面未修改。") nil)))))))
(princ)

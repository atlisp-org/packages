;;; ============================================================
;;; at-wire/wire-number.lsp — 线号分析、短路点分析
;;; 依赖：wire.lsp / wire-bom.lsp（table-make）/ wire-rules.lsp（attr-any 等）
;;; 入口：at-wire:ai-wire-number-analysis / at-wire:ai-wire-number-table /
;;;       at-wire:ai-short-point-analysis / at-wire:ai-short-point-table
;;; ============================================================
(vl-load-com)

;;; ---------------------------------------------------------------
;;; 线号 token 与记录
;;; ---------------------------------------------------------------

(defun at-wire:wn-value-tokens (val sep / trimmed parts out p)
  "内部：把线号属性值按分隔符 sep 拆分为非空 token 列表。"
  "字符串列表或 nil"
  "(at-wire:wn-value-tokens \"W1/W2\" \"/\") => (\"W1\" \"W2\")"
  (if (or (null val) (not (stringp val)))
      nil
    (progn
      (setq trimmed (at-wire:trim val))
      (cond
        ((= trimmed "") nil)
        ((or (null sep) (not (stringp sep)) (= sep ""))
         (list trimmed))
        (t
         (setq parts (at-wire:str-split trimmed sep)
               out nil)
         (foreach p parts
           (setq p (at-wire:trim p))
           (if (/= p "") (setq out (append out (list p)))))
         (if out out nil))))))

(defun at-wire:wn-record (ent sep
                          / attrs typ handle rawleft rawright rawgen raw
                            ltok rtok gtok left right numbers split twisted
                            shielded short wtype)
  "内部：从图元属性提取线号记录 alist：
handle/type/left/right/numbers/split/twisted/shielded/short/raw/ent。"
  "alist"
  "(at-wire:wn-record (car (entsel)) \"/\")"
  (setq attrs (at-wire:attribs ent)
        typ (at-wire:type ent)
        handle (at-wire:dxf ent 5)
        sep (if (and (stringp sep) (/= sep "")) sep "/"))
  (progn
      (setq rawleft (at-wire:attr-exact attrs
                                        '("左端线号" "左线号" "左端" "LINE1" "WIRE1"
                                          "LEFT-WIRE" "LEFT-NO" "线号1"))
            rawright (at-wire:attr-exact attrs
                                         '("右端线号" "右线号" "右端" "LINE2" "WIRE2"
                                           "RIGHT-WIRE" "RIGHT-NO" "线号2"))
            rawgen (at-wire:attr-exact attrs
                                       '("线号" "WIRE" "WIRENO" "WIRE-NO" "编号" "NO"))
            ltok (at-wire:wn-value-tokens rawleft sep)
            rtok (at-wire:wn-value-tokens rawright sep)
            gtok (at-wire:wn-value-tokens rawgen sep)
            left nil
            right nil
            numbers nil
            split nil)
      (cond
        ((and ltok rtok)
         (setq left (car ltok) right (car rtok))
         (if (or (> (length ltok) 1) (> (length rtok) 1)) (setq split T))
         (foreach tok ltok (setq numbers (append numbers (list tok))))
         (foreach tok rtok (setq numbers (append numbers (list tok)))))
        ((and ltok (null rtok))
         (if (>= (length ltok) 2)
             (progn
               (setq left (car ltok) right (cadr ltok) split T)
               (foreach tok ltok (setq numbers (append numbers (list tok)))))
           (progn
             (setq left (car ltok))
             (foreach tok ltok (setq numbers (append numbers (list tok)))))))
        ((and (null ltok) rtok)
         (if (>= (length rtok) 2)
             (progn
               (setq left (car rtok) right (cadr rtok) split T)
               (foreach tok rtok (setq numbers (append numbers (list tok)))))
           (progn
             (setq right (car rtok))
             (foreach tok rtok (setq numbers (append numbers (list tok)))))))
        (gtok
         (if (>= (length gtok) 2)
             (progn
               (setq left (car gtok) right (cadr gtok) split T)
               (foreach tok gtok (setq numbers (append numbers (list tok)))))
           (foreach tok gtok (setq numbers (append numbers (list tok)))))))
      (setq raw (cond
                  ((and (stringp rawleft) (/= (at-wire:trim rawleft) ""))
                   (at-wire:trim rawleft))
                  ((and (stringp rawright) (/= (at-wire:trim rawright) ""))
                   (at-wire:trim rawright))
                  ((and (stringp rawgen) (/= (at-wire:trim rawgen) ""))
                   (at-wire:trim rawgen))
                  (t "")))
      (setq twisted (at-wire:truthy-p
                     (at-wire:attr-exact attrs
                                         '("绞线" "绞号" "绞合" "TWISTED" "TWIST"
                                           "TWISTED-WIRE")))
            shielded (at-wire:truthy-p
                      (at-wire:attr-exact attrs
                                          '("屏蔽" "屏蔽线" "SHIELD" "SHIELDED")))
            short (if (= typ "短路点") T
                    (at-wire:truthy-p
                     (at-wire:attr-exact attrs '("短路" "SHORT" "SHORT-POINT"))))
            wtype (at-wire:attr-exact attrs '("线型" "导线类型" "WIRE-TYPE")))
      (if (and (stringp wtype)
               (or (vl-string-search "绞" wtype)
                   (vl-string-search "TWIST" (strcase wtype))))
          (setq twisted T))
      (if (and (stringp wtype)
               (or (vl-string-search "屏蔽" wtype)
                   (vl-string-search "SHIELD" (strcase wtype))))
          (setq shielded T))
      (list (cons "handle" (if handle handle ""))
            (cons "type" typ)
            (cons "left" (if left left ""))
            (cons "right" (if right right ""))
            (cons "numbers" numbers)
            (cons "split" (if split T nil))
            (cons "twisted" twisted)
            (cons "shielded" shielded)
            (cons "short" short)
            (cons "raw" raw)
            (cons "ent" ent))))

;;; ---------------------------------------------------------------
;;; 线号分析（纯逻辑 + AI 入口）
;;; ---------------------------------------------------------------

(defun at-wire:wn-item-ensure (items key wire / pair)
  "内部：确保 items 中存在线号 key 的统计项。"
  "items"
  "(at-wire:wn-item-ensure nil \"W1\" \"W1\")"
  (setq pair (assoc key items))
  (if pair
      items
    (append items (list
                   (cons key (list (cons "wire" wire)
                                   (cons "count" 0)
                                   (cons "short" nil)
                                   (cons "twisted" nil)
                                   (cons "shielded" nil)))))))

(defun at-wire:wn-item-set (items key field value / pair entry)
  "内部：设置 items 中线号 key 的统计字段。"
  "items"
  "(at-wire:wn-item-set items \"W1\" \"count\" 2)"
  (setq pair (assoc key items))
  (if pair
      (progn
        (setq entry (cdr pair))
        (if (assoc field entry)
            (setq entry (subst (cons field value) (assoc field entry) entry))
          (setq entry (append entry (list (cons field value)))))
        (subst (cons key entry) pair items))
    items))

(defun at-wire:wn-analyze-records (records opts
                                   / pairs missing splits
                                     items out-short out-twisted out-shielded
                                     duplicates items-out counts rec typ handle
                                     left right numbers ent tok up nums-u
                                     seen-u ecount
                                     short twisted shielded raw split)
  "纯逻辑：分析线号记录列表，返回结构化 alist。
records 每项为 at-wire:wn-record 结果（至少含 type/handle/left/right/numbers/
split/twisted/shielded/short/raw/ent）。
返回 ((\"ok\" . T) (\"pairs\" . ..) (\"duplicates\" . ..) (\"missing\" . ..)
      (\"splits\" . ..) (\"short\" . ..) (\"twisted\" . ..) (\"shielded\" . ..)
      (\"items\" . ..) (\"counts\" . ..))。"
  "alist"
  "(at-wire:wn-analyze-records records nil)"
  (setq pairs nil missing nil splits nil seen nil items nil
        out-short nil out-twisted nil out-shielded nil
        duplicates nil items-out nil)
  (foreach rec records
    (setq typ (cdr (assoc "type" rec))
          handle (cdr (assoc "handle" rec))
          left (cdr (assoc "left" rec))
          right (cdr (assoc "right" rec))
          numbers (cdr (assoc "numbers" rec))
          ent (cdr (assoc "ent" rec))
          raw (cdr (assoc "raw" rec))
          split (cdr (assoc "split" rec))
          twisted (cdr (assoc "twisted" rec))
          shielded (cdr (assoc "shielded" rec))
          short (cdr (assoc "short" rec))
          seen-u nil)
    ;; 左右端配对
    (if (and (stringp left) (/= (at-wire:trim left) "")
             (stringp right) (/= (at-wire:trim right) ""))
        (setq pairs (cons (append
                           (list (cons "left" left)
                                 (cons "right" right)
                                 (cons "pair" (strcat left "-" right))
                                 (cons "type" typ)
                                 (cons "handle" (if handle handle "")))
                           (if ent (list (cons "ent" ent)) nil))
                          pairs)))
    ;; 拆分记录
    (if (at-wire:truthy-p split)
        (setq splits (cons (append
                            (list (cons "handle" (if handle handle ""))
                                  (cons "type" typ)
                                  (cons "raw" (if raw raw ""))
                                  (cons "left" (if left left ""))
                                  (cons "right" (if right right ""))
                                  (cons "numbers" numbers))
                            (if ent (list (cons "ent" ent)) nil))
                           splits)))
    ;; 线号 token（每记录去重后计数，避免同号左右端重复计）
    (setq nums-u nil)
    (foreach tok (append (if (listp numbers) numbers nil)
                         (list left right))
      (if (and (stringp tok) (/= (at-wire:trim tok) ""))
          (progn
            (setq up (strcase (at-wire:trim tok)))
            (if (null (member up seen-u))
                (setq seen-u (cons up seen-u)
                      nums-u (append nums-u (list tok)))))))
    (if (null nums-u)
        (setq missing (cons (append
                             (list (cons "handle" (if handle handle ""))
                                   (cons "type" typ)
                                   (cons "msg" "缺少线号"))
                             (if ent (list (cons "ent" ent)) nil))
                            missing))
      (foreach tok nums-u
        (setq up (strcase (at-wire:trim tok)))
        (setq items (at-wire:wn-item-ensure items up (at-wire:trim tok)))
        (setq ecount (cdr (assoc "count" (cdr (assoc up items)))))
        (setq items (at-wire:wn-item-set items up "count" (1+ (if ecount ecount 0))))
        (if twisted (setq items (at-wire:wn-item-set items up "twisted" T)))
        (if shielded (setq items (at-wire:wn-item-set items up "shielded" T)))
        (if short (setq items (at-wire:wn-item-set items up "short" T))))))
  ;; 汇总 items -> duplicates / items / flags
  (foreach item items
    (setq ecount (cdr (assoc "count" (cdr item)))
          tok (cdr (assoc "wire" (cdr item)))
          short (cdr (assoc "short" (cdr item)))
          twisted (cdr (assoc "twisted" (cdr item)))
          shielded (cdr (assoc "shielded" (cdr item))))
    (if (> ecount 1)
        (setq duplicates (cons (list (cons "wire" tok)
                                     (cons "count" ecount))
                               duplicates)))
    (if (at-wire:truthy-p short) (setq out-short (append out-short (list tok))))
    (if (at-wire:truthy-p twisted) (setq out-twisted (append out-twisted (list tok))))
    (if (at-wire:truthy-p shielded) (setq out-shielded (append out-shielded (list tok))))
    (setq items-out
          (append items-out
                  (list (list (cons "线号" tok)
                              (cons "次数" ecount)
                              (cons "重复" (if (> ecount 1) T nil))
                              (cons "短路" (if (at-wire:truthy-p short) T nil))
                              (cons "绞线" (if (at-wire:truthy-p twisted) T nil))
                              (cons "屏蔽" (if (at-wire:truthy-p shielded) T nil)))))))
  (setq pairs (reverse pairs)
        missing (reverse missing)
        splits (reverse splits)
        duplicates (reverse duplicates)
        counts (list (cons "records" (length records))
                     (cons "pairs" (length pairs))
                     (cons "numbers" (length items-out))
                     (cons "duplicates" (length duplicates))
                     (cons "missing" (length missing))
                     (cons "splits" (length splits))
                     (cons "short" (length out-short))
                     (cons "twisted" (length out-twisted))
                     (cons "shielded" (length out-shielded))))
  (list (cons "ok" T)
        (cons "pairs" pairs)
        (cons "duplicates" duplicates)
        (cons "missing" missing)
        (cons "splits" splits)
        (cons "short" out-short)
        (cons "twisted" out-twisted)
        (cons "shielded" out-shielded)
        (cons "items" items-out)
        (cons "counts" counts)))

(defun at-wire:wn-split-sep (opts / sep)
  "内部：取线号拆分分隔符（opts \"split-sep\"/\"separator\"，默认 \"/\"）。"
  "字符串"
  "(at-wire:wn-split-sep nil) => \"/\""
  (setq sep (at-wire:alist-get-ci opts "split-sep" nil))
  (if (null sep) (setq sep (at-wire:alist-get-ci opts "separator" "/")))
  (if (or (not (stringp sep)) (= sep "")) (setq sep "/"))
  sep)

(defun at-wire:ai-wire-number-analysis (ents opts
                                        / lst types sep records e typ rec res
                                          counts)
  "AI 调用入口：读取电线/连接器/短路点属性中的线号，分析配对/重复/缺失/拆分/
短路线号/绞线号/屏蔽线号。无交互。
ents 可为选择集/ename/列表/nil（扫全图 INSERT）。
opts 可选：\"split-sep\"/\"separator\"（线号拆分分隔符，默认 \"/\"）、
\"types\"（参与分析类型，默认 电线/连接器/虚拟连接器/短路点）。
返回 alist：ok/pairs/duplicates/missing/splits/short/twisted/shielded/items/counts。
无对象返回 nil 并 princ 原因。
示例: (at-wire:ai-wire-number-analysis nil nil)"
  "alist 或 nil"
  "(at-wire:ai-wire-number-analysis nil nil)"
  (setq lst (at-wire:scan ents)
        types (at-wire:to-list (at-wire:alist-get-ci opts "types" nil)
                               '("电线" "连接器" "虚拟连接器" "短路点"))
        sep (at-wire:wn-split-sep opts)
        records nil)
  (foreach e lst
    (setq typ (at-wire:type e))
    (if (member-ci typ types)
        (progn
          (setq rec (at-wire:wn-record e sep))
          (if rec (setq records (cons rec records))))))
  (if (null records)
      (progn (princ "\nat-wire: 未找到电线/连接器/短路点对象。") nil)
    (progn
      (setq res (at-wire:wn-analyze-records (reverse records) opts)
            counts (cdr (assoc "counts" res)))
      (princ (strcat "\n线号分析: 对象 " (itoa (length records))
                     " 个, 线号 " (itoa (cdr (assoc "numbers" counts)))
                     ", 配对 " (itoa (cdr (assoc "pairs" counts)))
                     ", 重复 " (itoa (cdr (assoc "duplicates" counts)))
                     ", 缺失 " (itoa (cdr (assoc "missing" counts)))
                     ", 拆分 " (itoa (cdr (assoc "splits" counts)))))
      res)))

(defun at-wire:ai-wire-number-table (ents pt opts
                                     / res items header data it)
  "AI 调用入口：线号分析结果落表（lazy require at-stat/table）。无交互。
pt 为表格插入点；opts 同 at-wire:ai-wire-number-analysis。
成功返回表格 ename，失败返回 nil 并 princ 原因。
示例: (at-wire:ai-wire-number-table nil '(0 0 0) nil)"
  "ename 或 nil"
  "(at-wire:ai-wire-number-table nil '(0 0 0) nil)"
  (if (null pt)
      (progn (princ "\nat-wire: 缺少表格插入点。") nil)
    (progn
      (setq res (at-wire:ai-wire-number-analysis ents opts))
      (if (null res)
          nil
        (progn
          (setq items (cdr (assoc "items" res))
                header '("线号" "出现次数" "重复" "短路" "绞线" "屏蔽")
                data nil)
          (foreach it items
            (setq data (append data
                               (list (list (cdr (assoc "线号" it))
                                           (itoa (cdr (assoc "次数" it)))
                                           (if (cdr (assoc "重复" it)) "是" "")
                                           (if (cdr (assoc "短路" it)) "是" "")
                                           (if (cdr (assoc "绞线" it)) "是" "")
                                           (if (cdr (assoc "屏蔽" it)) "是" ""))))))
          (if (null data)
              (progn (princ "\nat-wire: 无线号数据，未绘制表格。") nil)
            (at-wire:table-make "线号分析" header data pt)))))))

;;; ---------------------------------------------------------------
;;; 短路点分析
;;; ---------------------------------------------------------------

(defun at-wire:short-point-row (ent / attrs handle)
  "内部：短路点块 -> 标准行 alist（序号/线号/线径/对应端子/剥皮/备注 + handle/ent）。"
  "alist 或 nil"
  "(at-wire:short-point-row (car (entsel)))"
  (setq attrs (at-wire:attribs ent))
  (progn
      (setq handle (at-wire:dxf ent 5))
      (list (cons "type" (at-wire:type ent))
            (cons "handle" (if handle handle ""))
            (cons "ent" ent)
            (cons "序号" (at-wire:trim
                          (at-wire:attr-any attrs '("序号" "ID" "SN" "NO"))))
            (cons "线号" (at-wire:trim
                          (at-wire:attr-any attrs
                                            '("线号" "线号1" "线号2" "WIRE" "WIRENO" "编号"))))
            (cons "线径" (at-wire:trim
                          (at-wire:attr-any attrs
                                            '("线径" "线规" "截面" "截面积" "SIZE" "CROSS-SECTION"))))
            (cons "对应端子" (at-wire:trim
                              (at-wire:attr-any attrs
                                                '("对应端子" "端子" "TERMINAL" "针脚"))))
            (cons "剥皮" (at-wire:trim
                          (at-wire:attr-any attrs
                                            '("剥皮" "剥皮长度" "剥线" "剥线长度" "STRIP" "STRIP-LENGTH"))))
            (cons "备注" (at-wire:trim
                          (at-wire:attr-any attrs
                                            '("备注" "说明" "REMARK" "NOTE" "COMMENT")))))))

(defun at-wire:wire-dia-of (wire-map wire / hit p w)
  "内部：按线号在电线线径映射中查线径。"
  "字符串或 nil"
  "(at-wire:wire-dia-of wire-map \"W1\")"
  (setq hit nil)
  (if (and (stringp wire) (/= (at-wire:trim wire) ""))
      (foreach p wire-map
        (if (null hit)
            (progn
              (setq w (at-wire:row-field p "wire"))
              (if (and (/= w "")
                       (= (strcase w) (strcase (at-wire:trim wire))))
                  (setq hit (at-wire:row-field p "dia")))))))
  hit)

(defun at-wire:dia-equal-p (a b / na nb)
  "内部：比较两个线径值（优先数值比较，否则字符串不区分大小写）。"
  "T 或 nil"
  "(at-wire:dia-equal-p \"0.5\" \"0.50\") => T"
  (setq na (at-wire:parse-number a -1.0)
        nb (at-wire:parse-number b -1.0))
  (if (and (> na 0.0) (> nb 0.0))
      (if (<= (abs (- na nb)) 0.000001) T nil)
    (if (= (strcase (at-wire:trim a)) (strcase (at-wire:trim b))) T nil)))

(defun at-wire:sp-problem (code row msg / ent)
  "内部：构造短路点问题 alist。"
  "alist"
  "(at-wire:sp-problem \"missing-terminal\" row \"缺少对应端子\")"
  (setq ent (cdr (assoc "ent" row)))
  (append (list (cons "code" code)
                (cons "序号" (at-wire:row-field row "序号"))
                (cons "线号" (at-wire:row-field row "线号"))
                (cons "handle" (at-wire:row-field row "handle"))
                (cons "msg" msg))
          (if ent (list (cons "ent" ent)) nil)))

(defun at-wire:short-point-analyze (rows wire-map opts
                                    / problems row sn wno dia term
                                      seen-sn tokens tok wdia flag up)
  "纯逻辑：分析短路点行列表，返回问题 alist 列表。
问题类型：missing-wire / missing-terminal / missing-diameter /
diameter-mismatch / duplicate-sn。"
  "问题 alist 列表或 nil"
  "(at-wire:short-point-analyze rows wire-map nil)"
  (setq problems nil seen-sn nil)
  (foreach row rows
    (setq sn (at-wire:row-field row "序号")
          wno (at-wire:row-field row "线号")
          dia (at-wire:row-field row "线径")
          term (at-wire:row-field row "对应端子"))
    (if (= wno "")
        (setq problems (cons (at-wire:sp-problem "missing-wire" row "缺少线号")
                             problems)))
    (if (= term "")
        (setq problems (cons (at-wire:sp-problem "missing-terminal" row
                                                 "缺少对应端子")
                             problems)))
    (if (= dia "")
        (setq problems (cons (at-wire:sp-problem "missing-diameter" row
                                                 "缺少线径")
                             problems)))
    ;; 线径与对应电线比较
    (if (and (/= wno "") (/= dia ""))
        (progn
          (setq tokens (at-wire:wn-value-tokens wno (at-wire:wn-split-sep opts))
                flag nil)
          (foreach tok tokens
            (if (null flag)
                (progn
                  (setq wdia (at-wire:wire-dia-of wire-map tok))
                  (if (and wdia (/= (at-wire:trim wdia) "")
                           (not (at-wire:dia-equal-p dia wdia)))
                      (setq flag T
                            problems (cons
                                      (at-wire:sp-problem
                                       "diameter-mismatch" row
                                       (strcat "线径不匹配: 短路点 " dia
                                               " / 电线 " (at-wire:trim wdia)))
                                      problems))))))))
    ;; 序号重复
    (if (/= sn "")
        (progn
          (setq up (strcase sn))
          (if (member up seen-sn)
              (setq problems (cons (at-wire:sp-problem "duplicate-sn" row
                                                       (strcat "序号重复: " sn))
                                   problems))
            (setq seen-sn (cons up seen-sn))))))
  (if problems (reverse problems) nil))

(defun at-wire:ai-short-point-analysis (ents opts
                                        / lst types sep rows e typ attrs
                                          wire-map row dia rec numbers tok res
                                          problems)
  "AI 调用入口：读取短路点块的序号/线号/线径/对应端子/剥皮/备注并检查问题。无交互。
ents 可为选择集/ename/列表/nil（扫全图 INSERT）；opts 可选：\"types\"（默认 (\"短路点\")）、
\"split-sep\"/\"separator\"。
返回 alist：ok/count/rows/problems/problem-count；无短路点返回 nil 并 princ 原因。
问题：missing-wire/missing-terminal/missing-diameter/diameter-mismatch/duplicate-sn。
示例: (at-wire:ai-short-point-analysis nil nil)"
  "alist 或 nil"
  "(at-wire:ai-short-point-analysis nil nil)"
  (setq lst (at-wire:scan ents)
        types (at-wire:to-list (at-wire:alist-get-ci opts "types" nil) '("短路点"))
        sep (at-wire:wn-split-sep opts)
        rows nil
        wire-map nil)
  ;; 电线线号 -> 线径 映射
  (foreach e lst
    (if (= (at-wire:type e) "电线")
        (progn
          (setq attrs (at-wire:attribs e)
                dia (at-wire:trim
                     (at-wire:attr-any attrs
                                       '("线径" "线规" "截面" "截面积" "SIZE" "CROSS-SECTION")))
                rec (at-wire:wn-record e sep)
                numbers (if rec (cdr (assoc "numbers" rec)) nil))
          (if (and (/= dia "") numbers)
              (foreach tok numbers
                (if (/= (at-wire:trim tok) "")
                    (setq wire-map (append
                                    wire-map
                                    (list (list (cons "wire" (at-wire:trim tok))
                                                (cons "dia" dia)))))))))))
  (foreach e lst
    (setq typ (at-wire:type e))
    (if (member-ci typ types)
        (progn
          (setq row (at-wire:short-point-row e))
          (if row (setq rows (cons row rows))))))
  (if (null rows)
      (progn (princ "\nat-wire: 未找到短路点对象。") nil)
    (progn
      (setq rows (reverse rows)
            problems (at-wire:short-point-analyze rows wire-map opts)
            res (list (cons "ok" (if problems nil T))
                      (cons "count" (length rows))
                      (cons "rows" rows)
                      (cons "problems" problems)
                      (cons "problem-count" (length problems))))
      (princ (strcat "\n短路点分析: " (itoa (length rows)) " 个短路点, "
                     (itoa (length problems)) " 个问题。"))
      res)))

(defun at-wire:ai-short-point-table (ents pt
                                     / res rows header data row)
  "AI 调用入口：短路点分析结果落表（lazy require at-stat/table）。无交互。
pt 为表格插入点；成功返回表格 ename，失败返回 nil 并 princ 原因。
示例: (at-wire:ai-short-point-table nil '(0 0 0))"
  "ename 或 nil"
  "(at-wire:ai-short-point-table nil '(0 0 0))"
  (if (null pt)
      (progn (princ "\nat-wire: 缺少表格插入点。") nil)
    (progn
      (setq res (at-wire:ai-short-point-analysis ents nil))
      (if (null res)
          nil
        (progn
          (setq rows (cdr (assoc "rows" res))
                header '("序号" "线号" "线径" "对应端子" "剥皮" "备注")
                data nil)
          (foreach row rows
            (setq data (append data
                               (list (list (at-wire:row-field row "序号")
                                           (at-wire:row-field row "线号")
                                           (at-wire:row-field row "线径")
                                           (at-wire:row-field row "对应端子")
                                           (at-wire:row-field row "剥皮")
                                           (at-wire:row-field row "备注"))))))
          (at-wire:table-make "短路点分析" header data pt))))))

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun at-wire:wire-number-show (/ ss res counts)
  "交互入口：选择线束块，执行线号分析并打印摘要。"
  "结果 alist 或 nil"
  "(at-wire:wire-number-show)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq res (at-wire:ai-wire-number-analysis ss nil))
      (if res
          (progn
            (setq counts (cdr (assoc "counts" res)))
            (princ (strcat "\n线号 " (itoa (cdr (assoc "numbers" counts)))
                           " 个, 重复 " (itoa (cdr (assoc "duplicates" counts)))
                           ", 缺失 " (itoa (cdr (assoc "missing" counts)))
                           ", 拆分 " (itoa (cdr (assoc "splits" counts)))))
            res)
        nil))))

(defun at-wire:short-point-show (/ ss res rows)
  "交互入口：选择线束块，执行短路点分析并打印摘要。"
  "结果 alist 或 nil"
  "(at-wire:short-point-show)"
  (princ "\n选择线束块:")
  (setq ss (ssget '((0 . "INSERT"))))
  (if (null ss)
      (progn (princ "\n未选择对象。") nil)
    (progn
      (setq res (at-wire:ai-short-point-analysis ss nil))
      (if res
          (progn
            (setq rows (cdr (assoc "rows" res)))
            (princ (strcat "\n短路点 " (itoa (length rows)) " 个, 问题 "
                           (itoa (cdr (assoc "problem-count" res))) " 个。"))
            res)
        nil))))

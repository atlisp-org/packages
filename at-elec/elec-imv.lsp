;; ============================================================
;; at-elec/elec-imv.lsp — 设备表（IMV）标准化与位号区间展开
;; 功能：
;;   1) 表头中英别名归一（位号/代号/名称/型号/功率/控制方式/安全分类等）
;;   2) CSV/TSV 解析（支持引号、转义引号、CRLF，记录行号，不静默截断）
;;   3) 位号区间展开（M01-M07、QF1-QF5、M01-07 等）
;;   4) 问题清单：重号、缺控制方式、缺功率、功率非法、安全分类模糊、
;;      缺列、非法行（列数不匹配）、非法区间、空文件/坏格式结构化错误
;;   5) 输出标准化行 alist 列表与稳定 JSON 字符串，可写 JSON 文件
;; AI 无交互入口：@elec:ai-imv-normalize / @elec:ai-imv-file /
;;   @elec:ai-imv-expand-tags / @elec:ai-imv-json
;; 全部失败路径返回结构化 alist（error/code/message），不弹模态框。
;; ============================================================

(defun @elec:imv-s (v)
  "值转字符串（nil 返回空串）。"
  "字符串"
  "(@elec:imv-s nil) => \"\""
  (cond
    ((null v) "")
    ((stringp v) v)
    ((= (type v) 'INT) (itoa v))
    ((numberp v) (rtos v 2 6))
    (t (vl-princ-to-string v))))

(defun @elec:imv-trim (v)
  "值转字符串并去除首尾空白。"
  "字符串"
  "(@elec:imv-trim \"  M01 \") => \"M01\""
  (vl-string-trim " \t\r\n" (@elec:imv-s v)))

(defun @elec:imv-join (lst sep / out)
  "字符串列表按分隔符拼接，空表返回空串。"
  "字符串"
  "(@elec:imv-join '(\"a\" \"b\") \",\") => \"a,b\""
  (setq out "")
  (foreach s lst
    (setq out (if (= out "") (@elec:imv-s s)
                (strcat out sep (@elec:imv-s s)))))
  out)

(defun @elec:imv-alist-set (al key val / old)
  "alist 设置字符串键 key 为 val，返回新 alist。"
  "alist"
  "(@elec:imv-alist-set '((\"a\" . 1)) \"b\" 2)"
  (setq old (assoc key al))
  (if old
      (subst (cons key val) old al)
    (append al (list (cons key val)))))

(defun @elec:imv-aget (al key default / p)
  "读取字符串键 alist 字段，缺失返回 default。"
  "任意"
  "(@elec:imv-aget '((\"a\" . 1)) \"a\" 0) => 1"
  (setq p (assoc key al))
  (if p (cdr p) default))

(defun @elec:imv-fields ()
  "设备表标准字段顺序（字符串列表）。"
  "字符串列表"
  "(@elec:imv-fields)"
  '("位号" "名称" "型号" "功率" "控制方式" "安全分类"
    "数量" "回路号" "安装位置" "备注" "电缆"))

(defun @elec:imv-required-fields ()
  "必需表头字段（缺失作为错误）。"
  "字符串列表"
  "(@elec:imv-required-fields)"
  '("位号" "名称" "功率" "控制方式"))

(defun @elec:imv-recommended-fields ()
  "建议表头字段（缺失作为警告）。"
  "字符串列表"
  "(@elec:imv-recommended-fields)"
  '("型号" "安全分类"))

(defun @elec:imv-alias-map ()
  "表头别名映射表（规范化别名大写无分隔符 -> 标准字段）。"
  "alist"
  "(@elec:imv-alias-map)"
  '(("位号" . "位号") ("代号" . "位号") ("编号" . "位号")
    ("设备位号" . "位号") ("设备代号" . "位号") ("设备编号" . "位号")
    ("标签" . "位号") ("TAG" . "位号") ("ID" . "位号") ("CODE" . "位号")
    ("DESIGNATION" . "位号") ("DEVICETAG" . "位号") ("TAGNO" . "位号")
    ("TAGNUMBER" . "位号") ("EQUIPTAG" . "位号")
    ("名称" . "名称") ("设备名称" . "名称") ("设备" . "名称")
    ("设备名" . "名称") ("NAME" . "名称") ("DEVICE" . "名称")
    ("DEVICENAME" . "名称") ("DESCRIPTION" . "名称") ("DESC" . "名称")
    ("EQUIPMENT" . "名称")
    ("型号" . "型号") ("规格" . "型号") ("规格型号" . "型号")
    ("型号规格" . "型号") ("MODEL" . "型号") ("TYPE" . "型号")
    ("SPEC" . "型号") ("SPECIFICATION" . "型号") ("MODELNO" . "型号")
    ("功率" . "功率") ("额定功率" . "功率") ("设备功率" . "功率")
    ("装机功率" . "功率") ("单台功率" . "功率") ("POWER" . "功率")
    ("RATEDPOWER" . "功率") ("KW" . "功率") ("W" . "功率") ("P" . "功率")
    ("POWERW" . "功率") ("POWERKW" . "功率") ("WATT" . "功率")
    ("WATTS" . "功率")
    ("控制方式" . "控制方式") ("控制" . "控制方式") ("控制类型" . "控制方式")
    ("启动方式" . "控制方式") ("操作方式" . "控制方式")
    ("CONTROL" . "控制方式") ("CONTROLMODE" . "控制方式")
    ("CTRL" . "控制方式") ("CTRLMODE" . "控制方式")
    ("STARTMODE" . "控制方式") ("OPERATION" . "控制方式")
    ("安全分类" . "安全分类") ("安全类别" . "安全分类")
    ("安全等级" . "安全分类") ("安全性分类" . "安全分类")
    ("安全" . "安全分类") ("SAFETY" . "安全分类")
    ("SAFETYCATEGORY" . "安全分类") ("SAFETYCLASS" . "安全分类")
    ("SAFETYLEVEL" . "安全分类") ("CATEGORY" . "安全分类")
    ("SIL" . "安全分类") ("SAFETYGRADE" . "安全分类")
    ("数量" . "数量") ("台数" . "数量") ("个数" . "数量")
    ("QTY" . "数量") ("QUANTITY" . "数量") ("COUNT" . "数量")
    ("NUM" . "数量") ("NUMBER" . "数量")
    ("回路号" . "回路号") ("回路" . "回路号") ("回路编号" . "回路号")
    ("CIRCUIT" . "回路号") ("CIRCUITNO" . "回路号")
    ("LOOP" . "回路号") ("CIRCUITID" . "回路号")
    ("安装位置" . "安装位置") ("位置" . "安装位置")
    ("LOCATION" . "安装位置") ("POS" . "安装位置")
    ("POSITION" . "安装位置") ("INSTALL" . "安装位置")
    ("INSTALLATION" . "安装位置")
    ("备注" . "备注") ("说明" . "备注") ("附注" . "备注")
    ("REMARK" . "备注") ("REMARKS" . "备注") ("NOTE" . "备注")
    ("NOTES" . "备注") ("COMMENT" . "备注") ("COMMENTS" . "备注")
    ("电缆" . "电缆") ("电缆型号" . "电缆") ("CABLE" . "电缆")
    ("CABLETYPE" . "电缆")))

(defun @elec:imv-header-key (s / raw up i n ch skip out code)
  "表头规范化键：去 BOM/空白/分隔符/括号内容后转大写。"
  "字符串"
  "(@elec:imv-header-key \"Power (W)\") => \"POWER\""
  (setq raw (@elec:imv-trim s)
        up "")
  (setq code (if (> (strlen raw) 0) (ascii (substr raw 1 1)) 0))
  (if (or (= code 65279) (= code 239) (= code 187) (= code 191))
      (progn
        (if (= code 65279)
            (setq raw (substr raw 2))
          (progn
            (while (and (> (strlen raw) 0)
                        (member (ascii (substr raw 1 1)) '(239 187 191)))
              (setq raw (substr raw 2)))))))
  (setq up (strcase raw) i 1 n (strlen up) out "" skip nil)
  (while (<= i n)
    (setq ch (substr up i 1))
    (cond
      (skip
       (if (or (= ch ")") (= ch "）")) (setq skip nil)))
      ((or (= ch "(") (= ch "（")) (setq skip T))
      ((vl-string-search ch " \t\r\n_-./\\:*") nil)
      (t (setq out (strcat out ch))))
    (setq i (1+ i)))
  out)

(defun @elec:imv-canonical-header (raw / key hit)
  "表头原文 -> 标准字段名；未识别返回 nil。"
  "字符串 或 nil"
  "(@elec:imv-canonical-header \"设备名称\") => \"名称\""
  (setq key (@elec:imv-header-key raw)
        hit (assoc key (@elec:imv-alias-map)))
  (if hit (cdr hit) nil))

;;; ---------------------------------------------------------------
;;; CSV / TSV 解析
;;; ---------------------------------------------------------------

(defun @elec:imv-char-in-p (ch chars)
  "单字符 ch 是否在字符串 chars 中。"
  "T 或 nil"
  "(@elec:imv-char-in-p \",\" \",;\") => T"
  (if (and (stringp ch) (= (strlen ch) 1) (stringp chars) (/= chars ""))
      (if (vl-string-search ch chars) T nil)
    nil))

(defun @elec:imv-detect-delim (text / i n ch inq tabs commas)
  "探测分隔符：首行（引号外）有制表符则用 TSV，否则 CSV。"
  "字符串分隔符"
  "(@elec:imv-detect-delim \"a\\tb\\nc\\td\") => \"\\t\""
  (setq i 1 n (strlen text) inq nil tabs 0 commas 0)
  (while (and (<= i n) (null inq))
    (setq ch (substr text i 1))
    (cond
      ((= ch "\"") (setq inq (not inq)))
      ((= ch "\n") (setq i n))
      ((= ch "\t") (setq tabs (1+ tabs)))
      ((= ch ",") (setq commas (1+ commas))))
    (setq i (1+ i)))
  (if (>= tabs 1) "\t" ","))

(defun @elec:imv-blank-row-p (cells / hit)
  "单元格列表是否全为空白。"
  "T 或 nil"
  "(@elec:imv-blank-row-p '(\"\" \" \")) => T"
  (setq hit nil)
  (foreach c cells
    (if (/= (vl-string-trim " \t\r\n" (@elec:imv-s c)) "") (setq hit T)))
  (if hit nil T))

(defun @elec:imv-parse-table (text delim / i n ch cur row rows inq line rec-line
                              field-start nextch last)
  "状态机解析 CSV/TSV 文本，返回 ((\"rows\" . ((行号 单元格...)...))
  (\"error\" . nil/alist))。支持引号字段、\"\" 转义、CRLF；未闭合引号返回结构化错误。"
  "alist"
  "(@elec:imv-parse-table \"a,b\\n1,2\" \",\")"
  (setq i 1 n (strlen text) cur "" row nil rows nil inq nil
        line 1 rec-line 1 field-start T)
  (while (<= i n)
    (setq ch (substr text i 1))
    (cond
      (inq
       (cond
         ((= ch "\"")
          (setq nextch (if (< i n) (substr text (1+ i) 1) ""))
          (if (= nextch "\"")
              (progn (setq cur (strcat cur "\"") i (1+ i)))
            (setq inq nil)))
         (t
          (setq cur (strcat cur ch))
          (if (= ch "\n") (setq line (1+ line))))))
      ((and (= ch "\"") field-start)
       (setq inq T field-start nil))
      ((= ch delim)
       (setq row (cons cur row) cur "" field-start T))
      ((= ch "\r")
       (setq nextch (if (< i n) (substr text (1+ i) 1) ""))
       (if (/= nextch "\n")
           (progn
             (setq row (cons cur row) cur "" field-start T last (reverse row) row nil)
             (if (not (@elec:imv-blank-row-p last))
                 (setq rows (cons (cons rec-line last) rows)))
             (setq line (1+ line) rec-line line))))
      ((= ch "\n")
       (setq row (cons cur row) cur "" field-start T last (reverse row) row nil)
       (if (not (@elec:imv-blank-row-p last))
           (setq rows (cons (cons rec-line last) rows)))
       (setq line (1+ line) rec-line line))
      (t
       (setq cur (strcat cur ch) field-start nil)))
    (setq i (1+ i)))
  (cond
    (inq
     (list (cons "rows" nil)
           (cons "error" (list (cons "code" "MALFORMED_CSV")
                               (cons "message" "CSV/TSV 引号未闭合")
                               (cons "line" rec-line)))))
    (t
     (if (or (/= cur "") row)
         (progn
           (setq last (reverse (cons cur row)))
           (if (not (@elec:imv-blank-row-p last))
               (setq rows (cons (cons rec-line last) rows)))))
     (list (cons "rows" (reverse rows))
           (cons "error" nil)))))

;;; ---------------------------------------------------------------
;;; 数值与位号区间展开
;;; ---------------------------------------------------------------

(defun @elec:imv-num-p (s / i n ch dot digit)
  "字符串是否为普通十进制数字（可带正负号与一个小数点）。"
  "T 或 nil"
  "(@elec:imv-num-p \"-12.5\") => T"
  (setq s (@elec:imv-trim s) i 1 n (strlen s) dot 0 digit 0)
  (if (= n 0)
      nil
    (progn
      (if (or (= (substr s 1 1) "+") (= (substr s 1 1) "-"))
          (setq i 2))
      (while (<= i n)
        (setq ch (substr s i 1))
        (cond
          ((= ch ".") (setq dot (1+ dot)))
          ((vl-string-search ch "0123456789") (setq digit (1+ digit)))
          (t (setq i (+ n 1))))
        (setq i (1+ i)))
      (if (and (<= dot 1) (>= digit 1)) T nil))))

(defun @elec:imv-parse-num (raw / s up len base)
  "解析数值（支持 W/kW/千瓦 后缀，kW 换算为 W）；无法解析返回 nil。"
  "实数 或 nil"
  "(@elec:imv-parse-num \"2.5kW\") => 2500.0"
  (setq s (vl-string-trim " \t\r\n" (@elec:imv-s raw)))
  (if (= s "")
      nil
    (progn
      (setq up (strcase s) len (strlen up) base nil)
      (cond
        ((and (>= len 2) (= (substr up (- len 1)) "KW"))
         (setq base (vl-string-trim " \t" (substr s 1 (- len 2))))
         (if (@elec:imv-num-p base) (* (atof base) 1000.0) nil))
        ((and (>= len 2) (= (substr s (- len 1)) "千瓦"))
         (setq base (vl-string-trim " \t" (substr s 1 (- len 2))))
         (if (@elec:imv-num-p base) (* (atof base) 1000.0) nil))
        ((and (>= len 2) (= (substr up len 1) "W"))
         (setq base (vl-string-trim " \t" (substr s 1 (1- len))))
         (if (@elec:imv-num-p base) (atof base) nil))
        ((and (>= len 2) (= (substr s len 1) "瓦"))
         (setq base (vl-string-trim " \t" (substr s 1 (1- len))))
         (if (@elec:imv-num-p base) (atof base) nil))
        (t
         (if (@elec:imv-num-p s) (atof s) nil))))))

(defun @elec:imv-pad-num (n width / s)
  "整数 n 左补 0 到 width 位（至少保持原位数）。"
  "字符串"
  "(@elec:imv-pad-num 7 2) => \"07\""
  (setq s (itoa n))
  (while (< (strlen s) width)
    (setq s (strcat "0" s)))
  s)

(defun @elec:imv-split-tags (spec / s i n ch cur out)
  "位号规格串按 , ; 、 空白拆分为 token 列表。"
  "字符串列表"
  "(@elec:imv-split-tags \"M01-M03; QF1-QF2\")"
  (setq s (@elec:imv-s spec) i 1 n (strlen s) cur "" out nil)
  (while (<= i n)
    (setq ch (substr s i 1))
    (if (@elec:imv-char-in-p ch ";；,，、 \t\r\n")
        (progn
          (setq cur (vl-string-trim " \t\r\n" cur))
          (if (/= cur "") (setq out (cons cur out)))
          (setq cur ""))
      (setq cur (strcat cur ch)))
    (setq i (1+ i)))
  (setq cur (vl-string-trim " \t\r\n" cur))
  (if (/= cur "") (setq out (cons cur out)))
  (reverse out))

(defun @elec:imv-tag-pattern (tok / i n ch seen prefix digits suffix)
  "拆分位号 token 为 (前缀 数字串 后缀)；无数字返回 nil。"
  "list 或 nil"
  "(@elec:imv-tag-pattern \"M01\") => (\"M\" \"01\" \"\")"
  (setq i 1 n (strlen tok) prefix "" digits "" suffix "" seen nil)
  (while (<= i n)
    (setq ch (substr tok i 1))
    (cond
      ((and (null seen) (vl-string-search ch "0123456789"))
       (setq seen T digits (strcat digits ch)))
      (seen
       (if (and (vl-string-search ch "0123456789")
                (= suffix ""))
           (setq digits (strcat digits ch))
         (setq suffix (strcat suffix ch))))
      (t (setq prefix (strcat prefix ch))))
    (setq i (1+ i)))
  (if seen (list prefix digits suffix) nil))

(defun @elec:imv-try-range (tok pos / left right lp rp lpre rpre lsuf rsuf
                            start end width k tags)
  "尝试在 pos 处分隔位号区间，成功返回 ((\"tags\" . (...)) (\"error\" . nil/alist))，
  非区间返回 nil。"
  "alist 或 nil"
  "(@elec:imv-try-range \"M01-M07\" 4)"
  (setq left (vl-string-trim " \t" (substr tok 1 (1- pos)))
        right (vl-string-trim " \t" (substr tok (1+ pos)))
        lp (if (/= left "") (@elec:imv-tag-pattern left) nil)
        rp (if (/= right "") (@elec:imv-tag-pattern right) nil))
  (if (and lp rp)
      (progn
        (setq lpre (car lp) rpre (car rp)
              lsuf (caddr lp) rsuf (caddr rp))
        (if (and (= rpre "") (= rsuf ""))
            (setq rpre lpre rsuf lsuf))
        (cond
          ((not (and (= (strcase lpre) (strcase rpre))
                     (= (strcase lsuf) (strcase rsuf))))
           (list (cons "tags" nil) (cons "error" nil)))
          (t
           (setq start (atoi (cadr lp)) end (atoi (cadr rp))
                 width (max (strlen (cadr lp)) (strlen (cadr rp))))
           (cond
             ((> start end)
              (list (cons "tags" (list tok))
                    (cons "error" (list (cons "code" "BAD_RANGE")
                                        (cons "token" tok)
                                        (cons "message" "位号区间起止倒置")))))
             ((> (- end start) 2000)
              (list (cons "tags" (list tok))
                    (cons "error" (list (cons "code" "RANGE_TOO_LARGE")
                                        (cons "token" tok)
                                        (cons "message" "位号区间过大，未展开")))))
             (t
              (setq k start tags nil)
              (while (<= k end)
                (setq tags (cons (strcat lpre
                                         (@elec:imv-pad-num k width)
                                         lsuf)
                                 tags))
                (setq k (1+ k)))
              (list (cons "tags" (reverse tags)) (cons "error" nil)))))))
    nil))

(defun @elec:imv-expand-one (tok / i n ch r tags errs mismatch)
  "展开单个位号 token，返回 ((\"tags\" . (...)) (\"errors\" . (...)))。"
  "alist"
  "(@elec:imv-expand-one \"M01-M03\")"
  (setq i 1 n (strlen tok) tags nil errs nil mismatch nil)
  (while (and (<= i n) (null tags))
    (setq ch (substr tok i 1))
    (if (@elec:imv-char-in-p ch "-~～–—－")
        (progn
          (setq r (@elec:imv-try-range tok i))
          (if r
              (if (@elec:imv-aget r "error" nil)
                  (setq tags (@elec:imv-aget r "tags" nil)
                        errs (list (@elec:imv-aget r "error" nil)))
                (if (@elec:imv-aget r "tags" nil)
                    (setq tags (@elec:imv-aget r "tags" nil))
                  (setq mismatch T))))))
    (setq i (1+ i)))
  (cond
    (tags
     (list (cons "tags" tags) (cons "errors" errs)))
    (mismatch
     (list (cons "tags" (list tok))
           (cons "errors"
                 (list (list (cons "code" "BAD_RANGE")
                             (cons "token" tok)
                             (cons "message" "位号区间前后缀不一致或格式非法"))))))
    (t
     (list (cons "tags" (list tok)) (cons "errors" nil)))))

(defun @elec:imv-expand-tags-detail (spec / toks tags errs one)
  "展开位号规格串，返回 ((\"tags\" . (...)) (\"errors\" . (...)))。"
  "alist"
  "(@elec:imv-expand-tags-detail \"M01-M03\")"
  (setq toks (@elec:imv-split-tags spec) tags nil errs nil)
  (foreach tok toks
    (setq one (@elec:imv-expand-one tok))
    (foreach tg (@elec:imv-aget one "tags" nil)
      (setq tags (append tags (list tg))))
    (foreach er (@elec:imv-aget one "errors" nil)
      (setq errs (append errs (list er)))))
  (list (cons "tags" tags) (cons "errors" errs)))

(defun @elec:imv-expand-tags (spec)
  "展开位号规格串，返回位号列表；非法区间保留原 token 不静默丢弃。"
  "字符串列表"
  "(@elec:imv-expand-tags \"M01-M03\") => (\"M01\" \"M02\" \"M03\")"
  (@elec:imv-aget (@elec:imv-expand-tags-detail spec) "tags" nil))

;;; ---------------------------------------------------------------
;;; 问题/JSON 与单行规范化
;;; ---------------------------------------------------------------

(defun @elec:imv-make-issue (code severity line rindex tag column msg)
  "构造标准问题 alist。"
  "alist"
  "(@elec:imv-make-issue \"DUPLICATE_TAG\" \"error\" 3 1 \"M01\" \"位号\" \"重复\")"
  (list (cons "code" (@elec:imv-s code))
        (cons "severity" (@elec:imv-s severity))
        (cons "line" (if (numberp line) line 0))
        (cons "row" (if (numberp rindex) rindex 0))
        (cons "tag" (@elec:imv-s tag))
        (cons "column" (@elec:imv-s column))
        (cons "message" (@elec:imv-s msg))))

(defun @elec:imv-fatal (code msg line format / err issue base)
  "构造致命错误结果 alist（含 JSON）。"
  "alist"
  "(@elec:imv-fatal \"EMPTY_FILE\" \"空文件\" 0 \"csv\")"
  (setq err (list (cons "code" code) (cons "message" msg)
                  (cons "line" (if (numberp line) line 0)))
        issue (@elec:imv-make-issue code "error" line 0 "" "" msg)
        base (list (cons "status" "error")
                   (cons "format" (@elec:imv-s format))
                   (cons "columns" nil)
                   (cons "unmapped_columns" nil)
                   (cons "input_rows" 0)
                   (cons "row_count" 0)
                   (cons "valid_rows" 0)
                   (cons "rows" nil)
                   (cons "issues" (list issue))
                   (cons "error" err)))
  (append base (list (cons "json" (@elec:imv-result-json base)))))

(defun @elec:imv-hex2 (n / digits hi lo)
  "0-255 转两位大写十六进制字符串。"
  "字符串"
  "(@elec:imv-hex2 10) => \"0A\""
  (setq digits "0123456789ABCDEF"
        hi (/ n 16)
        lo (rem n 16))
  (strcat (substr digits (1+ hi) 1) (substr digits (1+ lo) 1)))

(defun @elec:imv-json-esc (s / str out i n ch c)
  "JSON 字符串转义（含引号/反斜杠/控制字符）。"
  "字符串"
  "(@elec:imv-json-esc \"a\\\"b\")"
  (setq str (@elec:imv-s s) out "" i 1 n (strlen str))
  (while (<= i n)
    (setq ch (substr str i 1) c (ascii ch))
    (setq out (strcat out
                      (cond
                        ((= c 34) "\\\"")
                        ((= c 92) "\\\\")
                        ((= c 10) "\\n")
                        ((= c 13) "\\r")
                        ((= c 9) "\\t")
                        ((< c 32) (strcat "\\u00" (@elec:imv-hex2 c)))
                        (t ch))))
    (setq i (1+ i)))
  out)

(defun @elec:imv-alist-p (v / ok p)
  "判断是否为字符串/符号键 alist。"
  "T 或 nil"
  "(@elec:imv-alist-p '((\"a\" . 1))) => T"
  (setq ok (and (listp v) (vl-consp v) (vl-consp (car v))))
  (if ok
      (progn
        (setq ok T)
        (foreach p v
          (if (not (and (vl-consp p)
                        (or (stringp (car p)) (= (type (car p)) 'SYM))))
              (setq ok nil)))))
  ok)

(defun @elec:imv-json-enc1 (x / out)
  "内部：单个值的 JSON 编码。"
  "字符串"
  "(@elec:imv-json-enc1 '((\"a\" . 1)))"
  (cond
    ((null x) "null")
    ((eq x 'T) "true")
    ((numberp x) (if (= x (fix x)) (itoa (fix x)) (vl-prin1-to-string x)))
    ((stringp x) (strcat "\"" (@elec:imv-json-esc x) "\""))
    ((= (type x) 'SYM) (strcat "\"" (@elec:imv-json-esc (vl-symbol-name x)) "\""))
    ((listp x)
     (if (@elec:imv-alist-p x)
         (progn
           (setq out "")
           (foreach p x
             (setq out (strcat out (if (= out "") "" ",")
                               "\"" (@elec:imv-json-esc
                                     (if (stringp (car p)) (car p)
                                       (vl-symbol-name (car p))))
                               "\":" (@elec:imv-json-enc1 (cdr p)))))
           (strcat "{" out "}"))
       (progn
         (setq out "")
         (foreach e x
           (setq out (strcat out (if (= out "") "" ",")
                             (@elec:imv-json-enc1 e))))
         (strcat "[" out "]"))))
    (t (strcat "\"" (@elec:imv-json-esc (vl-princ-to-string x)) "\""))))

(defun @elec:imv-json-enc (v)
  "通用 JSON 编码（nil->null，数字/字符串/alist/列表）。"
  "字符串"
  "(@elec:imv-json-enc '((\"a\" . 1)))"
  (@elec:imv-json-enc1 v))

(defun @elec:imv-json-arr (lst / out)
  "编码 JSON 数组（空表输出 []）。"
  "字符串"
  "(@elec:imv-json-arr nil) => \"[]\""
  (setq out "")
  (foreach x lst
    (setq out (strcat out (if (= out "") "" ",") (@elec:imv-json-enc x))))
  (strcat "[" out "]"))

(defun @elec:imv-result-json (res / status format cols unmapped input rowcount
                              valid rows issues err src out)
  "把结果 alist 编码为稳定 JSON 字符串（空数组输出 []）。"
  "字符串"
  "(@elec:imv-result-json (@elec:imv-parse \"\"))"
  (setq status (@elec:imv-aget res "status" "ok")
        format (@elec:imv-aget res "format" "")
        cols (@elec:imv-aget res "columns" nil)
        unmapped (@elec:imv-aget res "unmapped_columns" nil)
        input (@elec:imv-aget res "input_rows" 0)
        rowcount (@elec:imv-aget res "row_count" 0)
        valid (@elec:imv-aget res "valid_rows" 0)
        rows (@elec:imv-aget res "rows" nil)
        issues (@elec:imv-aget res "issues" nil)
        err (@elec:imv-aget res "error" nil)
        src (@elec:imv-aget res "source" ""))
  (setq out (strcat
             "{\"status\":\"" (@elec:imv-json-esc status) "\""
             ",\"format\":\"" (@elec:imv-json-esc format) "\""
             ",\"columns\":" (@elec:imv-json-arr cols)
             ",\"unmapped_columns\":" (@elec:imv-json-arr unmapped)
             ",\"input_rows\":" (@elec:imv-json-enc input)
             ",\"row_count\":" (@elec:imv-json-enc rowcount)
             ",\"valid_rows\":" (@elec:imv-json-enc valid)
             ",\"rows\":" (@elec:imv-json-arr rows)
             ",\"issues\":" (@elec:imv-json-arr issues)
             ",\"error\":" (@elec:imv-json-enc err)))
  (if (and (stringp src) (/= src ""))
      (setq out (strcat out ",\"source\":\"" (@elec:imv-json-esc src) "\"")))
  (strcat out "}"))

(defun @elec:imv-ambiguous-safety-p (s / v up tokens hit tok)
  "安全分类是否缺失或语义模糊。"
  "T 或 nil"
  "(@elec:imv-ambiguous-safety-p \"待定\") => T"
  (setq v (@elec:imv-trim s)
        up (strcase v)
        tokens '("-" "—" "/" "?" "??" "???" "未知" "待定" "待确认" "模糊"
                 "不确定" "其他" "其它" "暂无" "N/A" "NA" "NONE"
                 "TBD" "UNKNOWN" "OTHER" "TODO")
        hit nil)
  (cond
    ((= v "") T)
    (t
     (foreach tok tokens
       (if (and (null hit) (= up tok)) (setq hit T)))
     (if (null hit)
         (foreach kw '("未知" "待定" "待确认" "模糊" "不确定")
           (if (and (null hit) (vl-string-search kw v)) (setq hit T))))
     (if hit T nil))))

(defun @elec:imv-norm-row (r / out f v p)
  "把单行 alist 规范化为标准字段（缺省字符串空 / 数量 1），保留未识别附加列。"
  "alist"
  "(@elec:imv-norm-row '((\"位号\" . \"M01\")))"
  (setq out nil)
  (foreach f (@elec:imv-fields)
    (setq p (assoc f r)
          v (if p (cdr p) (if (= f "数量") 1 "")))
    (if (null v) (setq v ""))
    (setq out (cons (cons f v) out)))
  (setq out (reverse out))
  (foreach p r
    (if (not (member (car p) (@elec:imv-fields)))
        (setq out (append out (list p)))))
  out)

(defun @elec:imv-row-check (row line rindex colkeys / issues tag power control
                            safety name model qty pnum qnum)
  "检查单个规范化行，返回问题 alist 列表。"
  "问题 alist 列表"
  "(@elec:imv-row-check row 2 1 colkeys)"
  (setq issues nil
        tag (@elec:imv-trim (@elec:imv-aget row "位号" ""))
        name (@elec:imv-trim (@elec:imv-aget row "名称" ""))
        model (@elec:imv-trim (@elec:imv-aget row "型号" ""))
        power (@elec:imv-trim (@elec:imv-aget row "功率" ""))
        control (@elec:imv-trim (@elec:imv-aget row "控制方式" ""))
        safety (@elec:imv-trim (@elec:imv-aget row "安全分类" ""))
        qty (@elec:imv-trim (@elec:imv-aget row "数量" "")))
  (if (and (member "名称" colkeys) (= name ""))
      (setq issues (cons (@elec:imv-make-issue "MISSING_NAME" "warning" line rindex tag "名称" "缺少设备名称") issues)))
  (if (and (member "型号" colkeys) (= model ""))
      (setq issues (cons (@elec:imv-make-issue "MISSING_MODEL" "warning" line rindex tag "型号" "缺少型号") issues)))
  (if (and (member "控制方式" colkeys) (= control ""))
      (setq issues (cons (@elec:imv-make-issue "MISSING_CONTROL" "warning" line rindex tag "控制方式" "缺少控制方式") issues)))
  (if (member "功率" colkeys)
      (cond
        ((= power "")
         (setq issues (cons (@elec:imv-make-issue "MISSING_POWER" "warning" line rindex tag "功率" "缺少功率") issues)))
        ((null (setq pnum (@elec:imv-parse-num power)))
         (setq issues (cons (@elec:imv-make-issue "BAD_POWER" "error" line rindex tag "功率"
                                                  (strcat "功率非数字: " power)) issues)))))
  (if (and (member "安全分类" colkeys)
           (@elec:imv-ambiguous-safety-p safety))
      (setq issues (cons (@elec:imv-make-issue "AMBIGUOUS_SAFETY" "warning" line rindex tag "安全分类"
                                               (strcat "安全分类缺失或模糊: "
                                                       (if (= safety "") "(空)" safety))) issues)))
  (if (and (member "数量" colkeys) (/= qty ""))
      (progn
        (setq qnum (@elec:imv-parse-num qty))
        (if (or (null qnum) (<= qnum 0.0))
            (setq issues (cons (@elec:imv-make-issue "BAD_QUANTITY" "warning" line rindex tag "数量"
                                                     (strcat "数量非正数: " qty)) issues)))))
  (reverse issues))

(defun @elec:imv-build-row (r / power control safety qty pnum qnum out)
  "整理单行数值字段（功率/数量）并补全标准字段。"
  "alist"
  "(@elec:imv-build-row r)"
  (setq power (@elec:imv-trim (@elec:imv-aget r "功率" ""))
        control (@elec:imv-trim (@elec:imv-aget r "控制方式" ""))
        safety (@elec:imv-trim (@elec:imv-aget r "安全分类" ""))
        qty (@elec:imv-trim (@elec:imv-aget r "数量" "")))
  (if (/= power "")
      (progn
        (setq pnum (@elec:imv-parse-num power))
        (setq r (@elec:imv-alist-set r "功率" (if pnum pnum power)))))
  (if (/= qty "")
      (progn
        (setq qnum (@elec:imv-parse-num qty))
        (setq r (@elec:imv-alist-set r "数量" (if qnum qnum qty)))))
  (setq r (@elec:imv-alist-set r "控制方式" control)
        r (@elec:imv-alist-set r "安全分类" safety)
        out (@elec:imv-norm-row r))
  out)

;;; ---------------------------------------------------------------
;;; 主解析入口
;;; ---------------------------------------------------------------

(defun @elec:imv-parse (text / delim tbl err rows header colkeys unmapped
                        seen-keys header-issues missing-err missing-warn
                        issues rows-out seen-tags raw-rows valid ri data-cell
                        row line hlen j key cell raw rawtag exp detail
                        tags tag pnum new-issues src-bad row-bad)
  "解析 CSV/TSV 设备表文本，返回结果 alist：
  status(ok/error)、format、columns、unmapped_columns、input_rows、row_count、
  valid_rows、rows(标准化行 alist 列表)、issues(问题清单)、error(致命错误)、json。
  CSV/TSV 支持引号与转义引号；空文件/未闭合引号/缺必需列返回结构化错误；
  区间位号展开（M01-M07/QF1-QF5）、重号/缺控制方式/缺功率/安全分类模糊列入 issues，
  非法行保留并标记 MALFORMED_ROW，不静默截断。"
  "alist"
  "(@elec:ai-imv-normalize \"位号,名称,功率,控制方式\\nM01-M02,灯,40,手动\")"
  (cond
    ((or (null text) (not (stringp text))
         (= (vl-string-trim " \t\r\n" text) ""))
     (@elec:imv-fatal "EMPTY_FILE" "文件为空或仅含空白" 0 ""))
    (t
     (setq delim (@elec:imv-detect-delim text)
           tbl (@elec:imv-parse-table text delim)
           err (@elec:imv-aget tbl "error" nil)
           rows (@elec:imv-aget tbl "rows" nil))
     (cond
       (err
        (@elec:imv-fatal (@elec:imv-aget err "code" "MALFORMED_CSV")
                         (@elec:imv-aget err "message" "CSV/TSV 格式错误")
                         (@elec:imv-aget err "line" 0)
                         (if (= delim "\t") "tsv" "csv")))
       ((null rows)
        (@elec:imv-fatal "EMPTY_FILE" "未找到表头或数据行" 0
                         (if (= delim "\t") "tsv" "csv")))
       (t
        (setq header (cdr (car rows))
              colkeys nil unmapped nil seen-keys nil header-issues nil)
        (foreach cell header
          (setq raw (@elec:imv-trim cell)
                key (@elec:imv-canonical-header raw))
          (if (null key)
              (progn
                (setq key raw)
                (if (and (/= raw "") (not (member raw unmapped)))
                    (setq unmapped (append unmapped (list raw))))
                (if (/= raw "")
                    (setq header-issues
                          (append header-issues
                                  (list (@elec:imv-make-issue "UNKNOWN_COLUMN" "warning"
                                                              1 0 "" raw
                                                              (strcat "未识别表头列: " raw))))))))
          (if (member key seen-keys)
              (setq header-issues
                    (append header-issues
                            (list (@elec:imv-make-issue "DUPLICATE_HEADER" "warning"
                                                        1 0 "" key
                                                        (strcat "表头列重复: " key))))))
          (setq seen-keys (append seen-keys (list key))
                colkeys (append colkeys (list key))))
        (setq missing-err nil missing-warn nil)
        (foreach f (@elec:imv-required-fields)
          (if (not (member f colkeys))
              (progn
                (setq missing-err (append missing-err (list f)))
                (setq header-issues
                      (append header-issues
                              (list (@elec:imv-make-issue "MISSING_COLUMN" "error"
                                                          1 0 "" f
                                                          (strcat "缺少必需列: " f))))))))
        (foreach f (@elec:imv-recommended-fields)
          (if (not (member f colkeys))
              (progn
                (setq missing-warn (append missing-warn (list f)))
                (setq header-issues
                      (append header-issues
                              (list (@elec:imv-make-issue "MISSING_COLUMN" "warning"
                                                          1 0 "" f
                                                          (strcat "缺少建议列: " f))))))))
        (setq issues header-issues rows-out nil seen-tags nil raw-rows 0 valid 0
              ri 0 hlen (length header))
        (foreach rec (cdr rows)
          (setq line (car rec) data-cell (cdr rec) ri (1+ ri) raw-rows (1+ raw-rows))
          (if (/= (length data-cell) hlen)
              (setq issues
                    (append issues
                            (list (@elec:imv-make-issue "MALFORMED_ROW" "error" line ri "" ""
                                                        (strcat "列数不匹配: 表头 "
                                                                (itoa hlen) " 列, 本行 "
                                                                (itoa (length data-cell)) " 列"))))))
          (setq row nil j 0)
          (foreach cell data-cell
            (setq key (nth j colkeys))
            (if key
                (if (assoc key row)
                    (setq row (cons (cons (strcat key "#" (itoa (1+ j))) cell) row))
                  (setq row (cons (cons key cell) row)))
              (setq row (cons (cons (strcat "列" (itoa (1+ j))) cell) row)))
            (setq j (1+ j)))
          ;; 补表头有但本行缺失的列（不截断）
          (while (< j hlen)
            (setq key (nth j colkeys))
            (if (and key (not (assoc key row)))
                (setq row (cons (cons key "") row)))
            (setq j (1+ j)))
          (setq row (reverse row)
                rawtag (@elec:imv-trim (@elec:imv-aget row "位号" ""))
                exp (@elec:imv-expand-tags-detail rawtag)
                tags (@elec:imv-aget exp "tags" nil))
          (setq src-bad nil)
          (foreach er (@elec:imv-aget exp "errors" nil)
            (setq src-bad T)
            (setq issues
                  (append issues
                          (list (@elec:imv-make-issue
                                 (@elec:imv-aget er "code" "BAD_RANGE") "error"
                                 line ri (@elec:imv-aget er "token" "") "位号"
                                 (@elec:imv-aget er "message" "位号区间非法"))))))
          (if (= rawtag "")
              (progn
                (setq src-bad T)
                (setq issues
                      (append issues
                              (list (@elec:imv-make-issue "MISSING_TAG" "error"
                                                          line ri "" "位号" "缺少位号"))))))
          (if (null tags) (setq tags (list "")))
          (foreach tag tags
            (setq row (@elec:imv-build-row
                       (@elec:imv-alist-set row "位号" tag))
                  new-issues nil)
            ;; 重号检查（大小写不敏感，保留重复行不删除）
            (if (/= (@elec:imv-trim tag) "")
                (if (member (strcase (@elec:imv-trim tag)) seen-tags)
                    (setq new-issues
                          (append new-issues
                                  (list (@elec:imv-make-issue
                                         "DUPLICATE_TAG" "error" line ri tag "位号"
                                         (strcat "位号重复: " (@elec:imv-trim tag))))))
                  (setq seen-tags (cons (strcase (@elec:imv-trim tag)) seen-tags))))
            (setq new-issues (append new-issues
                                     (@elec:imv-row-check row line ri colkeys))
                  row-bad src-bad)
            (foreach iss new-issues
              (if (= (@elec:imv-aget iss "severity" "") "error")
                  (setq row-bad T)))
            (if (null row-bad) (setq valid (1+ valid)))
            (setq issues (append issues new-issues)
                  rows-out (append rows-out (list row)))))
        (setq pnum (if missing-err
                       (list (cons "code" "MISSING_COLUMNS")
                             (cons "message" (strcat "缺少必需列: " (@elec:imv-join missing-err ",")))
                             (cons "line" 1))
                     nil))
        (setq detail
              (list (cons "status" (if missing-err "error" "ok"))
                    (cons "format" (if (= delim "\t") "tsv" "csv"))
                    (cons "columns" colkeys)
                    (cons "unmapped_columns" unmapped)
                    (cons "input_rows" raw-rows)
                    (cons "row_count" (length rows-out))
                    (cons "valid_rows" valid)
                    (cons "rows" rows-out)
                    (cons "issues" issues)
                    (cons "error" pnum)))
        (append detail (list (cons "json" (@elec:imv-result-json detail)))))))))

;;; ---------------------------------------------------------------
;;; 文件读取 / 写 JSON / AI 入口
;;; ---------------------------------------------------------------

(defun @elec:imv-read-text (path / fp line lines txt r)
  "读取 UTF-8 文本文件，失败返回 nil。"
  "字符串 或 nil"
  "(@elec:imv-read-text \"a.csv\")"
  (setq fp (vl-catch-all-apply 'open (list path "r" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "r"))))
  (if (or (null fp) (vl-catch-all-error-p fp))
      nil
    (progn
      (setq lines nil)
      (while (setq line (read-line fp))
        (setq lines (cons line lines)))
      (setq r (close fp))
      (setq txt (@elec:imv-join (reverse lines) "\n"))
      txt)))

(defun @elec:imv-write-text (path txt / fp r)
  "以 UTF-8 写文本文件，成功返回 path，失败返回 nil。"
  "字符串 或 nil"
  "(@elec:imv-write-text \"a.json\" \"{}\")"
  (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
      (setq fp (vl-catch-all-apply 'open (list path "w"))))
  (if (or (null fp) (vl-catch-all-error-p fp))
      nil
    (progn
      (write-line txt fp)
      (setq r (close fp))
      path)))

(defun @elec:imv-parse-file (path / txt res)
  "解析 CSV/TSV 设备表文件，返回与 @elec:imv-parse 相同结果（附 source/json）。"
  "alist"
  "(@elec:imv-parse-file \"equip.csv\")"
  (cond
    ((or (null path) (not (stringp path))
         (= (vl-string-trim " \t" path) ""))
     (@elec:imv-fatal "FILE_ERROR" "文件路径为空" 0 ""))
    (t
     (setq txt (@elec:imv-read-text path))
     (if (null txt)
         (@elec:imv-fatal "FILE_NOT_FOUND"
                          (strcat "无法读取文件: " path) 0 "")
       (progn
         (setq res (@elec:imv-parse txt)
               res (@elec:imv-alist-set res "source" path)
               res (@elec:imv-alist-set res "json" nil))
         (@elec:imv-alist-set res "json" (@elec:imv-result-json res)))))))

(defun @elec:ai-imv-expand-tags (spec)
  "AI 入口：展开位号规格串，返回位号列表；空/非法返回原 token 列表。"
  "字符串列表"
  "(@elec:ai-imv-expand-tags \"M01-M07\")"
  (@elec:imv-expand-tags spec))

(defun @elec:ai-imv-normalize (text)
  "AI 入口：解析并标准化 CSV/TSV 设备表文本，返回结果 alist（rows/issues/json/error）。
   输入为空或格式错误返回 status=error 的结构化错误，不抛异常。"
  "alist"
  "(@elec:ai-imv-normalize \"位号,名称,功率,控制方式\\nM01-M02,灯,40,手动\")"
  (@elec:imv-parse text))

(defun @elec:ai-imv-json (res)
  "AI 入口：把解析结果转为 JSON 字符串（已有 json 字段时直接返回）。"
  "字符串"
  "(@elec:ai-imv-json (@elec:ai-imv-normalize \"位号,名称,功率,控制方式\\nM01,灯,40,手动\"))"
  (if (and (listp res) (stringp (cdr (assoc "json" res))))
      (cdr (assoc "json" res))
    (@elec:imv-result-json res)))

(defun @elec:ai-imv-file (path out-json / res j ok)
  "AI 入口：解析 CSV/TSV 设备表文件；out-json 非空时写 UTF-8 JSON 报告。
   返回结果 alist（含 source、json，写成功时含 json_file）；失败返回结构化错误。"
  "alist"
  "(@elec:ai-imv-file \"equip.tsv\" \"equip.report.json\")"
  (setq res (@elec:imv-parse-file path))
  (if (and (stringp out-json) (/= (vl-string-trim " \t" out-json) ""))
      (progn
        (setq j (@elec:imv-aget res "json" ""))
        (setq ok (@elec:imv-write-text out-json j))
        (if ok
            (setq res (@elec:imv-alist-set res "json_file" out-json))
          (setq res (@elec:imv-alist-set
                     res "issues"
                     (append (@elec:imv-aget res "issues" nil)
                             (list (@elec:imv-make-issue
                                    "IO_ERROR" "error" 0 0 "" ""
                                    (strcat "JSON 写出失败: " out-json)))))))))
  res)

(princ)

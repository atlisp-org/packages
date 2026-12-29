;;; ============================================================================
;;; at-proxy.lsp --- 代理实体(ACAD_PROXY_ENTITY)处理
;;;
;;; 目前提供两项能力：
;;;   1) 按类别统计图纸里的代理实体(90/91/94 组码)；
;;;   2) 把天正(TCH)代理里存的文字还原成可编辑 TEXT。
;;;
;;; 天正把文字存进代理实体的二进制组码里。本包在 CAD 内部直接解这些组码，
;;; 生成 TEXT 实体，不需要导出/导入 DXF：
;;;   311 = 正文字符串数据流(UUID + 字段 + [01][字节长][UTF-16LE]正文 + 尾部)
;;;   310 = 几何数据流(最后一个 310 块: bit 36 起 Y, 30 字节块 bit 168 起 X,
;;;         22 字节块 bit 104 起 X, 均为小端 double)
;;;
;;; 两个取数据的通道：
;;;   A. entget 直接读(多数 CAD)：一次 in-place，最快；
;;;   B. 导出临时 DXF 再解析(ZWCAD 等 entget 不返回 310/311 的 CAD)：
;;;      自动降级，DXFOUT 到临时文件 -> 逐行解析 ENTITIES 段 -> 建 TEXT -> 删临时文件。
;;;      DXFOUT 出来的 DXF 里代理组码是完整的（实测 ZWCAD 2024）。
;;;
;;; 限制：
;;;   1) 字高不在代理数据里 —— 用配置的默认值或 *at-proxy:height-table* 对照表；
;;;   2) 一个代理只生成一条 TEXT，多段不同字高的文字(如「散水(600宽)」)只能取
;;;      整条一个字高；
;;;   3) 约 5% 的代理(块定义/图框类数据流)解不出正文，会打印句柄。
;;;   要 1:1 精确还原(含逐段字高)，仍建议先离线导出 DXF 再处理，或在天正环境
;;;   里打开后直接读真实体。
;;;
;;; 命令：PROXY2TEXT（文字还原）
;;; 入口：(at-proxy:run) / (at-proxy:run 400.0) / (at-proxy:run nil T)
;;;       (at-proxy:class-report)
;;; ============================================================================

(@:define-config '@proxy:default-height 350.0
                 "代理文字还原时的默认字高(代理数据里没有字高)")
(@:define-config '@proxy:layer ""
                 "还原出的文字放到哪个图层；空字符串表示沿用代理实体的图层")
(@:define-config '@proxy:style ""
                 "还原出的文字用什么文字样式；空字符串表示沿用代理实体的样式")
(@:define-config '@proxy:erase-proxy 0
                 "转换后是否删除原代理实体：0 保留，1 删除")

(setq *at-proxy:height-table* nil)
(setq *at-proxy:run-height* nil)
(setq *at-proxy:unicode*
      (not (vl-catch-all-error-p
            (vl-catch-all-apply (function chr) (list 20013)))))

(defun at-proxy:cfg (key default / v)
  "安全读取配置：配置缺失或读取失败时返回 default。
   key: 配置符号；default: 默认值。
   返回：配置值或默认值。
   示例: (at-proxy:cfg '@proxy:default-height 350.0)"
  (setq v (vl-catch-all-apply '@::get-config (list key)))
  (if (or (vl-catch-all-error-p v) (null v)) default v))

;; ---------------------------------------------------------------- 基础工具
(defun at-proxy:hexv (c)
  "十六进制字符的码值 -> 0-15，非法返回 nil。
   c: 字符码值。
   示例: (at-proxy:hexv 65) => 10"
  (cond ((and (>= c 48) (<= c 57)) (- c 48))
        ((and (>= c 65) (<= c 70)) (- c 55))
        ((and (>= c 97) (<= c 102)) (- c 87))
        (T nil)))

(defun at-proxy:hex->bytes (hex / lst a b va vb out)
  "十六进制串 -> 字节表(0-255)。
   hex: DXF 组码里的十六进制字符串；非法时返回 nil。
   示例: (at-proxy:hex->bytes \"0A11\") => (10 17)"
  (setq lst (vl-string->list hex) out '())
  (while (and lst (cdr lst))
    (setq a (car lst) b (cadr lst) lst (cddr lst)
          va (at-proxy:hexv a) vb (at-proxy:hexv b))
    (if (and va vb)
      (setq out (cons (+ (* va 16) vb) out))
      (setq lst nil out nil)))
  (if out (reverse out) nil))

(defun at-proxy:shift-bytes (bytes / b out v)
  "去掉数据流头部 10 bit，按 8 bit 重组为字节表。
   bytes: 字节表。
   示例: (at-proxy:shift-bytes '(10 17 129 4)) => (69 54)"
  (setq b bytes out '())
  (while (cddr b)
    (setq v (logior (lsh (logand (cadr b) 63) 2) (lsh (caddr b) -6)))
    (setq out (cons v out) b (cdr b)))
  (reverse out))

(defun at-proxy:hex4 (n / s d)
  "整数 -> 4 位十六进制串(用于 \\U+XXXX 转义)。
   n: 非负整数。
   示例: (at-proxy:hex4 20013) => \"4E2D\""
  (setq s "")
  (repeat 4
    (setq d (logand n 15))
    (setq s (strcat (substr "0123456789ABCDEF" (1+ d) 1) s))
    (setq n (lsh n -4)))
  s)

(defun at-proxy:char (cp)
  "码值 -> 字符串。支持 Unicode 的 CAD 直接 (chr)，否则退化成 \\U+XXXX 转义。
   cp: Unicode 码值。
   示例: (at-proxy:char 20013) => \"中\""
  (if *at-proxy:unicode*
    (chr cp)
    (if (< cp 128)
      (chr cp)
      (strcat "\\U+" (at-proxy:hex4 (logand cp 65535))))))

(defun at-proxy:printable (s / ok)
  "判断字符串是否全为可打印字符(与离线解包脚本的 isprintable 对齐)。
   s: 待判断字符串。
   示例: (at-proxy:printable \"散水\") => T"
  (setq ok (and s (> (strlen s) 0)))
  (if ok
    (foreach c (vl-string->list s)
      (if (or (< c 32) (= c 127) (and (>= c 55296) (<= c 57343)))
        (setq ok nil))))
  ok)

(defun at-proxy:skip (tl n / i)
  "列表向后跳过 n 个元素。
   tl: 列表；n: 元素个数。
   示例: (at-proxy:skip '(1 2 3 4) 2) => (3 4)"
  (setq i 0)
  (while (and tl (< i n)) (setq tl (cdr tl) i (1+ i)))
  tl)

(defun at-proxy:read-utf16 (tl n / i b0 b1 cp out ok)
  "从列表读 n 个 UTF-16LE 码元并拼成字符串，失败返回 nil。
   tl: 字节表起点；n: 码元个数。
   示例: (at-proxy:read-utf16 '(87 21) 1) => \"散\""
  (setq i 0 ok T out "")
  (while (and ok (< i n))
    (setq b0 (car tl) b1 (cadr tl))
    (if (or (null b1) (> b0 255) (> b1 255))
      (setq ok nil)
      (progn
        (setq cp (+ b0 (* 256 b1)))
        (setq out (strcat out (at-proxy:char cp)))
        (setq tl (cddr tl) i (1+ i)))))
  (if ok out nil))

;; ---------------------------------------------------------------- 文字解码
(defun at-proxy:segments (tl target strict / q segs ok n2 s)
  "从列表起贪心读取连续的 [01][长度][UTF-16LE] 段。
   strict 非 nil 时要求恰好读到 target 字节(逐位扫描时防误判)。
   tl: 字节表起点；target: 正文区字节数；strict: 是否严格要求对齐。
   返回：拼好的字符串或 nil。
   示例: (at-proxy:segments txt-tail 472 nil)"
  (setq q 0 segs '() ok T)
  (while (and ok (< q target))
    (if (or (null tl) (/= (car tl) 1))
      (setq ok nil)
      (progn
        (setq n2 (cadr tl))
        (if (or (null n2) (< n2 1) (> n2 255) (> (+ q 2 (* 2 n2)) target))
          (setq ok nil)
          (progn
            (setq s (at-proxy:read-utf16 (cddr tl) n2))
            (if (or (null s) (not (at-proxy:printable s)))
              (setq ok nil)
              (progn
                (setq segs (cons s segs))
                (setq tl (at-proxy:skip (cddr tl) (* 2 n2)))
                (setq q (+ q 2 (* 2 n2))))))))))
  (cond
    ((null segs) nil)
    ((and strict (not (and ok (= q target)))) nil)
    (T (apply (function strcat) (reverse segs)))))

(defun at-proxy:scan (bytes target / cur i best s)
  "在字节流里逐位试读正文段(处理不同的前缀偏移)，必须正好读到尾部。
   bytes: 字节表；target: 正文区字节数。
   示例: (at-proxy:scan sb (- n 191))"
  (setq cur bytes i 0 best nil)
  (while (and cur (< i target))
    (if (= (car cur) 1)
      (progn
        (setq s (at-proxy:segments cur (- target i) T))
        (if s (setq best s))))
    (setq cur (cdr cur) i (1+ i)))
  best)

(defun at-proxy:decode-text (hex / bytes sb n s)
  "311 数据流 -> 正文字符串；解不出返回 nil。
   hex: 311 组码拼接后的十六进制串。
   示例: (at-proxy:decode-text (apply 'strcat (at-proxy:groups 311 el)))"
  (setq bytes (at-proxy:hex->bytes hex))
  (if bytes
    (progn
      (setq sb (at-proxy:shift-bytes bytes))
      (setq n (length sb))
      (if (< n 200)
        nil
        (progn
          (setq s (at-proxy:segments (at-proxy:skip sb 444) (- n 191) nil))
          (if s s (at-proxy:scan sb (- n 191))))))
    nil))

;; ---------------------------------------------------------------- 多行文字解码
;; TCH_MTEXT(class 91=530) 的 311 里，正文不是固定从 444 开始：前面有 GUID、
;; TDBXDATAMAP_BLOCK_BEGIN_ 等变长字段，正文是「紧跟某个 0x01 之后的一段
;; UTF-16LE」，以 0x384A(㡊) 结尾，行间用 CRLF 分隔。
(defun at-proxy:text-char-ok (cp)
  "判断一个码值是否算「正文里会出现的字符」。
   cp: Unicode 码值。返回 T/nil。
   示例: (at-proxy:text-char-ok 20013) => T"
  (cond
    ((or (= cp 9) (= cp 10) (= cp 13)) T)
    ((and (>= cp 32) (<= cp 126)) T)       ;; ASCII
    ((and (>= cp 160) (<= cp 255)) T)      ;; Latin-1
    ((and (>= cp 880) (<= cp 1023)) T)     ;; 希腊字母(φ Φ 等)
    ((and (>= cp 1024) (<= cp 1279)) T)    ;; 西里尔
    ((and (>= cp 8192) (<= cp 8303)) T)    ;; 通用标点
    ((and (>= cp 8448) (<= cp 8607)) T)    ;; 罗马数字/箭头
    ((and (>= cp 8704) (<= cp 8959)) T)    ;; 数学符号(≤ ≥ 等)
    ((and (>= cp 12288) (<= cp 12351)) T)  ;; CJK 标点
    ((and (>= cp 19968) (<= cp 40959)) T)  ;; 常用汉字
    ((and (>= cp 65280) (<= cp 65519)) T)  ;; 全角符号
    (T nil)))

(defun at-proxy:mtext-text (bytes / n idx cur pos cands p s e cp txt res pass lo hi minlen)
  "从 311 字节流里取正文（含 CRLF 原文）。
   bytes: 311 解码后的字节表。返回：正文字符串或 nil。
   做法：以 0x01 为锚点、向后读到 0x384A(㡊) 或非法字符为止。
   第一轮只在「正文区」(起点 >=430、且在尾部 191 字节之前) 找，允许短到 2 个字
   （短标签如「涂料顶棚」）；找不到再放宽到全流，要求 >=10 个字防误判。
   跳过 TDBXDATAMAP 之类的数据标记。
   示例: (at-proxy:mtext-text (at-proxy:shift-bytes (at-proxy:hex->bytes h)))"
  (setq n (length bytes) idx 0 cur bytes pos '())
  (while cur
    (if (= (car cur) 1) (setq pos (cons idx pos)))
    (setq cur (cdr cur) idx (1+ idx)))
  (setq res nil pass 0)
  (while (and (null res) (< pass 2))
    (setq lo (if (= pass 0) 430 0)
          hi (- n 191)
          minlen (if (= pass 0) 4 20)
          cands '())
    (foreach p pos
      (foreach s (list (1+ p) (+ p 2))
        (if (and (>= s lo) (< s hi))
          (progn
            (setq e s cur (at-proxy:skip bytes s))
            (while (and cur (cdr cur)
                        (at-proxy:text-char-ok (logior (car cur) (lsh (cadr cur) 8))))
              (setq e (+ e 2) cur (cddr cur)))
            (if (>= (- e s) minlen)
              (setq cands (cons (list s e) cands)))))))
    (foreach c (vl-sort cands
                        '(lambda (a b) (> (- (cadr a) (car a)) (- (cadr b) (car b)))))
      (if (null res)
        (progn
          (setq txt "" s (car c) cur (at-proxy:skip bytes s))
          (while (< s (cadr c))
            (setq cp (logior (car cur) (lsh (cadr cur) 8)))
            (setq txt (strcat txt (at-proxy:char cp)))
            (setq cur (cddr cur) s (+ s 2)))
          (if (not (vl-string-search "TDBXDATAMAP" (strcase txt)))
            (setq res txt)))))
    (setq pass (1+ pass)))
  res)

;; ---------------------------------------------------------------- 坐标解码
(defun at-proxy:bit (bytes pos / b)
  "取字节表里第 pos 个 bit(0 起，MSB 在前)。用表而不是字符串，
   因为数据流里常有 0x00，字符串会被 NUL 截断。
   bytes: 字节表；pos: 位序号。
   示例: (at-proxy:bit '(69) 1) => 1"
  (setq b (nth (lsh pos -3) bytes))
  (if b
    (logand (lsh b (- (logand pos 7) 7)) 1)
    0))

(defun at-proxy:dbit (bytes pos b)
  "取 double 的第 b 位(b=0 为最低位)。数据流按字节 MSB 在前、字节序为小端，
   所以同一字节内要反过来读。
   bytes: 字节表；pos: 起点位；b: double 内的位序号。
   示例: (at-proxy:dbit bytes 36 63)"
  (at-proxy:bit bytes (+ pos (* 8 (lsh b -3)) (- 7 (logand b 7)))))

(defun at-proxy:f64 (bytes pos / sign e i m)
  "把字节表里 pos 起的 64 bit 解释成小端 IEEE-754 double。
   bytes: 字节表；pos: 起点位。
   示例: (at-proxy:f64 bytes 36) => 300439.859193464"
  (setq sign (at-proxy:dbit bytes pos 63) e 0 i 0)
  (while (< i 11)
    (setq e (+ (* e 2) (at-proxy:dbit bytes pos (- 62 i))) i (1+ i)))
  (cond
    ((= e 2047) (if (= sign 1) -1.0e308 1.0e308))
    (T (setq m 0.0 i 0)
       (while (< i 52)
         (if (= (at-proxy:dbit bytes pos (- 51 i)) 1)
           (setq m (+ m (expt 2.0 (- (1+ i))))))
         (setq i (1+ i)))
       (setq m (* (+ 1.0 m) (expt 2.0 (if (= e 0) (- 1022) (- e 1023)))))
       (if (= sign 1) (- m) m))))

(defun at-proxy:coords (hex / bytes n x y mtext)
  "310 数据块 -> (x y)；解不出返回 nil。
   头部为 0A 11 90 55 的是多行文字(TCH_MTEXT)：Y@84、X@152；
   其余(0A 11 81 04)是单行文字：Y@36，X 在 30 字节块取 168、22 字节块取 104。
   hex: 最后一个 310 组码的十六进制串。
   示例: (at-proxy:coords (car (reverse (at-proxy:groups 310 el))))"
  (setq bytes (at-proxy:hex->bytes hex))
  (if (and bytes (>= (length bytes) 22))
    (progn
      (setq n (length bytes))
      (setq mtext (and (>= n 30)
                       (= 10 (nth 0 bytes)) (= 17 (nth 1 bytes))
                       (= 144 (nth 2 bytes)) (= 85 (nth 3 bytes))))
      (if mtext
        (setq y (at-proxy:f64 bytes 84)
              x (at-proxy:f64 bytes (if (>= n 36) 216 152)))
        (progn
          (setq y (at-proxy:f64 bytes 36))
          (setq x (at-proxy:f64 bytes (if (>= n 30) 168 104)))))
      (if (and x y (< (abs x) 1.0e9) (< (abs y) 1.0e9) (/= x 0.0) (/= y 0.0))
        (list x y)
        nil))
    nil))

;; ---------------------------------------------------------------- 实体处理
(defun at-proxy:groups (code el / out)
  "取实体表里所有组码为 code 的值(310/311 会分块出现多次)。
   code: 组码；el: entget 结果。
   示例: (at-proxy:groups 310 (entget e))"
  (foreach p el
    (if (= (car p) code) (setq out (cons (cdr p) out))))
  (reverse out))

(defun at-proxy:last (lst)
  "取末元素(本运行时的 (last ...) 语义不同，统一用 car/reverse)。
   lst: 列表。
   示例: (at-proxy:last '(1 2 3)) => 3"
  (car (reverse lst)))

(defun at-proxy:style-of (h / e)
  "样式句柄 -> 样式名。
   h: 样式句柄字符串(如 \"1F4\")。
   示例: (at-proxy:style-of (cdr (assoc 340 el))) => \"Standard\""
  (if (and h (setq e (handent h)))
    (cdr (assoc 2 (entget e)))
    nil))

(defun at-proxy:gv (code el / v)
  "取实体表里某个组码值的字符串形式，缺失返回 \"-\"。
   code: 组码；el: entget 结果。
   示例: (at-proxy:gv 8 (entget e)) => \"WALL\""
  (setq v (cdr (assoc code el)))
  (cond ((null v) "-")
        ((= (type v) 'STR) v)
        ((= (type v) 'INT) (itoa v))
        ((= (type v) 'REAL) (rtos v 2 0))
        (T "-")))

(defun at-proxy:class-summary (els / out key old)
  "按代理类别(90/91/94 三个组码)统计数量。
   els: entget 结果列表。
   返回：((\"90/91/94\" . 个数) ...)，顺序不保证。
   示例: (at-proxy:class-summary (list el1 el2))"
  (foreach el els
    (setq key (strcat (at-proxy:gv 90 el) "/"
                      (at-proxy:gv 91 el) "/"
                      (at-proxy:gv 94 el)))
    (setq old (assoc key out))
    (if old
      (setq out (subst (cons key (1+ (cdr old))) old out))
      (setq out (cons (cons key 1) out))))
  (reverse out))

(defun at-proxy:class-report (/ ss i n els e out)
  "统计当前图形里代理实体按类别的数量并打印，返回统计表。
   示例: (at-proxy:class-report)"
  (setq ss (ssget "_X" '((0 . "ACAD_PROXY_ENTITY"))))
  (setq i 0 n (if ss (sslength ss) 0) els '())
  (while (< i n)
    (setq e (ssname ss i) i (1+ i))
    (setq els (cons (entget e) els)))
  (setq out (at-proxy:class-summary els))
  (princ (strcat "\n代理实体 " (itoa n) " 个，共 "
                 (itoa (length out)) " 种类别(90/91/94):"))
  (foreach p out
    (princ (strcat "\n  " (car p) " : " (itoa (cdr p)) " 个")))
  out)

(defun at-proxy:first-line (s / i n c)
  "取字符串的第一行（到 CR/LF 为止）。
   s: 字符串。返回：第一行。
   示例: (at-proxy:first-line \"甲\\r\\n乙\") => \"甲\""
  (setq i 1 n (strlen s))
  (while (and (<= i n) (not (setq c (member (ascii (substr s i 1)) '(10 13)))))
    (setq i (1+ i)))
  (if (> i n) s (substr s 1 (1- i))))

(defun at-proxy:line-count (txt / i n c cnt)
  "数一数正文有几行（按 CR/LF）。
   txt: 字符串。
   示例: (at-proxy:line-count \"a\\r\\nb\") => 2"
  (setq i 1 n (strlen txt) cnt 1)
  (while (<= i n)
    (if (= 10 (ascii (substr txt i 1))) (setq cnt (1+ cnt)))
    (setq i (1+ i)))
  cnt)

(defun at-proxy:bbox-box (el / e o r)
  "取代理图形的包围盒，返回 (minx miny maxx maxy)；没有图形时返回 nil。
   el: 代理实体的组码 alist。
   示例: (at-proxy:bbox-box (entget e)) => (67486.9 287478.3 69167.4 288528.1)"
  (setq e (if el (handent (cdr (assoc 5 el))) nil))
  (if e
    (progn
      (setq o (vlax-ename->vla-object e))
      (setq r (vl-catch-all-apply 'vla-getboundingbox (list o 'mn 'mx)))
      (if (or (vl-catch-all-error-p r) (null mn) (null mx))
        nil
        (progn
          (setq mn (vlax-safearray->list mn) mx (vlax-safearray->list mx))
          (if (and (> (- (car mx) (car mn)) 0.01) (> (- (cadr mx) (cadr mn)) 0.01))
            (list (car mn) (cadr mn) (car mx) (cadr mx))
            nil))))
    nil))

(defun at-proxy:bbox-height (el txt / e o r a b bh n)
  "从代理图形包围盒估算字高：单行 = 盒高；多行 = 盒高 / 行数。
   代理没有图形（包围盒无效）时返回 nil。
   el: 代理实体的组码 alist；txt: 正文字符串。
   示例: (at-proxy:bbox-height (entget e) \"散水\") => 350.4"
  (setq e (if el (handent (cdr (assoc 5 el))) nil))
  (if e
    (progn
      (setq o (vlax-ename->vla-object e))
      (setq r (vl-catch-all-apply 'vla-getboundingbox (list o 'mn 'mx)))
      (if (or (vl-catch-all-error-p r) (null mn) (null mx))
        nil
        (progn
          (setq a (vlax-safearray->list mn) b (vlax-safearray->list mx))
          (setq bh (- (cadr b) (cadr a)))
          (setq n (if (and txt (> (strlen txt) 0)) (at-proxy:line-count txt) 1))
          (if (and (> bh 1.0) (> n 0)) (/ bh n) nil))))
    nil))

(defun at-proxy:height (txt el / h ov)
  "决定字高：运行参数 > 实体自带 40 组码 > 对照表(整段/首行) > 代理图形包围盒 > 默认字高。
   txt: 正文字符串；el: entget 结果。
   示例: (at-proxy:height \"散水\" el) => 352.5926"
  (setq ov *at-proxy:run-height*)
  (setq h (cdr (assoc 40 el)))
  (cond
    ((and ov (> ov 0.0)) ov)
    ((and h (> h 0.0)) h)
    (T (setq h (if *at-proxy:height-table*
                 (cdr (assoc txt *at-proxy:height-table*))
                 nil))
       (if (null h)
         (setq h (if *at-proxy:height-table*
                   (cdr (assoc (at-proxy:first-line txt) *at-proxy:height-table*))
                   nil)))
       ;; 对照表没命中：代理有图形时用包围盒量（单行=盒高，多行=盒高/行数）
       (if (or (null h) (<= h 0.0))
         (setq h (at-proxy:bbox-height el txt)))
       (if (and h (> h 0.0))
         h
         (at-proxy:cfg '@proxy:default-height 350.0)))))

(defun at-proxy:make-text (txt x y h layer col style / lst)
  "创建 TEXT，返回 ename；失败返回 nil。
   txt: 正文；x/y: 插入点；h: 字高；layer/col/style: 图层/颜色/样式(nil 则省略)。
   col 允许是整数或 DXF 里的字符串。
   示例: (at-proxy:make-text \"散水\" 271986.177 287326.645 352.59 \"WALL\" 3 \"Standard\")"
  (if (= 'str (type col)) (setq col (atoi col)))
  (setq lst (list '(0 . "TEXT") '(100 . "AcDbEntity")))
  (if layer (setq lst (append lst (list (cons 8 layer)))))
  (if (and col (> col 0) (/= col 256))
    (setq lst (append lst (list (cons 62 col)))))
  (if style (setq lst (append lst (list (cons 7 style)))))
  (setq lst (append lst
                     (list '(100 . "AcDbText")
                           (cons 10 (list (float x) (float y) 0.0))
                           (cons 40 (float h))
                           (cons 1 txt)
                           (cons 50 0.0)
                           (cons 41 1.0)
                           (cons 51 0.0)
                           (cons 71 0)
                           (cons 72 0)
                           (cons 11 (list (float x) (float y) 0.0))
                           '(100 . "AcDbText")
                           (cons 73 0))))
  (entmakex (vl-remove nil lst)))

(defun at-proxy:make-mtext (txt x y h layer col style / lst)
  "创建 MTEXT(附着点左上)，返回 ename；失败返回 nil。
   txt 里的 CRLF 全部转成 \\P；正文整段写进组码 1（超过 250 字由 CAD 自己分段，
   用 vla-get-TextString 能读回完整内容）。
   txt: 正文；x/y: 左上角点；h: 字高；layer/col/style: 图层/颜色/样式(nil 则省略)。
   示例: (at-proxy:make-mtext \"1、做法\\r\\n2、做法\" 279119.0 303819.0 297.5 \"0\" 3 \"Standard\")"
  (if (= 'str (type col)) (setq col (atoi col)))
  (while (vl-string-search (strcat (chr 13) (chr 10)) txt)
    (setq txt (vl-string-subst "\\P" (strcat (chr 13) (chr 10)) txt)))
  (while (vl-string-search (chr 13) txt) (setq txt (vl-string-subst "" (chr 13) txt)))
  (while (vl-string-search (chr 10) txt) (setq txt (vl-string-subst "" (chr 10) txt)))
  (setq lst (list '(0 . "MTEXT") '(100 . "AcDbEntity")))
  (if layer (setq lst (append lst (list (cons 8 layer)))))
  (if (and col (> col 0) (/= col 256))
    (setq lst (append lst (list (cons 62 col)))))
  (if style (setq lst (append lst (list (cons 7 style)))))
  (setq lst (append lst
                     (list '(100 . "AcDbMText")
                           (cons 10 (list (float x) (float y) 0.0))
                           (cons 40 (float h))
                           (cons 41 0.0)
                           (cons 71 1)
                           (cons 72 1)
                           (cons 1 txt)
                           (cons 44 1.0))))
  (entmakex (vl-remove nil lst)))

(defun at-proxy:layer-name (orig / v)
  "取配置里的目标图层名；空则用原图层。
   orig: 代理实体的图层名。
   示例: (at-proxy:layer-name \"WALL\") => \"WALL\""
  (setq v (at-proxy:cfg '@proxy:layer ""))
  (if (and v (/= v "")) v orig))

(defun at-proxy:style-name (el / v)
  "取配置里的目标样式名；空则用代理实体自带的样式。
   el: entget 结果。
   示例: (at-proxy:style-name el) => \"Standard\""
  (setq v (at-proxy:cfg '@proxy:style ""))
  (if (and v (/= v ""))
    v
    (at-proxy:style-of (cdr (assoc 340 el)))))

(defun at-proxy:has-text (bytes / n idx cur ok L s)
  "粗判 311 里到底有没有正文：正文区(尾部 191 字节之前)存在一个
   [01][长度] 段、且不是 TDBXDATAMAP 之类的数据标记。
   bytes: 311 解码后的字节表。返回 T/nil。
   示例: (at-proxy:has-text sb) => nil   ; 空文字"
  (setq n (length bytes) idx 0 cur bytes ok nil)
  (while (and cur (null ok))
    (if (and (= (car cur) 1) (< idx (- n 191)))
      (progn
        (setq L (cadr cur))
        (if (and L (>= L 2) (<= L 255))
          (progn
            (setq s (at-proxy:read-utf16 (cddr cur) (min L 8)))
            (if (and s (null (vl-string-search "TDBX" s)))
              (setq ok T))))))
    (setq cur (cdr cur) idx (1+ idx)))
  ok)

(defun at-proxy:convert-el (el dry / t311 t310 sb txt xy hd h de cls mt crlf bb)
  "从组码 alist 还原一条文字。entget 结果和 DXF 文件解析出的记录都能用。
   class 91=530 的按多行文字(MTEXT)还原；正文里带换行的也按 MTEXT。
   el: 代理实体的组码 alist；dry: T = 只试算不创建。
   返回：T = 可转换(或已创建)，'empty = 空文字(没有正文)，
         'nontext = 图框/表格类代理(class 91=541)，nil = 解不出。
   示例: (at-proxy:convert-el (entget e) nil)"
  (setq cls (at-proxy:gv 91 el))
  (setq t311 (at-proxy:groups 311 el))
  (setq t310 (at-proxy:groups 310 el))
  (setq sb (if t311
             (at-proxy:shift-bytes
              (at-proxy:hex->bytes (apply (function strcat) t311)))
             nil))
  (setq txt (if sb
              (if (= cls "530")
                (at-proxy:mtext-text sb)
                (at-proxy:decode-text (apply (function strcat) t311)))
              nil))
  ;; 固定偏移解不出时，再按多行文字那种「任意偏移」的取法试一次
  (if (and (null txt) sb) (setq txt (at-proxy:mtext-text sb)))
  ;; 还是解不出：某些导出里原文字就在组码 1（代理只有图形+1，没有 311）
  (if (and (null txt) (cdr (assoc 1 el)))
    (setq txt (cdr (assoc 1 el))))
  ;; 图框/表格类代理(91=541)本来就不是单条文字，单独归类
  (if (= cls "541") (setq txt 'nontext))
  ;; 连正文区都没有 → 空文字，不是解析失败
  (if (and (null txt) sb (not (at-proxy:has-text sb))) (setq txt 'empty))
  (setq crlf (strcat (chr 13) (chr 10)))
  (setq mt (or (= cls "530")
               (and (= 'str (type txt)) (vl-string-search crlf txt))))
  ;; 位置：优先用代理图形包围盒（左下/TEXT，左上/MTEXT），没有图形再用 310
  (setq bb (at-proxy:bbox-box el))
  (setq xy (cond
             ((and bb mt) (list (car bb) (cadddr bb)))
             (bb (list (car bb) (cadr bb)))
             (t310 (at-proxy:coords (at-proxy:last t310)))
             (T nil)))
  (cond
    ((eq txt 'empty) 'empty)
    ((eq txt 'nontext) 'nontext)
    ((and txt xy)
     (if dry
       T
       (progn
         (setq hd (at-proxy:height txt el))
         (if (if mt
               (at-proxy:make-mtext txt (car xy) (cadr xy) hd
                                    (at-proxy:layer-name (cdr (assoc 8 el)))
                                    (cdr (assoc 62 el))
                                    (at-proxy:style-name el))
               (at-proxy:make-text txt (car xy) (cadr xy) hd
                                   (at-proxy:layer-name (cdr (assoc 8 el)))
                                   (cdr (assoc 62 el))
                                   (at-proxy:style-name el)))
           (progn
             (if (= 1 (at-proxy:cfg '@proxy:erase-proxy 0))
               (progn
                 (setq h (cdr (assoc 5 el)))
                 (if (and h (setq de (handent h))) (entdel de))))
             T)
           nil))))
    (T nil)))

(defun at-proxy:convert (e dry)
  "转换单个代理实体(ename)。
   e: 代理实体 ename；dry: T = 只试算不创建。
   示例: (at-proxy:convert (ssname ss 0) nil)"
  (at-proxy:convert-el (entget e) dry))

;; ---------------------------------------------------------------- DXF 方式
;; 部分 CAD(如 ZWCAD)的 entget 不返回代理实体的 310/311 二进制组码，
;; 但 DXFOUT 出来的 DXF 里是完整的。所以退化成「导出 DXF -> 解析 -> 建 TEXT」。
(defun at-proxy:temp-file (/ d)
  "给本次导出用的临时 DXF 路径。
   返回：完整路径字符串。
   示例: (at-proxy:temp-file) => \"C:\\\\Users\\\\...\\\\Temp\\\\at-proxy-export.dxf\""
  (setq d (vl-catch-all-apply 'getvar (list "TEMPPREFIX")))
  (if (or (vl-catch-all-error-p d) (null d) (= "" d) (null (vl-file-directory-p d)))
    (setq d (if (boundp '@::*prefix*) (strcat @::*prefix* "tmp\\") (getvar "DWGPREFIX"))))
  (strcat d "at-proxy-export.dxf"))

(defun at-proxy:dxf-open (path / fp)
  "以 UTF-8 打开 DXF(AC1027 起 DXF 固定 UTF-8)，失败退回默认编码。
   path: DXF 路径。
   示例: (at-proxy:dxf-open \"C:/tmp/a.dxf\")"
  (setq fp (vl-catch-all-apply 'open (list path "r" "utf8")))
  (if (or (null fp) (vl-catch-all-error-p fp))
    (setq fp (vl-catch-all-apply 'open (list path "r"))))
  (if (or (null fp) (vl-catch-all-error-p fp)) nil fp))

(defun at-proxy:dxf-proxies (path / fp ln code val section cur out)
  "读取 DXF 里 ENTITIES 段的代理实体记录(组码 alist 列表)。
   path: DXF 路径。返回：((组码 . 值) ...) 的列表。
   示例: (at-proxy:dxf-proxies \"C:/tmp/a.dxf\")"
  (setq fp (at-proxy:dxf-open path))
  (if (null fp)
    nil
    (progn
      (setq out '() cur nil section nil)
      (while (setq ln (read-line fp))
        (setq code (atoi ln))
        (setq val (if (setq ln (read-line fp)) (vl-string-trim " \t\r" ln) ""))
        (cond
          ((= code 0)
           (if cur (setq out (cons (reverse cur) out) cur nil))
           (cond
             ((= val "SECTION") (setq section 'pending))
             ((= val "ENDSEC") (setq section nil))
             ((and (= section "ENTITIES") (= val "ACAD_PROXY_ENTITY"))
              (setq cur (list (cons 0 val))))))
          ((and (= code 2) (eq section 'pending)) (setq section val))
          (T (if cur (setq cur (cons (cons code val) cur))))))
      (close fp)
      (reverse out))))

(defun at-proxy:run-dxf (dry / path oldfd recs el created failed skipped other bad n r)
  "导出临时 DXF 并解析其中 ENTITIES 段的代理文字，然后建 TEXT/MTEXT。
   dry: T = 只统计不创建。返回 (成功数 失败数 失败句柄表)。
   示例: (at-proxy:run-dxf nil)"
  (setq path (at-proxy:temp-file))
  (if (findfile path) (vl-file-delete path))
  (setq oldfd (getvar "filedia"))
  (setvar "filedia" 0)
  (vl-catch-all-apply 'vl-cmdf (list "_.DXFOUT" path "16"))
  (setvar "filedia" oldfd)
  (if (null (findfile path))
    (progn
      (princ "\n导出 DXF 失败(DXFOUT)，无法解析代理数据。")
      (list 0 0 nil))
    (progn
      (setq recs (at-proxy:dxf-proxies path))
      (vl-file-delete path)
      (setq n (length recs) created 0 failed 0 skipped 0 other 0 bad '())
      (foreach el recs
        (setq r (at-proxy:convert-el el dry))
        (cond
          ((eq r 'empty) (setq skipped (1+ skipped)))
          ((eq r 'nontext) (setq other (1+ other)))
          (r (setq created (1+ created)))
          (T (setq failed (1+ failed) bad (cons (cdr (assoc 5 el)) bad)))))
      (setq bad (reverse bad))
      (princ (strcat (if dry "\n代理文字 " "\n代理实体 ")
                     (itoa n) " 个: "
                     (if dry "可还原 " "还原 ")
                     (itoa created) " 个, 空文字 " (itoa skipped)
                     " 条, 非文字(图框/表格) " (itoa other)
                     " 条, 未能解析 " (itoa failed) " 个"))
      (if bad
        (progn
          (princ "\n未能解析的句柄: ")
          (foreach h bad (princ (strcat h " ")))))
      (list created failed bad))))

(defun at-proxy:run-entget (ss dry / i n e r created failed skipped other bad)
  "用 entget 直接读当前图形里的代理文字。
   ss: 代理实体选择集(可为 nil)；dry: T = 只统计。
   示例: (at-proxy:run-entget (ssget \"_X\" '((0 . \"ACAD_PROXY_ENTITY\"))) nil)"
  (setq i 0 n (if ss (sslength ss) 0)
        created 0 failed 0 skipped 0 other 0 bad '())
  (while (< i n)
    (setq e (ssname ss i) i (1+ i))
    (setq r (at-proxy:convert e dry))
    (cond
      ((eq r 'empty) (setq skipped (1+ skipped)))
      ((eq r 'nontext) (setq other (1+ other)))
      (r (setq created (1+ created)))
      (T (setq failed (1+ failed)
               bad (cons (cdr (assoc 5 (entget e))) bad)))))
  (setq bad (reverse bad))
  (princ (strcat (if dry "\n代理文字 " "\n代理实体 ")
                 (itoa n) " 个: "
                 (if dry "可还原 " "还原 ")
                 (itoa created) " 个, 空文字 " (itoa skipped)
                 " 条, 未能解析 " (itoa failed) " 个"))
  (if bad
    (progn
      (princ "\n未能解析的句柄: ")
      (foreach h bad (princ (strcat h " ")))))
  (list created failed bad))

(defun at-proxy:run (height dry / ss r)
  "转换当前图形里全部天正代理文字，返回 (成功数 失败数 失败句柄表)。
   height: 覆盖默认字高(nil = 用配置)；dry: T = 只统计不创建。
   先试 entget；若一条都取不到 310/311(部分 CAD 会隐藏)，自动改用 DXF 方式。
   示例: (at-proxy:run nil nil) / (at-proxy:run 400.0 T)"
  (setq *at-proxy:run-height* (if (and height (> height 0.0)) (float height) nil))
  (setq ss (ssget "_X" '((0 . "ACAD_PROXY_ENTITY"))))
  (if (null ss)
    (progn
      (princ "\n当前图形里没有代理实体(ACAD_PROXY_ENTITY)。")
      (setq r (list 0 0 nil)))
    (progn
      (setq r (at-proxy:run-entget ss dry))
      (if (and (= 0 (car r)) (> (cadr r) 0))
        (progn
          (princ (strcat "\n该 CAD 的 entget 不返回代理的 310/311 组码，"
                         "改用「导出 DXF 再解析」方式..."))
          (setq r (at-proxy:run-dxf dry))))))
  (setq *at-proxy:run-height* nil)
  r)

(defun at-proxy:report ()
  "只统计当前图形里有多少代理文字可还原，不创建任何实体。
   返回：(可还原数 失败数 失败句柄表)。
   示例: (at-proxy:report)"
  (at-proxy:run nil T))

(defun at-proxy:ai-convert (height)
  "AI 无交互入口：把当前图形里的天正代理文字全部转成 TEXT。
   height: 默认字高，nil = 用配置 @proxy:default-height。"
  "(成功数 失败数 失败句柄表)，不弹模态框。"
  "(at-proxy:ai-convert 352.593)
   (at-proxy:ai-convert nil)"
  (at-proxy:run height nil))

(defun at-proxy:purge (dry / ss i n e cnt byclass k doc blk bn bcnt lst)
  "清理代理对象：模型/布局空间的 ACAD_PROXY_ENTITY + 块定义里的僵尸实体(ZombieEntity)。
   dry: T = 只统计不删除。返回 (空间内数 块内数 类别统计)。
   示例: (at-proxy:purge T) / (at-proxy:purge nil)"
  (setq ss (ssget "_X" '((0 . "ACAD_PROXY_ENTITY"))))
  (setq n (if ss (sslength ss) 0) cnt 0 byclass nil)
  (setq i 0)
  (while (< i n)
    (setq e (ssname ss i) i (1+ i))
    (setq k (at-proxy:gv 91 (entget e)))
    (if (assoc k byclass)
      (setq byclass (subst (cons k (1+ (cdr (assoc k byclass)))) (assoc k byclass) byclass))
      (setq byclass (cons (cons k 1) byclass)))
    (if (not dry) (entdel e))
    (setq cnt (1+ cnt)))
  ;; 块定义里的（VLA 里显示为 AcDbZombieEntity）
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)) bcnt 0)
  (vlax-for blk (vla-get-Blocks doc)
    (setq bn (vla-get-Name blk))
    (if (not (member bn '("*Model_Space" "*Paper_Space" "Model_Space" "Paper_Space")))
      (progn
        (setq lst nil)
        (vlax-for o blk
          (if (wcmatch (strcase (vla-get-ObjectName o)) "*ZOMBIE*")
            (setq lst (cons o lst))))
        (setq bcnt (+ bcnt (length lst)))
        (if (not dry)
          (foreach o lst (vl-catch-all-apply 'vla-Delete (list o)))))))
  (princ (strcat (if dry "\n[试算] 模型/布局空间 " "\n已删除 模型/布局空间 ")
                 (itoa cnt) " 个代理实体，块定义内 "
                 (itoa bcnt) " 个僵尸实体" (if dry "（未动）" "（已删）")))
  (list cnt bcnt byclass))

(defun at-proxy:purge-ui ()
  "交互式清理代理对象：先问一句，再删；选 N 则只试算。
   示例: (at-proxy:purge-ui)"
  (initget "Y N")
  (if (= "Y" (getkword "\n确实要删除所有代理对象(含块内僵尸实体)吗? [Y/N] <N>: "))
    (at-proxy:purge nil)
    (at-proxy:purge T))
  (princ))

(defun at-proxy:ai-purge (dry)
  "AI 无交互入口：清理代理对象。
   dry: 非 nil = 只统计不删除。
   返回：(空间内数 块内数 类别统计)，不弹模态框。
   示例: (at-proxy:ai-purge T) / (at-proxy:ai-purge nil)"
  (at-proxy:purge dry))

(defun C:PROXYPURGE ()
  "命令：清理当前图形里的代理对象（模型/布局空间 + 块内僵尸实体）"
  (at-proxy:purge-ui))

(defun C:PROXY2TEXT ()
  "命令：把当前图形里的天正代理文字转换成 TEXT"
  (at-proxy:run nil nil)
  (princ))

(princ "\nat-proxy 已加载。命令 PROXY2TEXT / PROXYPURGE，或 (at-proxy:run)")
(princ)

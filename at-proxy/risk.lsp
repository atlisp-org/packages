;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-proxy/risk.lsp — 解析风险诊断（代理实体/未知实体/待审清单）
;; 依赖 at-proxy.lsp；只读扫描，不创建或删除图元。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:define-config '@proxy:class-names
                 "498/522=单行文字;498/530=多行/块内文字;498/541=图框/表格"
                 "代理类别(90/91/94)中文名对照，分号分隔 键=名")
(@:define-config '@proxy:known-types
                 "LINE,ARC,CIRCLE,LWPOLYLINE,POLYLINE,TEXT,MTEXT,ATTRIB,ATTDEF,DIMENSION,INSERT,HATCH,SPLINE,ELLIPSE,SOLID,3DFACE,REGION,VIEWPORT,POINT,XLINE,RAY,LEADER,MLEADER,ACAD_PROXY_ENTITY"
                 "已知实体类型白名单，逗号分隔")
(@:define-config '@proxy:review-max 100 "风险待审清单最大条数")

(defun at-proxy:--split (s sep / res cur pos n)
  "按分隔字符串拆分字符串。"
  "字符串列表"
  "(at-proxy:--split \"a;b\" \";\")"
  (setq s (if (stringp s) s "")
        n (strlen sep)
        res nil)
  (if (= n 0)
      (list s)
      (progn
        (while (setq pos (vl-string-search sep s))
          (setq cur (substr s 1 pos))
          (if (/= cur "") (setq res (cons cur res)))
          (setq s (substr s (+ pos n 1))))
        (if (/= s "") (setq res (cons s res)))
        (reverse res))))

(defun at-proxy:--class-tab (/ cfg res txt pos k v)
  "解析 @proxy:class-names，返回 ((键 . 中文名) ...)。"
  "alist"
  "(at-proxy:--class-tab)"
  (setq cfg (@:get-config '@proxy:class-names))
  (if (or (null cfg) (= cfg ""))
      (setq cfg "498/522=单行文字;498/530=多行/块内文字;498/541=图框/表格"))
  (foreach txt (at-proxy:--split cfg ";")
    (setq pos (vl-string-search "=" txt))
    (if pos
        (setq k (substr txt 1 pos)
              v (substr txt (+ pos 2)))
        (setq k txt v txt))
    (setq res (cons (cons k v) res)))
  (reverse res))

(defun at-proxy:class-name (key / tab hit)
  "代理类别键 → 中文名（未知返回原始键）。"
  "字符串"
  "(at-proxy:class-name \"498/522\") => \"单行文字\""
  (setq tab (at-proxy:--class-tab))
  (if (setq hit (assoc key tab)) (cdr hit) key))

(defun at-proxy:--pad2 (n)
  "两位数补零。"
  "字符串"
  "(at-proxy:--pad2 3) => \"03\""
  (if (< n 10) (strcat "0" (itoa n)) (itoa n)))

(defun at-proxy:--timestamp (/ c d tm)
  "本地时间 ISO 8601 字符串。"
  "字符串"
  "(at-proxy:--timestamp)"
  (setq c (getvar "CDATE")
        d (fix c)
        tm (fix (* (- c d) 1000000)))
  (strcat (itoa (/ d 10000)) "-"
          (at-proxy:--pad2 (rem (/ d 100) 100)) "-"
          (at-proxy:--pad2 (rem d 100)) "T"
          (at-proxy:--pad2 (/ tm 10000)) ":"
          (at-proxy:--pad2 (rem (/ tm 100) 100)) ":"
          (at-proxy:--pad2 (rem tm 100))))

(defun at-proxy:--sel-ents (sel / res i n)
  "nil=全图/选择集/ename/ename 列表 → ename 列表。"
  "ename 列表"
  "(at-proxy:--sel-ents nil)"
  (cond
    ((null sel)
     (setq res nil)
     (if (setq sel (ssget "_X"))
         (progn
           (setq i 0 n (sslength sel))
           (while (< i n)
             (setq res (cons (ssname sel i) res) i (1+ i)))
           (setq res (reverse res)))))
    ((eq 'ename (type sel)) (setq res (list sel)))
    ((eq 'pickset (type sel))
     (setq i 0 n (sslength sel))
     (while (< i n)
       (setq res (cons (ssname sel i) res) i (1+ i)))
     (setq res (reverse res)))
    ((listp sel) (setq res sel)))
  res)

(defun at-proxy:--proxy-els (ents / els hit e path oldfd recs handles)
  "取代理实体的组码表列表；entget 缺 310/311 时自动降级 DXFOUT 解析。"
  "alist 列表"
  "(at-proxy:--proxy-els (at-proxy:--sel-ents nil))"
  (setq els nil)
  (foreach e ents
    (if (and (entget e) (= "ACAD_PROXY_ENTITY" (cdr (assoc 0 (entget e)))))
        (setq els (cons (entget e) els))))
  (setq els (reverse els))
  (setq hit nil)
  (foreach el els
    (if (or (at-proxy:groups 310 el) (at-proxy:groups 311 el))
        (setq hit T)))
  (if (and els (not hit))
      (progn
        (setq path (at-proxy:temp-file))
        (if (findfile path) (vl-file-delete path))
        (setq oldfd (getvar "FILEDIA"))
        (setvar "FILEDIA" 0)
        (vl-catch-all-apply 'vl-cmdf (list "_.DXFOUT" path "16"))
        (setvar "FILEDIA" oldfd)
        (if (findfile path)
            (progn
              (setq recs (at-proxy:dxf-proxies path))
              (vl-file-delete path)
              (if ents
                  (progn
                    (setq handles nil)
                    (foreach e ents
                      (if (= "ACAD_PROXY_ENTITY" (cdr (assoc 0 (entget e))))
                          (setq handles (cons (cdr (assoc 5 (entget e))) handles))))
                    (setq els nil)
                    (foreach rec recs
                      (if (member (cdr (assoc 5 rec)) handles)
                          (setq els (cons rec els))))
                    (setq els (reverse els)))
                  (setq els recs))))))
  els)

(defun at-proxy:--status-of (el / r)
  "判断单条代理的解析状态：reconstructable/empty/nontext/failed。"
  "字符串"
  "(at-proxy:--status-of (car (at-proxy:--proxy-els nil)))"
  (setq r (vl-catch-all-apply 'at-proxy:convert-el (list el T)))
  (cond
    ((vl-catch-all-error-p r) "failed")
    ((eq r 'empty) "empty")
    ((eq r 'nontext) "nontext")
    (r "reconstructable")
    (t "failed")))

(defun at-proxy:--known-types (/ cfg res)
  "已知实体类型集合（大写字符串表）。"
  "字符串列表"
  "(at-proxy:--known-types)"
  (setq cfg (@:get-config '@proxy:known-types))
  (if (or (null cfg) (= cfg ""))
      (setq cfg "LINE,ARC,CIRCLE,LWPOLYLINE,POLYLINE,TEXT,MTEXT,ATTRIB,ATTDEF,DIMENSION,INSERT,HATCH,SPLINE,ELLIPSE,SOLID,3DFACE,REGION,VIEWPORT,POINT,XLINE,RAY,LEADER,MLEADER,ACAD_PROXY_ENTITY"))
  (foreach s (at-proxy:--split cfg ",")
    (setq res (cons (strcase s) res)))
  res)

(defun at-proxy:--unknown-entities (ents / known out d typ hit handles)
  "统计不在白名单的实体类型，返回 ((\"type\" . t) (\"count\" . n) (\"handles\" . (...)) ...)。"
  "alist 列表"
  "(at-proxy:--unknown-entities nil)"
  (setq known (at-proxy:--known-types) out nil)
  (foreach e ents
    (setq d (entget e)
          typ (if d (cdr (assoc 0 d)) nil))
    (if (and typ (not (member (strcase typ) known)))
        (progn
          (setq hit (assoc typ out))
          (if hit
              (progn
                (setq handles (cdr (assoc "handles" hit)))
                (if (< (length handles) 10)
                    (setq handles (append handles (list (cdr (assoc 5 d))))))
                (setq out (subst
                           (list (cons "type" typ)
                                 (cons "count" (1+ (cdr (assoc "count" hit))))
                                 (cons "handles" handles))
                           hit out)))
              (setq out (cons (list (cons "type" typ)
                                    (cons "count" 1)
                                    (cons "handles" (list (cdr (assoc 5 d)))))
                              out))))))
  (reverse out))

(defun at-proxy:--take (lst n / res)
  "取列表前 n 项。"
  "列表"
  "(at-proxy:--take '(1 2 3) 2)"
  (while (and lst (> n 0))
    (setq res (cons (car lst) res)
          lst (cdr lst)
          n (1- n)))
  (reverse res))

(defun at-proxy:--class-bump (tbl cls name st / hit row cnt r1 e1 n1 f1)
  "更新类别统计表；行格式 (cls name count recon empty nontext failed)。"
  "alist"
  "(at-proxy:--class-bump nil \"498/522\" \"单行文字\" \"reconstructable\")"
  (setq hit (assoc cls tbl))
  (if hit
      (progn
        (setq row (cdr hit)
              cnt (1+ (nth 1 row))
              r1 (+ (nth 2 row) (if (= st "reconstructable") 1 0))
              e1 (+ (nth 3 row) (if (= st "empty") 1 0))
              n1 (+ (nth 4 row) (if (= st "nontext") 1 0))
              f1 (+ (nth 5 row) (if (= st "failed") 1 0)))
        (subst (cons cls (list name cnt r1 e1 n1 f1)) hit tbl))
      (cons (cons cls (list name 1
                            (if (= st "reconstructable") 1 0)
                            (if (= st "empty") 1 0)
                            (if (= st "nontext") 1 0)
                            (if (= st "failed") 1 0)))
            tbl)))

(defun at-proxy:--json-esc (s / out i n ch c)
  "JSON 字符串转义。"
  "字符串"
  "(at-proxy:--json-esc \"a\\\"b\")"
  (setq out "\"" n (strlen s) i 1)
  (while (<= i n)
    (setq ch (substr s i 1) c (ascii ch))
    (setq out (strcat out
                      (cond
                        ((= c 34) "\\\"")
                        ((= c 92) "\\\\")
                        ((= c 10) "\\n")
                        ((= c 13) "\\r")
                        ((= c 9) "\\t")
                        (t ch))))
    (setq i (1+ i)))
  (strcat out "\""))

(defun at-proxy:--json-alist-p (v / ok p)
  "字符串键 alist 判断（列出对象/数组）。"
  "T 或 nil"
  "(at-proxy:--json-alist-p '((\"a\" . 1)))"
  (setq ok (and (listp v) (vl-consp v) (vl-consp (car v))))
  (if ok
      (progn
        (setq ok T)
        (foreach p v
          (if (not (and (vl-consp p) (stringp (car p))))
              (setq ok nil)))))
  ok)

(defun at-proxy:--json-encode (v / out)
  "极简 JSON 编码（不依赖 json:encode）。"
  "字符串"
  "(at-proxy:--json-encode '((\"a\" . 1)))"
  (cond
    ((null v) "null")
    ((= 'str (type v)) (at-proxy:--json-esc v))
    ((numberp v) (if (= v (fix v)) (itoa (fix v)) (rtos v 2 4)))
    ((= 'sym (type v)) (at-proxy:--json-esc (vl-symbol-name v)))
    ((listp v)
     (if (at-proxy:--json-alist-p v)
         (progn
           (setq out "")
           (foreach p v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-proxy:--json-esc (car p)) ":"
                               (at-proxy:--json-encode (cdr p)))))
           (strcat "{" out "}"))
         (progn
           (setq out "")
           (foreach x v
             (setq out (strcat out (if (= out "") "" ",")
                               (at-proxy:--json-encode x))))
           (strcat "[" out "]"))))
    (t "null")))

(defun at-proxy:--risk-level (total failed unknown-cnt / ratio)
  "按失败代理数与未知类型数判定风险等级 low/medium/high。"
  "字符串"
  "(at-proxy:--risk-level 205 0 0) => \"low\""
  (cond
    ((and (= total 0) (= unknown-cnt 0)) "low")
    ((= failed 0) (if (> unknown-cnt 0) "high" "low"))
    (t
     (setq ratio (/ (float failed) (float total)))
     (if (or (> ratio 0.2) (> unknown-cnt 0)) "high" "medium"))))

(defun at-proxy:ai-risk-report (sel opts / ents els by-class out review unknown
                                reconstruct empty nontext failed total level
                                maxn hit name rec el h cls st unk u row)
  "AI 入口：解析风险诊断（只读），返回结构化 alist（schema atlisp.proxy-risk.v1）。
   sel: nil=全图/选择集/ename 列表；opts 透传。
   return: total/reconstructable/empty/nontext/failed/by_class/unknown_entities/
           risk_level/review_list/truncated。"
  "alist"
  "(at-proxy:ai-risk-report nil nil)"
  (setq ents (at-proxy:--sel-ents sel)
        els (at-proxy:--proxy-els ents)
        by-class nil
        review nil
        reconstruct 0
        empty 0
        nontext 0
        failed 0)
  (foreach el els
    (setq h (cdr (assoc 5 el))
          cls (strcat (at-proxy:gv 90 el) "/"
                      (at-proxy:gv 91 el) "/"
                      (at-proxy:gv 94 el))
          name (at-proxy:class-name cls)
          st (at-proxy:--status-of el))
    (cond
      ((= st "reconstructable") (setq reconstruct (1+ reconstruct)))
      ((= st "empty") (setq empty (1+ empty)))
      ((= st "nontext") (setq nontext (1+ nontext)))
      (t (setq failed (1+ failed))))
    (setq by-class (at-proxy:--class-bump by-class cls name st))
    (if (or (= st "failed") (= st "nontext"))
        (setq review
              (cons (list (cons "handle" (if h h ""))
                          (cons "class" cls)
                          (cons "name" name)
                          (cons "reason" (if (= st "failed") "decode-failed" "nontext-proxy"))
                          (cons "suggestion"
                                (if (= st "failed")
                                    "人工核对或导出 DXF 检查"
                                    "图框/表格代理需人工核对或保留")))
                    review))))
  (setq out nil)
  (foreach p (reverse by-class)
    (setq row (list (cons "class" (car p))
                    (cons "name" (car (cdr p)))
                    (cons "count" (nth 1 (cdr p)))
                    (cons "reconstructable" (nth 2 (cdr p)))
                    (cons "empty" (nth 3 (cdr p)))
                    (cons "nontext" (nth 4 (cdr p)))
                    (cons "failed" (nth 5 (cdr p)))))
    (setq out (cons row out)))
  (setq unk (at-proxy:--unknown-entities ents))
  (foreach u unk
    (setq review
          (cons (list (cons "handle" (if (car (cdr (assoc "handles" u)))
                                         (car (cdr (assoc "handles" u))) ""))
                      (cons "class" (cdr (assoc "type" u)))
                      (cons "name" (cdr (assoc "type" u)))
                      (cons "reason" "unknown-type")
                      (cons "suggestion" "确认实体类型/插件依赖，必要时转换或排除"))
                review)))
  (setq total (length els)
        level (at-proxy:--risk-level total failed (length unk))
        review (reverse review)
        maxn (@:get-config '@proxy:review-max))
  (if (or (null maxn) (not (numberp maxn)) (< maxn 0)) (setq maxn 100))
  (if (> (length review) maxn)
      (setq review (at-proxy:--take review maxn)
            hit T)
      (setq hit nil))
  (list (cons "schema" "atlisp.proxy-risk.v1")
        (cons "generated" (at-proxy:--timestamp))
        (cons "drawing" (getvar "DWGNAME"))
        (cons "total" total)
        (cons "reconstructable" reconstruct)
        (cons "empty" empty)
        (cons "nontext" nontext)
        (cons "failed" failed)
        (cons "by_class" (reverse out))
        (cons "unknown_entities" unk)
        (cons "risk_level" level)
        (cons "review_list" review)
        (cons "truncated" (if hit T nil))))

(defun at-proxy:ai-risk-json (sel opts)
  "AI 入口：解析风险诊断并返回 JSON 字符串。"
  "字符串"
  "(at-proxy:ai-risk-json nil nil)"
  (at-proxy:--json-encode (at-proxy:ai-risk-report sel opts)))

(defun at-proxy:risk-report (/ res i n)
  "交互入口：打印解析风险诊断摘要与待审清单。"
  "alist 或 nil"
  "(at-proxy:risk-report)"
  (setq res (at-proxy:ai-risk-report nil nil))
  (princ (strcat "\n[解析风险] 代理 " (itoa (cdr (assoc "total" res)))
                 " 个：可还原 " (itoa (cdr (assoc "reconstructable" res)))
                 "，空文字 " (itoa (cdr (assoc "empty" res)))
                 "，非文字 " (itoa (cdr (assoc "nontext" res)))
                 "，失败 " (itoa (cdr (assoc "failed" res)))
                 "；未知类型 " (itoa (length (cdr (assoc "unknown_entities" res))))
                 "；风险 " (cdr (assoc "risk_level" res))))
  (setq i 0)
  (foreach row (cdr (assoc "by_class" res))
    (if (< i 20)
        (princ (strcat "\n  " (cdr (assoc "class" row))
                       " " (cdr (assoc "name" row))
                       " x" (itoa (cdr (assoc "count" row)))
                       " (可还原 " (itoa (cdr (assoc "reconstructable" row)))
                       ", 失败 " (itoa (cdr (assoc "failed" row))) ")")))
    (setq i (1+ i)))
  (setq n (length (cdr (assoc "review_list" res))))
  (princ (strcat "\n待审清单 " (itoa n) " 条"
                 (if (cdr (assoc "truncated" res)) "（已截断）" "")))
  res)

(princ)

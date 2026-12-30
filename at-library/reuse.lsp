;;; at-library/reuse.lsp — 图块复用分析：重复块检测 / 推荐 / 复用报告
;;; 只读、无交互；结果使用字符串键 alist，可被 MCP/Agent 直接调用。

(require 'library:*)

(defun at-library:--reuse-opt (opts key default / pair found)
  "取 opts 字符串键值。"
  "值"
  "(at-library:--reuse-opt '((\"limit\" . 5)) \"limit\" 5)"
  (if (listp opts)
      (progn
        (setq found nil)
        (foreach pair opts
          (if (and (listp pair) (equal (car pair) key)) (setq found (cdr pair))))
        (if found found default))
      default))

(defun at-library:--ss-inserts (scope)
  "取选择集/全图中的 INSERT 选择集；无则 nil。"
  "选择集或 nil"
  "(at-library:--ss-inserts nil)"
  (if scope scope (ssget "_X" '((0 . "INSERT")))))

(defun at-library:--insert-names (ss / i e d name out hit)
  "统计选择集内块名计数 alist ((块名 . 数量) ...)。"
  "alist"
  "(at-library:--insert-names (ssget \"_X\" '((0 . \"INSERT\"))))"
  (setq out nil)
  (if ss
      (progn
        (setq i 0)
        (while (< i (sslength ss))
          (setq e (ssname ss i)
                d (entget e))
          (setq name (if (equal (cdr (assoc 0 d)) "INSERT")
                         (cdr (assoc 2 d)) nil))
          (if (and name (/= name ""))
              (if (setq hit (assoc name out))
                  (setq out (subst (cons name (1+ (cdr hit))) hit out))
                  (setq out (cons (cons name 1) out))))
          (setq i (1+ i)))))
  (reverse out))

(defun at-library:--block-entity-sig (name / blk e d typ types tags cnt out)
  "块定义签名：图元类型计数 + ATTDEF 标签集合（用于重复块识别）。"
  "list"
  "(at-library:--block-entity-sig \"TK-A3\")"
  (setq blk (tblobjname "BLOCK" name)
        types nil tags nil cnt 0)
  (if blk
      (progn
        (setq e (entnext blk))
        (while (and e (/= "ENDBLK" (cdr (assoc 0 (entget e)))))
          (setq d (entget e) typ (cdr (assoc 0 d)))
          (if (member typ '("ATTDEF" "ATTRIB"))
              (setq tags (cons (strcase (vl-princ-to-string (cdr (assoc 2 d)))) tags)))
          (if (setq out (assoc typ types))
              (setq types (subst (cons typ (1+ (cdr out))) out types))
              (setq types (cons (cons typ 1) types)))
          (setq cnt (1+ cnt) e (entnext e)))))
  (setq types (vl-sort types (function (lambda (a b) (< (car a) (car b)))))
        tags (vl-sort tags '<))
  (list (cons "entities" cnt) (cons "types" types) (cons "tags" tags)))

(defun at-library:--sig-keys (sig / out)
  "转为可比较的字符串签名。"
  "字符串"
  "(at-library:--sig-keys (at-library:--block-entity-sig \"TK-A3\"))"
  (setq out (strcat "e=" (itoa (cdr (assoc "entities" sig))) ";t="))
  (foreach p (cdr (assoc "types" sig))
    (setq out (strcat out (car p) ":" (itoa (cdr p)) ",")))
  (setq out (strcat out ";a="))
  (foreach tx (cdr (assoc "tags" sig))
    (setq out (strcat out tx ",")))
  out)

(defun at-library:--group-add (groups sig name / hit)
  "把 NAME 加入按签名分组的列表。"
  "分组表"
  "(at-library:--group-add nil \"sig\" \"A\")"
  (setq hit (assoc sig groups))
  (if hit
      (subst (cons sig (cons name (cdr hit))) hit groups)
      (cons (cons sig (list name)) groups)))

(defun at-library:ai-duplicate-blocks (ss tol / names groups out pair sig)
  "AI 入口：检测图纸/选择集中的同名异几何/同几何异名块候选。
ss: 选择集或 nil（全图）；tol: 容错参数（保留，当前按结构签名比较）。
返回 ((signature . 结构签名) (blocks . (块名...)) (similarity . 1.0) (reason . \"same-structure\" ) ...)；
无重复返回 nil。"
  "list 或 nil"
  "(at-library:ai-duplicate-blocks nil nil)"
  (setq names (at-library:--insert-names (at-library:--ss-inserts ss))
        groups nil)
  (foreach pair names
    (setq sig (at-library:--sig-keys (at-library:--block-entity-sig (car pair))))
    (setq groups (at-library:--group-add groups sig (car pair))))
  (foreach pair groups
    (if (> (length (cdr pair)) 1)
        (setq out (cons (list (cons "signature" (car pair))
                              (cons "blocks" (reverse (cdr pair)))
                              (cons "similarity" 1.0)
                              (cons "reason" "same-structure"))
                        out))))
  (reverse out))

(defun at-library:ai-recommend-block (name / out hits)
  "AI 入口：按块名给出图库/标准节点候选建议（只读，不联网安装）。
返回 ((source id name score) ...)；无建议返回 nil。"
  "list 或 nil"
  "(at-library:ai-recommend-block \"双开门\")"
  (setq out nil)
  (if (null *library:rows*) (library:load))
  (setq hits (vl-catch-all-apply 'library:search (list name 5 nil)))
  (if (and hits (not (vl-catch-all-error-p hits)))
      (foreach it hits
        (setq out (cons (list (cons "source" "library")
                              (cons "id" (cdr (assoc "id" it)))
                              (cons "name" (cdr (assoc "name" it)))
                              (cons "score" (if (cdr (assoc "score" it))
                                                (cdr (assoc "score" it)) 0.5)))
                        out))))
  (if std:ai-search
      (progn
        (setq hits (vl-catch-all-apply 'std:ai-search (list name nil)))
        (if (and hits (not (vl-catch-all-error-p hits)))
            (foreach it hits
              (setq out (cons (list (cons "source" "std-details")
                                    (cons "id" (cdr (assoc "id" it)))
                                    (cons "name" (cdr (assoc "name" it)))
                                    (cons "score" 0.8))
                              out))))))
  (reverse out))

(defun at-library:ai-reuse-report (ss / names total unique unknown reusable items pair
                                        std-id id)
  "AI 入口：图块复用报告。
返回 ((schema . \"atlisp.library-reuse.v1\") (total . n) (unique . n)
      (reusable . n) (unknown . n) (reuse_rate . 0.0-1.0) (items . (...)))。"
  "alist"
  "(at-library:ai-reuse-report nil)"
  (setq names (at-library:--insert-names (at-library:--ss-inserts ss))
        total 0 unique (length names) unknown 0 reusable 0 items nil)
  (foreach pair names
    (setq total (+ total (cdr pair))
          std-id (at-library:--find-std-node (car pair))
          id nil)
    (if (null *library:rows*) (library:load))
    (if std-id
        (setq reusable (+ reusable (cdr pair)))
        (progn
          (setq id (at-library:ai-recommend-block (car pair)))
          (if id
              (setq reusable (+ reusable (cdr pair)))
              (setq unknown (+ unknown (cdr pair))))))
    (setq items (cons (list (cons "name" (car pair))
                            (cons "count" (cdr pair))
                            (cons "reusable" (if (or std-id id) T))
                            (cons "std_node" std-id))
                      items)))
  (list (cons "schema" "atlisp.library-reuse.v1")
        (cons "total" total)
        (cons "unique" unique)
        (cons "reusable" reusable)
        (cons "unknown" unknown)
        (cons "reuse_rate" (if (> total 0) (/ (float reusable) total) 0.0))
        (cons "items" (reverse items))))

(defun at-library:reuse-report (/ r)
  "命令入口：打印图块复用报告。"
  "alist"
  "(at-library:reuse-report)"
  (setq r (at-library:ai-reuse-report nil))
  (princ "\n===== 图块复用报告 =====")
  (princ (strcat "\n块参照 " (itoa (cdr (assoc "total" r)))
                 " / 唯一 " (itoa (cdr (assoc "unique" r)))
                 " / 可复用 " (itoa (cdr (assoc "reusable" r)))
                 " / 未知 " (itoa (cdr (assoc "unknown" r)))
                 " / 复用率 " (rtos (* 100.0 (cdr (assoc "reuse_rate" r))) 2 1) "%"))
  (foreach it (cdr (assoc "items" r))
    (princ (strcat "\n  " (if (cdr (assoc "reusable" it)) "[可复用] " "[未知]   ")
                   (cdr (assoc "name" it))
                   " x" (itoa (cdr (assoc "count" it))))))
  (princ)
  r)

(defun c:ATLIB-REUSE () (at-library:reuse-report) (princ))
(@:add-menu "@图库" "图块复用报告" "(at-library:reuse-report)")

;;; ---------- B5 企业图库增量扫描 / 审计导出 ----------

(setq *at-library:scan-cache* nil)

(defun at-library:--file-stamp (file / sz tm)
  "文件指纹（大小 + 修改时间字符串）；无法读取返回 nil。"
  "字符串或 nil"
  "(at-library:--file-stamp \"d:/lib/a.dwg\")"
  (setq sz (vl-catch-all-apply 'vl-file-size (list file)))
  (if (or (null sz) (vl-catch-all-error-p sz)) nil
      (progn
        (setq tm (vl-catch-all-apply 'vl-file-systime (list file)))
        (strcat (itoa sz) ":" (if (or (null tm) (vl-catch-all-error-p tm)) ""
                                     (vl-princ-to-string tm))))))

(defun at-library:ai-local-scan-diff (roots depth / rows map newmap added removed changed
                                                       path stamp old parent)
  "AI 入口：本地图库增量扫描（与上次成功扫描缓存比较）。
roots: 根目录表/字符串（分号或单目录）；depth 递归深度（默认 6）。
返回 ((\"schema\" . \"atlisp.library-scan-diff.v1\") (\"total\" . n)
(\"added\" . (路径...)) (\"removed\" . (路径...)) (\"changed\" . (路径...)))。"
  "alist"
  "(at-library:ai-local-scan-diff (list \"d:/lib\") 6)"
  (setq rows (at-library:local-scan-multi roots (if depth depth 6))
        newmap nil)
  (foreach it rows
    (setq path (cdr (assoc "file" it))
          stamp (at-library:--file-stamp path))
    (setq newmap (cons (cons path stamp) newmap)))
  (setq newmap (reverse newmap))
  (if (null *at-library:scan-cache*)
      (setq added (mapcar 'car newmap) removed nil changed nil)
      (progn
        (setq added nil removed nil changed nil)
        (foreach pair newmap
          (setq old (cdr (assoc (car pair) *at-library:scan-cache*)))
          (cond
            ((null (assoc (car pair) *at-library:scan-cache*))
             (setq added (cons (car pair) added)))
            ((not (equal old (cdr pair)))
             (setq changed (cons (car pair) changed)))))
        (foreach pair *at-library:scan-cache*
          (if (null (assoc (car pair) newmap))
              (setq removed (cons (car pair) removed))))))
  (setq *at-library:scan-cache* newmap)
  (list (cons "schema" "atlisp.library-scan-diff.v1")
        (cons "total" (length newmap))
        (cons "added" (reverse added))
        (cons "removed" (reverse removed))
        (cons "changed" (reverse changed))))

(defun at-library:ai-library-audit-export (path / rec fp)
  "AI 入口：导出图库健康报告 JSON（当前图纸块审查 + 复用报告），返回路径或 nil。"
  "字符串或 nil"
  "(at-library:ai-library-audit-export \"d:/out/library-audit.json\")"
  (cond
    ((or (null path) (not (stringp path)) (= path ""))
     (princ "\nat-library:ai-library-audit-export: 路径无效。") nil)
    (t
     (setq rec (list (cons "schema" "atlisp.library-audit.v1")
                     (cons "audit" (at-library:ai-audit-drawing))
                     (cons "reuse" (at-library:ai-reuse-report nil))))
     (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
     (if (or (null fp) (vl-catch-all-error-p fp)) (setq fp (vl-catch-all-apply 'open (list path "w"))))
     (if (or (null fp) (vl-catch-all-error-p fp))
         (progn (princ (strcat "\nat-library: 无法写入 " path)) nil)
         (progn (write-line (at-library:--json-encode rec) fp) (close fp) path)))))

;;; ---------- B6 图库样本 / 复用反馈导出（LB-P1-1） ----------

(defun at-library:--bench-add-cand (out src id nm sc / s i n k pair hit res)
  "内部：向候选表去重追加一条推荐候选（source/id/name/score）。"
  "新候选表"
  "(at-library:--bench-add-cand nil \"library\" \"门/双开门\" \"双开门\" 0.9)"
  (setq s (if (and src (stringp src) (/= src "")) src "unknown")
        i (if (and id (stringp id)) id "")
        n (if (and nm (stringp nm) (/= nm "")) nm i))
  (if (or (= i "") (>= (length out) 8))
      out
      (progn
        (setq k (strcat (strcase s) "|" (strcase i))
              hit nil)
        (foreach pair out
          (if (and (null hit)
                   (= (strcat (strcase (cdr (assoc "source" pair)))
                              "|"
                              (strcase (cdr (assoc "id" pair))))
                      k))
              (setq hit T)))
        (if hit
            out
            (progn
              (setq res (list (cons "source" s)
                              (cons "id" i)
                              (cons "name" n)
                              (cons "score" (if (numberp sc) sc 0.5))))
              (cons res out))))))

(defun at-library:--bench-candidates (name / out recs search it src id nm sc)
  "内部：汇总单个未入库块的推荐候选（复用 ai-recommend-block 与 ai-search-all）。"
  "候选 alist 列表或 nil"
  "(at-library:--bench-candidates \"旧款双开门\")"
  (setq out nil)
  (setq recs (vl-catch-all-apply 'at-library:ai-recommend-block (list name)))
  (if (and recs (not (vl-catch-all-error-p recs)))
      (foreach rec recs
        (setq out (at-library:--bench-add-cand
                   out
                   (cdr (assoc "source" rec))
                   (cdr (assoc "id" rec))
                   (cdr (assoc "name" rec))
                   (cdr (assoc "score" rec))))))
  (setq search (vl-catch-all-apply 'at-library:ai-search-all
                                   (list name 3 nil '(("source" . "all")))))
  (if (and search (not (vl-catch-all-error-p search)))
      (foreach it search
        (setq src (cdr (assoc "source" it))
              id (cdr (assoc "id" it))
              nm (cdr (assoc "name" it))
              sc (cdr (assoc "score" it)))
        (if (and (null nm) (null id) (cdr (assoc "file" it)))
            (setq nm (vl-filename-base (cdr (assoc "file" it)))))
        (if (null id) (setq id nm))
        (if (null nm) (setq nm id))
        (setq out (at-library:--bench-add-cand
                   out src id nm (if (numberp sc) sc 0.6)))))
  (reverse out))

(defun at-library:ai-library-samples (/ audit reuse items out sample name status id
                                      std-id suggestions src cands reason
                                      lib-refs std-refs unk-refs withrec failed
                                      count-n)
  "AI 调用入口：汇总当前图纸的图库符号/标准节点/未入库块样本清单与统计（只读）。
复用 ai-audit-drawing、ai-recommend-block、ai-reuse-report、ai-search-all。
返回 atlisp.library-samples.v1 alist（字符串键）；无块时 samples 为 nil。"
  "alist"
  "(at-library:ai-library-samples)"
  (setq audit (at-library:ai-audit-drawing)
        reuse (at-library:ai-reuse-report nil)
        items (cdr (assoc "items" audit))
        out nil lib-refs 0 std-refs 0 unk-refs 0 withrec 0 failed 0)
  (foreach it items
    (setq name (cdr (assoc "name" it))
          count-n (cdr (assoc "count" it))
          status (cdr (assoc "status" it))
          id (cdr (assoc "id" it))
          std-id (cdr (assoc "std_node" it))
          suggestions (cdr (assoc "suggestions" it))
          src (cond ((= status "standard-candidate") "std-details")
                    ((= status "library") "library")
                    (t nil))
          cands nil reason nil)
    (cond
      ((= status "standard-candidate")
       (setq std-refs (+ std-refs (if count-n count-n 0))))
      ((= status "library")
       (setq lib-refs (+ lib-refs (if count-n count-n 0))))
      (t
       (setq unk-refs (+ unk-refs (if count-n count-n 0)))
       (setq cands (at-library:--bench-candidates name))
       (cond
         ((or cands suggestions)
          (setq withrec (1+ withrec) reason "library_miss"))
         (t
          (setq failed (1+ failed) reason "no_candidate")))))
    (setq sample
          (list (cons "block" name)
                (cons "count" (if count-n count-n 0))
                (cons "status" status)
                (cons "source" src)
                (cons "id" id)
                (cons "std_node" std-id)
                (cons "suggestions" suggestions)
                (cons "candidates" cands)
                (cons "fallback_reason" reason)))
    (setq out (cons sample out)))
  (list (cons "schema" "atlisp.library-samples.v1")
        (cons "summary"
              (list (cons "total" (cdr (assoc "total" audit)))
                    (cons "unique" (cdr (assoc "unique" audit)))
                    (cons "library" lib-refs)
                    (cons "standard_candidate" std-refs)
                    (cons "unknown" unk-refs)
                    (cons "with_recommendation" withrec)
                    (cons "failed" failed)
                    (cons "reuse_rate" (cdr (assoc "reuse_rate" reuse)))))
        (cons "samples" (reverse out))
        (cons "reuse" reuse)))

(defun at-library:--bench-mkdir (path / dir)
  "内部：确保输出文件所在目录存在（单级）。"
  "T / nil"
  "(at-library:--bench-mkdir \"d:/out/a.json\")"
  (setq dir (vl-filename-directory path))
  (if (or (null dir) (= dir ""))
      T
      (if (vl-file-directory-p dir)
          T
          (not (vl-catch-all-error-p (vl-catch-all-apply 'vl-mkdir (list dir)))))))

(defun at-library:--bench-write-json (path data / fp)
  "内部：把 alist 编码为单行 JSON 写入 PATH（UTF-8 优先）。"
  "路径或 nil"
  "(at-library:--bench-write-json \"d:/out/a.json\" data)"
  (cond
    ((or (null path) (not (stringp path)) (= path ""))
     (princ "\nat-library: 输出路径无效。") nil)
    ((not (at-library:--bench-mkdir path))
     (princ (strcat "\nat-library: 无法创建目录: " path)) nil)
    (t
     (setq fp (vl-catch-all-apply 'open (list path "w" "utf8")))
     (if (or (null fp) (vl-catch-all-error-p fp))
         (setq fp (vl-catch-all-apply 'open (list path "w"))))
     (if (or (null fp) (vl-catch-all-error-p fp))
         (progn (princ (strcat "\nat-library: 无法写入 " path)) nil)
         (progn
           (write-line (at-library:--json-encode data) fp)
           (close fp)
           path)))))

(defun at-library:ai-library-samples-export (path / data res)
  "AI 调用入口：导出当前图纸图库样本清单/统计 JSON（atlisp.library-samples.v1）。
PATH 为输出文件路径；成功返回路径，失败/路径无效返回 nil。"
  "字符串或 nil"
  "(at-library:ai-library-samples-export \"d:/out/library-samples.json\")"
  (setq data (at-library:ai-library-samples))
  (setq res (at-library:--bench-write-json path data))
  res)

(defun at-library:ai-reuse-feedback (path / data samples existing line fp
                                     appended skipped unknown rec key found
                                     block cnt status suggestions cands reason
                                     recs)
  "AI 调用入口：把当前图纸的未知/未命中块样本追加沉淀到本地 JSONL 文件（失败可重试）。
PATH 为本地 JSONL 路径（不入公共仓库）；按块名去重。成功返回 alist：
((\"path\" . p) (\"appended\" . n) (\"skipped\" . n) (\"total\" . n))；失败返回 nil。"
  "alist 或 nil"
  "(at-library:ai-reuse-feedback \"d:/tmp/reuse-feedback.jsonl\")"
  (cond
    ((or (null path) (not (stringp path)) (= path ""))
     (princ "\nat-library:ai-reuse-feedback: 路径无效。") nil)
    (t
     (setq data (at-library:ai-library-samples)
           samples (cdr (assoc "samples" data))
           existing nil)
     (if (findfile path)
         (progn
           (setq fp (vl-catch-all-apply 'open (list path "r")))
           (if (and fp (not (vl-catch-all-error-p fp)))
               (progn
                 (while (setq line (read-line fp))
                   (if (and line (/= line "")) (setq existing (cons line existing))))
                 (close fp)))))
     (setq appended 0 skipped 0 unknown 0 recs nil)
     (foreach s samples
       (setq block (cdr (assoc "block" s))
             cnt (cdr (assoc "count" s))
             status (cdr (assoc "status" s))
             suggestions (cdr (assoc "suggestions" s))
             cands (cdr (assoc "candidates" s))
             reason (cdr (assoc "fallback_reason" s)))
       (if (= status "unknown")
           (progn
             (setq unknown (1+ unknown)
                   key (strcat "\"block\":" (at-library:--json-esc block))
                   found nil)
             (foreach line existing
               (if (and (null found) (vl-string-search key line))
                   (setq found T)))
             (if found
                 (setq skipped (1+ skipped))
                 (progn
                   (setq rec (list (cons "schema" "atlisp.library-reuse-feedback.v1")
                                   (cons "block" block)
                                   (cons "count" (if cnt cnt 0))
                                   (cons "status" status)
                                   (cons "suggestions" suggestions)
                                   (cons "candidates" cands)
                                   (cons "fallback_reason" reason)
                                   (cons "source" "at-library:ai-library-samples"))
                         recs (cons rec recs)))))))
     (if recs
         (progn
           (setq recs (reverse recs))
           (if (not (at-library:--bench-mkdir path))
               (progn (princ (strcat "\nat-library:ai-reuse-feedback: 无法创建目录 " path)) nil)
               (progn
                 (setq fp (vl-catch-all-apply 'open (list path "a" "utf8")))
                 (if (or (null fp) (vl-catch-all-error-p fp))
                     (setq fp (vl-catch-all-apply 'open (list path "a"))))
                 (if (or (null fp) (vl-catch-all-error-p fp))
                     (progn (princ (strcat "\nat-library:ai-reuse-feedback: 无法写入 " path)) nil)
                     (progn
                       (foreach rec recs
                         (write-line (at-library:--json-encode rec) fp)
                         (setq appended (1+ appended)))
                       (close fp)
                       (list (cons "path" path)
                             (cons "appended" appended)
                             (cons "skipped" skipped)
                             (cons "total" unknown)))))))
         (list (cons "path" path)
               (cons "appended" 0)
               (cons "skipped" skipped)
               (cons "total" unknown))))))

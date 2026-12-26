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

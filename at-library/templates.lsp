;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @图库 — AI 图框 / 图例 / 明细表模板复用入口（LB-P1-2）
;;
;; 无交互入口，统一返回字符串键 alist，含模板来源/版本与显式降级原因：
;;   (at-library:ai-frame size orient pt opts)      复用图库图框库/自定义图框块
;;   (at-library:ai-legend pt opts)                 调用既有 at-library:legend
;;   (at-library:ai-bom pt opts)                    调用既有 at-library:bom
;;   (at-library:ai-standard-node id pt scale opts) 复用 std-details 标准节点
;;
;; 约定：
;;   - 优先复用图库现有模板/既有函数，不在业务包硬编码块名；
;;   - opts 可指定 ("block" . "自定义块名") 或 ("file" . "模板.dwg")；
;;   - 重复调用只复用块定义（不重复定义/改名），结果记录 block_existed；
;;   - 模板缺失/图库不可用时返回 degraded=T 与 reason，不静默自由生成。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'library:*)

(setq *at-library:template-version* "1.0.0")

(defun at-library:--tpl-str (v)
  "内部：任意值转去空白字符串（nil -> 空串）。"
  "字符串"
  "(at-library:--tpl-str nil)"
  (if (null v)
      ""
      (if (stringp v)
          (vl-string-trim " \t\r\n" v)
          (vl-princ-to-string v))))

(defun at-library:--tpl-opt (opts key default / pair)
  "内部：从字符串键 opts 取值（大小写不敏感），不存在返回 default。"
  "值或 default"
  "(at-library:--tpl-opt '((\"scale\" . 2.0)) \"scale\" 1.0)"
  (setq pair nil)
  (if (listp opts)
      (foreach item opts
        (if (and (null pair) (consp item)
                 (= (strcase (at-library:--tpl-str (car item)))
                    (strcase key)))
            (setq pair item))))
  (if pair (cdr pair) default))

(defun at-library:--tpl-attach (alist key val / out hit k)
  "内部：在字符串键 alist 上设置 key=val（存在则替换，否则前置）。"
  "alist"
  "(at-library:--tpl-attach nil \"kind\" \"frame\")"
  (setq out nil hit nil k (strcase key))
  (foreach pair alist
    (if (and (null hit) (consp pair)
             (= (strcase (at-library:--tpl-str (car pair))) k))
        (progn (setq out (cons (cons key val) out) hit T))
        (setq out (cons pair out))))
  (if hit
      (reverse out)
      (reverse (cons (cons key val) out))))

(defun at-library:--tpl-block-names (/ n out)
  "内部：当前图纸块定义名表（大写）。"
  "字符串表"
  "(at-library:--tpl-block-names)"
  (setq n (tblnext "BLOCK" T))
  (while n
    (if (cdr (assoc 2 n))
        (setq out (cons (strcase (cdr (assoc 2 n))) out)))
    (setq n (tblnext "BLOCK")))
  out)

(defun at-library:--tpl-ents-since (last0 / e out)
  "内部：收集 last0 之后新建的实体（last0=nil 时从首个实体开始）。"
  "ename 表"
  "(at-library:--tpl-ents-since (entlast))"
  (setq e (if last0 (entnext last0) (entnext)))
  (while e
    (setq out (cons e out)
          e (entnext e)))
  (reverse out))

(defun at-library:--tpl-library-version (/ gen idx)
  "内部：在线图库索引版本标识（读索引 generated 时间戳），取不到返回 online-index。"
  "字符串"
  "(at-library:--tpl-library-version)"
  (setq gen nil idx nil)
  (if library:index-file
      (setq idx (vl-catch-all-apply 'library:index-file nil)))
  (if (and idx (not (vl-catch-all-error-p idx)))
      (progn
        (setq gen (vl-catch-all-apply 'library:--generated (list idx)))
        (if (vl-catch-all-error-p gen) (setq gen nil))))
  (if (or (null gen) (not (numberp gen)) (<= gen 0))
      (if (and (boundp '*library:generated*)
               (numberp *library:generated*)
               (> *library:generated* 0))
          (setq gen *library:generated*)
          (setq gen nil)))
  (if gen (strcat "online-index:" (itoa (fix gen))) "online-index"))

(defun at-library:--tpl-base (kind source version degraded reason)
  "内部：构造模板调用结果基础 alist（含来源/版本与降级原因）。"
  "alist"
  "(at-library:--tpl-base \"frame\" \"at-library:frame\" \"1.0.0\" nil \"\")"
  (list (cons "schema" "atlisp.template-result.v1")
        (cons "kind" kind)
        (cons "template_source" source)
        (cons "template_version" version)
        (cons "source" source)
        (cons "version" version)
        (cons "degraded" (if degraded T nil))
        (cons "degraded_reason" (if reason reason ""))
        (cons "reason" (if reason reason ""))))

(defun at-library:--tpl-ensure-std (/ f files ok)
  "内部：按需加载 std-details 标准节点库（不弹窗、不联网）。"
  "T 或 nil"
  "(at-library:--tpl-ensure-std)"
  (if (or (null std:insert) (not (boundp '*std-catalog*)))
      (progn
        (setq files '("std-details.lsp" "std-catalog.lsp"
                      "std-geometry.lsp" "std-meta.lsp"))
        (foreach nm files
          (setq f (cond
                    ((and @:package-path
                          (setq f (vl-catch-all-apply
                                   '@:package-path (list "std-details")))
                          (not (vl-catch-all-error-p f))
                          (setq f (findfile (strcat f nm)))))
                    ((setq f (findfile (strcat "packages/std-details/" nm))))
                    ((and (boundp '@::*prefix*)
                          (setq f (findfile
                                   (strcat @::*prefix*
                                           "packages/std-details/" nm)))))))
          (if f
              (progn
                (setq ok (vl-catch-all-apply 'load (list f)))
                (if (vl-catch-all-error-p ok) (setq ok nil)))))))
  (if (and std:insert (boundp '*std-catalog*)) T nil))

(defun at-library:ai-frame (size orient pt opts
                            / blk file scale rot before last0 res ent blkname
                              existed ents source version reason)
  "AI 调用入口：插入图框模板，返回模板来源/版本与降级信息（无交互）。
size: 图幅 \"A0\"~\"A4\"（传给既有 at-library:frame）；
orient: \"横\"/\"竖\"；pt: 左下角插入点，nil 取 (0 0 0)；
opts: 字符串键 alist，可选：
  block / block-name  使用当前图纸已存在的自定义图框块名（优先于图库）；
  file / template-file 自定义模板 dwg 文件路径；
  scale 缩放（默认 1.0）、rot 旋转角（默认 0.0）。
返回 alist：
  schema/kind/template_source/template_version/source/version/degraded/
  degraded_reason/block/entity/entities/block_existed/duplicate_definition。
自定义块缺失、图库模板缺失或图库不可用时 degraded=T 并给出 reason。"
  "alist"
  "(at-library:ai-frame \"A3\" \"横\" '(0 0 0) nil)"
  "(at-library:ai-frame \"A3\" \"横\" '(0 0 0) '((\"block\" . \"我的图框\")))"
  (setq pt (if pt pt '(0 0 0))
        scale (at-library:--tpl-opt opts "scale" 1.0)
        rot (at-library:--tpl-opt opts "rot"
                                  (at-library:--tpl-opt opts "rotation" 0.0)))
  (if (or (null scale) (not (numberp scale)) (<= scale 0.0))
      (setq scale 1.0))
  (if (or (null rot) (not (numberp rot))) (setq rot 0.0))
  (setq blk (at-library:--tpl-opt
             opts "block"
             (at-library:--tpl-opt
              opts "block-name"
              (at-library:--tpl-opt opts "template-block" nil)))
        file (at-library:--tpl-opt
              opts "file"
              (at-library:--tpl-opt opts "template-file" nil))
        blk (at-library:--tpl-str blk)
        file (at-library:--tpl-str file)
        before (at-library:--tpl-block-names))
  (cond
   ;; 1) 自定义块名：复用当前图纸块定义，不重复定义
   ((/= blk "")
    (if (tblsearch "BLOCK" blk)
        (progn
          (if (null block:insert)
              (vl-catch-all-apply 'require (list 'block:*)))
          (setq last0 (entlast)
                res (vl-catch-all-apply
                     'block:insert (list blk "" pt rot scale)))
          (if (vl-catch-all-error-p res) (setq res nil))
          (if (and res (= 'ename (type res)))
              (progn
                (setq ents (at-library:--tpl-ents-since last0))
                (if (not (member res ents)) (setq ents (cons res ents)))
                (at-library:--tpl-attach
                 (at-library:--tpl-attach
                  (at-library:--tpl-attach
                   (at-library:--tpl-attach
                    (at-library:--tpl-attach
                     (at-library:--tpl-attach
                      (at-library:--tpl-base
                       "frame" "custom-block" "drawing-block" nil "")
                      "block" blk)
                     "entity" res)
                    "entities" ents)
                   "block_existed" T)
                  "reused_definition" T)
                 "duplicate_definition" nil))
              (at-library:--tpl-attach
               (at-library:--tpl-base
                "frame" "custom-block" "drawing-block" T
                "custom-block-insert-failed")
               "block" blk)))
        ;; 自定义块不存在时，若给了模板文件则从文件插入
        (if (and (/= file "") (findfile file))
            (progn
              (if (null at-library:local-insert-file)
                  (vl-catch-all-apply 'require (list 'at-library:*)))
              (setq last0 (entlast)
                    res (vl-catch-all-apply
                         'at-library:local-insert-file
                         (list (findfile file) pt scale rot)))
              (if (vl-catch-all-error-p res) (setq res nil))
              (if (and res (= 'ename (type res)))
                  (progn
                    (setq ents (at-library:--tpl-ents-since last0))
                    (if (not (member res ents))
                        (setq ents (cons res ents)))
                    (at-library:--tpl-attach
                     (at-library:--tpl-attach
                      (at-library:--tpl-attach
                       (at-library:--tpl-attach
                        (at-library:--tpl-attach
                         (at-library:--tpl-base
                          "frame" "custom-file" "file-template" nil "")
                         "block" (vl-filename-base file))
                        "file" (findfile file))
                       "entity" res)
                      "entities" ents)
                     "duplicate_definition" nil))
                  (at-library:--tpl-attach
                   (at-library:--tpl-base
                    "frame" "custom-file" "file-template" T
                    "custom-template-insert-failed")
                   "file" file)))
            (at-library:--tpl-attach
             (at-library:--tpl-attach
              (at-library:--tpl-base
               "frame" "custom-block" "drawing-block" T
               "custom-block-missing")
              "block" blk)
             "file" file))))
   ;; 2) 图库现有图框模板（调用既有 at-library:frame）
   (t
    (if (null at-library:frame)
        (vl-catch-all-apply 'require (list 'at-library:*)))
    (setq last0 (entlast)
          ent nil)
    (if at-library:frame
        (setq res (vl-catch-all-apply
                   'at-library:frame (list size orient pt))))
    (if (vl-catch-all-error-p res) (setq res nil))
    (if res (setq ent res))
    (if (and ent (= 'ename (type ent)))
        (progn
          (setq blkname (vl-catch-all-apply 'entity:getdxf (list ent 2)))
          (if (vl-catch-all-error-p blkname) (setq blkname nil))
          (if (null blkname)
              (setq blkname (vl-catch-all-apply
                             'block:get-effectivename (list ent))))
          (if (vl-catch-all-error-p blkname) (setq blkname nil))
          (setq blkname (at-library:--tpl-str blkname)
                ents (at-library:--tpl-ents-since last0)
                existed (and (/= blkname "")
                             (if (member (strcase blkname) before) T nil))
                source "library:图框库"
                version (at-library:--tpl-library-version))
          (if (not (member ent ents)) (setq ents (cons ent ents)))
          (at-library:--tpl-attach
           (at-library:--tpl-attach
            (at-library:--tpl-attach
             (at-library:--tpl-attach
              (at-library:--tpl-attach
               (at-library:--tpl-attach
                (at-library:--tpl-attach
                 (at-library:--tpl-attach
                  (at-library:--tpl-base
                   "frame" source version nil "")
                  "size" size)
                 "orient" orient)
                "block" blkname)
               "entity" ent)
              "entities" ents)
             "block_existed" (if existed T nil))
            "reused_definition" (if existed T nil))
           "duplicate_definition" nil))
        (progn
          (setq reason "template-missing")
          (at-library:--tpl-attach
           (at-library:--tpl-attach
            (at-library:--tpl-attach
             (at-library:--tpl-attach
              (at-library:--tpl-base
               "frame" "library:图框库"
               (at-library:--tpl-library-version) T reason)
              "size" size)
             "orient" orient)
            "block" nil)
           "entities" nil))))))

(defun at-library:ai-legend (pt opts
                             / last0 res ents names source version count custom)
  "AI 调用入口：生成图例并返回模板来源/版本（无交互）。
pt: 图例左上角点，nil 取 (0 0 0)；
opts: 字符串键 alist，可带 (\"blocks\" . (\"块名\"...)) 指定自定义块名表。
默认调用既有 at-library:legend 扫描当前布局块参照（含自定义块名）；
指定 blocks 时复用图例绘制实现按给定块名生成（同样判定图库块）。
返回 alist：schema/kind/template_source/template_version/source/version/
degraded/degraded_reason/count/items/entities。布局无块参照时 degraded=T。"
  "alist"
  "(at-library:ai-legend '(0 0 0) nil)"
  (setq pt (if pt pt '(0 0 0))
        source "at-library:legend"
        version *at-library:template-version*)
  (if (null at-library:legend)
      (vl-catch-all-apply 'require (list 'at-library:*)))
  (setq custom (at-library:--tpl-opt
                opts "blocks"
                (at-library:--tpl-opt opts "names" nil)))
  (if (and custom (listp custom) (= 0 (length custom)))
      (setq custom nil))
  (if custom
      (setq names custom)
      (progn
        (setq names (vl-catch-all-apply 'at-library:--used-blocks nil))
        (if (vl-catch-all-error-p names) (setq names nil))))
  (setq last0 (entlast)
        res nil)
  (cond
   ((and custom at-library:--legend-render)
    (setq res (vl-catch-all-apply
               'at-library:--legend-render (list pt names))))
   (at-library:legend
    (setq res (vl-catch-all-apply 'at-library:legend (list pt))))
   (T (setq res nil)))
  (if (vl-catch-all-error-p res)
      (progn
        (setq ents (at-library:--tpl-ents-since last0))
        (at-library:--tpl-attach
         (at-library:--tpl-attach
          (at-library:--tpl-attach
           (at-library:--tpl-base
            "legend" source version T "legend-failed")
           "count" 0)
          "items" names)
         "entities" ents))
      (progn
        (setq count (if (numberp res) res 0)
              ents (at-library:--tpl-ents-since last0))
        (at-library:--tpl-attach
         (at-library:--tpl-attach
          (at-library:--tpl-attach
           (if (and (> count 0) ents)
               (at-library:--tpl-base "legend" source version nil "")
               (at-library:--tpl-base
                "legend" source version T
                (if (and (> count 0) (null ents))
                    "legend-no-entity" "no-blocks")))
           "count" count)
          "items" names)
         "entities" ents))))

(defun at-library:ai-bom (pt opts
                          / last0 res ents rows header source version count)
  "AI 调用入口：生成标准件明细表并返回模板来源/版本（无交互）。
pt: 表格左上角点，nil 取 (0 0 0)；opts: 保留字符串键 alist（兼容扩展）。
调用既有 at-library:bom 汇总当前布局块参照（含自定义块名）。
返回 alist：schema/kind/template_source/template_version/source/version/
degraded/degraded_reason/count/rows/headers/entities。布局无块参照时 degraded=T。"
  "alist"
  "(at-library:ai-bom '(0 0 0) nil)"
  (setq pt (if pt pt '(0 0 0))
        source "at-library:bom"
        version *at-library:template-version*
        header '("序号" "名称" "规格" "标准号" "数量"))
  (if (null at-library:bom)
      (vl-catch-all-apply 'require (list 'at-library:*)))
  (setq rows (vl-catch-all-apply 'at-library:--bom-rows nil))
  (if (vl-catch-all-error-p rows) (setq rows nil))
  (setq last0 (entlast)
        res nil)
  (if at-library:--bom-draw
      (setq res (vl-catch-all-apply 'at-library:--bom-draw (list pt))))
  (if (vl-catch-all-error-p res)
      (progn
        (setq ents (at-library:--tpl-ents-since last0))
        (at-library:--tpl-attach
         (at-library:--tpl-attach
          (at-library:--tpl-attach
           (at-library:--tpl-attach
            (at-library:--tpl-base
             "bom" source version T "bom-failed")
            "count" 0)
           "rows" rows)
          "headers" header)
         "entities" ents))
      (progn
        (setq count (if (numberp res) res 0)
              ents (at-library:--tpl-ents-since last0))
        (at-library:--tpl-attach
         (at-library:--tpl-attach
          (at-library:--tpl-attach
           (at-library:--tpl-attach
            (if (and (> count 0) ents)
                (at-library:--tpl-base "bom" source version nil "")
                (at-library:--tpl-base
                 "bom" source version T
                 (if (and (> count 0) (null ents))
                     "bom-no-entity" "no-blocks")))
            "count" count)
           "rows" rows)
          "headers" header)
         "entities" ents))))

(defun at-library:ai-standard-node (id pt scale opts
                                    / last0 res ents row meta source version
                                      name)
  "AI 调用入口：插入标准节点库（std-details）节点并返回模板来源/版本。
id: 标准节点编号（如 \"PAV-TPZ-PED-001\"）；pt: 插入点，nil 取 (0 0 0)；
scale: 比例（默认 1.0）；opts: 保留字符串键 alist。
复用 std-details 的 std:find / std:insert，不重复实现节点几何。
返回 alist：schema/kind/template_source/template_version/source/version/
degraded/degraded_reason/id/name/entities。节点缺失/库不可用时 degraded=T。"
  "alist"
  "(at-library:ai-standard-node \"PAV-TPZ-PED-001\" '(0 0 0) 1.0 nil)"
  (setq id (at-library:--tpl-str id)
        pt (if pt pt '(0 0 0))
        scale (if (and scale (numberp scale) (> scale 0.0)) scale 1.0)
        source "std-details"
        version (if (boundp '*std-version*) (at-library:--tpl-str *std-version*)
                   "0.1.0"))
  (cond
   ((= id "")
    (at-library:--tpl-base
     "standard-node" source version T "template-missing"))
   ((not (at-library:--tpl-ensure-std))
    (at-library:--tpl-attach
     (at-library:--tpl-base
      "standard-node" source version T "std-details-unavailable")
     "id" id))
   (t
    (setq row (vl-catch-all-apply 'std:find (list id)))
    (if (vl-catch-all-error-p row) (setq row nil))
    (if (null row)
        (at-library:--tpl-attach
         (at-library:--tpl-base
          "standard-node" source version T "template-missing")
         "id" id)
        (progn
          (setq meta (vl-catch-all-apply 'std:meta-get (list (car row))))
          (if (or (vl-catch-all-error-p meta) (null meta)) (setq meta nil))
          (if (and meta (at-library:--tpl-str (cdr (assoc "source" meta))) (/= "" (at-library:--tpl-str (cdr (assoc "source" meta)))))
              (setq source (at-library:--tpl-str (cdr (assoc "source" meta)))))
          (if (and meta (at-library:--tpl-str (cdr (assoc "version" meta))) (/= "" (at-library:--tpl-str (cdr (assoc "version" meta)))))
              (setq version (at-library:--tpl-str (cdr (assoc "version" meta)))))
          (setq last0 (entlast)
                res nil)
          (setq res (vl-catch-all-apply
                     'std:insert (list (car row) pt scale)))
          (if (vl-catch-all-error-p res) (setq res nil))
          (setq ents (at-library:--tpl-ents-since last0)
                name (at-library:--tpl-str (cadr row)))
          (if res
              (at-library:--tpl-attach
               (at-library:--tpl-attach
                (at-library:--tpl-attach
                 (at-library:--tpl-attach
                  (at-library:--tpl-base
                   "standard-node" source version nil "")
                  "id" (car row))
                 "name" name)
                "entities" ents)
               "duplicate_definition" nil)
              (at-library:--tpl-attach
               (at-library:--tpl-attach
                (at-library:--tpl-base
                 "standard-node" source version T
                 "template-insert-failed")
                "id" (car row))
               "name" name)))))))

(princ)

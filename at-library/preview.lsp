;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; @图库 (at-library) — 本地文件夹图库：选中即预览
;; 检索 → 选中 → 在当前图临时插入到 LIB-PREVIEW 图层并缩放到包围盒 →
;; Enter 保留 / Esc 或 N 取消（删除预览并恢复调用前的视图）。
;; 复用 local.lsp 的多根索引与插入逻辑；不做 .NET/Web 面板、不做多标签浏览器。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 不在此处 require block:*：local.lsp 已依赖它，且 lib 的 block:* 源码
;; 含顶层示例调用，单独 require 会在部分 CAD 上等待选择、卡住加载。
(require '(entity:*))
(vl-load-com)

(@:add-menu "@图库" "本地图库：选中预览" "(at-library:local-preview)")

;; 预览临时图层名
(if (null *at-library:preview-layer*) (setq *at-library:preview-layer* "LIB-PREVIEW"))
;; 最近一次预览插入前的当前图层（保留预览时可作为回退）
(if (null *at-library:preview-orig-layer*) (setq *at-library:preview-orig-layer* nil))

(defun at-library:preview-layer (/ lyr)
  "预览临时图层名；图层不存在时自动创建（颜色 8）。
   *at-library:preview-layer* 可改图层名，默认 LIB-PREVIEW。"
  "图层名字符串"
  "(at-library:preview-layer) => \"LIB-PREVIEW\""
  (setq lyr (if (= (type *at-library:preview-layer*) 'STR)
                *at-library:preview-layer*
              "LIB-PREVIEW"))
  (if (= lyr "") (setq lyr "LIB-PREVIEW"))
  (if (null (tblsearch "LAYER" lyr))
      (if layer:make
          (layer:make lyr 8 nil nil)
        (entmakex (list '(0 . "LAYER")
                        '(100 . "AcDbSymbolTableRecord")
                        '(100 . "AcDbLayerTableRecord")
                        (cons 2 lyr)
                        '(70 . 0)
                        '(62 . 8)
                        '(6 . "continuous")))))
  lyr)

(defun at-library:preview-box (ref / box)
  "内部：取预览图元的包围盒，返回 (左下角 右上角)，取不到返回 nil。"
  "两点表或 nil"
  "(at-library:preview-box (entlast))"
  (setq box (vl-catch-all-apply 'entity:getbox (list ref 0)))
  (if (or (null box)
          (vl-catch-all-error-p box)
          (/= 2 (length box)))
      nil
    box))

(defun at-library:preview-view-save ()
  "内部：记录当前视图中心与高度，供取消预览时恢复。"
  "(视图中心 视图高度)，失败返回 nil"
  "(at-library:preview-view-save)"
  (list (getvar "VIEWCTR") (getvar "VIEWSIZE")))

(defun at-library:preview-view-restore (view / ctr vs)
  "内部：恢复 at-library:preview-view-save 记录的视图（ZOOM 中心点 + 高度）。"
  "恢复成功返回 T，参数无效返回 nil"
  "(at-library:preview-view-restore (at-library:preview-view-save))"
  (setq ctr (car view))
  (setq vs (cadr view))
  (if (and ctr (numberp vs) (> vs 0.0))
      (progn
        (command "_.ZOOM" "C" ctr vs)
        T)))

(defun at-library:preview-zoom (box ref / p1 p2 w h m)
  "内部：把当前视图缩放到包围盒并留 10% 边距；包围盒退化时缩放到图元。
   box: (左下角 右上角)；ref: 预览图元（包围盒为空时用 ZOOM Object）。"
  "缩放成功返回 T，失败返回 nil"
  "(at-library:preview-zoom (at-library:preview-box (entlast)) (entlast))"
  (cond
   ((and box (= 2 (length box)))
    (setq p1 (car box))
    (setq p2 (cadr box))
    (setq w (abs (- (car p2) (car p1))))
    (setq h (abs (- (cadr p2) (cadr p1))))
    (if (and (> w 0.0) (> h 0.0))
        (progn
          (setq m (* 0.1 (max w h)))
          (setq p1 (list (- (car p1) m) (- (cadr p1) m) 0.0))
          (setq p2 (list (+ (car p2) m) (+ (cadr p2) m) 0.0))
          (command "_.ZOOM" "W" p1 p2)
          T)
      (if ref
          (progn (command "_.ZOOM" "O" ref "") T))))
   (ref
    (command "_.ZOOM" "O" ref "")
    T)))

(defun at-library:preview-print (rows / i)
  "内部：按序号打印预览候选（相对路径 + 来源根目录），返回原列表。"
  "条目列表"
  "(at-library:preview-print (at-library:local-search-multi \"门\" 20 nil))"
  (setq i 0)
  (foreach it rows
    (setq i (1+ i))
    (princ (strcat "\n  " (itoa i) ". " (cdr (assoc "rel" it))
                   "  [来源根目录 " (cdr (assoc "root" it)) "]")))
  (princ (strcat "\n共 " (itoa (length rows)) " 条"))
  rows)

(defun at-library:preview-keep (ref / lyr)
  "把预览图元放回当前图层（Enter 保留路径）。
   当前图层仍是预览图层时，回退到插入前记录的 *at-library:preview-orig-layer*。"
  "保留的图元 ename，ref 无效返回 nil"
  "(at-library:preview-keep (entlast))"
  (if (and ref (entget ref))
      (progn
        (setq lyr (getvar "CLAYER"))
        (if (or (null lyr)
                (= (strcase lyr) (strcase (at-library:preview-layer))))
            (setq lyr (if (= (type *at-library:preview-orig-layer*) 'STR)
                          *at-library:preview-orig-layer*
                        "0")))
        (entity:putdxf ref 8 lyr)
        (princ (strcat "\n已保留，图层: " lyr))
        ref)
    (progn
      (princ "\n预览图元不存在。")
      nil)))

(defun at-library:preview-discard (ref view)
  "删除预览图元并恢复调用前的视图（Esc / N 取消路径）。"
  "删除成功返回 T"
  "(at-library:preview-discard (entlast) (at-library:preview-view-save))"
  (if (and ref (entget ref)) (entdel ref))
  (at-library:preview-view-restore view)
  T)

(defun at-library:ai-local-preview (name pt root scale rot /
                                    file roots rows item ref box orig lyr)
  "AI 调用入口：检索本地图库符号，临时插入到 LIB-PREVIEW 图层并缩放到包围盒。
   name: 关键字或 dwg 全路径；pt: 插入点（缺省原点）；
   root: 根目录，字符串（多个用 ; 分隔）、字符串表，或 nil（用配置
   at-library:local-roots）；scale: 比例（缺省 1）；rot: 旋转角（弧度，缺省 0）。
   多根时取 local-search-multi 排序后的第一条。返回 (图元 ename 包围盒)，
   失败返回 nil 并 princ 原因；插入前的当前图层记在
   *at-library:preview-orig-layer*。"
  "(图元 ename 包围盒) 或 nil"
  "(at-library:ai-local-preview \"门\" '(0 0) nil 1.0 0.0)"
  (setq file (if (and name (= (type name) 'STR) (findfile name))
                 (findfile name)))
  (setq item nil)
  (if (null file)
      (progn
        (setq roots (at-library:local-norm-roots root))
        (if roots
            (setq rows (at-library:local-search-multi name 1 roots)))
        (if rows
            (progn
              (setq item (car rows))
              (setq file (cdr (assoc "file" item)))))))
  (cond
   ((null file)
    (princ (strcat "\nat-library:ai-local-preview 没有匹配: "
                   (if (= (type name) 'STR) name "")))
    nil)
   (t
    (if item
        (princ (strcat "\n来源根目录 " (cdr (assoc "root" item))
                       " | " (cdr (assoc "rel" item)))))
    (setq orig (getvar "CLAYER"))
    (setq ref (at-library:local-insert-file
               file (if pt pt '(0 0 0)) scale rot))
    (cond
     ((null ref)
      (princ (strcat "\nat-library:ai-local-preview 插入失败: " file))
      nil)
     (t
      (setq lyr (at-library:preview-layer))
      (entity:putdxf ref 8 lyr)
      (setq *at-library:preview-orig-layer* orig)
      (setq box (at-library:preview-box ref))
      (at-library:preview-zoom box ref)
      (princ (strcat "\n预览已插入: " (cdr (assoc 2 (entget ref)))
                     "，临时图层 " lyr))
      (list ref box))))))

(defun at-library:local-preview (/ roots kw rows n item pt view ref key done res)
  "本地图库：检索 → 选中 → 临时插入预览 → Enter 保留 / Esc 取消。
   关键字为空时列出全部（最多 20 条），候选显示「相对路径 [来源根目录]」。
   预览图元放在临时图层 LIB-PREVIEW 并缩放到包围盒（留 10% 边距）。
   Enter 或 Y 保留并把图元放回当前层；N 或 Esc 删除预览并恢复调用前的视图。"
  "保留的块参照 ename，取消返回 nil"
  "(at-library:local-preview)"
  (setq roots (at-library:local-roots-list))
  (if (null roots)
      (setq roots (at-library:local-norm-roots (at-library:local-ask-root))))
  (cond
   ((null roots)
    (princ "\n未配置本地图库根目录：请先执行 (at-library:local-set-roots)"))
   (t
    (setq kw (getstring T "\n关键字（空=全部）: "))
    (setq rows (at-library:local-search-multi kw 20 roots))
    (cond
     ((null rows)
      (princ "\n没有匹配的符号。"))
     (t
      (at-library:preview-print rows)
      (setq n (getint "\n选择序号 <取消>: "))
      (cond
       ((or (null n) (< n 1) (> n (length rows)))
        (princ "\n已取消。"))
       (t
        (setq item (nth (1- n) rows))
        (princ (strcat "\n预览: " (cdr (assoc "rel" item))
                       "  [来源根目录 " (cdr (assoc "root" item)) "]"))
        (setq pt (getpoint "\n预览插入点 <回车=视图中心>: "))
        (if (null pt)
            (setq pt (trans (getvar "VIEWCTR") 1 0)))
        (setq view (at-library:preview-view-save))
        (setq ref (at-library:ai-local-preview
                   (cdr (assoc "file" item)) pt nil 1.0 0.0))
        (cond
         ((null ref)
          (princ "\n预览失败。"))
         (t
          (setq done nil)
          (while (null done)
            (setq key (vl-catch-all-apply
                       'getstring
                       (list "\n回车保留 / N 取消 / Esc 取消: ")))
            (cond
             ((vl-catch-all-error-p key) (setq done 'cancel))
             ((/= (type key) 'STR) (setq done 'cancel))
             (t
              (setq key (strcase (vl-string-trim " \t" key)))
              (cond
               ((or (= key "") (= key "Y")) (setq done 'keep))
               ((or (= key "N") (= key "ESC")) (setq done 'cancel))
               (t (princ "\n请输入：回车保留 / N 取消 / Esc 取消"))))))
          (if (eq done 'keep)
              (setq res (at-library:preview-keep ref))
            (at-library:preview-discard ref view))))))))))
  (princ)
  res)

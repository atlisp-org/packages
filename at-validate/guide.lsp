;;; ============================================================
;;; at-validate/guide.lsp — 引导式图审/修复 P1
;;; 把 check-rules 的违规表转成结构化问题项，提供逐条审查、
;;; 无交互定位/高亮、复制问题值、问题汇总表。
;;; 问题项为字符串键 alist：
;;;   index / rule / type / code / entity / ename / layer / handle
;;;   / value / expected / note
;;; 入口：
;;;   at-validate:ai-review-items (rules ss)
;;;   at-validate:ai-locate (item) / ai-locate-entity (ent)
;;;   at-validate:ai-copy-value (item)
;;;   at-validate:ai-review-walk (rules ss) / at-validate:review-walk
;;;   at-validate:ai-review-summary (items) / ai-review-table (items pt)
;;; ============================================================
(vl-load-com)
(if (null string:from-list) (require 'string:*))
(if (null entity:getbox) (require 'entity:*))

(@:add-menus
 '(("图审引导"
    ("逐条审查" "(at-validate:review-walk)")
    ("问题汇总表" "(at-validate:review-table)")
    ("打印问题汇总" "(at-validate:review-summary-show)"))))

;;; ---------------------------------------------------------------
;;; 问题项构造与读取
;;; ---------------------------------------------------------------

(defun at-validate:item-str (item key / v)
  "读取问题项 alist 的字符串值，缺失返回空串。"
  "字符串"
  "(at-validate:item-str item \"code\")"
  (setq v (if item (cdr (assoc key item)) nil))
  (cond ((null v) "")
        ((stringp v) v)
        (t (vl-princ-to-string v))))

(defun at-validate:safe-dxf-str (en code / d v)
  "安全读取图元字符串组码（0/8/5 等），失败返回空串。"
  "字符串"
  "(at-validate:safe-dxf-str (car (entsel)) 8)"
  (setq v nil)
  (if (and en (= (type en) 'ENAME))
      (progn
        (setq d (vl-catch-all-apply 'entget (list en)))
        (if (not (vl-catch-all-error-p d))
            (setq v (cdr (assoc code d))))))
  (cond ((null v) "")
        ((stringp v) v)
        (t (vl-princ-to-string v))))

(defun at-validate:violations-to-items (violations rules
                                        / items v ri r e ename etype
                                          layer handle idx)
  "内部：把违规表 ((ri 代码 ename 实测值 期望值) ...) 转成结构化问题项表。
r 为对应规则 alist，用于取规则类型；规则表缺失时类型为空串。"
  "问题项 alist 表 或 nil"
  "(at-validate:violations-to-items viols rules)"
  (setq items nil idx 0)
  (foreach v violations
    (setq idx (1+ idx)
          ri (car v)
          r (if (and rules (numberp ri) (>= ri 1) (<= ri (length rules)))
                (nth (1- ri) rules)
                nil)
          e (nth 2 v)
          ename (if (and e (= (type e) 'ENAME)) e nil))
    (if ename
        (setq etype (at-validate:safe-dxf-str ename 0)
              layer (at-validate:safe-dxf-str ename 8)
              handle (at-validate:safe-dxf-str ename 5))
      (setq etype "" layer "" handle ""))
    (setq items
          (cons
           (list (cons "index" idx)
                 (cons "rule" ri)
                 (cons "type" (at-validate:rule-value r "type" ""))
                 (cons "code" (if (nth 1 v) (nth 1 v) ""))
                 (cons "entity" etype)
                 (cons "ename" ename)
                 (cons "layer" layer)
                 (cons "handle" handle)
                 (cons "value" (at-validate:fmt (nth 3 v)))
                 (cons "expected" (at-validate:fmt (nth 4 v)))
                 (cons "note" (at-validate:rule-note (nth 1 v))))
           items)))
  (if items (reverse items) nil))

;;; ---------------------------------------------------------------
;;; AI 入口：结构化问题项
;;; ---------------------------------------------------------------

(defun at-validate:ai-review-items (rules ss / eff sset viols res)
  "AI 调用入口：执行图审规则，返回结构化问题项列表（无问题返回 nil）。
rules 为 nil 时读 @validate:rules-file（空则内置规则），可为单条规则 alist；
ss 为选择集/ename/ename 列表/nil（全图）；关系规则类型经 check-rules 自动分发。
问题项为字符串键 alist:
  index(序号) rule(规则号) type(规则类型) code(违规码) entity(图元类型)
  ename layer handle value expected note
示例: (at-validate:ai-review-items nil nil)"
  "问题项 alist 表 或 nil"
  "(at-validate:ai-review-items nil nil)"
  (setq eff (if rules rules (at-validate:rules-load nil)))
  (if (and eff (listp eff) (assoc "type" eff))
      (setq eff (list eff)))
  (if (null eff)
      (progn
        (princ "\nat-validate: 没有可用的图审规则。")
        nil)
    (progn
      (setq sset (if ss ss (ssget "_X")))
      (setq viols (vl-catch-all-apply
                   'at-validate:check-rules (list eff sset)))
      (cond
        ((vl-catch-all-error-p viols)
         (princ (strcat "\nat-validate: 图审执行出错: "
                        (vl-catch-all-error-message viols)))
         nil)
        ((null viols) nil)
        (t
         (setq res (at-validate:violations-to-items viols eff))
         (if res res nil))))))

;;; ---------------------------------------------------------------
;;; 定位 / 高亮 / 复制
;;; ---------------------------------------------------------------

(defun at-validate:entity-box (ent / box p1 p3 obj res)
  "内部：取图元包围盒 ((min) (max))，失败返回 nil。"
  "点对表 或 nil"
  "(at-validate:entity-box (car (entsel)))"
  (setq box nil)
  (if (and ent (= (type ent) 'ENAME))
      (progn
        (setq box (vl-catch-all-apply 'entity:getbox (list ent 0.0)))
        (if (and (not (vl-catch-all-error-p box))
                 (listp box) (car box) (cadr box))
            nil
          (setq box nil))
        (if (null box)
            (progn
              (setq obj (vl-catch-all-apply 'vlax-ename->vla-object (list ent)))
              (if (and obj (not (vl-catch-all-error-p obj)))
                  (progn
                    (setq res (vl-catch-all-apply
                               (function
                                 (lambda () (vla-getboundingbox obj 'p1 'p3)))
                               nil))
                    (if (and (not (vl-catch-all-error-p res)) p1 p3)
                        (setq box (list p1 p3)))))))))
  box)

(defun at-validate:ai-highlight-entity (ent)
  "AI 入口：无交互高亮图元（redraw 3 + HIGHLIGHT=1），成功返回 ent，失败 nil。"
  "ename 或 nil"
  "(at-validate:ai-highlight-entity (car (entsel)))"
  (if (and ent (= (type ent) 'ENAME)
           (not (vl-catch-all-error-p
                 (vl-catch-all-apply 'entget (list ent)))))
      (progn
        (vl-catch-all-apply 'setvar (list "HIGHLIGHT" 1))
        (vl-catch-all-apply 'redraw (list ent 3))
        ent)
    nil))

(defun at-validate:ai-locate-entity (ent / box pmin pmax app res)
  "AI 入口：无交互定位图元（高亮 + 缩放视图），返回包围盒 ((min) (max))，失败 nil。
ent 为 ename；nil 或非图元返回 nil。"
  "点对表 或 nil"
  "(at-validate:ai-locate-entity (car (entsel)))"
  (if (or (null ent) (/= (type ent) 'ENAME))
      nil
    (progn
      (setq box (at-validate:entity-box ent))
      (at-validate:ai-highlight-entity ent)
      (if box
          (progn
            (setq pmin (car box) pmax (cadr box))
            (setq app (vl-catch-all-apply 'vlax-get-acad-object nil))
            (if (not (vl-catch-all-error-p app))
                (progn
                  (setq res (vl-catch-all-apply
                             'vla-ZoomWindow
                             (list app (vlax-3d-point pmin)
                                   (vlax-3d-point pmax))))
                  (if (vl-catch-all-error-p res)
                      (vl-catch-all-apply
                       'command
                       (list "_.ZOOM" "_O" ent "")))))
            box)
        (progn
          (vl-catch-all-apply
           'command (list "_.ZOOM" "_O" ent ""))
          nil)))))

(defun at-validate:ai-locate (item / ent)
  "AI 入口：按问题项定位图元（高亮并缩放），返回包围盒，失败 nil。
item 为 ai-review-items 的问题项 alist（读取 \"ename\"），也可直接传 ename。"
  "点对表 或 nil"
  "(at-validate:ai-locate (car (at-validate:ai-review-items nil nil)))"
  (if (null item)
      nil
    (if (= (type item) 'ENAME)
        (at-validate:ai-locate-entity item)
      (progn
        (setq ent (cdr (assoc "ename" item)))
        (if (and ent (= (type ent) 'ENAME))
            (at-validate:ai-locate-entity ent)
          (progn
            (princ "\nat-validate: 问题项没有可定位的图元。")
            nil))))))

(defun at-validate:ai-copy-value (item / ent box pmin pmax cx cy pos str res
                                   code val handle layer)
  "AI 入口：把问题项的值/位置/句柄复制到剪贴板，成功返回复制文本，失败 nil。
item 为问题项 alist；缺少剪贴板库或调用失败时 princ 提示并返回 nil。"
  "字符串 或 nil"
  "(at-validate:ai-copy-value (car (at-validate:ai-review-items nil nil)))"
  (if (null item)
      nil
    (progn
      (setq code (at-validate:item-str item "code")
            val (at-validate:item-str item "value")
            handle (at-validate:item-str item "handle")
            layer (at-validate:item-str item "layer")
            ent (cdr (assoc "ename" item))
            pos "")
      (if (and ent (= (type ent) 'ENAME))
          (progn
            (setq box (at-validate:entity-box ent))
            (if box
                (progn
                  (setq pmin (car box)
                        pmax (cadr box)
                        cx (/ (+ (car pmin) (car pmax)) 2.0)
                        cy (/ (+ (cadr pmin) (cadr pmax)) 2.0)
                        pos (strcat "(" (rtos cx 2 2) "," (rtos cy 2 2) ")"))))))
      (setq str (strcat "代码=" (if (= code "") "-" code)
                        " 值=" (if (= val "") "-" val)
                        " 期望=" (if (= (at-validate:item-str item "expected") "")
                                     "-"
                                   (at-validate:item-str item "expected"))
                        " 句柄=" (if (= handle "") "-" handle)
                        " 图层=" (if (= layer "") "-" layer)
                        " 位置=" (if (= pos "") "-" pos)))
      (if (null clipboard:setdata)
          (vl-catch-all-apply 'require (list 'clipboard:*)))
      (if clipboard:setdata
          (progn
            (setq res (vl-catch-all-apply 'clipboard:setdata (list str)))
            (if (vl-catch-all-error-p res)
                (progn
                  (princ (strcat "\nat-validate: 剪贴板写入失败: "
                                 (vl-catch-all-error-message res)))
                  nil)
              str))
        (progn
          (princ "\nat-validate: 剪贴板库不可用，无法复制。")
          nil)))))

;;; ---------------------------------------------------------------
;;; 逐条审查
;;; ---------------------------------------------------------------

(defun at-validate:review-show (item idx total)
  "内部：打印当前问题项（序号/代码/图层/值/期望）。"
  "nil"
  "(at-validate:review-show item 1 3)"
  (princ (strcat "\n=== 图审引导 " (itoa idx) "/" (itoa total) " ==="))
  (princ (strcat "\n  代码: " (at-validate:item-str item "code")
                 "  " (at-validate:item-str item "note")))
  (princ (strcat "\n  规则: #" (at-validate:item-str item "rule")
                 " " (at-validate:item-str item "type")
                 "  图元: " (at-validate:item-str item "entity")
                 "  图层: " (at-validate:item-str item "layer")
                 "  句柄: " (at-validate:item-str item "handle")))
  (princ (strcat "\n  值: " (at-validate:item-str item "value")
                 "  期望: " (at-validate:item-str item "expected")))
  (princ))

(defun at-validate:ai-review-walk (rules ss / items n i cur raw key done)
  "AI 交互入口：逐条审查问题项（命令行键盘输入，不弹模态框）。
rules/ss 同 at-validate:ai-review-items；按键:
  N(回车) 下一条 / P 上一条 / Z 定位缩放 / H 高亮 / C 复制值 / Q 退出
返回退出时的问题项列表（无问题返回 nil）。"
  "问题项 alist 表 或 nil"
  "(at-validate:ai-review-walk nil nil)"
  (setq items (at-validate:ai-review-items rules ss))
  (if (null items)
      (progn
        (princ "\nat-validate: 未发现问题项。")
        nil)
    (progn
      (setq n (length items) i 0 done nil)
      (while (not done)
        (setq cur (nth i items))
        (at-validate:review-show cur (1+ i) n)
        (setq raw (getstring
                   "\n[N]下一条 [P]上一条 [Z]定位 [H]高亮 [C]复制 [Q]退出 <N>: "))
        (if (null raw)
            (setq done T)
          (progn
            (setq key (strcase (vl-string-trim " \t" raw)))
            (cond
              ((= key "Q") (setq done T))
              ((= key "P")
               (if (> i 0)
                   (setq i (1- i))
                 (princ "\nat-validate: 已是第一条。")))
              ((= key "Z")
               (if (at-validate:ai-locate cur)
                   (princ "\nat-validate: 已定位。")
                 (princ "\nat-validate: 该问题项无可定位图元。")))
              ((= key "H")
               (if (at-validate:ai-highlight-item cur)
                   (princ "\nat-validate: 已高亮。")
                 (princ "\nat-validate: 未高亮（无可定位图元）。")))
              ((= key "C")
               (if (at-validate:ai-copy-value cur)
                   (princ "\nat-validate: 已复制到剪贴板。")
                 (princ "\nat-validate: 复制失败（剪贴板不可用）。")))
              ((or (= key "N") (= key ""))
               (if (< (1+ i) n)
                   (setq i (1+ i))
                 (princ "\nat-validate: 已是最后一条，按 Q 退出。")))
              (T
               (princ "\nat-validate: 无效输入，请输入 N/P/Z/H/C/Q。"))))))
      (if items items nil))))

(defun at-validate:ai-highlight-item (item / ent)
  "AI 入口：高亮问题项对应图元（不缩放），成功返回 ename，失败 nil。"
  "ename 或 nil"
  "(at-validate:ai-highlight-item (car (at-validate:ai-review-items nil nil)))"
  (if (null item)
      nil
    (if (= (type item) 'ENAME)
        (at-validate:ai-highlight-entity item)
      (progn
        (setq ent (cdr (assoc "ename" item)))
        (if (and ent (= (type ent) 'ENAME))
            (at-validate:ai-highlight-entity ent)
          nil)))))

(defun at-validate:review-walk ()
  "交互命令：逐条审查问题项（规则取配置/内置，范围全图）。"
  "问题项 alist 表 或 nil"
  "(at-validate:review-walk)"
  (at-validate:ai-review-walk nil nil))

;;; ---------------------------------------------------------------
;;; 汇总与汇总表
;;; ---------------------------------------------------------------

(defun at-validate:ai-review-summary (items / rows it code rule hit)
  "AI 入口：按违规代码/规则分组统计，返回行 alist 表。
每行为 ((\"code\" . 代码) (\"rule\" . 规则号) (\"count\" . 条数) (\"note\" . 说明))；
items 为 ai-review-items 的结果，空返回 nil。"
  "行 alist 表 或 nil"
  "(at-validate:ai-review-summary (at-validate:ai-review-items nil nil))"
  (setq rows nil)
  (foreach it items
    (setq code (at-validate:item-str it "code")
          rule (at-validate:item-str it "rule")
          hit nil)
    (foreach r rows
      (if (and (null hit)
               (= (at-validate:item-str r "code") code)
               (= (at-validate:item-str r "rule") rule))
          (setq hit r)))
    (if hit
        (setq rows
              (subst (list (cons "code" code)
                           (cons "rule" rule)
                           (cons "count" (1+ (cdr (assoc "count" hit))))
                           (cons "note" (at-validate:item-str hit "note")))
                     hit rows))
      (setq rows
            (append rows
                    (list (list (cons "code" code)
                                (cons "rule" rule)
                                (cons "count" 1)
                                (cons "note" (at-validate:item-str it "note"))))))))
  (if rows rows nil))

(defun at-validate:review-summary-show (/ items sums)
  "交互命令：检查全图并打印按代码/规则分组的汇总。"
  "汇总表 或 nil"
  "(at-validate:review-summary-show)"
  (setq items (at-validate:ai-review-items nil nil))
  (if (null items)
      (progn (princ "\nat-validate: 未发现问题项。") nil)
    (progn
      (setq sums (at-validate:ai-review-summary items))
      (princ (strcat "\n=== 图审问题汇总（共 " (itoa (length items)) " 条）==="))
      (foreach row sums
        (princ (strcat "\n  代码 " (at-validate:item-str row "code")
                       " 规则#" (at-validate:item-str row "rule")
                       " ×" (at-validate:item-str row "count")
                       "  " (at-validate:item-str row "note"))))
      (princ)
      sums)))

(defun at-validate:ai-review-table (items pt / headers data it i title
                                    res)
  "AI 入口：把问题项输出为 CAD 表格（优先 at-stat:make-table，其次 table:make）。
items 为 ai-review-items 的结果；pt 为插入点（nil 用 (0 0 0)）；
返回表格 ename 或图元表，失败返回 nil。"
  "表格 ename/图元表 或 nil"
  "(at-validate:ai-review-table (at-validate:ai-review-items nil nil) '(0 0 0))"
  (if (null items)
      (progn
        (princ "\nat-validate: 没有可输出表格的问题项。")
        nil)
    (progn
      (setq headers (list "序号" "规则" "代码" "图元" "图层" "句柄"
                          "实测值" "期望值" "说明")
            data nil
            i 0
            title "图审问题汇总"
            pt (if pt pt '(0 0 0)))
      (foreach it items
        (setq i (1+ i))
        (setq data
              (cons (list (itoa i)
                          (at-validate:item-str it "rule")
                          (at-validate:item-str it "code")
                          (at-validate:item-str it "entity")
                          (at-validate:item-str it "layer")
                          (at-validate:item-str it "handle")
                          (at-validate:item-str it "value")
                          (at-validate:item-str it "expected")
                          (at-validate:item-str it "note"))
                    data)))
      (setq data (reverse data))
      (if (null at-stat:make-table)
          (vl-catch-all-apply 'require (list 'at-stat:*)))
      (setq res (if at-stat:make-table
                    (vl-catch-all-apply
                     'at-stat:make-table
                     (list title headers data pt))
                  nil))
      (if (and res (not (vl-catch-all-error-p res)) res)
          res
        (progn
          (if (null table:make)
              (vl-catch-all-apply 'require (list 'table:*)))
          (setq res (if table:make
                        (vl-catch-all-apply
                         'table:make
                         (list pt title headers data))
                      nil))
          (if (and res (not (vl-catch-all-error-p res)) res)
              res
            (progn
              (princ "\nat-validate: 表格绘制失败（at-stat/table 不可用）。")
              nil)))))))

(defun at-validate:review-table (/ items pt)
  "交互命令：检查全图，选插入点后输出问题汇总表。"
  "表格 ename/图元表 或 nil"
  "(at-validate:review-table)"
  (setq items (at-validate:ai-review-items nil nil))
  (if (null items)
      (progn (princ "\nat-validate: 未发现问题项，未输出表格。") nil)
    (progn
      (setq pt (getpoint "\n问题汇总表插入点（左上角）："))
      (if (null pt)
          (progn (princ "\nat-validate: 已取消。") nil)
        (at-validate:ai-review-table items pt)))))

(princ)

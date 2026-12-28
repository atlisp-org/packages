;;; ============================================================
;;; at-block/group.lsp — 组管理（复现 SLdesign `slmakgroup` / `sl-renamgroup` / `delgps`）
;;; AI 入口：@block:ai-group-make / ai-group-rename / ai-group-delete / ai-group-list
;;; 命令：C:SLMAKGROUP / C:SL-RENAMGROUP
;;; ============================================================
(vl-load-com)
(if (null entity:make-line) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menus
 '((_ "Block Operations")
    ((_ "Create group") "(@block:group-make)")
    ((_ "Rename group") "(@block:group-rename)")
    ((_ "Delete group") "(@block:group-delete)")
    ((_ "List groups") "(@block:group-list)")))

;;; ---------------------------------------------------------------
;;; 内部
;;; ---------------------------------------------------------------

(defun @block:doc (/)
  "内部：当前文档对象。"
  "VLA 对象"
  "(@block:doc)"
  (vla-get-ActiveDocument (vlax-get-acad-object)))

(defun @block:groups (/)
  "内部：文档的 Groups 集合。"
  "VLA 集合"
  "(@block:groups)"
  (vla-get-Groups (@block:doc)))

(defun @block:group-obj (name / grp)
  "内部：按名称取组对象，不存在返回 nil。"
  "VLA 组对象或 nil"
  "(@block:group-obj \"GROUP1\")"
  (setq grp (vl-catch-all-apply 'vla-Item (list (@block:groups) name)))
  (if (vl-catch-all-error-p grp) nil grp))

(defun @block:names-taken-p (name)
  "内部：组名是否已存在。"
  "T 或 nil"
  "(@block:names-taken-p \"GROUP1\")"
  (@block:group-obj name))

(defun @block:free-name (name / base i nm)
  "内部：若组名已存在，自动追加 -1/-2… 返回可用名。"
  "字符串"
  "(@block:free-name \"GROUP1\")"
  (setq base (if (and name (/= name "")) name "GROUP")
        nm base
        i 1)
  (while (and (@block:names-taken-p nm) (< i 500))
    (setq nm (strcat base "-" (itoa i))
          i (1+ i)))
  nm)

(defun @block:ents->array (ents / arr i)
  "内部：图元列表转 COM 安全数组（对象型）。"
  "safearray"
  "(@block:ents->array (pickset:to-list (ssget)))"
  (setq ents (if (eq 'pickset (type ents)) (pickset:to-list ents) ents))
  (setq arr (vlax-make-safearray vlax-vbObject (cons 0 (1- (length ents))))
        i 0)
  (foreach e ents
    (vlax-safearray-put-element arr i (vlax-ename->vla-object e))
    (setq i (1+ i)))
  arr)

;;; ---------------------------------------------------------------
;;; AI 入口
;;; ---------------------------------------------------------------

(defun @block:ai-group-make (ents name / nm grp arr)
  "AI 入口：把图元建成一个组，返回组名（重名自动加 -1/-2 后缀）。
  ents: 图元或选择集；name: 组名（nil/空串用 \"GROUP\"）。
  示例: (@block:ai-group-make (ssget) \"门窗组\")"
  "字符串或 nil"
  "(@block:ai-group-make (ssget) \"G1\")"
  (setq ents (if (eq 'pickset (type ents)) (pickset:to-list ents) ents))
  (cond
    ((or (null ents) (< (length ents) 1))
     (princ "@block: 建组 - 未选择图元") nil)
    (t
     (setq nm (@block:free-name name))
     (setq grp (vl-catch-all-apply 'vla-Add (list (@block:groups) nm)))
     (cond
       ((vl-catch-all-error-p grp)
        (princ (strcat "@block: 建组失败 " (vl-catch-all-error-message grp)))
        nil)
       (t
        (setq arr (@block:ents->array ents))
        (setq arr (vl-catch-all-apply 'vla-AppendItems (list grp arr)))
        (if (vl-catch-all-error-p arr)
            (progn
              (vl-catch-all-apply 'vla-Delete (list grp))
              (princ "@block: 建组失败（图元无法加入组）")
              nil)
            nm))))))

(defun @block:ai-group-rename (old new / grp nm)
  "AI 入口：组改名，返回新组名；组不存在或新名冲突返回 nil。
  old: 原组名；new: 新组名。
  示例: (@block:ai-group-rename \"G1\" \"门窗\")"
  "字符串或 nil"
  "(@block:ai-group-rename \"G1\" \"G2\")"
  (cond
    ((or (null old) (null new) (= new ""))
     (princ "@block: 组改名 - 需要新旧组名") nil)
    ((null (setq grp (@block:group-obj old)))
     (princ (strcat "@block: 组改名 - 找不到组 " old)) nil)
    ((and (/= old new) (@block:names-taken-p new))
     (princ (strcat "@block: 组改名 - 新组名已存在 " new)) nil)
    (t
     (setq nm (vl-catch-all-apply 'vla-put-Name (list grp new)))
     (if (vl-catch-all-error-p nm)
         (progn (princ "@block: 组改名失败") nil)
         new))))

(defun @block:ai-group-delete (name / grp res)
  "AI 入口：删除组（组内图元保留），返回 T；组不存在返回 nil。
  name: 组名。
  示例: (@block:ai-group-delete \"G1\")"
  "T 或 nil"
  "(@block:ai-group-delete \"G1\")"
  (cond
    ((null name) (princ "@block: 删组 - 需要组名") nil)
    ((null (setq grp (@block:group-obj name))) nil)
    (t
     (setq res (vl-catch-all-apply 'vla-Delete (list grp)))
     (if (vl-catch-all-error-p res)
         (progn (princ "@block: 删组失败") nil)
         t))))

(defun @block:ai-group-list (/ grps n i res nm cnt)
  "AI 入口：列出图中的组，返回 ((\"组名\" . 图元数) ...)。
  示例: (@block:ai-group-list)"
  "点对表或 nil"
  "(@block:ai-group-list)"
  (setq grps (@block:groups)
        n (vla-get-Count grps)
        i 0
        res nil)
  (while (< i n)
    (setq nm (vl-catch-all-apply 'vla-Item (list grps i)))
    (if (not (vl-catch-all-error-p nm))
        (progn
          (setq cnt (vl-catch-all-apply 'vla-get-Count (list nm)))
          (if (vl-catch-all-error-p cnt) (setq cnt nil))
          (setq res (cons (cons (vla-get-Name nm) (if cnt cnt 0)) res))))
    (setq i (1+ i)))
  res)

;;; ---------------------------------------------------------------
;;; 交互入口
;;; ---------------------------------------------------------------

(defun @block:group-make (/ ss nm)
  "交互入口：选图元后输入组名建组。"
  "字符串或 nil"
  "(@block:group-make)"
  (if (setq ss (ssget))
      (progn
        (setq nm (getstring T "\n组名 <GROUP>: "))
        (@block:ai-group-make ss nm))))

(defun @block:group-rename (/ old new)
  "交互入口：输入原组名与新组名。"
  "字符串或 nil"
  "(@block:group-rename)"
  (setq old (getstring T "\n原组名: "))
  (if (/= old "")
      (progn
        (setq new (getstring T "\n新组名: "))
        (@block:ai-group-rename old new))))

(defun @block:group-delete (/ nm)
  "交互入口：输入组名删除组。"
  "T 或 nil"
  "(@block:group-delete)"
  (setq nm (getstring T "\n要删除的组名: "))
  (if (/= nm "") (@block:ai-group-delete nm)))

(defun @block:group-list (/ lst)
  "交互入口：列出所有组。"
  "点对表或 nil"
  "(@block:group-list)"
  (setq lst (@block:ai-group-list))
  (if lst
      (foreach x lst
        (princ (strcat "\n" (car x) "  (" (itoa (cdr x)) " 个图元)")))
      (princ "\n图中没有组。"))
  lst)

(defun c:slmakgroup () "命令入口：建组。" (@block:group-make) (princ))
(defun c:sl-renamgroup () "命令入口：组改名。" (@block:group-rename) (princ))

(princ)

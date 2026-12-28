;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-layout/layout-dcl.lsp — 通用 DCL 参数对话框
;; 为交互入口提供轻量表单对话框（edit_box / popup_list / toggle），
;; 对话框不可用或取消时返回 nil / cancel，由调用方回退命令行提示。
;; 不改变任何 AI 入口的行为。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun @layout:dcl-esc (s / res i n ch)
  "转义 DCL 字符串中的反斜杠与双引号。"
  "字符串"
  "示例: (@layout:dcl-esc \"A\\\"B\")"
  (setq res "" i 1 n (strlen s))
  (while (<= i n)
    (setq ch (substr s i 1))
    (cond
      ((= ch "\\") (setq res (strcat res "\\\\")))
      ((= ch "\"") (setq res (strcat res "\\\"")))
      (t (setq res (strcat res ch))))
    (setq i (1+ i)))
  res)

(defun @layout:dcl-lines (title fields / lines spec ptype key label
                                  default items width)
  "生成单表单对话框的 DCL 文本行表。
fields 每项为:
  (\"edit\"  key label default [width])
  (\"popup\" key label items [index])
  (\"toggle\" key label default)
返回 DCL 行字符串列表。"
  "字符串列表"
  "(@layout:dcl-lines \"标题\" '((\"edit\" \"a\" \"名称\" \"默认\")))"
  (setq lines
        (list "atlisp_layout_form : dialog {"
              (strcat "  label = \"" (@layout:dcl-esc title) "\";")
              "  : column {"))
  (foreach spec fields
    (setq ptype (car spec)
          key (cadr spec)
          label (caddr spec))
    (cond
      ((= ptype "edit")
       (setq default (if (and (cadddr spec) (stringp (cadddr spec)))
                         (cadddr spec)
                         "")
             width (if (and (nth 4 spec) (numberp (nth 4 spec)))
                       (fix (nth 4 spec))
                       24))
       (setq lines
             (append lines
                     (list (strcat "    : edit_box { key = \""
                                   (@layout:dcl-esc key)
                                   "\"; label = \""
                                   (@layout:dcl-esc label)
                                   "\"; edit_width = " (itoa width)
                                   "; value = \""
                                   (@layout:dcl-esc default) "\"; }")))))
      ((= ptype "popup")
       (setq items (cadddr spec))
       (setq lines
             (append lines
                     (list (strcat "    : popup_list { key = \""
                                   (@layout:dcl-esc key)
                                   "\"; label = \""
                                   (@layout:dcl-esc label)
                                   "\"; edit_width = 26; }")))))
      ((= ptype "toggle")
       (setq default (if (cadddr spec) "1" "0"))
       (setq lines
             (append lines
                     (list (strcat "    : toggle { key = \""
                                   (@layout:dcl-esc key)
                                   "\"; label = \""
                                   (@layout:dcl-esc label)
                                   "\"; value = \"" default "\"; }")))))
      (t nil)))
  (append lines (list "  }" "  ok_cancel;" "}")))

(setq *layout:dcl-fields* nil)
(setq *layout:dcl-last* nil)

(defun @layout:dcl-read-fields (/ res spec key val items ptype)
  "在对话框仍打开时读取 *layout:dcl-fields* 指定字段的值。"
  "关联表"
  "(@layout:dcl-read-fields)"
  (setq res nil)
  (foreach spec *layout:dcl-fields*
    (setq ptype (car spec)
          key (cadr spec)
          val (vl-catch-all-apply 'get_tile (list key)))
    (if (or (vl-catch-all-error-p val) (null val))
        (setq val ""))
    (cond
      ((= ptype "edit")
       (setq res (cons (cons key val) res)))
      ((= ptype "popup")
       (setq items (cadddr spec))
       (setq res
             (cons (cons key
                         (if (and (stringp val) (/= "" val))
                             (nth (atoi val) items)
                             nil))
                   res)))
      ((= ptype "toggle")
       (setq res (cons (cons key (= val "1")) res)))
      (t nil)))
  (reverse res))

(defun @layout:dcl-form (title fields / tmp fp id ok close res spec key
                                val items ptype n)
  "显示参数对话框，成功返回 ((\"key\" . value) ...) 关联表。
edit 返回字符串；popup 返回选中项字符串；toggle 返回 T/nil。
用户取消返回符号 cancel；当前 CAD 不支持/无法加载 DCL 时返回 nil，
调用方可据此回退到命令行 getstring/getint 提示。"
  "关联表 / cancel / nil"
  "(@layout:dcl-form \"参数\" '((\"edit\" \"scale\" \"比例\" \"100\")))"
  (setq tmp (vl-filename-mktemp "atlisp-layout" nil ".dcl"))
  (setq fp (open tmp "w"))
  (if (null fp)
      nil
      (progn
        (foreach line (@layout:dcl-lines title fields)
          (write-line line fp))
        (close fp)
        (setq id (vl-catch-all-apply 'load_dialog (list tmp)))
        (if (or (vl-catch-all-error-p id) (null id) (<= id 0))
            (progn (vl-file-delete tmp) nil)
            (progn
              (setq ok (vl-catch-all-apply 'new_dialog
                                           (list "atlisp_layout_form" id)))
              (if (or (vl-catch-all-error-p ok) (not ok))
                  (progn
                    (unload_dialog id)
                    (vl-file-delete tmp)
                    nil)
                  (progn
                    (foreach spec fields
                      (setq ptype (car spec)
                            key (cadr spec))
                      (cond
                        ((= ptype "edit")
                         (set_tile key
                                   (if (and (nth 3 spec)
                                            (stringp (nth 3 spec)))
                                       (nth 3 spec)
                                       "")))
                        ((= ptype "popup")
                         (setq items (cadddr spec)
                               n (if (and (nth 4 spec)
                                           (numberp (nth 4 spec)))
                                     (fix (nth 4 spec))
                                     0))
                         (if (< n 0) (setq n 0))
                         (if (>= n (length items)) (setq n 0))
                         (start_list key)
                         (foreach x items (add_list x))
                         (end_list)
                         (set_tile key (itoa n)))
                        ((= ptype "toggle")
                         (set_tile key (if (cadddr spec) "1" "0")))
                        (t nil)))
                    (setq *layout:dcl-fields* fields
                          *layout:dcl-last* nil)
                    (action_tile
                     "accept"
                     (strcat "(setq *layout:dcl-last* "
                             "(@layout:dcl-read-fields)) (done_dialog 1)"))
                    (setq close (vl-catch-all-apply 'start_dialog nil))
                    (if (and (not (vl-catch-all-error-p close)) (= close 1))
                        (setq res *layout:dcl-last*)
                        (setq res 'cancel))
                    (unload_dialog id)
                    (vl-file-delete tmp)
                    res)))))))

(defun @layout:dcl-get (res key)
  "从 @layout:dcl-form 的返回值取字段值。"
  "字段值 / nil"
  "(@layout:dcl-get '((\"scale\" . \"100\")) \"scale\")"
  (if (listp res)
      (cdr (assoc key res))
      nil))

(defun @layout:dcl-str (res key default / v)
  "从对话框结果取字符串，空串时返回 default。"
  "字符串"
  "(@layout:dcl-str '((\"name\" . \"\")) \"name\" \"局部图\")"
  (setq v (@layout:dcl-get res key))
  (if (and (stringp v) (/= "" (vl-string-trim " \t\r\n" v)))
      (vl-string-trim " \t\r\n" v)
      default))

(defun @layout:dcl-num (res key default / v)
  "从对话框结果取实数，空串或无效时返回 default。"
  "实数"
  "(@layout:dcl-num '((\"scale\" . \"\")) \"scale\" 100.0)"
  (setq v (@layout:dcl-get res key))
  (if (and (stringp v) (/= "" (vl-string-trim " \t\r\n" v)))
      (setq v (atof v))
      (setq v nil))
  (if (and (numberp v) (> v 0.0)) v default))

(defun @layout:dcl-int (res key default / v)
  "从对话框结果取整数，空串或无效时返回 default。"
  "整数"
  "(@layout:dcl-int '((\"n\" . \"4\")) \"n\" 2)"
  (setq v (@layout:dcl-str res key ""))
  (if (/= v "")
      (setq v (atoi v))
      (setq v nil))
  (if (numberp v) v default))

(princ)

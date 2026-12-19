;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-session/file-search.lsp — 多根目录文件查找与按类型打开
;; 借鉴 CZWJ.VLX 的“查找文件”对话框，改为配置驱动 + lib 通用函数：
;;   file:search / system:open-file
;; AI 入口统一 at-session:ai-*，无交互、失败返回 nil。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null file:search) (require 'file:*))
(if (null system:open-file) (require 'system:*))
(if (null string:split) (require 'string:*))

(@:add-menus
 '(("文件工具2"
    ("查找文件" "(at-session:search-files-ui)"))))

(if (null *at-session-search-results*) (setq *at-session-search-results* nil))
(if (null *at-session-search-last-open*) (setq *at-session-search-last-open* 0))

;; ============ 搜索根目录 ============

(defun @session:norm-root (d / s)
  "内部：规范化目录字符串（去空白和末尾 / 或 \\）；非字符串返回 nil。"
  "目录字符串或 nil"
  "(@session:norm-root \"D:/dwg/\") => \"D:/dwg\""
  (if (eq 'str (type d))
      (progn
        (setq s (vl-string-trim " \t\r\n" d))
        (while (and (> (strlen s) 0)
                    (member (last (vl-string->list s)) '(47 92)))
          (setq s (substr s 1 (1- (strlen s)))))
        (if (= s "") nil s))
      nil))

(defun at-session:search-roots (/ raw lst out seen d)
  "返回文件搜索根目录表：配置项 at-session:search-roots（分号分隔或表）
+ 当前图纸目录 DWGPREFIX，去重并过滤不存在的目录。
配置示例: (@:set-config 'at-session:search-roots \"D:/dwg;D:/lib\")"
  "目录字符串表"
  "(at-session:search-roots)"
  (if (null string:split) (require 'string:*))
  (setq raw (@:get-config 'at-session:search-roots)
        lst (if (null raw)
                nil
                (if (eq 'str (type raw))
                    (string:split raw ";")
                    (if (listp raw) raw nil))))
  (setq out nil seen nil)
  (foreach d lst
    (setq d (@session:norm-root d))
    (if (and d
             (vl-file-directory-p d)
             (not (member (strcase d T) seen)))
        (setq seen (cons (strcase d T) seen)
              out (append out (list d)))))
  (setq d (vl-catch-all-apply 'getvar (list "DWGPREFIX")))
  (if (and (eq 'str (type d)) (/= d ""))
      (progn
        (setq d (@session:norm-root d))
        (if (and d
                 (vl-file-directory-p d)
                 (not (member (strcase d T) seen)))
            (setq out (cons d out)))))
  out)

;; ============ AI 入口 ============

(defun at-session:ai-search-files (pattern roots max-depth max-results / res)
  "AI 调用入口：多根目录递归查找文件，无交互，返回完整路径表或 nil。
pattern: 文件名通配符（如 \"*.dwg\"，可用 ; 分隔多个）
roots: nil 用 at-session:search-roots；字符串（; 分隔）或路径表
max-depth: 最大递归深度，nil 不限制
max-results: 最大结果数，nil 不限制
示例: (at-session:ai-search-files \"*.dwg\" nil 3 100)"
  "字符串列表或 nil"
  "(at-session:ai-search-files \"*.dwg\" nil 3 100)"
  (if (or (null pattern)
          (not (eq 'str (type pattern)))
          (= pattern ""))
      (progn
        (princ "\nat-session:ai-search-files: pattern 为空")
        nil)
      (progn
        (if (null roots)
            (setq roots (at-session:search-roots)))
        (setq res (file:search roots pattern max-depth max-results))
        (if res
            (progn
              (princ (strcat "\n找到 " (itoa (length res)) " 个文件"))
              res)
            (progn
              (princ "\n未找到匹配文件")
              nil)))))

;; ============ 对话框回调 ============

(defun @session:search-fill (res / x)
  "内部：清空并填充查找结果列表框。"
  "nil"
  "(@session:search-fill '(\"D:/a.dwg\"))"
  (setq *at-session-search-results* res)
  (start_list "d" 3)
  (end_list)
  (start_list "d")
  (foreach x res (add_list x))
  (end_list)
  (set_tile "t2" (strcat (itoa (if res (length res) 0)) " 个"))
  (princ))

(defun @session:search-do (/ pat roots res)
  "内部：对话框搜索按钮回调。"
  "nil"
  "(@session:search-do)"
  (setq pat (get_tile "e"))
  (if (or (null pat) (= (vl-string-trim " \t" pat) ""))
      (setq pat "*"))
  (setq roots (at-session:search-roots)
        res (file:search roots pat 6 1000))
  (@session:search-fill res)
  (if (null res)
      (princ "\n未找到匹配文件"))
  (princ))

(defun @session:search-open (/ res idx path now)
  "内部：结果列表选择回调，打开选中文件（4 单位防抖）。"
  "nil"
  "(@session:search-open)"
  (setq res *at-session-search-results*)
  (if res
      (progn
        (setq idx (get_tile "d"))
        (if (and idx (/= idx ""))
            (progn
              (setq path (nth (atoi idx) res))
              (if path
                  (progn
                    (setq now (atoi (substr (rtos (getvar "date") 2 15) 9 6)))
                    (if (or (null *at-session-search-last-open*)
                            (>= (- now *at-session-search-last-open*) 4))
                        (progn
                          (setq *at-session-search-last-open* now)
                          (if (system:open-file path)
                              (princ (strcat "\n已打开 " path))
                              (princ (strcat "\n打开失败 " path)))))))))))
  (princ))

(defun @session:search-dcl (dcl / fp x)
  "内部：写入查找文件对话框临时 DCL，成功返回路径。"
  "字符串或 nil"
  "(@session:search-dcl \"D:/tmp/a.dcl\")"
  (setq fp (open dcl "w"))
  (if (null fp)
      nil
      (progn
        (foreach x
          '("files : dialog {"
            "  label = \"查找文件\";"
            "  : edit_box { key = \"e\"; label = \"名称/通配符:\"; width = 50; }"
            "  : row {"
            "    : button { key = \"ss\"; label = \"搜索\"; is_default = true; fixed_width = true; }"
            "    : text { key = \"t2\"; width = 20; }"
            "  }"
            "  : list_box { key = \"d\"; height = 20; width = 80; }"
            "  ok_cancel;"
            "}")
          (write-line x fp))
        (close fp)
        (if (findfile dcl) dcl nil))))

;; ============ 交互入口 ============

(defun at-session:search-files-ui (/ dcl dch)
  "打开“查找文件”对话框：输入通配符搜索多个根目录，选择结果按类型打开。
根目录来自配置 at-session:search-roots 与当前图纸目录。返回 nil。"
  "nil"
  "(at-session:search-files-ui)"
  (setq dcl (strcat (if @:*tmp-path* @:*tmp-path* "")
                    "tmp-at-session-files.dcl"))
  (if (null (@session:search-dcl dcl))
      (progn
        (princ "\nat-session:search-files-ui: 无法写入临时 DCL")
        nil)
      (progn
        (setq dch (load_dialog dcl))
        (if (< dch 1)
            (progn
              (vl-file-delete dcl)
              (princ "\nat-session:search-files-ui: DCL 加载失败")
              nil)
            (if (not (new_dialog "files" dch))
                (progn
                  (unload_dialog dch)
                  (vl-file-delete dcl)
                  (princ "\nat-session:search-files-ui: 无法打开对话框")
                  nil)
                (progn
                  (set_tile "e" "*.dwg")
                  (set_tile "t2" "0 个")
                  (setq *at-session-search-results* nil)
                  (action_tile "ss" "(@session:search-do)")
                  (action_tile "d" "(@session:search-open)")
                  (start_dialog)
                  (unload_dialog dch)
                  (vl-file-delete dcl)
                  (princ)))))))

(princ)

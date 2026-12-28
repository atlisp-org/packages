;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-text/shell-text.lsp — 外部编辑器书写（mini_shell_text）
;; 把多行文字写入临时 txt，启动外部编辑器编辑，回读后创建/更新 MTEXT。
;; AI 入口统一 @text:ai-*：全参数、无交互、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(if (null entity:make-text) (require 'entity:*))
(if (null text:get-mtext) (require 'text:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:define-config '@text:shell-editor "notepad" "外部编辑器程序（默认 notepad，可填完整路径）。")
(@:define-config '@text:shell-editor-args "" "外部编辑器附加参数（可选）。")
(@:define-config '@text:shell-height 3.5 "外部编辑器书写默认字高。")
(@:define-config '@text:shell-width 0.0 "外部编辑器书写默认 MTEXT 宽度（0=不限）。")

;; ============ 公共辅助 ============

(defun @text:shell-str-replace (s from to / slen flen pos i res)
  "内部：把字符串 s 中所有 from 替换为 to。
   返回替换后的字符串。"
  "string"
  "(@text:shell-str-replace \"a-b-c\" \"-\" \"+\")"
  (if (or (null s) (not (= 'str (type s))) (= from ""))
      (if (= 'str (type s)) s "")
      (progn
        (setq slen (strlen s) flen (strlen from) pos 0 res "")
        (while (and (<= pos slen) (setq i (vl-string-search from s pos)))
          (setq res (strcat res (substr s (1+ pos) (- i pos)) to)
                pos (+ i flen)))
        (strcat res (if (< pos slen) (substr s (1+ pos)) "")))))

(defun @text:shell-normalize (s)
  "内部：把 CRLF / CR 统一成 LF。
   返回规范化后的字符串。"
  "string"
  "(@text:shell-normalize \"a\r\nb\")"
  (@text:shell-str-replace
    (@text:shell-str-replace (if (= 'str (type s)) s "") "\r\n" "\n")
    "\r" "\n"))

(defun @text:shell-lines (s / pos i res slen)
  "内部：按 LF 拆分成行（保留空行）。
   返回字符串列表。"
  "list"
  "(@text:shell-lines \"a\nb\")"
  (setq s (@text:shell-normalize s)
        slen (strlen s)
        pos 0
        res nil)
  (while (setq i (vl-string-search "\n" s pos))
    (setq res (cons (substr s (1+ pos) (- i pos)) res)
          pos (1+ i)))
  (setq res (cons (if (< pos slen) (substr s (1+ pos)) "") res))
  (reverse res))

(defun @text:shell-text->mtext (s)
  "内部：多行文本转 MTEXT 组码 1 格式（换行替换为 \\P）。
   返回字符串。"
  "string"
  "(@text:shell-text->mtext \"a\nb\")"
  (@text:shell-str-replace (@text:shell-normalize s) "\n" "\\P"))

(defun @text:shell-mtext->text (s)
  "内部：MTEXT 内容中的 \\P 转为换行符，便于外部编辑。
   返回字符串。"
  "string"
  "(@text:shell-mtext->text \"a\\Pb\")"
  (@text:shell-str-replace
    (if (= 'str (type s)) s "")
    "\\P" "\n"))

(defun @text:shell-read-file (file / fp line lines res)
  "读取文本文件全部内容（保留行间换行符，统一为 LF）。
   file: 文件路径。返回字符串，文件不可读返回 nil。"
  "string 或 nil"
  "(@text:shell-read-file \"D:/tmp/a.txt\")"
  (if (and file (setq fp (open file "r")))
      (progn
        (while (setq line (read-line fp))
          (setq lines (cons line lines)))
        (close fp)
        (setq lines (reverse lines))
        (if lines
            (progn
              (setq res (car lines))
              (foreach line (cdr lines)
                (setq res (strcat res "\n" line)))
              res)
            ""))
      nil))

(defun @text:shell-write-file (file content / fp)
  "把 content 写入文本文件（按行写入），成功返回 T。
   file: 文件路径；content: 字符串（\\n 换行）。"
  "T 或 nil"
  "(@text:shell-write-file \"D:/tmp/a.txt\" \"第一行\\n第二行\")"
  (if (and file (= 'str (type content)) (setq fp (open file "w")))
      (progn
        (foreach line (@text:shell-lines content)
          (write-line line fp))
        (close fp)
        t)
      nil))

;; ============ 外部编辑器回读 ============

(defun @text:shell-edit-external (content / tmp ed args r res)
  "把 content 写入临时 txt，启动外部编辑器，用户保存并确认后回读内容。
   content: 初始文本（nil=空）；使用配置 @text:shell-editor /
   @text:shell-editor-args。返回回读字符串，取消或启动失败返回 nil。"
  "string 或 nil"
  "(@text:shell-edit-external \"第一行\n第二行\")"
  (setq content (if (= 'str (type content)) content "")
        tmp (vl-filename-mktemp "shelltext" nil ".txt"))
  (if (or (null tmp) (null (@text:shell-write-file tmp content)))
      (progn (princ "\n@text:shell-edit-external: 临时文件写入失败。") nil)
      (progn
        (setq ed (@:get-config '@text:shell-editor)
              args (@:get-config '@text:shell-editor-args)
              ed (if (and (= 'str (type ed)) (/= ed "")) ed "notepad")
              args (if (= 'str (type args)) args ""))
        (setq r nil)
        (if startapp
            (progn
              (setq r (vl-catch-all-apply
                        'startapp
                        (list ed
                              (strcat (if (= args "") "" (strcat args " "))
                                      "\"" tmp "\""))))
              (if (vl-catch-all-error-p r) (setq r nil))))
        (if (null r)
            (progn
              (vl-file-delete tmp)
              (princ (strcat "\n@text:shell-edit-external: 无法启动编辑器 "
                             ed "（请在配置 @text:shell-editor 指定程序）。"))
              nil)
            (progn
              (princ (strcat "\n已在外部编辑器打开临时文件: " tmp))
              (getstring t "\n编辑并保存后按回车回读: ")
              (setq res (@text:shell-read-file tmp))
              (vl-file-delete tmp)
              res)))))

;; ============ AI 入口 ============

(defun @text:ai-shell-text (pt content height width layer style / h w lay sty e)
  "外部编辑器书写（AI 入口，无交互）：把多行文本写成 MTEXT 插入 pt。
   pt: 插入点 (x y [z])；content: 多行文本（\\n / \\r\\n 换行，也支持已有 \\P）；
   height: 字高 (nil 用配置 @text:shell-height)；
   width: MTEXT 宽度 (nil 用配置 @text:shell-width，0=不限)；
   layer: 图层 (nil=当前层)；style: 文字样式 (nil=当前样式)。
   返回新 MTEXT 的 ename，参数无效或失败返回 nil。
   示例: (@text:ai-shell-text '(0 0) \"第一行\\n第二行\" 3.5 0 nil nil)"
  "ename 或 nil"
  "(@text:ai-shell-text '(0 0) \"第一行\\n第二行\" 3.5 0 nil nil)"
  (if (or (null pt)
          (null content)
          (not (= 'str (type content)))
          (= (@text:shell-normalize content) ""))
      (progn (princ "\n@text:ai-shell-text: 参数无效或内容为空。") nil)
      (progn
        (setq h (if (and (numberp height) (> height 0))
                    (float height)
                    (@:get-config '@text:shell-height))
              h (if (and (numberp h) (> h 0)) h 3.5)
              w (if (and (numberp width) (>= width 0))
                    (float width)
                    (@:get-config '@text:shell-width))
              w (if (and (numberp w) (>= w 0)) w 0.0)
              lay (if (and (= 'str (type layer)) (/= layer ""))
                      layer
                      (getvar "CLAYER"))
              sty (if (and (= 'str (type style)) (/= style ""))
                      style
                      (getvar "TEXTSTYLE"))
              e (@text:make-mtext
                  (@text:shell-text->mtext content)
                  (list (car pt) (cadr pt) 0.0)
                  sty h w))
        (if e
            (progn
              (entity:putdxf e 8 lay)
              (entupd e)
              (princ "\n已生成外部编辑器文字。")
              e)
            (progn (princ "\n@text:ai-shell-text: MTEXT 创建失败。") nil)))))

;; ============ 交互入口 ============

(defun @text:shell-text-apply (e new / typ raw lay sty h pt ang ne)
  "内部：把外部编辑回读的 new 写回文字图元 e。
   MTEXT 直接改内容；TEXT 若含多行则替换为 MTEXT；单行文字直接改内容。
   返回图元 ename，失败返回 nil。"
  "ename 或 nil"
  "(@text:shell-text-apply (car (entsel)) \"第一行\\n第二行\")"
  (if (or (null e) (null new) (= (@text:shell-normalize new) ""))
      (progn (princ "\n@text:shell-text-apply: 参数无效或内容为空。") nil)
      (progn
        (setq typ (entity:getdxf e 0))
        (cond
          ((= typ "MTEXT")
           (if (@text:set-content e (@text:shell-text->mtext new))
               e
               nil))
          ((and (= typ "TEXT")
                (vl-string-search "\n" (@text:shell-normalize new)))
           (setq raw (entget e)
                 pt (cdr (assoc 10 raw))
                 h (cdr (assoc 40 raw))
                 sty (cdr (assoc 7 raw))
                 lay (cdr (assoc 8 raw))
                 ang (cdr (assoc 50 raw))
                 ne (@text:ai-shell-text pt new h nil lay sty))
           (if ne
               (progn
                 (if (and (numberp ang) (/= ang 0.0))
                     (entity:putdxf ne 50 ang))
                 (entdel e)
                 ne)
               nil))
          (t
           (if (@text:set-content
                 e (@text:shell-str-replace (@text:shell-normalize new)
                                            "\n" " "))
               e
               nil))))))

(defun @text:shell-text (/ e pt h w new res c)
  "交互入口：外部编辑器书写多行文字。
   选择已有文字则载入其内容编辑，回车则新建；编辑保存后按回车回读。"
  "ename 或 nil"
  "(@text:shell-text)"
  (@:prompt "外部编辑器书写：在外部编辑器输入多行文字，保存后回车回读为多行文字。")
  (setq e (car (entsel "\n选择要编辑的文字 (回车新建): ")))
  (if (and e (null (@text:entity-content e)))
      (progn (princ "\n所选图元不是可编辑文字。") nil)
      (if e
          (progn
            (setq c (@text:entity-content e)
                  new (@text:shell-edit-external
                        (if (= "MTEXT" (entity:getdxf e 0))
                            (@text:shell-mtext->text c)
                            (if (= 'str (type c)) c ""))))
            (if (or (null new) (= (@text:shell-normalize new) ""))
                (progn (princ "\n已取消或内容为空。") nil)
                (progn
                  (setq res (@text:shell-text-apply e new))
                  (if res (princ "\n已更新文字。"))
                  res)))
          (progn
            (setq pt (getpoint "\n插入点: "))
            (if (null pt)
                (progn (princ "\n已取消。") nil)
                (progn
                  (setq h (getdist
                            (strcat "\n字高 <"
                                    (rtos (@:get-config '@text:shell-height) 2 2)
                                    ">: "))
                        w (getdist
                            (strcat "\nMTEXT 宽度 <"
                                    (rtos (@:get-config '@text:shell-width) 2 2)
                                    ">: "))
                        new (@text:shell-edit-external ""))
                  (if (or (null new) (= (@text:shell-normalize new) ""))
                      (progn (princ "\n已取消或内容为空。") nil)
                      (progn
                        (setq res (@text:ai-shell-text pt new h w nil nil))
                        (if res (princ "\n已插入多行文字。"))
                        res))))))))

(defun c:shelltext ()
  "命令入口：外部编辑器书写多行文字。"
  (@text:shell-text)
  (princ))

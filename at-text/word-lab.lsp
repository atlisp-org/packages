;; word-lab.lsp — @云词库（词库文件浏览/插入/添加/改图中字）
;; 词库为词库目录下的 *.txt，一行一词；插入文字使用 @text: 命名空间，无全局副作用。
(vl-load-com)

(@:define-config '@text:word-dir
  (strcat (if @:*prefix* @:*prefix* "") "packages/at-text/")
  "词库目录（*.txt，一行一词）。")
(@:define-config '@text:word-height 300 "词库插入文字字高。")
(@:define-config '@text:word-style "-宋体" "词库插入文字样式，空=当前样式。")
(@:define-config '@text:word-layer "" "词库插入图层，空=当前图层。")

(@:add-menu "文本" "云词库" "(c:ck)")
(@:add-menu "文本" "词典替换" "(c:word-replace)")

(defun @text:word-dir (/ d)
  "返回词库目录（不存在时回退到包目录）。"
  "目录字符串"
  "(@text:word-dir)"
  (setq d (@:get-config '@text:word-dir))
  (if (or (null d) (= "" d))
      (strcat (if @:*prefix* @:*prefix* "") "packages/at-text/")
      d))

(defun @text:word-files (/ d)
  "列出词库目录下的 .txt 文件（不含路径）。"
  "字符串表或 nil"
  "(@text:word-files)"
  (setq d (@text:word-dir))
  (if (vl-directory-files d "*.txt" 1)
      (vl-directory-files d "*.txt" 1)))

(defun @text:word-list (file / fp line res)
  "读取词库文件，返回非空行列表（保持文件顺序）。"
  "字符串表或 nil"
  "(@text:word-list \"floor.txt\")"
  (if (and file (findfile file))
      (progn
        (setq fp (open file "r"))
        (if fp
            (progn
              (while (setq line (read-line fp))
                (setq line (vl-string-trim " \t\r" line))
                (if (/= "" line)
                    (setq res (cons line res))))
              (close fp)
              (if res (reverse res)))))
      nil))

(defun @text:word-add (file word / fp)
  "向词库文件追加一条词，成功返回 T。"
  "T 或 nil"
  "(@text:word-add \"floor.txt\" \"三层\")"
  (if (and file word (/= "" word))
      (progn
        (setq fp (open file "a"))
        (if fp
            (progn (write-line word fp) (close fp) t)
            nil))))

(defun @text:ai-word-insert (word pt style height layer / e h sty mode lay)
  "AI 入口：在 pt 插入词库词。
style：0/1（单行/多行）或文字样式名（字符串）；height：字高（nil 用配置）；
layer：图层（nil 用配置，空用当前层）。返回文字 ename。"
  "ename 或 nil"
  "(@text:ai-word-insert \"三层\" '(0 0) 0 2.5 nil)"
  (if (or (null word) (= "" word) (null pt))
      (progn (princ "\n词或插入点为空。") nil)
      (progn
        (setq sty (if (and (= 'str (type style))
                           (not (member style '("0" "1"))))
                      style
                      (@:get-config '@text:word-style))
              mode (cond
                     ((numberp style) style)
                     ((and (= 'str (type style))
                           (member style '("0" "1")))
                      (atoi style))
                     (t 0))
              h (if (numberp height) height (@:get-config '@text:word-height))
              lay (if (and (= 'str (type layer)) (/= layer ""))
                      layer
                      (@:get-config '@text:word-layer))
              lay (if (and (= 'str (type lay)) (/= lay ""))
                      lay
                      (getvar "CLAYER")))
        (if (= mode 1)
            (setq e (entity:make-mtext
                      word (list (car pt) (cadr pt) 0.0) h 0.0 0.0))
            (setq e (entity:make-text
                      word (list (car pt) (cadr pt) 0.0) h 0 0.8 0 "LB")))
        (if e
            (progn
              (entity:putdxf e 8 lay)
              (if (and sty (= 'str (type sty)) (/= sty "")
                       (tblsearch "STYLE" sty))
                  (entity:putdxf e 7 sty))
              e)
            (progn (princ "\n文字创建失败。") nil)))))

(defun @text:word-set-selected (word / ss n i e cnt)
  "把图中选中的文字内容改为 word（TEXT/MTEXT/ATTRIB/TCH_TEXT），返回修改数。"
  "整数"
  "(@text:word-set-selected \"三层\")"
  (if (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB,TCH_TEXT"))))
      (progn
        (command "_.UNDO" "Begin")
        (setq n (sslength ss) i 0 cnt 0)
        (while (< i n)
          (setq e (ssname ss i))
          (if (@text:set-content e word) (setq cnt (1+ cnt)))
          (setq i (1+ i)))
        (command "_.UNDO" "End")
        (princ (strcat "\n已修改 " (itoa cnt) " 个文字。"))
        cnt)
      (progn (princ "\n未选择文字。") 0)))

(defun @text:word-dialog
  (/ dcl-tmp fp dclid re files words sel-file sel-word dlg-mode nw pt e)
  "打开 @云词库 DCL：浏览/插入单行多行/添加/改图中字。"
  "插入的 ename 或 nil"
  "(@text:word-dialog)"
  (setq files (@text:word-files))
  (if (null files)
      (progn
        (princ (strcat "\n词库目录没有 .txt 文件: " (@text:word-dir)))
        nil)
      (progn
        (setq dcl-tmp (vl-filename-mktemp "wordlab" nil ".dcl")
              fp (open dcl-tmp "w"))
        (foreach l
                 '("wordlab : dialog {"
                   " label = \"@云词库\";"
                   " :row {"
                   "  :list_box { key=\"files\"; label=\"词库文件\"; width=18; height=20; }"
                   "  :list_box { key=\"words\"; label=\"词条\"; width=40; height=20; }"
                   " }"
                   " :row {"
                   "  :edit_box { key=\"new\"; label=\"新增词条\"; width=40; }"
                   "  :button { key=\"add\"; label=\"添加\"; }"
                   " }"
                   " :row {"
                   "  :button { key=\"ins\"; label=\"插入单行\"; }"
                   "  :button { key=\"insm\"; label=\"插入多行\"; }"
                   "  :button { key=\"repl\"; label=\"改图中字\"; }"
                   "  cancel_button;"
                   " }"
                   "}")
          (write-line l fp))
        (close fp)
        (setq dclid (load_dialog dcl-tmp))
        (if (not (new_dialog "wordlab" dclid))
            (progn
              (unload_dialog dclid)
              (vl-file-delete dcl-tmp)
              (princ "\n词库对话框加载失败。")
              nil)
            (progn
              (setq sel-file (car files))
              (setq words (@text:word-list
                            (strcat (@text:word-dir) sel-file))
                    sel-word (car words)
                    dlg-mode 0)
              (start_list "files") (mapcar 'add_list files) (end_list)
              (start_list "words") (mapcar 'add_list words) (end_list)
              (action_tile
                "files"
                "(progn (setq sel-file (nth (atoi $value) files)) (setq words (@text:word-list (strcat (@text:word-dir) sel-file))) (setq sel-word (car words)) (start_list \"words\") (mapcar 'add_list words) (end_list))")
              (action_tile
                "words"
                "(if words (setq sel-word (nth (atoi $value) words)))")
              (action_tile
                "add"
                "(progn (setq nw (get_tile \"new\")) (if (/= nw \"\") (progn (@text:word-add (strcat (@text:word-dir) sel-file) nw) (setq words (@text:word-list (strcat (@text:word-dir) sel-file))) (start_list \"words\") (mapcar 'add_list words) (end_list) (set_tile \"new\" \"\"))))")
              (action_tile
                "ins"
                "(progn (if words (setq sel-word (nth (atoi (get_tile \"words\")) words))) (setq dlg-mode 0) (done_dialog 1))")
              (action_tile
                "insm"
                "(progn (if words (setq sel-word (nth (atoi (get_tile \"words\")) words))) (setq dlg-mode 1) (done_dialog 1))")
              (action_tile
                "repl"
                "(progn (if words (setq sel-word (nth (atoi (get_tile \"words\")) words))) (done_dialog 3))")
              (action_tile "cancel" "(done_dialog 0)")
              (setq re (start_dialog))
              (unload_dialog dclid)
              (vl-file-delete dcl-tmp)
              (cond
                ((and (= re 1) sel-word)
                 (if (setq pt (getpoint "\n插入点: "))
                     (progn
                       (setq e (@text:ai-word-insert
                                 sel-word pt dlg-mode nil nil))
                       (if e (princ "\n已插入词条。"))
                       e)
                     nil))
                ((and (= re 3) sel-word)
                 (@text:word-set-selected sel-word)
                 nil)))))))

(defun c:ck ()
  "命令入口：@云词库。"
  (@text:word-dialog)
  (princ))

(princ)

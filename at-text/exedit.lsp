;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-text/exedit.lsp — 动态菜单编辑单选（mini_exedit）
;; 点选单个文字，弹出动态 DCL 菜单：词库列表联动编辑框，点选词条或手工
;; 输入新内容后确认，直接改写所选文字；支持 TEXT/MTEXT/ATTRIB/TCH_TEXT。
;; AI 入口 @text:ai-exedit 无交互、全参数、失败返回 nil。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(@:define-config '@text:exedit-dict "" "动态菜单编辑附加词库文件路径（UTF-8，一行一词；空=仅用内置词库）。")

;; ============ 词表 ============

(defun @text:exedit-word-files (/ custom p res)
  "取动态菜单使用的词库文件路径列表（内置 floor/room 加配置附加词库）。
   返回文件路径列表，均不存在时返回 nil。"
  "list 或 nil"
  "(@text:exedit-word-files)"
  (foreach p (list (@text:word-lib-path "floor.txt")
                   (@text:word-lib-path "room.txt"))
    (if (and p (not (member p res)))
        (setq res (cons p res))))
  (setq custom (@:get-config '@text:exedit-dict))
  (if (and (= 'str (type custom)) (/= custom ""))
      (progn
        (setq p (findfile custom))
        (if (and p (not (member p res)))
            (setq res (cons p res)))))
  (reverse res))

(defun @text:exedit-words (/ res w)
  "读取动态菜单词表：合并内置词库与配置附加词库，按出现顺序去重。
   返回词条字符串列表，无词条返回 nil。"
  "list 或 nil"
  "(@text:exedit-words)"
  (foreach file (@text:exedit-word-files)
    (foreach w (@text:load-word-lib file)
      (if (not (member w res))
          (setq res (cons w res)))))
  (reverse res))

;; ============ AI 入口 ============

(defun @text:ai-exedit (ent content / old)
  "动态菜单编辑单选（AI 入口，无交互）：把单个文字的内容改为 content。
   ent: 单个文字图元 ename（TEXT/MTEXT/ATTRIB/TCH_TEXT）；
   content: 新内容字符串（不能为空）。
   返回被编辑的 ename，参数无效或失败返回 nil。
   示例: (@text:ai-exedit (car (entsel)) \"新文字内容\")"
  "ename 或 nil"
  "(@text:ai-exedit (car (entsel)) \"新文字内容\")"
  (if (or (null ent)
          (not (= 'ename (type ent)))
          (null content)
          (not (= 'str (type content)))
          (= content ""))
      (progn (princ "\n@text:ai-exedit: 图元或内容无效。") nil)
      (if (null (setq old (@text:entity-content ent)))
          (progn (princ "\n@text:ai-exedit: 所选图元不是可编辑文字。") nil)
          (if (equal content old)
              (progn (princ "\n@text:ai-exedit: 内容未变化。") ent)
              (if (@text:set-content ent content)
                  (progn (princ (strcat "\n已更新文字内容: " content)) ent)
                  (progn (princ "\n@text:ai-exedit: 写入文字内容失败。") nil))))))

;; ============ 动态菜单交互入口 ============

(defun @text:exedit (/ e content words dcl-tmp fp dclid re new)
  "动态菜单编辑单选：点选一个文字，弹出动态菜单选择词条或输入新内容。
   词库来自内置 floor.txt / room.txt 与配置 @text:exedit-dict 附加词库；
   点选列表词条会实时更新编辑框，确定后写回所选文字。
   返回修改后的 ename，取消或失败返回 nil。"
  "ename 或 nil"
  "(@text:exedit)"
  (@::prompt "动态菜单编辑：点选单个文字，在弹出菜单中选择或输入新内容。")
  (if (not (setq e (car (entsel "\n选择要编辑的单个文字: "))))
      (progn (princ "\n未选择文字。") nil)
      (if (null (setq content (@text:entity-content e)))
          (progn (princ "\n所选图元不是可编辑文字。") nil)
          (progn
            (setq words (@text:exedit-words)
                  dcl-tmp (vl-filename-mktemp "exedit" nil ".dcl")
                  fp (open dcl-tmp "w"))
            (foreach l
                     '("exedit : dialog {"
                       " label = \"动态菜单编辑单选\";"
                       " : edit_box { key=\"content\"; label=\"当前文字\"; edit_width=40; }"
                       " : list_box { key=\"words\"; label=\"词库（单选）\"; width=50; height=16; }"
                       " ok_cancel;"
                       "}")
              (write-line l fp))
            (close fp)
            (setq dclid (load_dialog dcl-tmp))
            (if (not (new_dialog "exedit" dclid))
                (progn
                  (unload_dialog dclid)
                  (vl-file-delete dcl-tmp)
                  (princ "\n动态菜单对话框加载失败。")
                  nil)
                (progn
                  (set_tile "content" content)
                  (if words
                      (progn
                        (start_list "words")
                        (mapcar 'add_list words)
                        (end_list)
                        (action_tile
                          "words"
                          "(if (and words (>= (atoi $value) 0)) (set_tile \"content\" (nth (atoi $value) words)))")
                        (set_tile "words" "0")))
                  (action_tile
                    "accept"
                    "(setq new (get_tile \"content\")) (done_dialog 1)")
                  (action_tile "cancel" "(done_dialog 0)")
                  (setq re (start_dialog))
                  (unload_dialog dclid)
                  (vl-file-delete dcl-tmp)
                  (if (= re 1)
                      (if (or (null new) (= "" new))
                          (progn (princ "\n内容为空，未修改。") nil)
                          (@text:ai-exedit e new))
                      (progn (princ "\n已取消。") nil))))))))

(defun c:exedit ()
  "命令入口：动态菜单编辑单选。"
  (@text:exedit)
  (princ))

(princ)

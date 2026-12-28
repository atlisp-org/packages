;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 简繁一键切换：离线单字简繁转换，支持 TEXT/MTEXT/ATTRIB/ATTDEF 及
;; 块定义内文字（含嵌套块与天正 TCH_TEXT/TCH_MTEXT）。
;; 映射表 fanjian.txt 为 UTF-8（每行 繁体=简体），随包内置，运行时不联网。
;; AI 入口 @text:ai-fanjian，交互入口 @text:fanjian / 命令 C:FANJIAN。
;; Author: VitalGG
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(if (null string:s2l-ansi) (require 'string:*))

;; 映射表缓存（首次调用时从 fanjian.txt 加载）
(setq @text:*fanjian-s2t* nil)
(setq @text:*fanjian-t2s* nil)

(defun @text:fanjian-path ()
  "取包内置简繁映射文件 fanjian.txt 的完整路径。
  返回 string，找不到返回 nil。"
  "string 或 nil"
  "(@text:fanjian-path)"
  (or (if (boundp '@::*prefix*)
          (findfile (strcat @::*prefix* "packages/at-text/fanjian.txt"))
          nil)
      (findfile "packages/at-text/fanjian.txt")
      (findfile "fanjian.txt")))

(defun @text:fanjian-load (/ file pairs t2s s2t p)
  "加载 fanjian.txt 简繁映射表（首次加载后缓存）。
  文件每行为 繁体=简体；t2s 直接读取，s2t 由其反推。
  返回 (s2t 映射 t2s 映射)，失败返回 nil。"
  "list 或 nil"
  "(@text:fanjian-load)"
  (if (and @text:*fanjian-s2t* @text:*fanjian-t2s*)
      (list @text:*fanjian-s2t* @text:*fanjian-t2s*)
      (progn
        (setq file (@text:fanjian-path))
        (cond
          ((null file)
           (princ "\n简繁切换：找不到映射文件 fanjian.txt")
           nil)
          ((null (setq pairs (@text:load-pair-file file)))
           (princ (strcat "\n简繁切换：映射文件为空或无效: " file))
           nil)
          (t
           (setq t2s nil s2t nil)
           (foreach p pairs
             (if (and (> (strlen (car p)) 0) (> (strlen (cdr p)) 0))
                 (progn
                   (setq t2s (cons (cons (car p) (cdr p)) t2s))
                   (if (null (assoc (cdr p) s2t))
                       (setq s2t (cons (cons (cdr p) (car p)) s2t))))))
           (setq @text:*fanjian-t2s* (reverse t2s))
           (setq @text:*fanjian-s2t* (reverse s2t))
           (if (and @text:*fanjian-s2t* @text:*fanjian-t2s*)
               (list @text:*fanjian-s2t* @text:*fanjian-t2s*)
               (progn
                 (princ "\n简繁切换：映射表没有有效条目")
                 nil)))))))

(defun @text:fanjian-chr (c)
  "把字符编码转回单字符字符串（兼容 DBCS/Unicode）。
   c: string:s2l-ansi 返回的单个字符编码。
   返回单字符字符串。"
  "string"
  "(@text:fanjian-chr 20013)"
  (string:l2s-ansi (list c)))

(defun @text:fanjian-convert (str dir mtext-p / maps map codes parts c pair
                              nc ch done)
  "按方向对字符串做离线单字简繁转换。
   str: 原字符串；dir: \"s2t\" 简转繁 / \"t2s\" 繁转简；
   mtext-p: 非 nil 时保留 MTEXT 转义序列（\\P、\\f...; 等）。
   只替换映射表中的单字，其余字符原样保留；返回新字符串或 nil。"
  "string 或 nil"
  "(@text:fanjian-convert \"中文123\" \"s2t\" nil)"
  (cond
    ((or (null str) (= "" str)) str)
    ((null (setq maps (@text:fanjian-load))) nil)
    (t
     (setq map (if (= (strcase (@text:str dir)) "S2T")
                   (car maps)
                   (cadr maps)))
     (setq codes (string:s2l-ansi str))
     (setq parts nil)
     (while codes
       (setq c (car codes)
             codes (cdr codes))
       (cond
         ((and mtext-p (= c 92))
          ;; MTEXT 转义序列整体保留；\f 或 \F 字体名复制到分号
          (setq parts (cons "\\" parts))
          (if codes
              (progn
                (setq nc (car codes)
                      codes (cdr codes))
                (setq parts (cons (@text:fanjian-chr nc) parts))
                (if (member nc '(70 102))
                    (progn
                      (setq done nil)
                      (while (and codes (not done))
                        (setq nc (car codes)
                              codes (cdr codes))
                        (setq parts (cons (@text:fanjian-chr nc) parts))
                        (if (= nc 59) (setq done t))))))))
         ((< c 128)
          (setq parts (cons (chr c) parts)))
         (t
          (setq ch (@text:fanjian-chr c))
          (if (setq pair (assoc ch map))
              (setq parts (cons (cdr pair) parts))
              (setq parts (cons ch parts))))))
     (if parts
         (apply 'strcat (reverse parts))
         ""))))

(defun @text:fanjian-write (e new mtext-p / dx r)
  "把转换后的内容写回文字图元，长 MTEXT 重排组码 1/3 防截断。
   e: 文字 ename；new: 新内容；mtext-p: 非 nil 按 MTEXT 组码 1/3 写入。
   返回成功 t，失败 nil。"
  "t 或 nil"
  "(@text:fanjian-write ent \"新内容\" nil)"
  (if mtext-p
      (if (setq dx (entget e))
          (progn
            (setq dx (@text:paint-content-merge
                      dx
                      (@text:paint-content-groups new t)))
            (setq r (vl-catch-all-apply 'entmod (list dx)))
            (if (or (vl-catch-all-error-p r) (null r))
                (@text:set-content e new)
                (progn
                  (vl-catch-all-apply 'entupd (list e))
                  t)))
          nil)
      (@text:set-content e new)))

(defun @text:fanjian-one (e dir / dx typ content new mtext-p)
  "转换单个文字图元的内容。
   e: 文字 ename；dir: \"s2t\" 或 \"t2s\"。
   内容有变化且写回成功返回 t，否则返回 nil。"
  "t 或 nil"
  "(@text:fanjian-one (car (entsel)) \"s2t\")"
  (if (and (setq dx (entget e))
           (setq typ (cdr (assoc 0 dx)))
           (@text:paint-text-type-p typ)
           (setq content (@text:paint-content-of e)))
      (progn
        (setq mtext-p (if (member typ '("MTEXT" "TCH_MTEXT")) t nil))
        (setq new (@text:fanjian-convert content dir mtext-p))
        (if (and new (/= new content))
            (@text:fanjian-write e new mtext-p)
            nil))
      nil))

(defun @text:ai-fanjian (ents dir / maps d ee texts changed e)
  "简繁一键切换（AI 入口，无交互）。
   ents: 文字 ename；ename 列表；或选择集（可含 INSERT，递归块定义）；
   dir: \"s2t\" 简转繁 / \"t2s\" 繁转简。
   只替换映射表中的汉字，保留数字/英文/MTEXT 格式码与属性归属；
   共享块定义只处理一次，重复执行幂等。
   返回被修改的文字 ename 列表，方向非法或空集返回 nil。"
  "list 或 nil"
  "(@text:ai-fanjian (ssget) \"s2t\")"
  (setq d (strcase (@text:str dir)))
  (cond
    ((not (member d '("S2T" "T2S")))
     (princ "@text:ai-fanjian: 方向无效，应为 \"s2t\"（简转繁）或 \"t2s\"（繁转简）")
     nil)
    ((null ents)
     (princ "@text:ai-fanjian: 未选择文字")
     nil)
    ((null (setq maps (@text:fanjian-load)))
     nil)
    (t
     (setq @text:*paint-visited* nil)
     (setq @text:*paint-defmap* nil)
     (setq ee (@text:paint-ents ents nil))
     (setq texts (car ee))
     (if (null texts)
         (progn (princ "@text:ai-fanjian: 未选择可转换的文字") nil)
         (progn
           (setq d (if (= d "S2T") "s2t" "t2s"))
           (setq changed nil)
           (foreach e texts
             (if (@text:fanjian-one e d)
                 (setq changed (cons e changed))))
           (setq changed (reverse changed))
           (princ (strcat "\n简繁切换（"
                          (if (= d "s2t") "简转繁" "繁转简")
                          "）：已修改 "
                          (itoa (length changed))
                          " 个文字"))
           changed)))))

(defun @text:fanjian (/ dir ss res changed)
  "简繁切换：选择文字后选择方向，批量做离线简转繁/繁转简。
   支持 TEXT/MTEXT/ATTRIB/ATTDEF 及块/嵌套块内文字（含 TCH_TEXT/TCH_MTEXT）。
   命令内使用 UNDO 分组。返回 nil。"
  "nil"
  (@::prompt "简繁切换：选择转换方向，再选择文字（支持块内文字）")
  (initget "S2T T2S")
  (setq dir (getkword "\n转换方向 [简转繁(S2T)/繁转简(T2S)] <S2T>: "))
  (if (null dir) (setq dir "S2T"))
  (setq dir (strcase dir))
  (setq ss (ssget '((0 . "TEXT,MTEXT,ATTRIB,ATTDEF,INSERT,TCH_TEXT,TCH_MTEXT"))))
  (if (null ss)
      (princ "\n未选择文字，命令取消。")
      (progn
        (command "_.UNDO" "Begin")
        (setq res (vl-catch-all-apply
                   '@text:ai-fanjian
                   (list ss (if (= dir "S2T") "s2t" "t2s"))))
        (command "_.UNDO" "End")
        (if (vl-catch-all-error-p res)
            (princ (strcat "\n简繁切换失败: "
                           (vl-catch-all-error-message res)))
            (progn
              (setq changed (length res))
              (princ (strcat "\n完成，共修改 " (itoa changed) " 个文字。"))))))
  (princ))

(defun c:fanjian ()
  "命令入口：简繁一键切换。"
  (@text:fanjian)
  (princ))

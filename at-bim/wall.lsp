;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; at-bim / wall.lsp — M1-1 墙
;; 中心线 + 墙厚 + 墙高 → 底面轮廓（斜接）→ 竖向拉伸 → 3DSOLID + 构件语义
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(@:add-menu "BIM" "画墙" "(at-bim:wall)")

(defvar '*at-bim:layer-wall* "BIM-WALL" "墙的三维图层名")

(defun at-bim:opt (opts key default / v)
  "从选项 alist（字符串键）取值，缺省返回 default。"
  "值"
  "示例: (at-bim:opt '((\"H\" . 3000.0)) \"H\" 0.0)"
  (setq v (assoc key opts))
  (if v (cdr v) default))

(defun at-bim:default-level (/ lv)
  "取项目楼层表的第一层 ID，没有则返回 \"L1\"。"
  "楼层 ID"
  "示例: (at-bim:default-level)"
  (setq lv (at-bim:proj-get "LEVELS"))
  (if (and lv (car lv) (assoc "ID" (car lv)))
      (cdr (assoc "ID" (car lv)))
      "L1"))

(defun at-bim:closed-pts (pts / p)
  "首尾点重合则去掉末点并返回 (点表 闭合标志)。"
  "list"
  "示例: (at-bim:closed-pts '((0 0) (1000 0) (0 0)))"
  (setq p (mapcar 'at-bim:pt-2d pts))
  (if (and (> (length p) 2) (equal (car p) (car (reverse p))))
      (list (reverse (cdr (reverse p))) T)
      (list p nil)))

(defun at-bim:ai-wall (pts th h z opts
                       / cp p2 closed outline inner en id level typ pset justify
                       sa po pi ei data mat)
  "AI 入口：由中心线生成 BIM 墙实体，返回 ename；参数不合法返回 nil。
pts: 中心线点表（2D/3D 均可，mm）；th: 墙厚；h: 墙高；z: 底标高。
opts（可为 nil）：(\"LEVEL\" . \"L1\") (\"TYPE\" . \"WALL-200\")
                  (\"JUSTIFY\" . \"CENTER\"/\"LEFT\"/\"RIGHT\") (\"PSET\" . ((\"k\" . v)...))"
  "ename 或 nil"
  "示例: (at-bim:ai-wall '((0 0) (6000 0) (6000 4000)) 200 3000 0.0 nil)"
  (if (or (null pts) (< (length pts) 2) (null th) (<= th 0.0)
          (null h) (<= h 0.0) (null z))
      (progn
        (princ "\nat-bim:ai-wall: 参数不合法（需要 pts/th/h/z，th/h 必须为正）。")
        nil)
      (progn
        (setq cp (at-bim:closed-pts pts)
              p2 (car cp)
              closed (cadr cp)
              justify (at-bim:opt opts "JUSTIFY" "CENTER"))
        (if (and (not closed) (< (length p2) 2))
            (progn (princ "\nat-bim:ai-wall: 有效点不足。") nil)
            (progn
              ;; 闭合环（房间外墙）：外环实体 - 内环实体，避免"内外环拼接"在接缝处漏一段
              (if closed
                  (progn
                    (setq sa (at-bim:poly-signed-area p2))
                    (if (> sa 0.0)
                        (setq po (at-bim:offset-side p2 (/ (float th) -2.0) T)
                              pi (at-bim:offset-side p2 (/ (float th) 2.0) T))
                        (setq po (at-bim:offset-side p2 (/ (float th) 2.0) T)
                              pi (at-bim:offset-side p2 (/ (float th) -2.0) T)))
                    (setq outline po
                          inner pi)
                    (setq en (at-bim:make-solid po (float z) (float h) *at-bim:layer-wall*))
                    (if en
                        (progn
                          (setq ei (at-bim:make-solid pi (- (float z) 1.0)
                                                      (+ (float h) 2.0)
                                                      *at-bim:layer-wall*))
                          (if ei
                              (progn
                                (if (null (at-bim:bool "SUBTRACT" en ei))
                                    (princ "\nat-bim:ai-wall: 闭合墙扣内环失败，保留外轮廓。"))
                                (vl-catch-all-apply 'entdel (list ei)))))))
                  (progn
                    (setq outline (at-bim:wall-outline p2 (float th) justify closed)
                          inner nil)
                    (setq en (at-bim:make-solid outline (float z) (float h)
                                                *at-bim:layer-wall*))))
              (if (null en)
                  nil
                  (progn
                    (setq level (at-bim:opt opts "LEVEL" (at-bim:default-level)))
                    (setq typ (at-bim:opt opts "TYPE" (strcat "WALL-" (itoa (fix th)))))
                    (setq pset (at-bim:opt opts "PSET" nil))
                    (if (at-bim:type-get typ)
                        (setq pset (append pset (at-bim:type-get typ))))
                    (setq id (at-bim:new-id "WALL" level))
                    (at-bim:tag en id 1)
                    (setq data (list (cons "VERSION" 1)
                                     (cons "ID" id)
                                     (cons "CLASS" "WALL")
                                     (cons "TYPE" typ)
                                     (cons "LEVEL" level)
                                     (cons "PARAMS" (list (cons "PTS" p2)
                                                          (cons "TH" (float th))
                                                          (cons "H" (float h))
                                                          (cons "Z" (float z))
                                                          (cons "JUSTIFY" justify)
                                                          (cons "CLOSED" closed)))
                                     (cons "OUTLINE" outline)
                                     (cons "PSET" pset)))
                    (if inner (setq data (cons (cons "INNER" inner) data)))
                    (setq mat (at-bim:opt opts "MATERIAL" nil))
                    (if mat (setq data (cons (cons "MATERIAL" mat) data)))
                    (at-bim:set-data en data)
                    (princ (strcat "\n墙 " id " 已生成（"
                                   (itoa (length p2)) " 点，厚 "
                                   (rtos th 2 0) "，高 " (rtos h 2 0) "）。"))
                    en)))))))

(defun at-bim:wall (/ pts p th h z en env lv lh)
  "画 BIM 墙：连续拾取中心线点，按墙厚与层高生成三维墙实体。"
  "nil"
  "示例: (at-bim:wall)"
  (@:help '("画 BIM 墙：拾取中心线 → 墙厚 → 墙高，生成三维墙实体"))
  (at-bim:proj-init)
  (setq lv (at-bim:proj-get "LEVELS"))
  (setq lh 3000.0)
  (if (and lv (car lv) (assoc "HEIGHT" (car lv)))
      (setq lh (float (cdr (assoc "HEIGHT" (car lv))))))
  (@:prompt "指定墙中心线起点:")
  (setq p (getpoint))
  (if (null p)
      (princ "\n已取消。")
      (progn
        (setq pts (list (trans p 1 0)))
        (while (setq p (getpoint (trans (car (reverse pts)) 0 1) "\n下一点(回车结束):"))
          (setq pts (append pts (list (trans p 1 0)))))
        (if (< (length pts) 2)
            (princ "\n至少需要两个点。")
            (progn
              (setq th (getint (strcat "\n墙厚<200>:")))
              (if (null th) (setq th 200))
              (setq h (getdist (strcat "\n墙高<" (rtos lh 2 0) ">:")))
              (if (null h) (setq h lh))
              (setq z (caddr (car pts)))
              (setq env (at-bim:env-save))
              (command "_.UNDO" "Begin")
              (setq en (at-bim:ai-wall pts th h z nil))
              (command "_.UNDO" "End")
              (at-bim:env-restore env)
              (if en
                  (princ (strcat "\n墙已生成，高度 " (rtos h 2 0) "。"))
                  (princ "\n墙生成失败。"))))))
  (princ))

(princ)

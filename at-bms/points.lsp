;;; at-bms/points.lsp — 点位清单

(defun at-bms:ai-point-list (ss opts / rules rows i e d blk attrs typ id floor room
                                 protocol point model remark qty energy row n)
  "AI 入口：从点位块/属性提取点位表。
ss：选择集/nil=全图 INSERT；opts 字符串键：rules（规则表）、rooms（房间图层）、
include-unmatched（T 时保留未匹配类型的 INSERT）。
返回行 alist 列表：(id/type/block/floor/room/protocol/point/model/qty/remark/energy)；
无匹配返回 nil 并 princ。"
  "list 或 nil"
  "(at-bms:ai-point-list nil nil)"
  (setq rules (at-bms:--opt opts "rules" (at-bms:--rules))
        rows nil n 0)
  (foreach e (at-bms:--ents ss)
    (setq d (entget e))
    (if (= (cdr (assoc 0 d)) "INSERT")
        (progn
          (setq blk (cdr (assoc 2 d))
                typ (at-bms:--type-of blk rules))
          (if (or typ (at-bms:--opt opts "include-unmatched" nil))
              (progn
                (setq attrs (at-bms:--attrs e)
                      n (1+ n)
                      id (at-bms:--attr-val attrs "id")
                      floor (at-bms:--attr-val attrs "floor")
                      room (at-bms:--attr-val attrs "room"))
                (if (or (null id) (= id "")) (setq id (strcat blk "-" (itoa n))))
                (if (null floor) (setq floor ""))
                (if (or (null room) (= room ""))
                    (setq room (at-bms:--room-at (cdr (assoc 10 d)) opts)))
                (setq protocol (at-bms:--attr-val attrs "protocol")
                      point (at-bms:--attr-val attrs "point")
                      model (at-bms:--attr-val attrs "model")
                      qty (at-bms:--attr-val attrs "qty")
                      remark (at-bms:--attr-val attrs "remark")
                      energy (at-bms:--attr-val attrs "energy"))
                (if (null protocol) (setq protocol ""))
                (if (null point) (setq point ""))
                (if (null model) (setq model ""))
                (if (null qty) (setq qty "1"))
                (if (null remark) (setq remark ""))
                (if (null energy) (setq energy ""))
                (if (null typ) (setq typ "未知"))
                (setq row (list (cons "id" id) (cons "type" typ)
                                (cons "block" blk) (cons "floor" floor)
                                (cons "room" room) (cons "protocol" protocol)
                                (cons "point" point) (cons "model" model)
                                (cons "qty" qty) (cons "remark" remark)
                                (cons "energy" energy)))
                (setq rows (cons row rows)))))))
  (if rows (reverse rows)
      (progn (princ "\nat-bms:ai-point-list: 未找到匹配点位块。") nil)))

(defun at-bms:point-table (/ rows)
  "命令入口：打印点位清单摘要。"
  "list 或 nil"
  "(at-bms:point-table)"
  (setq rows (at-bms:ai-point-list nil nil))
  (princ (strcat "\n===== 智能建筑点位表（" (itoa (length rows)) " 条）====="))
  (foreach r rows
    (princ (strcat "\n" (cdr (assoc "id" r)) " [" (cdr (assoc "type" r)) "] "
                   "楼层=" (cdr (assoc "floor" r)) " 房间=" (cdr (assoc "room" r))
                   " 协议=" (cdr (assoc "protocol" r)))))
  (princ)
  rows)

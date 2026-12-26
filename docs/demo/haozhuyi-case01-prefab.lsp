;;; 演示案例 01：装配式 BOM/状态 → 数字交付包
;;; 入口：(haozhuyi-demo:case01 "w:/tmp/demo01")
(defun haozhuyi-demo:case01 (out-dir / bom row id st art r path manifest verify)
  "运行案例 01，返回摘要 alist；失败返回 nil。"
  "alist 或 nil"
  "(haozhuyi-demo:case01 \"w:/tmp/demo01\")"
  (if (or (null prefabricated-building:ai-prefab-bom) (null at-digital:ai-handover-build))
      (progn (princ "\n[case01] 缺少 prefabricated-building 或 at-digital。") nil)
      (progn
        (setq bom (prefabricated-building:ai-prefab-bom nil nil))
        (if (null bom)
            (progn (princ "\n[case01] 当前图纸没有装配式构件可提取。") nil)
            (progn
              (setq row (car (cdr (assoc "items" bom)))
                    id (if row (cdr (assoc "id" row)) "PC-01"))
              (setq st (prefabricated-building:ai-prefab-status-set id "production" "demo"))
              (setq path (strcat out-dir "/prefab.json"))
              (prefabricated-building:ai-prefab-export path)
              (setq manifest (at-digital:ai-handover-build
                              (list (cons "project" "好逐易案例01-装配式")
                                    (cons "include-prefab" T)
                                    (cons "include-bms" nil)
                                    (cons "include-site" nil))
                              out-dir))
              (setq verify (if manifest (at-digital:ai-handover-verify out-dir) nil))
              (list (cons "bom_count" (cdr (assoc "count" bom)))
                    (cons "status" (if st T nil))
                    (cons "manifest" manifest)
                    (cons "verify" (if verify (cdr (assoc "ok" verify)) nil))))))))

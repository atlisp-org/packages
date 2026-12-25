;;; 演示案例 05：施工场地布置 → site.json
;;; 入口：(haozhuyi-demo:case05 "w:/tmp/demo05/site.json")
;;; 注意：本脚本会在当前图纸 SITE-* 图层创建图元；演示后按需清理。
(defun haozhuyi-demo:case05 (path / r1 r2 r3 r4 q ex)
  "运行案例 05，返回摘要 alist；失败返回 nil。"
  "alist 或 nil"
  "(haozhuyi-demo:case05 \"w:/tmp/demo05/site.json\")"
  (if (null at-site:ai-tower-crane)
      (progn (princ "\n[case05] 缺少 at-site。") nil)
      (progn
        (setq r1 (at-site:ai-tower-crane '(0 0 0) 50000 (list (cons "id" "TC-01")))
              r2 (at-site:ai-site-road (list (list 0 -10000) (list 60000 -10000)) 6000 nil)
              r3 (at-site:ai-site-fence (list (list -5000 -15000) (list 65000 -15000)
                                              (list 65000 15000)) nil)
              r4 (at-site:ai-site-temp-area (list 40000 -5000 0) 6000 4000 "堆场" nil)
              q (at-site:ai-site-quantities nil nil)
              ex (at-site:ai-site-export path))
        (list (cons "crane" (cdr (assoc "crane" q)))
              (cons "road_length" (cdr (assoc "road_length" q)))
              (cons "fence_length" (cdr (assoc "fence_length" q)))
              (cons "temp_count" (cdr (assoc "temp_count" q)))
              (cons "export" ex)))))

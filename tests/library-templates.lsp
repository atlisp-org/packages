;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; tests/library-templates.lsp — LB-P1-2 图框/图例/明细表模板复用自测
;; 用法（CAD 中，加载 at-library / at-pm / at-arch 后）:
;;   (load "tests/library-templates.lsp")
;;   (@tests:library-templates-run)
;; 会创建少量测试图元/自定义块并在结束时清理；请在临时图纸中运行。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq @tests:libtpl-pass 0
      @tests:libtpl-fail 0
      @tests:libtpl-fails nil)

(defun @tests:libtpl-check (name cond)
  "内部：记录一条模板复用断言。"
  "T 或 nil"
  "(@tests:libtpl-check \"x\" T)"
  (if cond
      (progn (setq @tests:libtpl-pass (1+ @tests:libtpl-pass)) T)
      (progn
        (setq @tests:libtpl-fail (1+ @tests:libtpl-fail)
              @tests:libtpl-fails (cons name @tests:libtpl-fails))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun @tests:libtpl-opt (alist key / pair)
  "内部：取字符串键 alist 字段。"
  "值或 nil"
  "(@tests:libtpl-opt '((\"a\" . 1)) \"a\")"
  (setq pair (assoc key alist))
  (if pair (cdr pair) nil))

(defun @tests:libtpl-block-count (/ n out)
  "内部：统计当前图纸块定义数量。"
  "整数"
  "(@tests:libtpl-block-count)"
  (setq n (tblnext "BLOCK" T) out 0)
  (while n
    (setq out (1+ out) n (tblnext "BLOCK")))
  out)

(defun @tests:libtpl-ensure-block (name / ok)
  "内部：确保测试用块定义存在（仅临时测试图纸使用）。"
  "T 或 nil"
  "(@tests:libtpl-ensure-block \"LP12_CUSTOM_FRAME\")"
  (if (not (tblsearch "BLOCK" name))
      (progn
        (setq ok (entmake
                  (list '(0 . "BLOCK") '(8 . "0")
                        (cons 2 name) '(70 . 0) '(10 0.0 0.0 0.0))))
        (if ok
            (entmake '((0 . "LINE") (8 . "0")
                       (10 0.0 0.0 0.0) (11 100.0 60.0 0.0))))
        (if ok
            (entmake '((0 . "ENDBLK") (8 . "0"))))))
  (if (tblsearch "BLOCK" name) T nil))

(defun @tests:libtpl-del (ents)
  "内部：删除测试创建的实体（不删除块定义）。"
  "删除数量"
  "(@tests:libtpl-del ents)"
  (setq ents (if (listp ents) ents (if ents (list ents) nil)))
  (foreach e ents
    (if (and e (= 'ename (type e)) (entget e))
        (vl-catch-all-apply 'entdel (list e))))
  (length ents))

(defun @tests:library-templates-run (/ r1 r2 r3 p1 p2 p3 p4 p5 p6 p7 rl rb rn
                                      ins b0 b1 b2 items rows found spec rarch
                                      f1 f2)
  "运行图框/图例/明细表模板复用自测，返回 ((pass . n) (fail . n) (fails . ...))。"
  "alist"
  "(@tests:library-templates-run)"
  (setq @tests:libtpl-pass 0
        @tests:libtpl-fail 0
        @tests:libtpl-fails nil)
  (princ "\n=== LB-P1-2 图框/图例/明细表模板复用自测 ===")

  ;; 1) 自定义块名 + 重复块定义边界
  (@tests:libtpl-ensure-block "LP12_CUSTOM_FRAME")
  (setq b0 (@tests:libtpl-block-count)
        r1 (at-library:ai-frame
            "A3" "横" '(0 0 0) '(("block" . "LP12_CUSTOM_FRAME")))
        b1 (@tests:libtpl-block-count))
  (@tests:libtpl-check "自定义图框未降级"
    (and r1 (not (@tests:libtpl-opt r1 "degraded"))))
  (@tests:libtpl-check "自定义图框来源/版本非空"
    (and (= "custom-block" (@tests:libtpl-opt r1 "template_source"))
         (stringp (@tests:libtpl-opt r1 "template_version"))
         (/= "" (@tests:libtpl-opt r1 "template_version"))))
  (@tests:libtpl-check "自定义图框返回实体"
    (and (@tests:libtpl-opt r1 "entity")
         (> (length (@tests:libtpl-opt r1 "entities")) 0)))
  (@tests:libtpl-check "首次插入未新增重复块定义" (= b0 b1))
  (setq r2 (at-library:ai-frame
            "A3" "横" '(500 0 0) '(("block" . "LP12_CUSTOM_FRAME")))
        b2 (@tests:libtpl-block-count))
  (@tests:libtpl-check "重复调用复用块定义"
    (and r2 (@tests:libtpl-opt r2 "block_existed")
         (null (@tests:libtpl-opt r2 "duplicate_definition"))))
  (@tests:libtpl-check "重复调用块定义数不变" (= b1 b2))
  (@tests:libtpl-del (@tests:libtpl-opt r1 "entities"))
  (@tests:libtpl-del (@tests:libtpl-opt r2 "entities"))

  ;; 2) 缺失自定义模板显式降级
  (setq r3 (at-library:ai-frame
            "A3" "横" '(0 0 0) '(("block" . "LP12_MISSING_FRAME"))))
  (@tests:libtpl-check "缺失自定义块显式降级"
    (and r3 (@tests:libtpl-opt r3 "degraded")
         (= "custom-block-missing" (@tests:libtpl-opt r3 "reason"))
         (null (@tests:libtpl-opt r3 "entity"))))

  ;; 3) 图例/明细表覆盖自定义块名，并输出模板来源/版本
  (setq ins (entmakex (list '(0 . "INSERT") '(8 . "0")
                            '(2 . "LP12_CUSTOM_FRAME") '(10 0.0 0.0 0.0))))
  (setq rl (at-library:ai-legend '(10000 10000 0) nil))
  (setq items (@tests:libtpl-opt rl "items"))
  (@tests:libtpl-check "图例来源/版本非空且未降级"
    (and rl (not (@tests:libtpl-opt rl "degraded"))
         (stringp (@tests:libtpl-opt rl "template_source"))
         (/= "" (@tests:libtpl-opt rl "template_source"))
         (stringp (@tests:libtpl-opt rl "template_version"))
         (/= "" (@tests:libtpl-opt rl "template_version"))))
  (@tests:libtpl-check "图例包含自定义块名"
    (and (> (@tests:libtpl-opt rl "count") 0)
         (member "LP12_CUSTOM_FRAME" items)))
  (@tests:libtpl-del (@tests:libtpl-opt rl "entities"))

  (setq rb (at-library:ai-bom '(20000 10000 0) nil))
  (setq rows (@tests:libtpl-opt rb "rows"))
  (setq found nil)
  (foreach row rows
    (if (member "LP12_CUSTOM_FRAME" row) (setq found T)))
  (@tests:libtpl-check "明细表来源/版本非空且未降级"
    (and rb (not (@tests:libtpl-opt rb "degraded"))
         (stringp (@tests:libtpl-opt rb "template_source"))
         (/= "" (@tests:libtpl-opt rb "template_source"))
         (stringp (@tests:libtpl-opt rb "template_version"))
         (/= "" (@tests:libtpl-opt rb "template_version"))))
  (@tests:libtpl-check "明细表包含自定义块名"
    (and (> (@tests:libtpl-opt rb "count") 0) found))
  (@tests:libtpl-del (@tests:libtpl-opt rb "entities"))

  ;; 图例显式自定义块名列表（不依赖布局扫描）
  (setq rl (at-library:ai-legend
            '(30000 10000 0)
            '(("blocks" . ("LP12_CUSTOM_FRAME" "LP12_SECOND")))))
  (@tests:libtpl-check "图例支持显式自定义块名"
    (and (= 2 (@tests:libtpl-opt rl "count"))
         (member "LP12_SECOND" (@tests:libtpl-opt rl "items"))))
  (@tests:libtpl-del (@tests:libtpl-opt rl "entities"))
  (@tests:libtpl-del ins)

  ;; 4) 标准节点缺失模板显式降级（不联网）
  (setq rn (at-library:ai-standard-node "LP12-NO-SUCH-NODE" '(0 0 0) 1.0 nil))
  (@tests:libtpl-check "缺失标准节点显式降级"
    (and rn (@tests:libtpl-opt rn "degraded")
         (= "template-missing" (@tests:libtpl-opt rn "reason"))
         (stringp (@tests:libtpl-opt rn "template_version"))))

  ;; 5) at-pm 组合入口：自定义块优先；缺失块显式降级到既有图框
  (if @pm:ai-insert-frame-ex
      (progn
        (setq p1 (@pm:ai-insert-frame-ex
                  "A3" '(40000 0 0) t
                  '(("block" . "LP12_CUSTOM_FRAME"))))
        (@tests:libtpl-check "at-pm 自定义图框复用块"
          (and p1 (not (@tests:libtpl-opt p1 "degraded"))
               (= "custom-block" (@tests:libtpl-opt p1 "template_source"))))
        (@tests:libtpl-del (@tests:libtpl-opt p1 "entities"))
        (setq p2 (@pm:ai-insert-frame-ex
                  "A3" '(45000 0 0) t
                  '(("block" . "LP12_MISSING_FRAME"))))
        (@tests:libtpl-check "at-pm 缺失自定义块显式降级"
          (and p2 (@tests:libtpl-opt p2 "degraded")
               (= "custom-block-missing" (@tests:libtpl-opt p2 "reason"))
               (> (length (@tests:libtpl-opt p2 "entities")) 0)))
        (@tests:libtpl-del (@tests:libtpl-opt p2 "entities"))))

  ;; 6) at-arch 组合入口：spec 接入图框/明细表模板并回传来源/降级
  (if at-arch:ai-arch-plan
      (progn
        (setq spec
              (list
               (cons "project" "LP12")
               (cons "sheet" "A-101")
               (cons "frame"
                     (list (cons "size" "A3")
                           (cons "orient" "横")
                           (cons "pt" '(60000 0 0))
                           (cons "block" "LP12_CUSTOM_FRAME")))
               (cons "bom" (list (cons "pt" '(70000 0 0))))
               (cons "nodes" '("LP12-NO-SUCH-NODE")))
              rarch (at-arch:ai-arch-plan spec '(0 0 0))
              f1 (@tests:libtpl-opt rarch "frame")
              f2 (@tests:libtpl-opt rarch "nodes"))
        (@tests:libtpl-check "at-arch 输出图框模板来源/版本"
          (and f1 (not (@tests:libtpl-opt f1 "degraded"))
               (= "custom-block" (@tests:libtpl-opt f1 "template_source"))
               (stringp (@tests:libtpl-opt f1 "template_version"))))
        (@tests:libtpl-check "at-arch 缺模板显式降级并列出原因"
          (and rarch (@tests:libtpl-opt rarch "degraded")
               (> (length (@tests:libtpl-opt rarch "degraded_reasons")) 0)
               f2 (not (null f2))))
        (@tests:libtpl-del (@tests:libtpl-opt rarch "entities"))))

  (princ (strcat "\n结果: " (itoa @tests:libtpl-pass) " 通过, "
                 (itoa @tests:libtpl-fail) " 失败"))
  (list (cons "pass" @tests:libtpl-pass)
        (cons "fail" @tests:libtpl-fail)
        (cons "fails" (reverse @tests:libtpl-fails))))

(princ)

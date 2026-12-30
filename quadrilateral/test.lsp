;; quadrilateral/test.lsp — 纯逻辑自测（不绘图、不点选）
;; 用法（CAD 中，先安装/加载本包使 quad-io.lsp 已加载）:
;;   (load "quadrilateral/test.lsp")
;;   (quadrilateral:test-run)
;;
;; 覆盖 CSV 解析/错误分支与 quad-core.lsp 四边形识别纯函数，不写图元、不改系统变量。
;; 返回值：T 全部通过 / nil 有失败或依赖未加载。

(setq quadrilateral:*test-pass* 0
      quadrilateral:*test-fail* 0
      quadrilateral:*test-fails* nil)

(defun quadrilateral:test-check (name ok)
  (if ok
    (progn (setq quadrilateral:*test-pass* (1+ quadrilateral:*test-pass*)) T)
    (progn
      (setq quadrilateral:*test-fail* (1+ quadrilateral:*test-fail*)
            quadrilateral:*test-fails* (cons name quadrilateral:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun quadrilateral:test-run (/ r tmp f sq sq2 r2 eds gw)
  (setq quadrilateral:*test-pass* 0
        quadrilateral:*test-fail* 0
        quadrilateral:*test-fails* nil)
  (if (or (null quadrilateral:csv-fields)
          (null quadrilateral:ai-export)
          (null quadrilateral:ai-import))
      (progn
        (princ "\nquadrilateral:test-run: 请先加载 quad-io.lsp（安装本包后自动加载）。")
        nil)
      (progn
        (princ "\n=== quadrilateral 纯逻辑自测 ===")

        ;; csv-fields 拆分
        (quadrilateral:test-check "csv-fields 三列"
          (equal '("1" "2" "3") (quadrilateral:csv-fields "1,2,3")))
        (quadrilateral:test-check "csv-fields 表头"
          (equal '("ID" "X1" "Y1") (quadrilateral:csv-fields "ID,X1,Y1")))
        (quadrilateral:test-check "csv-fields 空字段"
          (equal '("a" "" "c") (quadrilateral:csv-fields "a,,c")))
        (quadrilateral:test-check "csv-fields 末尾逗号"
          (equal '("1" "") (quadrilateral:csv-fields "1,")))
        (quadrilateral:test-check "csv-fields 单字段"
          (equal '("abc") (quadrilateral:csv-fields "abc")))

        ;; 导入逐行校验（纯逻辑）
        (setq r (quadrilateral:parse-row "ID,X1,Y1,X2,Y2,X3,Y3,X4,Y4"))
        (quadrilateral:test-check "parse-row 识别表头"
          (and (= "header" (car r)) (null (caddr r))))
        (setq r (quadrilateral:parse-row "1,0,0,100,0,100,50,0,50"))
        (quadrilateral:test-check "parse-row 合法数据行"
          (and (= "ok" (car r)) (= 4 (length (caddr r)))
               (equal '(100.0 0.0 0.0) (cadr (caddr r)))
               (equal '(0.0 50.0 0.0) (car (reverse (caddr r))))))
        (setq r (quadrilateral:parse-row "1,0,0,100"))
        (quadrilateral:test-check "parse-row 列数不足跳过"
          (and (= "skip" (car r))
               (vl-string-search "列数" (cadr r))))
        (setq r (quadrilateral:parse-row "1,0,0,abc,0,100,50,0,50"))
        (quadrilateral:test-check "parse-row 非数字坐标跳过"
          (and (= "skip" (car r))
               (vl-string-search "不是数字" (cadr r))))
        (setq r (quadrilateral:parse-row "1,0,0,100,0,100,50,0,0"))
        (quadrilateral:test-check "parse-row 退化四边形跳过"
          (and (= "skip" (car r))
               (vl-string-search "面积为 0" (cadr r))))
        (quadrilateral:test-check "parse-row 行内空格容错"
          (= "ok" (car (quadrilateral:parse-row
                         " 1, 0 , 0, 100.5, 0, 100.5, 50, 0, 50 "))))
        ;; 图层检查（仅探测已存在的图层，不写图元）
        (quadrilateral:test-check "ensure-layer 已存在图层直接返回"
          (= "0" (quadrilateral:ensure-layer "0")))
        (quadrilateral:test-check "ensure-layer 空图层回落当前层"
          (= (strcase (getvar "clayer"))
             (strcase (quadrilateral:ensure-layer ""))))

        ;; ai-export 参数错误分支
        (quadrilateral:test-check "ai-export 空参数返回 nil"
          (null (quadrilateral:ai-export nil nil)))

        ;; ai-import 文件不存在分支
        (quadrilateral:test-check "ai-import 文件不存在返回 nil"
          (null (quadrilateral:ai-import
                  (vl-filename-mktemp "quad-missing.csv") nil)))

        ;; ai-import 仅表头（无数据行）返回 nil
        (setq tmp (vl-filename-mktemp "quadtest.csv"))
        (setq f (open tmp "w"))
        (if f
          (progn
            (write-line "ID,X1,Y1,X2,Y2,X3,Y3,X4,Y4" f)
            (close f)))
        (quadrilateral:test-check "ai-import 仅表头返回 nil"
          (null (quadrilateral:ai-import tmp nil)))
        (if (findfile tmp) (vl-file-delete tmp))

        ;; 四边形识别纯逻辑（quad-core.lsp 随包加载；未加载则跳过）
        (if (and quadrilateral:poly-quad quadrilateral:poly-edges
                 quadrilateral:graph-quads quadrilateral:norm-pairs
                 quadrilateral:find-quads quadrilateral:core-segments)
          (progn
            (setq sq (list (cons '(0 0 0) 0.0) (cons '(100 0 0) 0.0)
                           (cons '(100 50 0) 0.0) (cons '(0 50 0) 0.0))
                  sq2 (list (cons '(0 0 0) 0.0) (cons '(100 0 0) 0.0)
                            (cons '(100 50 0) 0.0) (cons '(0 50 0) 0.5)))
            (quadrilateral:test-check "poly-quad 闭合 4 直线点"
              (equal 4 (length (quadrilateral:poly-quad sq T))))
            (quadrilateral:test-check "poly-quad 开放返回 nil"
              (null (quadrilateral:poly-quad sq nil)))
            (quadrilateral:test-check "poly-quad 含弧段返回 nil"
              (null (quadrilateral:poly-quad sq2 T)))
            (setq r2 (quadrilateral:norm-pairs
                       (append sq (list (cons '(0 0 0) 0.0))) nil))
            (quadrilateral:test-check "norm-pairs 去重末点并闭合"
              (and (equal 4 (length (car r2))) (cadr r2)))
            ;; 4 条独立边（含容差内端点偏移）构成 1 个 4 环
            (setq eds (list (list 'e1 '(0 0 0) '(100 0 0))
                            (list 'e2 '(100.0005 0 0) '(100 50 0))
                            (list 'e3 '(100 50 0) '(0 50 0))
                            (list 'e4 '(0 50 0) '(0 0 0))))
            (setq gw (quadrilateral:graph-quads eds))
            (quadrilateral:test-check "graph-quads 4 边成 4 环"
              (and (= 1 (length gw)) (equal 4 (length (car (car gw))))))
            (quadrilateral:test-check "graph-quads 3 边不成环"
              (null (quadrilateral:graph-quads (list (car eds) (cadr eds) (caddr eds)))))
            ;; 多段线 4 直线段（开放首尾相接由重复点闭合）同样可成环
            (setq gw (quadrilateral:graph-quads
                       (quadrilateral:poly-edges sq T 'pl)))
            (quadrilateral:test-check "poly-edges + graph-quads 闭合多段线"
              (= 1 (length gw)))
            ;; 纯函数识别入口：输入线段端点表 / 顶点表，输出四边形顶点序列
            (quadrilateral:test-check "core-segments 闭合多段线取 4 段"
              (= 4 (length (quadrilateral:core-segments sq T))))
            (setq gw (quadrilateral:find-quads
                       (list (list '(0 0 0) '(100 0 0))
                             (list '(100 0 0) '(100 50 0))
                             (list '(100 50 0) '(0 50 0))
                             (list '(0 50 0) '(0 0 0)))
                       nil))
            (quadrilateral:test-check "find-quads 4 线段输出 1 个 4 点四边形"
              (and (= 1 (length gw)) (equal 4 (length (car gw)))))
            (quadrilateral:test-check "find-quads 3 线段不输出四边形"
              (null (quadrilateral:find-quads
                      (list (list '(0 0 0) '(100 0 0))
                            (list '(100 0 0) '(100 50 0))
                            (list '(100 50 0) '(0 50 0)))
                      nil)))
            (setq gw (quadrilateral:find-quads
                       (quadrilateral:core-segments sq T)
                       (list (quadrilateral:poly-quad sq T))))
            (quadrilateral:test-check "find-quads 直接四边形与图识别合并保留预置项"
              (and (= 2 (length gw))
                   (equal 4 (length (car gw)))))
            (quadrilateral:test-check "find-quads 保留预置顶点顺序"
              (equal (quadrilateral:poly-quad sq T) (car gw)))
            ;; 标注偏移与样式解析（配置化）
            (if quadrilateral:offset-value
              (progn
                (quadrilateral:test-check "offset-value 缺省 750"
                  (equal 750.0 (quadrilateral:offset-value 1.0 nil)))
                (quadrilateral:test-check "offset-value 比例×系数"
                  (equal 1500.0 (quadrilateral:offset-value 2.0 750)))
                (quadrilateral:test-check "offset-value 自定义系数"
                  (equal 1000.0 (quadrilateral:offset-value 1.0 1000)))
                (quadrilateral:test-check "offset-value 非法系数回落 750"
                  (equal 750.0 (quadrilateral:offset-value 1.0 -5)))
                (quadrilateral:test-check "offset-value 数字字符串系数"
                  (equal 250.0 (quadrilateral:offset-value 0.5 "500")))))
            (if quadrilateral:dimstyle-name
              (progn
                (quadrilateral:test-check "dimstyle-name 空返回 nil"
                  (null (quadrilateral:dimstyle-name "")))
                (quadrilateral:test-check "dimstyle-name 不存在返回 nil"
                  (null (quadrilateral:dimstyle-name "___NO_SUCH_DIMSTYLE___")))))
            ;; 标注预览与回滚辅助（纯逻辑）
            (if quadrilateral:quad-summary
              (progn
                (setq gw (quadrilateral:quad-summary (quadrilateral:poly-quad sq T)))
                (quadrilateral:test-check "quad-summary 返回 4 边 2 对角长"
                  (and (= 6 (length gw))
                       (equal '(100.0 50.0 100.0 50.0)
                              (list (nth 0 gw) (nth 1 gw) (nth 2 gw) (nth 3 gw))
                              0.0001)))
                (quadrilateral:test-check "quad-summary 非法输入返回 nil"
                  (null (quadrilateral:quad-summary nil)))))
            (if quadrilateral:limit-quads
              (progn
                (setq gw (list sq sq sq sq sq sq sq))
                (quadrilateral:test-check "limit-quads DEMO 上限 6"
                  (= 6 (length (quadrilateral:limit-quads gw "DEMO"))))
                (quadrilateral:test-check "limit-quads 非 DEMO 原样返回"
                  (= 7 (length (quadrilateral:limit-quads gw "FULL"))))))
            (if quadrilateral:rollback-entities
              (quadrilateral:test-check "rollback-entities 空表返回 0"
                (= 0 (quadrilateral:rollback-entities nil))))))
        (setq r (zerop quadrilateral:*test-fail*))
        (princ (strcat "\n结果: " (itoa quadrilateral:*test-pass*) " 通过 / "
                       (itoa quadrilateral:*test-fail*) " 失败"))
        (if (not r)
          (progn (princ "\n失败项: ")
                 (foreach x (reverse quadrilateral:*test-fails*)
                   (princ (strcat x " ")))))
        (princ)
        r)))

(princ "\n;; quadrilateral tests loaded. Run (quadrilateral:test-run).\n")

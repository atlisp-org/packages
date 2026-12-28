;;; ============================================================
;;; at-hotel/test.lsp — 纯逻辑自测（不绘图、不点选）
;;; CAD 中加载后运行: (at-hotel:test-run)
;;; 返回值：T 全部通过 / nil 有失败。
;;; ============================================================

(setq at-hotel:*test-pass* 0
      at-hotel:*test-fail* 0
      at-hotel:*test-fails* nil)

(defun at-hotel:test-check (name cond)
  "记录单项测试结果。"
  "T 或 nil"
  "(at-hotel:test-check \"case\" T)"
  (if cond
    (progn
      (setq at-hotel:*test-pass* (1+ at-hotel:*test-pass*))
      T)
    (progn
      (setq at-hotel:*test-fail* (1+ at-hotel:*test-fail*)
            at-hotel:*test-fails* (cons name at-hotel:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)
  )
)

(defun at-hotel:test-near (name got exp tol)
  "浮点近似比较测试。"
  "T 或 nil"
  "(at-hotel:test-near \"area\" 100.0 100.0 1e-6)"
  (at-hotel:test-check name
    (and (numberp got) (<= (abs (- got exp)) tol)))
)

(defun at-hotel:test-run (/ r)
  "运行 at-hotel 纯逻辑自测，全部通过返回 T。"
  "T 或 nil"
  "(at-hotel:test-run)"
  (setq at-hotel:*test-pass* 0
        at-hotel:*test-fail* 0
        at-hotel:*test-fails* nil)
  (princ "\n=== at-hotel 纯逻辑自测 ===")

  (at-hotel:test-check "房号递增 L1-101"
    (= "L1-102" (at-hotel:next-room-no "L1-101")))
  (at-hotel:test-check "房号递增保留补零"
    (= "L1-100" (at-hotel:next-room-no "L1-099")))
  (at-hotel:test-check "房号递增无数字"
    (= "ROOM-1" (at-hotel:next-room-no "ROOM")))

  (at-hotel:test-near "面积 100x100 mm²"
    (at-hotel:poly-area '((0 0) (100 0) (100 100) (0 100)))
    10000.0 1e-6)
  (at-hotel:test-near "面积 m² 换算"
    (at-hotel:poly-area-m2 '((0 0) (1000 0) (1000 1000) (0 1000)))
    1.0 1e-9)
  (at-hotel:test-check "点表平移"
    (equal '((10 20) (11 21))
           (at-hotel:points-move '((0 0) (1 1)) 10 20)))
  (at-hotel:test-check "点关于水平轴镜像"
    (equal '(1.0 -2.0)
           (at-hotel:point-reflect '(1 2) '(0 0) '(10 0))))
  (at-hotel:test-check "点关于竖直轴镜像"
    (equal '(-1.0 2.0)
           (at-hotel:point-reflect '(1 2) '(0 0) '(0 10))))

  (at-hotel:test-check "饰面部位中文映射"
    (= "WALL" (at-hotel:finish-key "墙面")))
  (at-hotel:test-check "饰面部位英文映射"
    (= "CEILING" (at-hotel:finish-key "ceiling")))
  (at-hotel:test-check "饰面部位未知返回 nil"
    (null (at-hotel:finish-key "unknown")))
  (at-hotel:test-check "饰面 XDATA 键"
    (= "FIN_FLOOR" (at-hotel:finish-xkey "地面")))

  (at-hotel:test-check "XDATA 键值读取"
    (= "L1-101" (at-hotel:kv-get '("NO=L1-101" "TYPE=STD-K") "NO")))
  (at-hotel:test-check "XDATA 键值更新"
    (equal '("NO=L1-102" "TYPE=STD-K")
           (at-hotel:kv-put '("NO=L1-101" "TYPE=STD-K") "NO" "L1-102")))
  (at-hotel:test-check "XDATA 键值新增"
    (equal '("NO=L1-101" "FLOOR=L1")
           (at-hotel:kv-put '("NO=L1-101") "FLOOR" "L1")))

  (at-hotel:test-near "房间中心 X"
    (car (at-hotel:poly-centroid '((0 0) (100 0) (100 100) (0 100))))
    50.0 1e-9)
  (at-hotel:test-near "房间中心 Y"
    (cadr (at-hotel:poly-centroid '((0 0) (100 0) (100 100) (0 100))))
    50.0 1e-9)
  (at-hotel:test-check "包围盒"
    (equal '(0 0 100 50)
           (at-hotel:poly-bbox '((0 0) (100 50) (20 10)))))
  (at-hotel:test-check "房间条件匹配"
    (at-hotel:room-match-p
      '(("FLOOR" . "L1") ("TYPE" . "STD-K")) "L1" "STD-K"))
  (at-hotel:test-check "房间条件通配"
    (at-hotel:room-match-p
      '(("FLOOR" . "L1") ("TYPE" . "STD-K")) "*" ""))
  (at-hotel:test-check "房间条件不匹配"
    (null (at-hotel:room-match-p
            '(("FLOOR" . "L1") ("TYPE" . "STD-K")) "L2" "*")))
  (at-hotel:test-check "字符串比较"
    (and (< (at-hotel:str-compare "A" "B") 0)
         (= 0 (at-hotel:str-compare "abc" "ABC"))
         (> (at-hotel:str-compare "L2" "L1") 0)))
  (at-hotel:test-check "CSV 转义逗号"
    (= "a，b" (at-hotel:csv-cell "a,b")))
  (at-hotel:test-check "字符串拼接"
    (= "a,b,c" (at-hotel:join '("a" "b" "c") ",")))

  (at-hotel:test-near "字符串转实数"
    (at-hotel:to-real "12.5" 0.0) 12.5 1e-9)
  (at-hotel:test-check "空串转实数默认值"
    (= 3.0 (at-hotel:to-real "" 3.0)))
  (at-hotel:test-check "字符串转整数"
    (= 2 (at-hotel:to-int "2" 0)))
  (at-hotel:test-near "周长"
    (at-hotel:poly-perimeter '((0 0) (1000 0) (1000 1000) (0 1000)))
    4000.0 1e-6)
  (at-hotel:test-near "工程量汇总累加"
    (cadddr (car (at-hotel:quantity-upsert
                   (at-hotel:quantity-upsert nil "ST-01" "地面" "m²" 31.92)
                   "ST-01" "地面" "m²" 31.92)))
    63.84 1e-9)
  (at-hotel:test-check "点在多边形内"
    (at-hotel:point-in-poly-p '(50 50) '((0 0) (100 0) (100 100) (0 100))))
  (at-hotel:test-check "点在多边形外"
    (null (at-hotel:point-in-poly-p '(150 50) '((0 0) (100 0) (100 100) (0 100)))))
  (at-hotel:test-near "点到线段距离"
    (car (at-hotel:point-seg-info '(50 50) '(0 0) '(100 0))) 50.0 1e-9)
  (at-hotel:test-near "点到线段投影距离"
    (cadr (at-hotel:point-seg-info '(50 50) '(0 0) '(100 0))) 50.0 1e-9)
  (at-hotel:test-check "XML 转义"
    (= "a&amp;b&lt;c&gt;" (at-hotel:xml-escape "a&b<c>")))
  (at-hotel:test-check "字符串拆分"
    (equal '("1" "500" "900" "2100" "0")
           (at-hotel:split "1|500|900|2100|0" "|")))
  (at-hotel:test-check "饰面样式石材"
    (and (= "ANSI32" (cdr (assoc "PATTERN" (at-hotel:finish-style "ST-01"))))
         (= 120.0 (cdr (assoc "SCALE" (at-hotel:finish-style "ST-01"))))))
  (at-hotel:test-check "饰面样式涂料"
    (= 200.0 (cdr (assoc "SCALE" (at-hotel:finish-style "PT-01")))))
  (at-hotel:test-check "洞口解析"
    (equal '(1 500.0 900.0 2100.0 0.0 "" "OPEN")
           (at-hotel:opening-parse "1|500|900|2100|0")))
  (at-hotel:test-check "门窗洞口解析"
    (equal '(1 500.0 900.0 2100.0 0.0 "D-01" "DOOR")
           (at-hotel:opening-parse "1|500|900|2100|0|D-01|DOOR")))
  (at-hotel:test-check "洞口解析非法返回 nil"
    (null (at-hotel:opening-parse "bad")))
  (at-hotel:test-check "门窗分类防火门"
    (= "FIRE" (at-hotel:door-kind-classify "DOOR" "FHM-01")))
  (at-hotel:test-check "门窗分类卫生间门"
    (= "BATH" (at-hotel:door-kind-classify "DOOR" "BATH-01")))
  (at-hotel:test-check "门窗分类房门"
    (= "ROOM" (at-hotel:door-kind-classify "DOOR" "D-01")))
  (at-hotel:test-check "门窗分类窗"
    (= "WINDOW" (at-hotel:door-kind-classify "WINDOW" "W-01")))
  (at-hotel:test-check "防火门含闭门器"
    (at-hotel:str-has (nth 5 (at-hotel:door-spec "DOOR" "FHM-01" 1000 2100))
                      "闭门器"))
  (at-hotel:test-near "房门门扇宽"
    (nth 3 (at-hotel:door-spec "DOOR" "D-01" 900 2100)) 780.0 1e-6)
  (at-hotel:test-near "房门门扇高"
    (nth 4 (at-hotel:door-spec "DOOR" "D-01" 900 2100)) 2040.0 1e-6)
  (at-hotel:test-check "五金解析数量"
    (equal '(("房门锁" 1) ("合页" 3))
           (at-hotel:hardware-parse "房门锁+合页x3")))
  (at-hotel:test-check "五金汇总累加"
    (equal '(("合页" 6 2))
           (at-hotel:hardware-upsert
             (at-hotel:hardware-upsert nil "合页" 3) "合页" 3)))
  (at-hotel:test-check "CSV 拆分"
    (equal '("a" "b,c") (at-hotel:csv-split "a,\"b,c\"" ",")))

  (at-hotel:test-check "FF&E 目录查询"
    (= "双人床" (at-hotel:record-get
                  (at-hotel:ffe-catalog-get "BED-K") "NAME")))
  (at-hotel:test-check "FF&E 目录不存在返回 nil"
    (null (at-hotel:ffe-catalog-get "NOT-EXIST")))
  (at-hotel:test-check "卫生间房型判断"
    (at-hotel:wet-room-p '(("TYPE" . "BATH"))) )
  (at-hotel:test-check "普通房型判断"
    (null (at-hotel:wet-room-p '(("TYPE" . "STD-K")))))

  (setq r (zerop at-hotel:*test-fail*))
  (princ (strcat "\n结果: " (itoa at-hotel:*test-pass*) " 通过 / "
                 (itoa at-hotel:*test-fail*) " 失败"))
  (if (not r)
    (progn
      (princ "\n失败项: ")
      (foreach x (reverse at-hotel:*test-fails*) (princ (strcat x " ")))
    )
  )
  (princ)
  r
)

(princ "\n;; at-hotel tests loaded. Run (at-hotel:test-run).\n")
(princ)

;;; ============================================================
;;; at-hotel/schedule.lsp — 房间表与检查报告导出
;;; ============================================================

(defun at-hotel:ai-room-schedule (file / rows rooms rec)
  "导出房间基本表；返回二维表。file 非空时同时写 UTF-8 CSV。
  示例: (at-hotel:ai-room-schedule \"d:/hotel-rooms.csv\")"
  "二维表或 nil"
  "(at-hotel:ai-room-schedule \"d:/hotel-rooms.csv\")"
  (setq rooms (at-hotel:ai-room-list)
        rows (list (list "楼层" "房号" "房型" "饰面方案" "品牌标准" "面积m2")))
  (foreach rec rooms
    (setq rows
      (append rows
        (list
          (list
            (at-hotel:record-get rec "FLOOR")
            (at-hotel:record-get rec "NO")
            (at-hotel:record-get rec "TYPE")
            (at-hotel:record-get rec "SCHEME")
            (at-hotel:record-get rec "BRAND")
            (rtos (at-hotel:record-get rec "AREA") 2 2)))))
  )
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

(defun at-hotel:ai-check-report (file / issues rows item)
  "导出房间检查报告 CSV；返回二维表（房号 / 代码 / 说明）。
  示例: (at-hotel:ai-check-report \"d:/hotel-check.csv\")"
  "二维表或 nil"
  "(at-hotel:ai-check-report \"d:/hotel-check.csv\")"
  (setq issues (at-hotel:ai-room-check)
        rows (list (list "房号" "问题代码" "说明")))
  (foreach item issues
    (setq rows (append rows (list item)))
  )
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

(defun at-hotel:room-schedule (/ file rows)
  "交互命令：导出房间基本表 CSV。"
  "二维表或 nil"
  "(at-hotel:room-schedule)"
  (setq file (getfiled "导出房间表" "hotel-room-schedule" "csv" 1))
  (setq rows (at-hotel:ai-room-schedule file))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 间房基本信息。"))
  )
  rows
)

(defun at-hotel:check-report (/ file rows)
  "交互命令：导出房间检查报告 CSV 并在命令行提示。"
  "二维表或 nil"
  "(at-hotel:check-report)"
  (setq file (getfiled "导出房间检查报告" "hotel-check-report" "csv" 1))
  (setq rows (at-hotel:ai-check-report file))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 条检查问题。"))
  )
  rows
)

(defun at-hotel:quantity-upsert (rows code part unit qty /
                                 out hit row)
  "把一条工程量合并进汇总行表（按编号+部位+单位累加数量和房间数）。"
  "二维表"
  "(at-hotel:quantity-upsert rows \"ST-01\" \"地面\" \"m²\" 31.92)"
  (setq out nil hit nil)
  (foreach row rows
    (if (and (not hit)
             (= (strcase (at-hotel:str (nth 0 row))) (strcase (at-hotel:str code)))
             (= (nth 1 row) part)
             (= (nth 2 row) unit))
      (progn
        (setq out (cons (list (nth 0 row) (nth 1 row) (nth 2 row)
                              (+ (nth 3 row) qty) (1+ (nth 4 row))) out)
              hit T)
      )
      (setq out (cons row out))
    )
  )
  (if hit
    (reverse out)
    (append rows (list (list code part unit qty 1)))
  )
)

(defun at-hotel:ai-finish-quantity (file wall-height /
                                    rows rooms rec ent area perim h h-m items it
                                    open-area door-width wall-area skirt-len
                                    wet-code wet-area fcode wcode ccode scode tcode)
  "输出逐间饰面工程量表（面积 m² / 长度 m），返回二维表。
  wall-height: 墙高 mm，缺省 3000；file 非空时写 UTF-8 CSV。
  示例: (at-hotel:ai-finish-quantity \"d:/hotel-qty.csv\" 3000)"
  "二维表或 nil"
  "(at-hotel:ai-finish-quantity \"d:/hotel-qty.csv\" 3000)"
  (if (or (null wall-height) (not (numberp wall-height)) (<= wall-height 0.0))
    (setq wall-height 3000.0))
  (setq h wall-height h-m (/ wall-height 1000.0))
  (setq rows
    (list
      (list "楼层" "房号" "类型" "面积m2" "周长m" "墙高m"
            "地面编号" "地面面积m2"
            "墙面编号" "墙面面积m2"
            "天花编号" "天花面积m2"
            "踢脚编号" "踢脚长度m"
            "防水编号" "防水面积m2"
            "收口编号" "收口长度m")))
  (foreach rec (at-hotel:ai-room-list)
    (setq ent (at-hotel:record-get rec "ENT")
          area (at-hotel:record-get rec "AREA")
          perim (/ (at-hotel:poly-perimeter (at-hotel:poly-points ent)) 1000.0)
          items (at-hotel:ai-opening-detail-list (at-hotel:record-get rec "NO"))
          open-area 0.0 door-width 0.0)
    (foreach it items
      (setq open-area (+ open-area (* (nth 2 it) (nth 3 it))))
      (if (<= (nth 4 it) 1e-6)
        (setq door-width (+ door-width (nth 2 it)))
      )
    )
    (setq wall-area (max 0.0 (- (* perim h-m) (/ open-area 1000000.0)))
          skirt-len (max 0.0 (- perim (/ door-width 1000.0)))
          wet-code (at-hotel:room-finish-value rec "wet")
          wet-area (if (/= (at-hotel:trim wet-code) "") area 0.0)
          fcode (at-hotel:room-finish-value rec "floor")
          wcode (at-hotel:room-finish-value rec "wall")
          ccode (at-hotel:room-finish-value rec "ceiling")
          scode (at-hotel:room-finish-value rec "skirting")
          tcode (at-hotel:room-finish-value rec "trim"))
    (setq rows
      (append rows
        (list
          (list
            (at-hotel:record-get rec "FLOOR")
            (at-hotel:record-get rec "NO")
            (at-hotel:record-get rec "TYPE")
            (rtos area 2 2)
            (rtos perim 2 2)
            (rtos h-m 2 2)
            fcode (rtos area 2 2)
            wcode (rtos wall-area 2 2)
            ccode (rtos area 2 2)
            scode (rtos skirt-len 2 2)
            wet-code (rtos wet-area 2 2)
            tcode (rtos perim 2 2)))))
  )
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

(defun at-hotel:ai-finish-summary (file wall-height /
                                   qrows rows row fcode wcode ccode scode
                                   wcode2 tcode area wall-area ceil-area
                                   skirt-len wet-area trim-len)
  "按饰面编号汇总工程量，返回二维表（编号/部位/单位/数量/房间数）。
  wall-height: 墙高 mm，缺省 3000；file 非空时写 UTF-8 CSV。
  示例: (at-hotel:ai-finish-summary \"d:/hotel-qty-summary.csv\" 3000)"
  "二维表或 nil"
  "(at-hotel:ai-finish-summary \"d:/hotel-qty-summary.csv\" 3000)"
  (setq qrows (at-hotel:ai-finish-quantity nil wall-height)
        rows nil)
  (foreach row (cdr qrows)
    (setq fcode (nth 6 row)
          area (atof (nth 7 row))
          wcode (nth 8 row)
          wall-area (atof (nth 9 row))
          ccode (nth 10 row)
          ceil-area (atof (nth 11 row))
          scode (nth 12 row)
          skirt-len (atof (nth 13 row))
          wcode2 (nth 14 row)
          wet-area (atof (nth 15 row))
          tcode (nth 16 row)
          trim-len (atof (nth 17 row)))
    (if (/= (at-hotel:trim fcode) "")
      (setq rows (at-hotel:quantity-upsert rows fcode "地面" "m²" area)))
    (if (/= (at-hotel:trim wcode) "")
      (setq rows (at-hotel:quantity-upsert rows wcode "墙面" "m²" wall-area)))
    (if (/= (at-hotel:trim ccode) "")
      (setq rows (at-hotel:quantity-upsert rows ccode "天花" "m²" ceil-area)))
    (if (/= (at-hotel:trim scode) "")
      (setq rows (at-hotel:quantity-upsert rows scode "踢脚" "m" skirt-len)))
    (if (/= (at-hotel:trim wcode2) "")
      (setq rows (at-hotel:quantity-upsert rows wcode2 "防水" "m²" wet-area)))
    (if (/= (at-hotel:trim tcode) "")
      (setq rows (at-hotel:quantity-upsert rows tcode "收口" "m" trim-len)))
  )
  (setq rows (append (list (list "编号" "部位" "单位" "数量" "房间数")) rows))
  (if (and file (/= (at-hotel:str file) ""))
    (at-hotel:csv-write rows file)
  )
  rows
)

(defun at-hotel:finish-quantity (/ h file rows)
  "交互命令：导出逐间饰面工程量 CSV。"
  "二维表或 nil"
  "(at-hotel:finish-quantity)"
  (setq h (getdist "\n墙高 (mm) <3000>: "))
  (if (null h) (setq h 3000.0))
  (setq file (getfiled "导出逐间饰面工程量" "hotel-finish-quantity" "csv" 1))
  (setq rows (at-hotel:ai-finish-quantity file h))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 间房工程量。")))
  rows
)

(defun at-hotel:finish-summary (/ h file rows)
  "交互命令：导出饰面工程量汇总 CSV。"
  "二维表或 nil"
  "(at-hotel:finish-summary)"
  (setq h (getdist "\n墙高 (mm) <3000>: "))
  (if (null h) (setq h 3000.0))
  (setq file (getfiled "导出饰面工程量汇总" "hotel-finish-summary" "csv" 1))
  (setq rows (at-hotel:ai-finish-summary file h))
  (if file
    (princ (strcat "\nat-hotel: 已导出 "
                   (itoa (max 0 (1- (length rows)))) " 条饰面汇总。")))
  rows
)

(defun at-hotel:xml-escape (s / v i n ch out)
  "XML 文本转义：& < > \" 转为实体。"
  "字符串"
  "(at-hotel:xml-escape \"a&b\")"
  (setq v (at-hotel:str s) n (strlen v) i 1 out "")
  (while (<= i n)
    (setq ch (substr v i 1))
    (setq out
      (strcat out
        (cond
          ((= ch "&") "&amp;")
          ((= ch "<") "&lt;")
          ((= ch ">") "&gt;")
          ((= ch "\"") "&quot;")
          (t ch))))
    (setq i (1+ i))
  )
  out
)

(defun at-hotel:xml-cell (value header / style)
  "生成 SpreadsheetML 单元格 XML。"
  "字符串"
  "(at-hotel:xml-cell \"L1-101\" nil)"
  (setq style (if header " ss:StyleID=\"Header\"" ""))
  (strcat "<Cell" style "><Data ss:Type=\"String\">"
          (at-hotel:xml-escape value)
          "</Data></Cell>")
)

(defun at-hotel:xml-row (row header / out cell)
  "生成 SpreadsheetML 行 XML。"
  "字符串"
  "(at-hotel:xml-row '("房号" "面积") T)"
  (setq out "<Row>")
  (foreach cell row
    (setq out (strcat out (at-hotel:xml-cell cell header)))
  )
  (strcat out "</Row>")
)

(defun at-hotel:xml-write-sheet (fp name rows / first row)
  "向工作簿文件写入一个 Worksheet。"
  "T"
  "(at-hotel:xml-write-sheet fp \"房间表\" rows)"
  (write-line (strcat " <Worksheet ss:Name=\"" (at-hotel:xml-escape name) "\">") fp)
  (write-line "  <Table>" fp)
  (setq first T)
  (foreach row rows
    (write-line (strcat "   " (at-hotel:xml-row row first)) fp)
    (setq first nil)
  )
  (write-line "  </Table>" fp)
  (write-line " </Worksheet>" fp)
  T
)

(defun at-hotel:ai-export-workbook (file wall-height / fp rows)
  "把房间/饰面/FF&E/门窗/门套五金/工程量/检查报告导出为 Excel 多工作表 XML 工作簿。
  file: 输出 .xml 路径；wall-height: 墙高 mm，缺省 3000。成功返回文件路径。
  可用 Excel / WPS 直接打开（SpreadsheetML 2003 多 Sheet）。
  示例: (at-hotel:ai-export-workbook \"d:/hotel-workbook.xml\" 3000)"
  "字符串或 nil"
  "(at-hotel:ai-export-workbook \"d:/hotel-workbook.xml\" 3000)"
  (if (or (null file) (= (at-hotel:str file) ""))
    (progn (princ "\nat-hotel: 缺少工作簿输出路径。") nil)
    (progn
      (setq fp (at-hotel:open-write-utf8 file))
      (if (null fp)
        (progn (princ (strcat "\nat-hotel: 无法写入 " file)) nil)
        (progn
          (write-line "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" fp)
          (write-line "<?mso-application progid=\"Excel.Sheet\"?>" fp)
          (write-line "<Workbook xmlns=\"urn:schemas-microsoft-com:office:spreadsheet\"" fp)
          (write-line " xmlns:o=\"urn:schemas-microsoft-com:office:office\"" fp)
          (write-line " xmlns:x=\"urn:schemas-microsoft-com:office:excel\"" fp)
          (write-line " xmlns:ss=\"urn:schemas-microsoft-com:office:spreadsheet\">" fp)
          (write-line " <Styles>" fp)
          (write-line "  <Style ss:ID=\"Header\"><Font ss:Bold=\"1\"/>" fp)
          (write-line "   <Interior ss:Color=\"#D9E1F2\" ss:Pattern=\"Solid\"/></Style>" fp)
          (write-line " </Styles>" fp)
          (at-hotel:xml-write-sheet fp "房间表" (at-hotel:ai-room-schedule nil))
          (at-hotel:xml-write-sheet fp "饰面表" (at-hotel:ai-finish-schedule nil))
          (at-hotel:xml-write-sheet fp "FF&E清单" (at-hotel:ai-ffe-schedule nil))
          (at-hotel:xml-write-sheet fp "门窗表" (at-hotel:ai-opening-schedule nil))
          (at-hotel:xml-write-sheet fp "门套五金表" (at-hotel:ai-door-schedule nil))
          (at-hotel:xml-write-sheet fp "五金汇总" (at-hotel:ai-hardware-summary nil))
          (at-hotel:xml-write-sheet fp "逐间工程量" (at-hotel:ai-finish-quantity nil wall-height))
          (at-hotel:xml-write-sheet fp "饰面汇总" (at-hotel:ai-finish-summary nil wall-height))
          (at-hotel:xml-write-sheet fp "检查报告" (at-hotel:ai-check-report nil))
          (write-line "</Workbook>" fp)
          (close fp)
          (princ (strcat "\nat-hotel: 已导出 Excel 工作簿 " file))
          file
        )
      )
    )
  )
)

(defun at-hotel:export-workbook (/ file h)
  "交互命令：导出多工作表 Excel XML 工作簿。"
  "字符串或 nil"
  "(at-hotel:export-workbook)"
  (setq file (getfiled "导出 Excel 工作簿" "hotel-workbook" "xml" 1))
  (if file
    (progn
      (setq h (getdist "\n墙高 (mm) <3000>: "))
      (if (null h) (setq h 3000.0))
      (at-hotel:ai-export-workbook file h)
    )
  )
)

(princ "\n;; at-hotel schedule 已加载。\n")
(princ)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; quadrilateral/quad-io.lsp — 四边形数据导出/导入（CSV）
;; AI 入口 quadrilateral:ai-export / quadrilateral:ai-import，无交互。
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(vl-load-com)

(if (null entity:getdxf) (require 'entity:*))
(if (null pickset:to-list) (require 'pickset:*))

(@:add-menu "四边形标注" "导出四边" "(quadrilateral:export-csv)")
(@:add-menu "四边形标注" "导入四边" "(quadrilateral:import-csv)")

(defun quadrilateral:pl-points (e / d res x)
  "内部：取四点多段线/四段线的 4 个顶点。"
  "点表 / nil"
  "(quadrilateral:pl-points (car (entsel)))"
  (setq d (entget e))
  (if (null d)
      nil
      (progn
        (foreach x d
          (if (= 10 (car x)) (setq res (cons (cdr x) res))))
        (setq res (reverse res))
        (if (= 4 (length res)) res nil))))

(defun quadrilateral:ai-export (pls file / lst res f n e pts p i)
  "导出四边：把 4 顶点四边形导出为 CSV（ID,X1,Y1,...,X4,Y4）。
   pls 图元表/选择集，file 输出路径。返回导出数量，失败 nil。"
  "整数或 nil"
  "(quadrilateral:ai-export (ssget) \"C:/tmp/quad.csv\")"
  (setq lst (if (eq 'pickset (type pls)) (pickset:to-list pls) pls))
  (if (or (null lst) (null file))
      (progn (princ "quadrilateral:ai-export: 参数无效") nil)
      (progn
        (setq f (open file "w"))
        (if (null f)
            (progn (princ "quadrilateral:ai-export: 无法写文件") nil)
            (progn
              (write-line "ID,X1,Y1,X2,Y2,X3,Y3,X4,Y4" f)
              (setq n 0)
              (foreach e lst
                (setq pts (quadrilateral:pl-points e))
                (if pts
                    (progn
                      (setq n (1+ n))
                      (setq p (strcat (itoa n)))
                      (foreach q pts
                        (setq p (strcat p ","
                                        (rtos (car q) 2 3) ","
                                        (rtos (cadr q) 2 3))))
                      (write-line p f))))
              (close f)
              (if (> n 0) n nil))))))

(defun quadrilateral:csv-fields (s / res i st)
  "内部：按逗号拆分 CSV 行。"
  "字符串表"
  "(quadrilateral:csv-fields \"1,2,3\")"
  (setq res nil st 1 i 1)
  (while (<= i (strlen s))
    (if (= "," (substr s i 1))
        (progn
          (setq res (cons (substr s st (1- i)) res))
          (setq st (1+ i))))
    (setq i (1+ i)))
  (setq res (cons (substr s st) res))
  (reverse res))

(defun quadrilateral:str-trim (s)
  "内部：去掉字符串首尾空白。"
  "字符串"
  "(quadrilateral:str-trim \"  1.0 \")"
  (if (eq 'str (type s)) (vl-string-trim " \t\r\n" s) ""))

(defun quadrilateral:str-to-num (s / v)
  "内部：严格解析数字字符串，非法返回 nil。"
  "实数或 nil"
  "(quadrilateral:str-to-num \"12.5\")"
  (setq s (quadrilateral:str-trim s))
  (if (= s "")
      nil
      (progn
        (setq v (distof s))
        (if (numberp v) v nil))))

(defun quadrilateral:parse-row (line / fields i s v v1 v2 pts ok reason dup)
  "内部：逐行校验 CSV 数据行。返回 (状态 原因 点表)：
   状态 \"ok\" 数据行，\"header\" 表头行，\"skip\" 非法/跳过行。"
  "表 (状态 原因 点表)"
  "(quadrilateral:parse-row \"1,0,0,100,0,100,50,0,50\")"
  (setq fields (quadrilateral:csv-fields line))
  (cond
    ((and (> (length fields) 0)
          (member (strcase (quadrilateral:str-trim (car fields))) '("ID")))
     (list "header" "表头行" nil))
    ((vl-string-search "X1" line)
     (list "header" "表头行" nil))
    ((/= 9 (length fields))
     (list "skip" (strcat "列数应为 9，实际 " (itoa (length fields))) nil))
    (T
     (progn
       (setq ok T i 1 pts nil reason nil)
       (while (and ok (< i 9))
         (setq v1 (quadrilateral:str-to-num (nth i fields))
               v2 (quadrilateral:str-to-num (nth (1+ i) fields)))
         (cond
           ((null v1)
            (setq ok nil
                  reason (strcat "第 " (itoa (1+ i)) " 列不是数字: "
                                 (quadrilateral:str-trim (nth i fields)))))
           ((null v2)
            (setq ok nil
                  reason (strcat "第 " (itoa (+ i 2)) " 列不是数字: "
                                 (quadrilateral:str-trim (nth (1+ i) fields)))))
           (T
            (setq pts (append pts (list (list v1 v2 0.0))))))
         (setq i (+ i 2)))
       ;; 顶点重复或面积为 0 视为退化的无效四边形
       (if (and ok (quadrilateral:degenerate-p pts))
           (setq ok nil reason "四个顶点重复或面积为 0"))
       (if ok
           (list "ok" "" pts)
           (list "skip" reason nil))))))

(defun quadrilateral:degenerate-p (pts / p q seen area)
  "内部：判断 4 个点是否存在重复或围合面积为 0。"
  "T 或 nil"
  "(quadrilateral:degenerate-p '((0 0 0) (1 0 0) (1 1 0) (0 1 0)))"
  (setq seen nil)
  (foreach p pts
    (if (member p seen)
        (setq seen 'dup)
        (if (not (eq seen 'dup))
            (setq seen (cons p seen)))))
  (if (eq seen 'dup)
      T
      (if (= 4 (length pts))
          (progn
            (setq area 0.0)
            (setq p (car pts))
            (foreach q (cdr pts)
              (setq area (+ area (* (car p) (cadr q))
                                  (- (* (car q) (cadr p)))))
              (setq p q))
            (if (equal area 0.0 1e-9) T nil))
          T)))

(defun quadrilateral:ensure-layer (layer / name ok)
  "内部：确保目标图层存在，不存在时按需创建；返回图层名或 nil。
   layer 为空/nil 时返回当前图层 CLayer。"
  "图层名字符串或 nil"
  "(quadrilateral:ensure-layer \"QUAD_IMPORT\")"
  (setq name (if (and (eq 'str (type layer))
                      (/= (quadrilateral:str-trim layer) ""))
                 (quadrilateral:str-trim layer)
                 (getvar "clayer")))
  (if (tblsearch "LAYER" name)
      name
      (progn
        (setq ok (entmake
                   (list '(0 . "LAYER")
                         '(100 . "AcDbSymbolTableRecord")
                         '(100 . "AcDbLayerTableRecord")
                         (cons 2 name)
                         '(70 . 0)
                         '(62 . 7)
                         '(6 . "Continuous"))))
        (if (or ok (tblsearch "LAYER" name))
            (if (tblsearch "LAYER" name) name nil)
            (progn
              (princ (strcat "\nquadrilateral:ai-import: 无法创建图层: " name))
              nil)))))

(defun quadrilateral:ai-import (file layer / f line parsed status reason pts e res n lineno skipped target)
  "导入四边：读取 ai-export 生成的 CSV，创建闭合四边形多段线。
   图层不存在时自动创建；逐行校验数据，跳过行打印行号与原因。
   file CSV 路径，layer 可选图层。返回新多段线表，失败 nil。"
  "ename 列表或 nil"
  "(quadrilateral:ai-import \"C:/tmp/quad.csv\" nil)"
  (if (or (null file) (null (findfile file)))
      (progn (princ "quadrilateral:ai-import: 文件不存在") nil)
      (progn
        (setq target (quadrilateral:ensure-layer layer))
        (if (null target)
            (progn (princ "\nquadrilateral:ai-import: 目标图层无效") nil)
            (progn
              (setq f (open file "r")
                    res nil
                    n 0
                    lineno 0
                    skipped 0)
              (if (null f)
                  (progn (princ "quadrilateral:ai-import: 无法读文件") nil)
                  (progn
                    (while (setq line (read-line f))
                      (setq lineno (1+ lineno))
                      (setq parsed (quadrilateral:parse-row line))
                      (setq status (car parsed)
                            reason (cadr parsed)
                            pts (caddr parsed))
                      (cond
                        ((= status "header") nil)
                        ((= status "ok")
                         (setq e (entmakex (append
                                            (list '(0 . "LWPOLYLINE")
                                                  '(100 . "AcDbEntity")
                                                  (cons 8 target)
                                                  '(100 . "AcDbPolyline")
                                                  '(90 . 4)
                                                  '(70 . 1))
                                            (mapcar '(lambda (p)
                                                       (list 10 (car p) (cadr p)))
                                                    pts))))
                         (if e
                             (progn (setq res (cons e res))
                                    (setq n (1+ n)))
                             (progn
                               (setq skipped (1+ skipped))
                               (princ (strcat "\nquadrilateral:ai-import: 第 "
                                              (itoa lineno) " 行跳过: 创建多段线失败")))))
                        (T
                         (setq skipped (1+ skipped))
                         (princ (strcat "\nquadrilateral:ai-import: 第 "
                                        (itoa lineno) " 行跳过: " reason)))))
                    (close f)
                    (if (> skipped 0)
                        (princ (strcat "\nquadrilateral:ai-import: 共导入 "
                                       (itoa n) " 行，跳过 " (itoa skipped) " 行")))
                    (if res (reverse res) nil))))))))

(defun quadrilateral:export-csv (/ ss file r)
  (if (setq ss (ssget '((0 . "LWPOLYLINE"))))
      (progn
        (setq file (getstring t "\nCSV 路径: "))
        (setq r (quadrilateral:ai-export ss file))
        (princ (strcat "\n已导出 " (itoa (if r r 0)) " 个四边形"))))
  (princ))

(defun quadrilateral:import-csv (/ file layer r)
  (setq file (getstring t "\nCSV 路径: "))
  (setq layer (getstring t "\n图层(空=当前): "))
  (setq r (quadrilateral:ai-import file (if (= layer "") nil layer)))
  (princ (strcat "\n已导入 " (itoa (if r (length r) 0)) " 个四边形"))
  (princ))

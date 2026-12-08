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

(defun quadrilateral:ai-import (file layer / f line fields i pts e res n)
  "导入四边：读取 ai-export 生成的 CSV，创建闭合四边形多段线。
   file CSV 路径，layer 可选图层。返回新多段线表，失败 nil。"
  "ename 列表或 nil"
  "(quadrilateral:ai-import \"C:/tmp/quad.csv\" nil)"
  (if (or (null file) (null (findfile file)))
      (progn (princ "quadrilateral:ai-import: 文件不存在") nil)
      (progn
        (setq f (open file "r")
              res nil
              n 0)
        (if (null f)
            (progn (princ "quadrilateral:ai-import: 无法读文件") nil)
            (progn
              (while (setq line (read-line f))
                (setq fields (quadrilateral:csv-fields line))
                (if (and (= 9 (length fields))
                         (numberp (atof (cadr fields)))
                         (not (vl-string-search "X1" line)))
                    (progn
                      (setq pts nil i 1)
                      (while (< i 9)
                        (setq pts (append pts
                                          (list (list
                                                 (atof (nth i fields))
                                                 (atof (nth (1+ i) fields))
                                                 0.0))))
                        (setq i (+ i 2)))
                      (setq e (entmakex (append
                                         (list '(0 . "LWPOLYLINE")
                                               '(100 . "AcDbEntity")
                                               (cons 8 (if (and (eq 'str (type layer))
                                                                (/= layer ""))
                                                           layer
                                                           (getvar "clayer")))
                                               '(100 . "AcDbPolyline")
                                               '(90 . 4)
                                               '(70 . 1))
                                         (mapcar '(lambda (p)
                                                    (list 10 (car p) (cadr p)))
                                                 pts))))
                      (if e
                          (progn (setq res (cons e res))
                                 (setq n (1+ n)))))))
              (close f)
              (if res (reverse res) nil))))))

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

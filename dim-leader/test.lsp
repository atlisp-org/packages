;; dim-leader/test.lsp — 纯几何核心自测（不绘图、不点选、不修改图形）
;; 用法（CAD 中，先安装/加载 dim-leader 包）:
;;   (load ".../dim-leader/test.lsp")
;;   (dim-leader:test-run)
;;
;; 覆盖 box / seg / route / grid / chip / channels 的纯函数与确定性布局辅助函数；
;; 不会 entmod / entmake，也不读写图形数据库。返回值：T 全部通过 / nil 有失败。
;; 参照 base/test.lsp 的 push-var / pop-var 写法保存并恢复系统变量。

(setq dim-leader:*test-pass* 0
      dim-leader:*test-fail* 0
      dim-leader:*test-fails* nil)

(defun dim-leader:test-check (name cond)
  "记录一条断言：cond 为真则通过，否则记为失败并打印名称。"
  (if cond
    (progn (setq dim-leader:*test-pass* (1+ dim-leader:*test-pass*)) T)
    (progn
      (setq dim-leader:*test-fail* (1+ dim-leader:*test-fail*)
            dim-leader:*test-fails* (cons name dim-leader:*test-fails*))
      (princ (strcat "\n  [FAIL] " name))
      nil)))

(defun dim-leader:test-near (name got exp tol)
  "断言数值 got 与 exp 的误差不超过 tol。"
  (dim-leader:test-check name
    (and (numberp got) (<= (abs (- got exp)) tol))))

(defun dim-leader:test-near-list (name got exp tol / ok i g e)
  "断言两个等长数值表逐项误差不超过 tol。"
  (setq ok (and (listp got) (listp exp) (= (length got) (length exp))))
  (if ok
    (progn
      (setq i 0)
      (while (and ok (< i (length exp)))
        (setq g (nth i got)
              e (nth i exp))
        (if (not (and (numberp g) (numberp e) (<= (abs (- g e)) tol)))
          (setq ok nil))
        (setq i (1+ i)))))
  (dim-leader:test-check name ok))

(defun dim-leader:test-run (/ ok p1 p2 g g2 placed boxes cands c res1 res2
                              r1 plan recs le route hs vs crow ext dt txt ln)
  "运行 dim-leader 纯核心单测，返回 T 全部通过 / nil 有失败。"
  (setq dim-leader:*test-pass* 0
        dim-leader:*test-fail* 0
        dim-leader:*test-fails* nil)
  (push-var '("cmdecho" "osmode"))
  (princ "\n=== dim-leader 纯几何核心自测 ===")

  ;; ------------------------------------------------------------------
  ;; 角度 / 圆心键 / DXF 工具
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "span-to-half 弧度半圆"
    (dim-leader:span-to-half pi (* 2.0 pi) pi 0.02))
  (dim-leader:test-check "span-to-half 负角归一化"
    (dim-leader:span-to-half (- pi) (* 2.0 pi) pi 0.02))
  (dim-leader:test-check "span-to-half 角度半圆"
    (dim-leader:span-to-half 180.0 360.0 180.0 0.5))
  (dim-leader:test-check "span-to-half 整圆不是半圆"
    (not (dim-leader:span-to-half 0.0 (* 2.0 pi) pi 0.02)))
  (dim-leader:test-check "half-circle-p 弧度"
    (dim-leader:half-circle-p 0.0 pi))
  (dim-leader:test-check "half-circle-p 角度"
    (dim-leader:half-circle-p 0.0 180.0))
  (dim-leader:test-check "half-circle-p 整圆不是半圆"
    (not (dim-leader:half-circle-p 0.0 (* 2.0 pi))))
  ;; F4 圆心判定放宽：半径聚类 / 弧数规则 / 同半径弧组校验
  (setq c (dim-leader:cluster-radii
            (list (list 10.0 "a") (list 10.005 "b") (list 20.0 "c")) 0.01))
  (dim-leader:test-check "cluster-radii 半径容差内归为一组"
    (and (= 2 (length c))
         (= 2 (length (car c)))
         (= 1 (length (cadr c)))))
  (setq c (dim-leader:cluster-radii
            (list (list 10.0 "a") (list 10.0 "b") (list 10.0 "c")) 0.01))
  (dim-leader:test-check "cluster-radii 同半径重复项不丢失"
    (and (= 1 (length c)) (= 3 (length (car c)))))
  (setq c (dim-leader:cluster-radii
            (list (list 10.0 "a") (list 10.001 "b")) 0.0))
  (dim-leader:test-check "cluster-radii 容差 0 时近似精确匹配"
    (= 2 (length c)))
  (dim-leader:test-check "arc-count-ok-p 固定弧数与自动模式"
    (and (dim-leader:arc-count-ok-p 2 2)
         (not (dim-leader:arc-count-ok-p 4 2))
         (dim-leader:arc-count-ok-p 4 4)
         (dim-leader:arc-count-ok-p 2 0)
         (dim-leader:arc-count-ok-p 4 0)
         (not (dim-leader:arc-count-ok-p 1 0))))
  (dim-leader:test-check "arc-group-valid-p 双半圆弧有效/非半圆无效"
    (and (dim-leader:arc-group-valid-p
           (list (list 5.0 "a" 0.0 pi) (list 5.0 "b" pi (* 2.0 pi))) 2)
         (not (dim-leader:arc-group-valid-p
                (list (list 5.0 "a" 0.0 pi) (list 5.0 "b" 0.0 (* 0.5 pi))) 2))
         (not (dim-leader:arc-group-valid-p
                (list (list 5.0 "a" 0.0 pi) (list 5.0 "b" pi (* 2.0 pi))) 4))
         (dim-leader:arc-group-valid-p
           (list (list 5.0 "a" 0.0 pi) (list 5.0 "b" pi (* 2.0 pi))
                 (list 5.0 "c" 0.0 pi) (list 5.0 "d" pi (* 2.0 pi))) 0)))
  (setq c (dim-leader:center-key '(1.234 2.345)))
  (dim-leader:test-check "center-key 返回字符串"
    (and (= (type c) 'STR) (> (strlen c) 0)))
  (dim-leader:test-check "center-key 同点同键"
    (equal (dim-leader:center-key '(1.234 2.345))
           (dim-leader:center-key '(1.234 2.345))))
  (dim-leader:test-check "center-key 异点异键"
    (not (equal (dim-leader:center-key '(1.0 2.0))
                (dim-leader:center-key '(2.0 2.0)))))
  (dim-leader:test-check "center-key 0.001 内不同圆心不撞键"
    (not (equal (dim-leader:center-key '(1.2341 2.0))
                (dim-leader:center-key '(1.2342 2.0)))))
  (dim-leader:test-check "setd 替换已有组码"
    (equal "NEW" (cdr (assoc 8 (dim-leader:setd '((0 . "TEXT") (8 . "OLD")) 8 "NEW")))))
  (dim-leader:test-check "setd 追加新组码"
    (equal "L1" (cdr (assoc 8 (dim-leader:setd '((0 . "TEXT")) 8 "L1")))))

  ;; ------------------------------------------------------------------
  ;; 选择范围 normalize-scope（F1）
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "normalize-scope 数字 0/1/2"
    (and (= 0 (dim-leader:normalize-scope 0))
         (= 1 (dim-leader:normalize-scope 1))
         (= 2 (dim-leader:normalize-scope 2))))
  (dim-leader:test-check "normalize-scope 字符串英文"
    (and (= 0 (dim-leader:normalize-scope "all"))
         (= 1 (dim-leader:normalize-scope "SPACE"))
         (= 2 (dim-leader:normalize-scope "selection"))))
  (dim-leader:test-check "normalize-scope 字符串中文"
    (and (= 0 (dim-leader:normalize-scope "全图"))
         (= 1 (dim-leader:normalize-scope "当前空间"))
         (= 2 (dim-leader:normalize-scope "当前选择集"))))
  (dim-leader:test-check "normalize-scope 非法值返回 nil"
    (and (null (dim-leader:normalize-scope 9))
         (null (dim-leader:normalize-scope "bogus"))
         (null (dim-leader:normalize-scope -1))))

  ;; ------------------------------------------------------------------
  ;; 布局结果契约（R2）：写图分派只看显式布局编号，不再靠短记录 nil
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "layout-align-p 仅布局 4-8 写 72/73"
    (and (not (dim-leader:layout-align-p 0))
         (not (dim-leader:layout-align-p 1))
         (not (dim-leader:layout-align-p 3))
         (dim-leader:layout-align-p 4)
         (dim-leader:layout-align-p 5)
         (dim-leader:layout-align-p 6)
         (dim-leader:layout-align-p 7)
         (dim-leader:layout-align-p 8)
         (not (dim-leader:layout-align-p nil))
         (not (dim-leader:layout-align-p "4"))))

  ;; ------------------------------------------------------------------
  ;; MTEXT 支持（F5）：类型判断、锚点/旋转/附着点、多行盒与格式清理
  ;; ------------------------------------------------------------------
  (setq dt '((0 . "MTEXT") (1 . "AB") (10 0.0 0.0 0.0) (40 . 2.5)
             (41 . 0.0) (71 . 1) (72 . 1)))
  (dim-leader:test-check "mtext-p 区分 MTEXT/TEXT"
    (and (dim-leader:mtext-p dt)
         (not (dim-leader:mtext-p '((0 . "TEXT"))))))
  (dim-leader:test-check "types-filter 字符串/类型表"
    (and (equal "ARC" (dim-leader:types-filter "ARC"))
         (equal "TEXT,MTEXT" (dim-leader:types-filter '("TEXT" "MTEXT")))))
  (dim-leader:test-check "text-anchor MTEXT 取 10 不误用方向向量 11"
    (and (equal '(5.0 6.0 0.0)
                (dim-leader:text-anchor
                  '((0 . "MTEXT") (10 5.0 6.0 0.0) (11 0.0 1.0 0.0))))
         (equal '(1.0 2.0 0.0)
                (dim-leader:text-anchor
                  '((0 . "TEXT") (10 0.0 0.0 0.0) (11 1.0 2.0 0.0))))))
  (dim-leader:test-check "text-rotation 50 与 MTEXT 方向向量"
    (and (<= (abs (- (dim-leader:text-rotation '((0 . "MTEXT") (50 . 1.0))) 1.0)) 1.0e-9)
         (<= (abs (- (dim-leader:text-rotation '((0 . "MTEXT") (11 0.0 1.0 0.0)))
                     (/ pi 2.0))) 1.0e-9)
         (<= (abs (- (dim-leader:text-rotation '((0 . "TEXT") (11 0.0 1.0 0.0)))
                     0.0)) 1.0e-9)))
  (dim-leader:test-check "text-attachment 映射 hj/vj 到 1..9"
    (and (= 4 (dim-leader:text-attachment 0 2))
         (= 6 (dim-leader:text-attachment 2 2))
         (= 2 (dim-leader:text-attachment 1 3))
         (= 8 (dim-leader:text-attachment 1 0))))
  (dim-leader:test-check "mtext-plain-text 去格式码并 \\P 换行"
    (equal "AB\nC" (dim-leader:mtext-plain-text "{\\fArial|b0;AB}\\PC")))
  (setq ext (dim-leader:mtext-extents dt))
  (dim-leader:test-check "mtext-extents 单行 71=1 左上锚点盒"
    (and (<= (abs (- (car (car ext)) 0.0)) 1.0e-9)
         (<= (abs (- (cadr (car ext)) -3.75)) 1.0e-9)
         (<= (abs (- (car (cadr ext)) 3.0)) 1.0e-9)
         (<= (abs (- (cadr (cadr ext)) 0.0)) 1.0e-9)))
  (setq ext (dim-leader:mtext-extents
              '((0 . "MTEXT") (1 . "A\\PB") (40 . 2.5)
                (41 . 0.0) (71 . 1) (72 . 1))))
  (dim-leader:test-check "mtext-extents 多行高度翻倍"
    (<= (abs (- (- (cadr (cadr ext)) (cadr (car ext))) 7.5)) 1.0e-9))
  (setq ext (dim-leader:mtext-extents
              '((0 . "MTEXT") (1 . "AB") (40 . 2.5)
                (41 . 0.0) (71 . 9) (72 . 1))))
  (dim-leader:test-check "mtext-extents 71=9 右下锚点盒"
    (and (<= (abs (- (car (car ext)) -3.0)) 1.0e-9)
         (<= (abs (- (cadr (car ext)) 0.0)) 1.0e-9)
         (<= (abs (- (car (cadr ext)) 0.0)) 1.0e-9)
         (<= (abs (- (cadr (cadr ext)) 3.75)) 1.0e-9)))
  (setq ext (dim-leader:mtext-extents
              '((0 . "MTEXT") (1 . "AB") (40 . 2.5)
                (41 . 0.0) (71 . 5) (72 . 1))))
  (dim-leader:test-check "mtext-extents 71=5 居中锚点盒"
    (and (<= (abs (/ (+ (car (car ext)) (car (cadr ext))) 2.0)) 1.0e-9)
         (<= (abs (/ (+ (cadr (car ext)) (cadr (cadr ext))) 2.0)) 1.0e-9)))
  (setq ext (dim-leader:mtext-extents
              '((0 . "MTEXT") (1 . "AB") (40 . 2.5)
                (41 . 0.0) (71 . 1) (72 . 3))))
  (dim-leader:test-check "mtext-extents 72=3 竖向绘制交换宽高"
    (and (<= (abs (- (- (car (cadr ext)) (car (car ext))) 3.75)) 1.0e-9)
         (<= (abs (- (- (cadr (cadr ext)) (cadr (car ext))) 3.0)) 1.0e-9)))

  ;; ------------------------------------------------------------------
  ;; 标注表导出（F6）：行构造、数值格式与 CSV 转义纯函数
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "annotation-header 4 列"
    (equal '("序号" "圆心X" "圆心Y" "文本") (dim-leader:annotation-header)))
  (dim-leader:test-check "coord-str 去尾零/整数/负数"
    (and (equal "1234.5" (dim-leader:coord-str 1234.5))
         (equal "0" (dim-leader:coord-str 0.0))
         (equal "-12.25" (dim-leader:coord-str -12.25))))
  (setq crow (dim-leader:pair-row '(10.5 -2.25 0.0) "A-1" 3))
  (dim-leader:test-check "pair-row 生成记录"
    (equal '("3" "10.5" "-2.25" "A-1") crow))
  (dim-leader:test-check "annotation-rows 保持顺序并取文本"
    (equal '(("1" "1" "2" "") ("2" "3" "4" ""))
           (dim-leader:annotation-rows
             (list (list '(1.0 2.0) nil 1)
                   (list '(3.0 4.0) nil -1)))))
  (dim-leader:test-check "valid-pt-p 接受 2D/3D 点拒绝非法"
    (and (dim-leader:valid-pt-p '(0 0 0))
         (dim-leader:valid-pt-p '(0.0 1.0))
         (not (dim-leader:valid-pt-p nil))
         (not (dim-leader:valid-pt-p '(0)))
         (not (dim-leader:valid-pt-p '("a" 0)))))
  (dim-leader:test-check "csv-escape 普通/逗号/引号/换行"
    (and (equal "abc" (dim-leader:csv-escape "abc"))
         (equal "\"a,b\"" (dim-leader:csv-escape "a,b"))
         (equal "\"a\"\"b\"" (dim-leader:csv-escape "a\"b"))
         (equal "\"a\nb\"" (dim-leader:csv-escape "a\nb"))))
  (dim-leader:test-check "csv-line 拼接字段"
    (equal "1,10,20,\"a,b\""
           (dim-leader:csv-line '("1" "10" "20" "a,b"))))
  (dim-leader:test-check "csv-lines 表头+数据行"
    (equal '("序号,圆心X,圆心Y,文本" "1,10.5,-2.25,A-1")
           (dim-leader:csv-lines
             (list (dim-leader:pair-row '(10.5 -2.25) "A-1" 1)))))

  ;; ------------------------------------------------------------------
  ;; 配置数值边界（N9/I13）
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "cfg-int 非数字回退默认/越界钳制"
    (and (= 4 (dim-leader:cfg-int "x" 4 0 100))
         (= 0 (dim-leader:cfg-int -3 4 0 100))
         (= 100 (dim-leader:cfg-int 999 4 0 100))
         (= 8 (dim-leader:cfg-int 8.9 4 1 100))
         (= 1 (dim-leader:cfg-int 0 8 1 100))))
  (dim-leader:test-check "cfg-positive/cfg-nonneg 边界"
    (and (= 1.0 (dim-leader:cfg-positive 0 1.0))
         (= 1.0 (dim-leader:cfg-positive -2 1.0))
         (= 1.0 (dim-leader:cfg-positive "2" 1.0))
         (= 2.5 (dim-leader:cfg-positive 2.5 1.0))
         (= 0.5 (dim-leader:cfg-nonneg -1 0.5))
         (= 0.0 (dim-leader:cfg-nonneg 0 0.5))
         (= 2.0 (dim-leader:cfg-nonneg 2.0 0.5))))

  ;; ------------------------------------------------------------------
  ;; box 组：box-hit-p / pt-in-rect / mk-placed / eval-place
  ;; ------------------------------------------------------------------
  (setq placed '((0.0 10.0 0.0 10.0)))
  (dim-leader:test-check "box-hit-p 内部相交"
    (dim-leader:box-hit-p placed 5.0 15.0 5.0 15.0))
  (dim-leader:test-check "box-hit-p 贴边不算相交"
    (not (dim-leader:box-hit-p placed 10.0 20.0 0.0 10.0)))
  (dim-leader:test-check "box-hit-p 分离"
    (not (dim-leader:box-hit-p placed 11.0 20.0 0.0 10.0)))
  (dim-leader:test-check "box-hit-p 空表"
    (not (dim-leader:box-hit-p nil 0.0 1.0 0.0 1.0)))
  (dim-leader:test-check "pt-in-rect 边界包含"
    (and (dim-leader:pt-in-rect 0.0 0.0 0.0 10.0 0.0 10.0)
         (dim-leader:pt-in-rect 10.0 10.0 0.0 10.0 0.0 10.0)
         (dim-leader:pt-in-rect 5.0 5.0 0.0 10.0 0.0 10.0)))
  (dim-leader:test-check "pt-in-rect 外部"
    (not (dim-leader:pt-in-rect 11.0 5.0 0.0 10.0 0.0 10.0)))
  (setq p1 (dim-leader:mk-placed 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0 11.0 12.0))
  (dim-leader:test-check "mk-placed 14 元素"
    (= 14 (length p1)))
  (dim-leader:test-check "mk-placed x 范围"
    (and (equal 1.0 (nth 12 p1)) (equal 11.0 (nth 13 p1))))
  (dim-leader:test-check "mk-placed 保留盒与引线"
    (and (equal 1.0 (nth 0 p1))
         (equal 12.0 (nth 11 p1))))

  ;; ------------------------------------------------------------------
  ;; seg 组：seg-seg-hit / seg-rect-hit / orient / seg-seg-hit2 / seg-box-hit2
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "seg-seg-hit 交叉"
    (dim-leader:seg-seg-hit 0.0 0.0 10.0 10.0 0.0 10.0 10.0 0.0))
  (dim-leader:test-check "seg-seg-hit 平行"
    (not (dim-leader:seg-seg-hit 0.0 0.0 10.0 0.0 0.0 1.0 10.0 1.0)))
  (dim-leader:test-check "seg-seg-hit 分离"
    (not (dim-leader:seg-seg-hit 0.0 0.0 5.0 0.0 6.0 0.0 10.0 0.0)))
  (dim-leader:test-check "seg-seg-hit 共端点(一般位置判 nil)"
    (not (dim-leader:seg-seg-hit 0.0 0.0 10.0 0.0 10.0 0.0 10.0 10.0)))
  (dim-leader:test-check "seg-rect-hit 穿过矩形"
    (dim-leader:seg-rect-hit -5.0 5.0 15.0 5.0 0.0 10.0 0.0 10.0))
  (dim-leader:test-check "seg-rect-hit 端点在矩形内"
    (dim-leader:seg-rect-hit 5.0 5.0 20.0 20.0 0.0 10.0 0.0 10.0))
  (dim-leader:test-check "seg-rect-hit 完全在外"
    (not (dim-leader:seg-rect-hit 20.0 20.0 30.0 30.0 0.0 10.0 0.0 10.0)))
  (dim-leader:test-check "orient 逆时针/顺时针/共线"
    (and (= 1 (dim-leader:orient 0.0 0.0 10.0 0.0 5.0 5.0))
         (= -1 (dim-leader:orient 0.0 0.0 10.0 0.0 5.0 -5.0))
         (= 0 (dim-leader:orient 0.0 0.0 10.0 0.0 5.0 0.0))))
  (dim-leader:test-check "seg-seg-hit2 交叉与端点相接"
    (and (dim-leader:seg-seg-hit2 0.0 0.0 10.0 10.0 0.0 10.0 10.0 0.0)
         (dim-leader:seg-seg-hit2 0.0 0.0 10.0 0.0 10.0 0.0 10.0 10.0)
         (dim-leader:seg-seg-hit2 0.0 0.0 10.0 0.0 5.0 0.0 15.0 0.0)))
  (dim-leader:test-check "seg-seg-hit2 平行分离/共线分离"
    (and (not (dim-leader:seg-seg-hit2 0.0 0.0 10.0 0.0 0.0 1.0 10.0 1.0))
         (not (dim-leader:seg-seg-hit2 0.0 0.0 10.0 0.0 20.0 0.0 30.0 0.0))))
  (dim-leader:test-check "seg-box-hit2 穿过/贴边"
    (and (dim-leader:seg-box-hit2 -5.0 5.0 15.0 5.0 0.0 10.0 0.0 10.0)
         (dim-leader:seg-box-hit2 10.0 0.0 10.0 10.0 0.0 10.0 0.0 10.0)
         (not (dim-leader:seg-box-hit2 20.0 20.0 30.0 30.0 0.0 10.0 0.0 10.0))))

  ;; ------------------------------------------------------------------
  ;; 网格组：grid-clamp / lst-set / rec-bounds / make-grid / grid-put /
  ;;         grid-add / box-hit-grid / eval-place-grid
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "grid-clamp 下界/区间/上界"
    (and (= 0 (dim-leader:grid-clamp -5.0 0.0 10.0))
         (= 5 (dim-leader:grid-clamp 5.0 0.0 10.0))
         (= 10 (dim-leader:grid-clamp 15.0 0.0 10.0))))
  (dim-leader:test-check "lst-set 替换重复值中的指定下标"
    (equal '(nil nil x) (dim-leader:lst-set '(nil nil nil) 2 'x)))
  (dim-leader:test-check "lst-set 下标 0"
    (equal '(9 2 3) (dim-leader:lst-set '(1 2 3) 0 9)))
  (dim-leader:test-check "rec-bounds 4 元盒"
    (equal '(0.0 0.0 10.0 10.0) (dim-leader:rec-bounds '(0.0 10.0 0.0 10.0))))
  (setq p1 (dim-leader:mk-placed 0.0 10.0 0.0 10.0 -5.0 0.0 0.0 0.0 10.0 0.0 20.0 0.0))
  (dim-leader:test-check "rec-bounds 含引线端点联合盒"
    (equal '(-5.0 0.0 20.0 10.0) (dim-leader:rec-bounds p1)))

  (setq g (dim-leader:make-grid '((0.0 10.0 0.0 10.0)) 5.0 5.0))
  (dim-leader:test-check "make-grid 结构"
    (and (= 8 (length g))
         (>= (nth 2 g) 2)
         (>= (nth 3 g) 2)
         (= 1 (length (nth 7 g)))))
  (dim-leader:test-check "box-hit-grid 命中"
    (dim-leader:box-hit-grid g 5.0 15.0 5.0 15.0))
  (dim-leader:test-check "box-hit-grid 未命中"
    (not (dim-leader:box-hit-grid g 20.0 30.0 20.0 30.0)))
  (dim-leader:test-check "make-grid 空表"
    (not (dim-leader:box-hit-grid (dim-leader:make-grid nil 5.0 5.0)
                                  0.0 1.0 0.0 1.0)))
  ;; grid-add 不越界：必须真的进桶
  (setq g2 (dim-leader:grid-add g '(4.0 6.0 4.0 6.0)))
  (dim-leader:test-check "grid-add 不越界进桶"
    (and (dim-leader:box-hit-grid g2 5.0 5.5 5.0 5.5)
         (= 2 (length (nth 7 g2)))))
  ;; grid-add 越界：重建后新旧盒都能查到
  (setq g2 (dim-leader:grid-add g2 '(100.0 110.0 100.0 110.0)))
  (dim-leader:test-check "grid-add 越界重建保留旧盒与新盒"
    (and (dim-leader:box-hit-grid g2 5.0 6.0 5.0 6.0)
         (dim-leader:box-hit-grid g2 101.0 105.0 101.0 105.0)
         (= 3 (length (nth 7 g2)))))

  ;; eval-place 与网格版在命中/穿越/空位三类候选上结果一致
  (setq p1 (dim-leader:mk-placed 0.0 10.0 0.0 10.0 10.0 5.0 30.0 5.0 30.0 5.0 30.0 15.0)
        p2 (dim-leader:mk-placed 8.0 18.0 8.0 18.0 18.0 12.0 35.0 12.0 35.0 12.0 35.0 20.0)
        placed (list p1 p2)
        g (dim-leader:make-grid placed 10.0 10.0)
        cands (list
                (list 5.0 15.0 5.0 15.0 15.0 5.0 15.0 0.0 15.0 0.0 20.0 0.0)
                (list 25.0 35.0 0.0 5.0 25.0 2.0 5.0 2.0 25.0 2.0 30.0 2.0)
                (list 40.0 50.0 40.0 50.0 40.0 45.0 50.0 45.0 40.0 40.0 40.0 50.0)
                (list 28.0 38.0 4.0 6.0 28.0 5.0 28.0 5.0 28.0 5.0 28.0 5.0)))
  (dim-leader:test-check "eval-place 基准：重叠/穿越/空位"
    (and (equal '(T 0) (apply (function dim-leader:eval-place) (cons placed (car cands))))
         (equal '(nil 1) (apply (function dim-leader:eval-place) (cons placed (cadr cands))))
         (equal '(nil 0) (apply (function dim-leader:eval-place) (cons placed (caddr cands))))
         (equal '(nil 1) (apply (function dim-leader:eval-place) (cons placed (cadddr cands))))))
  (setq ok t)
  (foreach c cands
    (setq res1 (apply (function dim-leader:eval-place) (cons placed c))
          res2 (apply (function dim-leader:eval-place-grid) (cons g c)))
    (if (not (equal res1 res2))
      (setq ok nil)))
  (dim-leader:test-check "eval-place-grid 与 eval-place 全部一致" ok)
  (dim-leader:test-check "eval-place 容忍 4 元盒记录(不越界)"
    (and (equal '(T 0) (dim-leader:eval-place
                          '((0.0 10.0 0.0 10.0))
                          5.0 15.0 5.0 15.0
                          5.0 5.0 5.0 5.0 5.0 5.0 5.0 5.0))
         (equal '(nil 0) (dim-leader:eval-place
                            '((0.0 10.0 0.0 10.0))
                            20.0 30.0 20.0 30.0
                            20.0 20.0 20.0 20.0 20.0 20.0 20.0 20.0))))

  ;; ------------------------------------------------------------------
  ;; route 组：折线/走廊/数值工具/chip 简单通路
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "setnth 替换/越界"
    (and (equal '(a x c) (dim-leader:setnth '(a b c) 1 'x))
         (equal '(a b) (dim-leader:setnth '(a b) 5 'x))))
  (dim-leader:test-check "list-nil"
    (and (equal '(nil nil nil) (dim-leader:list-nil 3))
         (null (dim-leader:list-nil 0))))
  (dim-leader:test-check "dedupe-pts 去重相邻重复点"
    (equal '((0.0 0.0) (1.0 0.0) (2.0 0.0))
           (dim-leader:dedupe-pts '((0.0 0.0) (0.0 0.0) (1.0 0.0)
                                    (1.0000001 0.0) (2.0 0.0)))))
  (dim-leader:test-check "make-polyline 拒绝退化折线(少于 2 个顶点)"
    (and (null (dim-leader:make-polyline nil nil 0))
         (null (dim-leader:make-polyline '((0.0 0.0)) nil 0))
         (null (dim-leader:make-polyline '((0.0 0.0) (0.0 0.0)) nil 0))))
  (setq boxes '((0.0 10.0 0.0 10.0) (20.0 30.0 0.0 10.0)))
  (dim-leader:test-check "seg-cross-boxes 计数与 x 粗筛"
    (and (= 1 (dim-leader:seg-cross-boxes boxes -5.0 5.0 15.0 5.0))
         (= 2 (dim-leader:seg-cross-boxes boxes -5.0 5.0 35.0 5.0))
         (= 0 (dim-leader:seg-cross-boxes boxes -5.0 15.0 35.0 15.0))))
  (dim-leader:test-check "route-cross 折线穿盒总数"
    (= 1 (dim-leader:route-cross boxes '((-5.0 5.0) (15.0 5.0) (15.0 15.0)))))
  (dim-leader:test-check "route-hit-box/boxes"
    (and (dim-leader:route-hit-box '((-5.0 5.0) (15.0 5.0)) '(0.0 10.0 0.0 10.0))
         (not (dim-leader:route-hit-box '((-5.0 15.0) (15.0 15.0)) '(0.0 10.0 0.0 10.0)))
         (dim-leader:route-hit-boxes '((-5.0 5.0) (15.0 5.0)) boxes)
         (not (dim-leader:route-hit-boxes '((-5.0 15.0) (15.0 15.0)) boxes))))
  (dim-leader:test-check "route-hit-route 交叉/平行分离"
    (and (dim-leader:route-hit-route '((0.0 0.0) (10.0 0.0))
                                     '((5.0 -5.0) (5.0 5.0)))
         (not (dim-leader:route-hit-route '((0.0 0.0) (10.0 0.0))
                                          '((0.0 1.0) (10.0 1.0))))))
  (setq recs (dim-leader:route-keepouts '((0.0 0.0) (0.0 10.0) (10.0 10.0)) 1.0))
  (dim-leader:test-check "route-keepouts 数量与膨胀盒"
    (and (= 2 (length recs))
         (dim-leader:test-near-list "route-keepouts 第1段" (car recs) '(-1.0 1.0 -1.0 11.0) 1.0e-9)
         (dim-leader:test-near-list "route-keepouts 第2段" (cadr recs) '(-1.0 11.0 9.0 11.0) 1.0e-9)))
  (dim-leader:test-check "route-safe-p 安全/撞盒/撞 keepout"
    (and (dim-leader:route-safe-p '((0.0 0.0) (0.0 10.0)) '((5.0 15.0 0.0 10.0)) nil)
         (not (dim-leader:route-safe-p '((5.0 0.0) (5.0 10.0)) boxes nil))
         (not (dim-leader:route-safe-p '((0.0 2.0) (0.0 5.0)) nil '((-1.0 1.0 -1.0 11.0))))))
  (dim-leader:test-near "route-length 3 段折线"
    (dim-leader:route-length '((0.0 0.0) (3.0 4.0) (3.0 14.0))) 15.0 1.0e-9)
  (dim-leader:test-near "route-length 单点"
    (dim-leader:route-length '((0.0 0.0))) 0.0 1.0e-9)
  (dim-leader:test-check "route-bends 直线/拐角"
    (and (= 0 (dim-leader:route-bends '((0.0 0.0) (5.0 0.0) (10.0 0.0))))
         (= 1 (dim-leader:route-bends '((0.0 0.0) (10.0 0.0) (10.0 10.0))))
         (= 2 (dim-leader:route-bends '((0.0 0.0) (10.0 0.0) (10.0 10.0) (20.0 10.0))))))
  (dim-leader:test-check "unique-nums 排序去重过滤非数值"
    (dim-leader:test-near-list "unique-nums 结果"
      (dim-leader:unique-nums '(3.0 1.0 2.0 "x" nil 1.0 2.00000001))
      '(1.0 2.0 3.0) 1.0e-9))
  (dim-leader:test-near-list "expand-nums 展开并去重"
    (dim-leader:expand-nums '(0.0 10.0) 1.0)
    '(-1.0 0.0 1.0 9.0 10.0 11.0) 1.0e-9)
  (dim-leader:test-near-list "thin-nums 等距抽稀"
    (dim-leader:thin-nums '(0.0 10.0 20.0 30.0 40.0) 3)
    '(0.0 20.0 40.0) 1.0e-9)
  (dim-leader:test-check "thin-nums 不超过上限原样返回"
    (dim-leader:test-near-list "thin-nums 原样"
      (dim-leader:thin-nums '(1.0 2.0) 5) '(1.0 2.0) 1.0e-9))

  (dim-leader:test-near "chip-route-cost 长度+折弯惩罚"
    (dim-leader:chip-route-cost '((0.0 0.0) (10.0 0.0) (10.0 10.0)) 2.0) 24.0 1.0e-9)
  (dim-leader:test-check "chip-consider 合法/撞盒/退化"
    (and (dim-leader:test-near "chip-consider 合法代价"
           (dim-leader:chip-consider '((0.0 0.0) (10.0 0.0) (10.0 10.0))
                                     nil nil 2.0)
           24.0 1.0e-9)
         (null (dim-leader:chip-consider '((-5.0 5.0) (15.0 5.0))
                                         boxes nil 2.0))
         (null (dim-leader:chip-consider '((5.0 5.0) (5.0 5.0)) nil nil 2.0))))
  (setq r1 (dim-leader:chip-find-route '(0.0 0.0) '(10.0 10.0) nil nil nil nil nil 1.0))
  (dim-leader:test-check "chip-find-route L 形候选"
    (and (= 3 (length r1))
         (dim-leader:test-near "chip-find-route L 形代价"
           (dim-leader:chip-route-cost r1 1.0) 22.0 1.0e-9)))
  (setq r1 (dim-leader:chip-find-route '(0.0 0.0) '(0.0 10.0) nil nil nil nil nil 1.0))
  (dim-leader:test-check "chip-find-route 共线直达"
    (and (= 2 (length r1))
         (dim-leader:test-near "chip-find-route 直达长度"
           (dim-leader:route-length r1) 10.0 1.0e-9)))
  (setq r1 (dim-leader:chip-find-route '(0.0 0.0) '(10.0 0.0) nil '(2.0) nil
                                        '((4.0 6.0 -1.0 1.0)) nil 1.0))
  (dim-leader:test-check "chip-find-route 绕开障碍盒"
    (and r1
         (not (dim-leader:route-hit-boxes r1 '((4.0 6.0 -1.0 1.0))))
         (dim-leader:test-near "chip-find-route 绕行代价"
           (dim-leader:chip-route-cost r1 1.0) 18.0 1.0e-9)))
  (dim-leader:test-check "chip-find-route 无路返回 nil"
    (null (dim-leader:chip-find-route '(0.0 0.0) '(10.0 0.0) nil nil nil
                                      '((-100.0 100.0 -100.0 100.0)) nil 1.0)))

  (setq plan (dim-leader:chip-side-plans
               (list (list '(0.0 0.0) 'e1 0.0 0.0 4.0 2.0)
                     (list '(0.0 5.0) 'e2 0.0 0.0 4.0 2.0))
               1 10.0 0.0 3.0 2 5.0 1.0))
  (dim-leader:test-check "chip-side-plans 右侧两行"
    (and (= 2 (length plan))
         (= 1 (nth 0 (car plan)))
         (= 10.0 (nth 3 (car plan)))
         (= 0.0 (nth 4 (car plan)))
         (= 0 (nth 5 (car plan)))
         (= 10.0 (nth 3 (cadr plan)))
         (= 3.0 (nth 4 (cadr plan)))
         (dim-leader:test-near-list "chip-side-plans 盒子"
           (nth 7 (car plan)) '(10.0 14.0 -1.0 1.0) 1.0e-9)
         (dim-leader:test-near-list "chip-side-plans 起点/终点"
           (nth 8 (car plan)) '(0.0 0.0) 1.0e-9)
         (dim-leader:test-near-list "chip-side-plans 终点"
           (nth 9 (car plan)) '(9.5 0.0) 1.0e-9)))
  (setq plan (dim-leader:chip-side-plans
               (list (list '(0.0 0.0) 'e1 0.0 0.0 4.0 2.0)
                     (list '(0.0 5.0) 'e2 0.0 0.0 4.0 2.0))
               2 10.0 0.0 3.0 1 5.0 1.0))
  (dim-leader:test-check "chip-side-plans 左侧两列"
    (and (= 2 (length plan))
         (= 2 (nth 0 (car plan)))
         (= 10.0 (nth 3 (car plan)))
         (= 2 (nth 5 (car plan)))
         (= 5.0 (nth 3 (cadr plan)))
         (dim-leader:test-near "chip-side-plans 左侧终点0"
           (car (nth 9 (car plan))) 10.5 1.0e-9)
         (dim-leader:test-near "chip-side-plans 左侧终点1"
           (car (nth 9 (cadr plan))) 5.5 1.0e-9)))

  (dim-leader:test-check "routes-valid-p 合法/撞盒/交叉"
    (and (dim-leader:routes-valid-p
           '(((0.0 0.0) (10.0 0.0)) ((0.0 5.0) (10.0 5.0))) nil)
         (not (dim-leader:routes-valid-p
                '(((0.0 0.0) (10.0 0.0))) '((5.0 15.0 -1.0 1.0))))
         (not (dim-leader:routes-valid-p
                '(((0.0 0.0) (10.0 0.0)) ((5.0 -5.0) (5.0 5.0))) nil))))

  ;; chip.lsp 的颜色解析（纯字符串 -> ACI 表）
  (dim-leader:test-check "parse-colors 数字表/空串/坏串"
    (and (equal '(1 3 5) (dim-leader:parse-colors "1 3 5"))
         (null (dim-leader:parse-colors ""))
         (null (dim-leader:parse-colors nil))
         (null (dim-leader:parse-colors "("))))
  (dim-leader:test-check "parse-colors 过滤符号/浮点/越界/负值"
    (and (equal '(3 255) (dim-leader:parse-colors "1.5 foo 300 0 -2 3 255"))
         (equal '(2 4) (dim-leader:parse-colors (list 2 "x" 4 999)))))

  ;; ------------------------------------------------------------------
  ;; channels 组：ch-* 纯函数与确定性带布线辅助
  ;; ------------------------------------------------------------------
  (dim-leader:test-check "ch-ceil 向上取整"
    (and (= 3 (dim-leader:ch-ceil 5 2))
         (= 2 (dim-leader:ch-ceil 4 2))
         (= 1 (dim-leader:ch-ceil 0 2))))
  (dim-leader:test-near "ch-sum 求和"
    (dim-leader:ch-sum '(1 2 3)) 6.0 1.0e-9)
  (dim-leader:test-near "ch-sum 空表"
    (dim-leader:ch-sum nil) 0.0 1.0e-9)
  (dim-leader:test-check "ch-sort-order 稳定排序保留同坐标"
    (equal '(((1.0 0.0) b) ((1.0 0.0) c) ((2.0 0.0) a))
           (dim-leader:ch-sort-order 0
             '(((2.0 0.0) a) ((1.0 0.0) b) ((1.0 0.0) c)))))
  (dim-leader:test-check "ch-sort-order 按 y"
    (equal '(((0.0 1.0) a) ((0.0 2.0) b))
           (dim-leader:ch-sort-order 1
             '(((0.0 2.0) b) ((0.0 1.0) a)))))
  (dim-leader:test-check "ch-buttlast 去尾"
    (and (equal '(1 2) (dim-leader:ch-buttlast '(1 2 3)))
         (null (dim-leader:ch-buttlast '(1)))
         (null (dim-leader:ch-buttlast nil))))
  (dim-leader:test-near-list "ch-isotonic 已满足间距保持原位"
    (dim-leader:ch-isotonic '(0.0 10.0 20.0) 4.0)
    '(0.0 10.0 20.0) 1.0e-9)
  (dim-leader:test-near-list "ch-isotonic PAVA 合并挤压段"
    (dim-leader:ch-isotonic '(0.0 1.0 2.0) 4.0)
    '(-3.0 1.0 5.0) 1.0e-9)
  (dim-leader:test-near-list "ch-isotonic 全同值"
    (dim-leader:ch-isotonic '(0.0 0.0 0.0) 2.0)
    '(-2.0 0.0 2.0) 1.0e-9)
  (setq le (dim-leader:ch-left-edge '((0.0 5.0) (5.0 10.0) (1.0 3.0))))
  (dim-leader:test-check "ch-left-edge 区间分配去重轨道"
    (and (equal '(0 0 1) (car le))
         (= 2 (cadr le))))
  (setq le (dim-leader:ch-left-edge '((5.0 0.0) (1.0 3.0))))
  (dim-leader:test-check "ch-left-edge 端点归一化"
    (and (equal '(0 1) (car le))
         (= 2 (cadr le))))
  (dim-leader:test-check "ch-chunks 分段"
    (and (equal '((1 2) (3 4) (5)) (dim-leader:ch-chunks '(1 2 3 4 5) 2))
         (null (dim-leader:ch-chunks nil 2))))
  (dim-leader:test-near-list "ch-spread 单点取中点"
    (dim-leader:ch-spread 1 0.0 10.0) '(5.0) 1.0e-9)
  (dim-leader:test-near-list "ch-spread 三点等距"
    (dim-leader:ch-spread 3 0.0 10.0) '(0.0 5.0 10.0) 1.0e-9)

  ;; 水平带：上方标签，8 元素记录 + 正交引线，端点落在文字边
  (setq hs (dim-leader:ch-band-h
             '(((5.0 0.0) e1 4.0 2.0))
             T 1.0 1.0 2.0 0.0 10.0 0.0 5.0 0 0))
  (dim-leader:test-check "ch-band-h 上方单点记录"
    (and (= 1 (length hs))
         (= 8 (length (car hs)))
         (= 90 (nth 4 (car hs)))
         (= 1 (nth 5 (car hs)))
         (= 2 (nth 6 (car hs)))
         (dim-leader:test-near "ch-band-h 锚点 y" (nth 3 (car hs)) 10.0 1.0e-9)
         (dim-leader:test-near-list "ch-band-h 引线起点"
           (car (nth 7 (car hs))) '(5.0 0.0) 1.0e-9)
         (dim-leader:test-near-list "ch-band-h 引线终点"
           (nth (1- (length (nth 7 (car hs)))) (nth 7 (car hs)))
           '(5.0 8.0) 1.0e-9)))
  (setq hs (dim-leader:ch-band-h
             '(((5.0 0.0) e1 4.0 2.0))
             nil 1.0 1.0 2.0 0.0 10.0 0.0 5.0 0 0))
  (dim-leader:test-check "ch-band-h 下方单点"
    (and (= 1 (length hs))
         (dim-leader:test-near "ch-band-h 下方锚点 y" (nth 3 (car hs)) -5.0 1.0e-9)))

  ;; 竖直带：右侧标签；检查记录与正交路由
  (setq vs (dim-leader:ch-band-v
             '(((0.0 5.0) e1 4.0 2.0))
             T 1.0 1.0 2.0 0.0 5.0 0.0 10.0 0 0))
  (dim-leader:test-check "ch-band-v 右侧单点记录"
    (and (= 1 (length vs))
         (= 8 (length (car vs)))
         (= 0 (nth 4 (car vs)))
         (= 0 (nth 5 (car vs)))
         (= 2 (nth 6 (car vs)))
         (dim-leader:test-near "ch-band-v 锚点 x" (nth 2 (car vs)) 8.0 1.0e-9)
         (dim-leader:test-near-list "ch-band-v 引线起点"
           (car (nth 7 (car vs))) '(0.0 5.0) 1.0e-9)
         (dim-leader:test-near-list "ch-band-v 引线终点"
           (nth (1- (length (nth 7 (car vs)))) (nth 7 (car vs)))
           '(8.0 5.0) 1.0e-9)))
  (setq vs (dim-leader:ch-band-v
             '(((0.0 5.0) e1 4.0 2.0))
             nil 1.0 1.0 2.0 0.0 5.0 0.0 10.0 0 0))
  (dim-leader:test-check "ch-band-v 左侧单点"
    (and (= 1 (length vs))
         (dim-leader:test-near "ch-band-v 左侧锚点 x" (nth 2 (car vs)) -3.0 1.0e-9)))
  (dim-leader:test-check "ch-band-h/v 空带返回 nil"
    (and (null (dim-leader:ch-band-h nil T 1.0 1.0 2.0 0.0 10.0 0.0 5.0 0 0))
         (null (dim-leader:ch-band-v nil T 1.0 1.0 2.0 0.0 5.0 0.0 10.0 0 0))))

  ;; 所有确定性带输出应是 8 元素记录，且折线相邻点只水平/竖直变化
  (setq ok t)
  (foreach route (mapcar (function (lambda (r) (nth 7 r)))
                         (append hs vs))
    (setq c 0)
    (while (< c (1- (length route)))
      (if (not (or (equal (car (nth c route)) (car (nth (1+ c) route)))
                   (equal (cadr (nth c route)) (cadr (nth (1+ c) route)))))
        (setq ok nil))
      (setq c (1+ c))))
  (dim-leader:test-check "ch-band-h/v 折线全正交" ok)

  ;; ------------------------------------------------------------------
  ;; 配置对话框（F3）：布局联动显隐 / 取值解析 / DCL 生成
  ;; ------------------------------------------------------------------
  (setq le (mapcar 'car (dim-leader:layout-config-keys 0)))
  (dim-leader:test-check "config-dialog 布局0 显隐"
    (and (member 'dim-leader:layout le)
         (member 'dim-leader:gap le)
         (member 'dim-leader:layer le)
         (member 'dim-leader:columns le)
         (member 'dim-leader:rotate le)
         (member 'dim-leader:avoid-leader le)
         (not (member 'dim-leader:zones le))
         (not (member 'dim-leader:side-distance le))
         (not (member 'dim-leader:lane-gap le))
         (not (member 'dim-leader:channels-lines le))))
  (setq le (mapcar 'car (dim-leader:layout-config-keys 1)))
  (dim-leader:test-check "config-dialog 布局1 仅通用项"
    (and (member 'dim-leader:gap le)
         (member 'dim-leader:arc-count le)
         (member 'dim-leader:radius-tol le)
         (not (member 'dim-leader:columns le))
         (not (member 'dim-leader:zones le))
         (not (member 'dim-leader:side-distance le))
         (not (member 'dim-leader:lane-gap le))))
  (setq le (mapcar 'car (dim-leader:layout-config-keys 2)))
  (dim-leader:test-check "config-dialog 布局2 显隐 zones"
    (and (member 'dim-leader:zones le)
         (not (member 'dim-leader:columns le))
         (not (member 'dim-leader:lane-gap le))))
  (setq le (mapcar 'car (dim-leader:layout-config-keys 7)))
  (dim-leader:test-check "config-dialog 布局7 显隐 side-distance"
    (and (member 'dim-leader:side-distance le)
         (not (member 'dim-leader:columns le))
         (not (member 'dim-leader:zones le))
         (not (member 'dim-leader:lane-gap le))))
  (setq le (mapcar 'car (dim-leader:layout-config-keys 8)))
  (dim-leader:test-check "config-dialog 布局8 显隐 channels-*"
    (and (member 'dim-leader:lane-gap le)
         (member 'dim-leader:channels-lines le)
         (member 'dim-leader:channels-columns le)
         (member 'dim-leader:channels-blocks le)
         (not (member 'dim-leader:columns le))
         (not (member 'dim-leader:zones le))
         (not (member 'dim-leader:side-distance le))))
  (dim-leader:test-check "config-tile-key 规范化"
    (and (equal "cfg_layer" (dim-leader:config-tile-key 'dim-leader:layer))
         (equal "cfg_lane_gap" (dim-leader:config-tile-key 'dim-leader:lane-gap))))
  (dim-leader:test-check "config-format-value nil/串/整/实"
    (and (equal "" (dim-leader:config-format-value nil))
         (equal "点图2" (dim-leader:config-format-value "点图2"))
         (equal "4" (dim-leader:config-format-value 4))
         (equal "2.5" (dim-leader:config-format-value 2.5))))
  (dim-leader:test-check "config-parse-value 数值校验"
    (and (= 3.5 (dim-leader:config-parse-value 'dim-leader:offset "3.5"))
         (= 2.0 (dim-leader:config-parse-value 'dim-leader:offset "abc"))
         (= 1.0 (dim-leader:config-parse-value 'dim-leader:gap "0"))
         (= 100 (dim-leader:config-parse-value 'dim-leader:columns "999"))
         (= 4 (dim-leader:config-parse-value 'dim-leader:columns "x"))
         (= 1 (dim-leader:config-parse-value 'dim-leader:zones "0"))
         (= 8 (dim-leader:config-parse-value 'dim-leader:layout "8"))
         (= 8 (dim-leader:config-parse-value 'dim-leader:layout "99"))
         (= 0 (dim-leader:config-parse-value 'dim-leader:layout "x"))
         (= 0 (dim-leader:config-parse-value 'dim-leader:rotate "0"))
         (= 0 (dim-leader:config-parse-value 'dim-leader:arc-count "0"))
         (= 100 (dim-leader:config-parse-value 'dim-leader:arc-count "999"))
         (= 2 (dim-leader:config-parse-value 'dim-leader:arc-count "x"))
         (= 0.5 (dim-leader:config-parse-value 'dim-leader:radius-tol "0.5"))
         (= 0.01 (dim-leader:config-parse-value 'dim-leader:radius-tol "-1"))
         (= 0.01 (dim-leader:config-parse-value 'dim-leader:radius-tol "x"))
         (= 2 (dim-leader:config-parse-value 'dim-leader:scope "5"))
         (= 0 (dim-leader:config-parse-value 'dim-leader:channels-columns "0"))
         (null (dim-leader:config-parse-value 'dim-leader:leader-width ""))
         (= 0.5 (dim-leader:config-parse-value 'dim-leader:leader-width "0.5"))
         (equal "点图2" (dim-leader:config-parse-value 'dim-leader:layer "点图2"))
         (equal "1 3" (dim-leader:config-parse-value 'dim-leader:leader-colors " 1 3 "))))
  (setq le (dim-leader:config-dialog-dcl-lines 0) ok nil)
  (foreach ln le
    (if (vl-string-search "cfg_columns" ln) (setq ok T)))
  (dim-leader:test-check "config-dialog DCL 布局0 含 columns 不含 zones"
    (and ok
         (not (vl-string-search "cfg_zones" (apply 'strcat le)))))
  (setq le (dim-leader:config-dialog-dcl-lines 8) ok nil)
  (foreach ln le
    (if (vl-string-search "cfg_lane_gap" ln) (setq ok T)))
  (dim-leader:test-check "config-dialog DCL 布局8 含 lane_gap 不含 columns"
    (and ok
         (not (vl-string-search "cfg_columns" (apply 'strcat le)))
         (not (vl-string-search "cfg_zones" (apply 'strcat le)))))

  (pop-var)
  (setq ok (zerop dim-leader:*test-fail*))
  (princ (strcat "\n结果: " (itoa dim-leader:*test-pass*) " 通过 / "
                 (itoa dim-leader:*test-fail*) " 失败"))
  (if (not ok)
    (progn
      (princ "\n失败项: ")
      (foreach x (reverse dim-leader:*test-fails*)
        (princ (strcat x " ")))))
  (princ)
  ok)

(princ "\n;; dim-leader tests loaded. Run (dim-leader:test-run).\n")

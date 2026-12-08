;;============================================================
;; pipe.lsp — 一键双线管道（动态预览/16 向角度锁定/弯头/封头/中心线）
;; 从 ~/gd.lsp 重构并入 at-interior，命名空间 at-interior:，参数改 @interior: 配置。
;;============================================================
(vl-load-com)

(@:define-config '@interior:pipe-width 100.0 "双线管默认宽度（图面单位）。")
(@:define-config '@interior:pipe-centerline 1 "是否生成中心线：1 生成，0 不生成。")
(@:define-config '@interior:pipe-offset-mode 0 "生成方式：0 居中，1 左侧，-1 右侧。")
(@:define-config '@interior:pipe-elbow-radius 0.0 "弯头转弯半径，0=直角。")
(@:define-config '@interior:pipe-cap-style 0 "封头样式：0 圆弧，1 直线。")
(@:define-config '@interior:pipe-angle-lock 1 "角度吸附：1 开，0 关。")

(defun at-interior:pipe-width () "当前管道宽度。" "实数" "(at-interior:pipe-width)" (@:get-config '@interior:pipe-width))
(defun at-interior:pipe-centerline () "是否生成中心线。" "T/nil" "(at-interior:pipe-centerline)" (= 1 (@:get-config '@interior:pipe-centerline)))
(defun at-interior:pipe-offset-mode () "生成方式 0/1/-1。" "整数" "(at-interior:pipe-offset-mode)" (@:get-config '@interior:pipe-offset-mode))
(defun at-interior:pipe-elbow-radius () "弯头半径。" "实数" "(at-interior:pipe-elbow-radius)" (@:get-config '@interior:pipe-elbow-radius))
(defun at-interior:pipe-cap-style () "封头样式 0/1。" "整数" "(at-interior:pipe-cap-style)" (@:get-config '@interior:pipe-cap-style))
(defun at-interior:pipe-angle-lock () "角度吸附。" "T/nil" "(at-interior:pipe-angle-lock)" (= 1 (@:get-config '@interior:pipe-angle-lock)))

;;============================================================
;; 一键管道（双线预览 + 16 向角度锁定 + 动态文字 + 双封头）
;; 状态提示：S宽 D弯头 F封头 Q方式 A中心线 E角度吸附
;; 参数保存在 @interior:pipe-* 配置。
;;============================================================
;;============================================================
;; 文字格式化
;;============================================================
(defun at-interior:pipe-fmt (w)
   (if (= w (fix w)) (itoa (fix w)) (rtos w 2 2))
)
(defun at-interior:pipe-cl-text () (if (at-interior:pipe-centerline) "生成" "不生成"))
(defun at-interior:pipe-offset-text ()
   (cond ((= (at-interior:pipe-offset-mode) 1)  "左")
         ((= (at-interior:pipe-offset-mode) -1) "右")
         (t "中"))
)
(defun at-interior:pipe-elbow-text ()
   (if (> (at-interior:pipe-elbow-radius) 0.0)
       (rtos (at-interior:pipe-elbow-radius) 2 2)
       "0(直角)")
)
(defun at-interior:pipe-cap-text () (if (= (at-interior:pipe-cap-style) 1) "直线" "圆弧"))

;;============================================================
;; 角度吸附计算 (返回吸附点和角度)
;;============================================================
(defun at-interior:pipe-snap (base p / ang dist deg closest-deg tang)
   (setq ang (angle base p))
   (setq dist (distance base p))
   (if (< dist 1e-6)
       (list base 0.0)
       (progn
          (setq deg (/ (* ang 180.0) pi))
          (setq closest-deg
             (cond
                ((or (< deg 15.0) (>= deg 345.0)) 0.0)
                ((< deg 37.5)  30.0)
                ((< deg 52.5)  45.0)
                ((< deg 75.0)  60.0)
                ((< deg 105.0) 90.0)
                ((< deg 127.5) 120.0)
                ((< deg 142.5) 135.0)
                ((< deg 165.0) 150.0)
                ((< deg 195.0) 180.0)
                ((< deg 217.5) 210.0)
                ((< deg 232.5) 225.0)
                ((< deg 255.0) 240.0)
                ((< deg 285.0) 270.0)
                ((< deg 307.5) 300.0)
                ((< deg 322.5) 315.0)
                ((< deg 345.0) 330.0)
                (t 0.0)
             )
          )
          (setq tang (/ (* closest-deg pi) 180.0))
          (list (polar base tang dist) closest-deg)
       )
   )
)

;;============================================================
;; 辅助绘制函数
;;============================================================
(defun at-interior:pipe-line (p1 p2 ss)
   (if (and p1 p2 (> (distance p1 p2) 1e-6))
       (if (entmake (list '(0 . "LINE")
                          (cons 10 (list (car p1) (cadr p1) 0.0))
                          (cons 11 (list (car p2) (cadr p2) 0.0))
                          (cons 8 (getvar "CLAYER"))))
           (if ss (ssadd (entlast) ss))
       )
   )
   (princ)
)

(defun at-interior:pipe-cap (cp1 cp2 ss / cpt3 cpt4 cpt5 cpt6 cang cdis)
   (setq cdis (distance cp1 cp2) cang (angle cp1 cp2))
   (setq cpt3 (polar cp1 cang (* cdis 0.5)))
   (setq cpt4 (polar cp1 (+ cang (/ pi 6)) (/ cdis (* 4.0 (cos (/ pi 6))))))
   (setq cpt5 (polar cp1 (- cang (/ pi 6)) (/ cdis (* 4.0 (cos (/ pi 6))))))
   (setq cpt6 (polar cpt3 (- cang (/ pi 6)) (/ cdis (* 4.0 (cos (/ pi 6))))))
   (command "_.arc" cp1 cpt4 cpt3)
   (command "_.mirror" (entlast) "" cp1 cp2 "_y")
   (if (entlast) (ssadd (entlast) ss))
   (command "_.arc" cp1 cpt5 cpt3)
   (command "_.mirror" (entlast) "" cp1 cp2 "_y")
   (if (entlast) (ssadd (entlast) ss))
   (command "_.arc" cpt3 cpt6 cp2)
   (command "_.mirror" (entlast) "" cp1 cp2 "_y")
   (if (entlast) (ssadd (entlast) ss))
   (princ)
)

;;============================================================
;; 几何辅助
;;============================================================
(defun at-interior:pi-vec (p2 p1) (list (- (car p2) (car p1)) (- (cadr p2) (cadr p1))))
(defun at-interior:pi-perp (dx dy side / len)
   (setq len (sqrt (+ (* dx dx) (* dy dy))))
   (if (< len 1e-10) (list 0.0 0.0)
       (if (> side 0) (list (/ (- dy) len) (/ dx len)) (list (/ dy len) (/ (- dx) len)))
   )
)
(defun at-interior:pi-x (p1 d1 p2 d2 / denom tt)
   (setq denom (- (* (car d1) (cadr d2)) (* (cadr d1) (car d2))))
   (if (< (abs denom) 1e-10) nil
       (progn
          (setq tt (/ (- (* (- (car p2) (car p1)) (cadr d2)) (* (- (cadr p2) (cadr p1)) (car d2))) denom))
          (list (+ (car p1) (* tt (car d1))) (+ (cadr p1) (* tt (cadr d1))))
       )
   )
)
(defun at-interior:pi-miter (pt prev next halfW side / d1 d2 u1 u2 p1 p2 inter)
   (setq d1 (at-interior:pi-vec pt prev) d2 (at-interior:pi-vec next pt))
   (setq u1 (at-interior:pi-perp (car d1) (cadr d1) side))
   (setq u2 (at-interior:pi-perp (car d2) (cadr d2) side))
   (setq p1 (list (+ (car pt) (* halfW (car u1))) (+ (cadr pt) (* halfW (cadr u1)))))
   (setq p2 (list (+ (car pt) (* halfW (car u2))) (+ (cadr pt) (* halfW (cadr u2)))))
   (setq inter (at-interior:pi-x p1 d1 p2 d2))
   (if inter inter p1)
)
(defun at-interior:pi-zeros (n / r)
   (setq r nil)
   (repeat n (setq r (cons 0.0 r)))
   r
)

;;============================================================
;; 倒角与偏移
;;============================================================
(defun at-interior:pi-fillet (pts r / n newpts bulges i Pi Pprev Pnext d1 d2 len1 len2 cos-a alpha tt T1 T2 b lenb C cross dlt bulge)
   (setq n (length pts))
   (cond
      ((or (< n 3) (null r) (<= r 0.0)) (list pts (at-interior:pi-zeros (1- n))))
      (t
       (setq newpts (list (nth 0 pts)) bulges nil i 1)
       (while (< i (1- n))
          (setq Pprev (nth (1- i) pts) Pi (nth i pts) Pnext (nth (1+ i) pts))
          (setq d1 (at-interior:pi-vec Pi Pprev) d2 (at-interior:pi-vec Pnext Pi))
          (setq len1 (distance Pi Pprev) len2 (distance Pnext Pi))
          (cond
             ((or (< len1 1e-9) (< len2 1e-9))
              (setq newpts (append newpts (list Pi)))
              (setq bulges (append bulges (list 0.0))))
             (t
              (setq d1 (list (/ (car d1) len1) (/ (cadr d1) len1)))
              (setq d2 (list (/ (car d2) len2) (/ (cadr d2) len2)))
              (setq cos-a (+ (* (car d1) (car d2)) (* (cadr d1) (cadr d2))))
              (setq alpha (atan (sqrt (max 0.0 (- 1.0 (* cos-a cos-a)))) cos-a))
              (setq tt (* r (/ (sin (/ alpha 2.0)) (cos (/ alpha 2.0)))))
              (setq b (at-interior:pi-vec d2 d1))
              (setq lenb (sqrt (+ (* (car b) (car b)) (* (cadr b) (cadr b)))))
              (cond
                 ((<= cos-a -0.999999)
                  (setq newpts (append newpts (list Pi)))
                  (setq bulges (append bulges (list 0.0))))
                 ((or (<= tt 1e-9) (> tt (* 0.499 len1)) (> tt (* 0.499 len2)))
                  (setq newpts (append newpts (list Pi)))
                  (setq bulges (append bulges (list 0.0))))
                 ((< lenb 1e-9)
                  (setq newpts (append newpts (list Pi)))
                  (setq bulges (append bulges (list 0.0))))
                 (t
                  (setq T1 (list (- (car Pi) (* tt (car d1))) (- (cadr Pi) (* tt (cadr d1)))))
                  (setq T2 (list (+ (car Pi) (* tt (car d2))) (+ (cadr Pi) (* tt (cadr d2)))))
                  (setq b (list (/ (car b) lenb) (/ (cadr b) lenb)))
                  (setq C (list (+ (car Pi) (* (/ r (cos (/ alpha 2.0))) (car b))) (+ (cadr Pi) (* (/ r (cos (/ alpha 2.0))) (cadr b)))))
                  (setq cross (- (* (- (car T1) (car C)) (- (cadr T2) (cadr C))) (* (- (cadr T1) (cadr C)) (- (car T2) (car C)))))
                  (setq dlt alpha)
                  (setq bulge (* (if (> cross 0.0) 1.0 -1.0) (/ (sin (/ dlt 4.0)) (cos (/ dlt 4.0)))))
                  (setq newpts (append newpts (list T1 T2)))
                  (setq bulges (append bulges (list 0.0 bulge)))
                 )
              )
             )
          )
          (setq i (1+ i))
       )
       (setq newpts (append newpts (list (last pts))))
       (setq bulges (append bulges (list 0.0)))
       (list newpts bulges)
      )
   )
)

(defun at-interior:pi-offset (pts bulges halfW side / n newpts i Pcur pre_dir post_dir nrm pre-bulge post-bulge prev-pt len1 ang1 th1 tang)
   (setq n (length pts))
   (cond
      ((< n 2) pts)
      (t
       (setq newpts nil i 0)
       (while (< i n)
          (setq Pcur (nth i pts))
          (cond
             ((= i 0)
              (setq nrm (at-interior:pi-perp (- (car (nth 1 pts)) (car Pcur)) (- (cadr (nth 1 pts)) (cadr Pcur)) side))
              (setq newpts (list (list (+ (car Pcur) (* halfW (car nrm))) (+ (cadr Pcur) (* halfW (cadr nrm)))))))
             ((= i (1- n))
              (setq nrm (at-interior:pi-perp (- (car Pcur) (car (nth (1- i) pts))) (- (cadr Pcur) (cadr (nth (1- i) pts))) side))
              (setq newpts (append newpts (list (list (+ (car Pcur) (* halfW (car nrm))) (+ (cadr Pcur) (* halfW (cadr nrm))))))))
             (t
              (setq pre-bulge (nth (1- i) bulges) post-bulge (nth i bulges))
              (setq pre-dir (if (equal pre-bulge 0.0 1e-9) (at-interior:pi-vec Pcur (nth (1- i) pts)) nil))
              (setq post-dir (if (equal post-bulge 0.0 1e-9) (at-interior:pi-vec (nth (1+ i) pts) Pcur) nil))
              (cond
                 ((and pre-dir post-dir)
                  (setq newpts (append newpts (list (at-interior:pi-miter Pcur (nth (1- i) pts) (nth (1+ i) pts) halfW side)))))
                 ((and (null pre-dir) (null post-dir))
                  (setq prev-pt (nth (1- i) pts) len1 (distance prev-pt Pcur))
                  (if (> len1 1e-9)
                      (progn
                         (setq ang1 (angle prev-pt Pcur) th1 (* 4.0 (atan (abs pre-bulge))))
                         (setq tang (if (> pre-bulge 0.0) (+ ang1 (/ th1 2.0)) (- ang1 (/ th1 2.0))))
                         (setq nrm (at-interior:pi-perp (cos tang) (sin tang) side))
                         (setq newpts (append newpts (list (list (+ (car Pcur) (* halfW (car nrm))) (+ (cadr Pcur) (* halfW (cadr nrm))))))))
                      (progn
                         (setq nrm (at-interior:pi-perp (- (car (nth (1+ i) pts)) (car prev-pt)) (- (cadr (nth (1+ i) pts)) (cadr prev-pt)) side))
                         (setq newpts (append newpts (list (list (+ (car Pcur) (* halfW (car nrm))) (+ (cadr Pcur) (* halfW (cadr nrm))))))))))
                 (pre-dir
                  (setq nrm (at-interior:pi-perp (car pre-dir) (cadr pre-dir) side))
                  (setq newpts (append newpts (list (list (+ (car Pcur) (* halfW (car nrm))) (+ (cadr Pcur) (* halfW (cadr nrm))))))))
                 (post-dir
                  (setq nrm (at-interior:pi-perp (car post-dir) (cadr post-dir) side))
                  (setq newpts (append newpts (list (list (+ (car Pcur) (* halfW (car nrm))) (+ (cadr Pcur) (* halfW (cadr nrm))))))))
                 (t (setq newpts (append newpts (list Pcur))))
              )
             )
          )
          (setq i (1+ i))
       )
       newpts
      )
   )
)

;;============================================================
;; 预览采样与绘制
;;============================================================
(defun at-interior:pi-samples (pts bulges / result i n p1 p2 bulge chord theta r dist mid perp center start-ang nseg j ang cur-pt)
   (setq result (list (nth 0 pts)) i 0 n (length pts))
   (while (< i (1- n))
      (setq p1 (nth i pts) p2 (nth (1+ i) pts) bulge (nth i bulges))
      (cond
         ((or (null bulge) (equal bulge 0.0 1e-9)) (setq result (append result (list p2))))
         (t
          (setq theta (* 4.0 (atan bulge)) chord (distance p1 p2))
          (cond
             ((< chord 1e-9) (setq result (append result (list p2))))
             (t
              (setq r (/ chord (* 2.0 (sin (/ (abs theta) 2.0)))))
              (setq dist (* (if (> theta 0.0) 1.0 -1.0) r (cos (/ theta 2.0))))
              (setq mid (list (/ (+ (car p1) (car p2)) 2.0) (/ (+ (cadr p1) (cadr p2)) 2.0)))
              (setq perp (at-interior:pi-perp (- (car p2) (car p1)) (- (cadr p2) (cadr p1)) 1))
              (setq center (list (+ (car mid) (* dist (car perp))) (+ (cadr mid) (* dist (cadr perp)))))
              (setq start-ang (angle center p1) nseg 12 j 1)
              (while (<= j nseg)
                 (setq ang (+ start-ang (* theta (/ j (float nseg)))))
                 (setq cur-pt (list (+ (car center) (* r (cos ang))) (+ (cadr center) (* r (sin ang)))))
                 (setq result (append result (list cur-pt)))
                 (setq j (1+ j))
              )
             )
          )
         )
      )
      (setq i (1+ i))
   )
   result
)

(defun at-interior:pi-draw-samples (samps color)
   (while (and samps (cdr samps))
      (grdraw (car samps) (cadr samps) color 0)
      (setq samps (cdr samps))
   )
)

(defun at-interior:pi-offsets (rawpts halfW / fl cpts cbulge m)
   (setq fl (at-interior:pi-fillet rawpts (at-interior:pipe-elbow-radius)))
   (setq cpts (car fl) cbulge (cadr fl) m (at-interior:pipe-offset-mode))
   (cond
      ((= m 1) (list (list (at-interior:pi-offset cpts cbulge (* 2.0 halfW) 1) cbulge) (list cpts cbulge) (list (at-interior:pi-offset cpts cbulge halfW 1) cbulge)))
      ((= m -1) (list (list cpts cbulge) (list (at-interior:pi-offset cpts cbulge (* 2.0 halfW) -1) cbulge) (list (at-interior:pi-offset cpts cbulge halfW -1) cbulge)))
      (t (list (list (at-interior:pi-offset cpts cbulge halfW 1) cbulge) (list (at-interior:pi-offset cpts cbulge halfW -1) cbulge) (list cpts cbulge)))
   )
)

(defun at-interior:pi-preview (pts halfW / off Ls Rs)
   (if (>= (length pts) 2)
       (progn
          (setq off (at-interior:pi-offsets pts halfW))
          (setq Ls (car off) Rs (cadr off))
          (at-interior:pi-draw-samples (at-interior:pi-samples (car Ls) (cadr Ls)) 1)
          (at-interior:pi-draw-samples (at-interior:pi-samples (car Rs) (cadr Rs)) 1)
       )
   )
)

;;============================================================
;; entmake & 中心线 & 状态设置
;;============================================================
(defun at-interior:pi-pline (pts bulges layer ss / data i n)
   (setq n (length pts) i 0)
   (setq data (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (if layer (cons 8 layer) (cons 8 (getvar "CLAYER"))) '(100 . "AcDbPolyline") (cons 90 n) '(70 . 0)))
   (while (< i n)
      (setq data (append data (list (cons 10 (list (car (nth i pts)) (cadr (nth i pts)))))))
      (if (and (< i (length bulges)) (not (equal (nth i bulges) 0.0 1e-9)))
          (setq data (append data (list (cons 42 (nth i bulges))))))
      (setq i (1+ i))
   )
   (if (entmake data) (progn (if ss (ssadd (entlast) ss)) (entlast)) nil)
)

(defun at-interior:pi-dote-layer (/ ed)
   (if (not (tblsearch "LAYER" "DOTE"))
       (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbLayerTableRecord") (cons 2 "DOTE") '(70 . 0) '(62 . 251) '(6 . "CONTINUOUS"))))
   (if (setq ed (entget (tblobjname "LAYER" "DOTE")))
       (if (/= (cdr (assoc 62 ed)) 251) (entmod (subst (cons 62 251) (assoc 62 ed) ed))))
   (princ)
)

;; ---- 以下4个 toggle 均已增加注册表保存 ----
(defun at-interior:pi-toggle-centerline ()
   (@:set-config '@interior:pipe-centerline
                 (if (at-interior:pipe-centerline) 0 1))
   (princ (strcat "\n>> 中心线: " (at-interior:pipe-cl-text)))
   (princ))

(defun at-interior:pi-toggle-offset ()
   (@:set-config '@interior:pipe-offset-mode
                 (cond ((= (at-interior:pipe-offset-mode) 0) 1)
                       ((= (at-interior:pipe-offset-mode) 1) -1)
                       (t 0)))
   (princ (strcat "\n>> 生成方式: " (at-interior:pipe-offset-text)))
   (princ))

(defun at-interior:pi-toggle-cap ()
   (@:set-config '@interior:pipe-cap-style
                 (if (= (at-interior:pipe-cap-style) 0) 1 0))
   (princ (strcat "\n>> 两端封头: " (at-interior:pipe-cap-text)))
   (princ))

(defun at-interior:pi-toggle-angle ()
   (@:set-config '@interior:pipe-angle-lock
                 (if (at-interior:pipe-angle-lock) 0 1))
   (princ (strcat "\n>> 角度吸附: " (if (at-interior:pipe-angle-lock) "开" "关")))
   (princ))

(defun at-interior:pi-centerline (cpts cbulges ss / oldLay)
   (if (and (at-interior:pipe-centerline) cpts (>= (length cpts) 2))
       (progn (at-interior:pi-dote-layer) (setq oldLay (getvar "CLAYER")) (setvar "CLAYER" "DOTE") (at-interior:pi-pline cpts cbulges "DOTE" ss) (setvar "CLAYER" oldLay)))
   (princ)
)

;; ---- set-* 均已增加注册表保存 ----
(defun at-interior:pi-set-width (/ w)
   (setq w (getreal (strcat "\n请输入管道宽度 <" (at-interior:pipe-fmt (at-interior:pipe-width)) ">: ")))
   (if (and w (> w 0.0))
       (progn
          (@:set-config '@interior:pipe-width w)))
   (princ (strcat "\n>> 管道宽度: " (at-interior:pipe-fmt (at-interior:pipe-width))))
   (princ)
)

(defun at-interior:pi-set-elbow (/ r)
   (setq r (getreal (strcat "\n请输入弯头转弯半径 <" (at-interior:pipe-elbow-text) "，0=直角>: ")))
   (if (and r (>= r 0.0))
       (progn
          (@:set-config '@interior:pipe-elbow-radius r)))
   (princ (strcat "\n>> 弯头转弯半径: " (at-interior:pipe-elbow-text)))
   (princ)
)

;;============================================================
;; 状态显示
;;============================================================
(defun at-interior:pi-status (cur-deg / s deg-str)
   (if cur-deg
       (setq deg-str (strcat "【 " (rtos cur-deg 2 0) "° 】"))
       (setq deg-str (if (at-interior:pipe-angle-lock) "开" "关"))
   )
   (setq s (strcat "宽:" (at-interior:pipe-fmt (at-interior:pipe-width))
                   " 弯头:" (at-interior:pipe-elbow-text)
                   " 封头:" (at-interior:pipe-cap-text)
                   " 方式:" (at-interior:pipe-offset-text)
                   " 锁定:" deg-str
                   " | S宽 D弯头 F封头 Q方式 A中心线 E锁定"))
   (vl-catch-all-apply 'grtext (list -1 s))
)
(defun at-interior:pi-prompt-start ()
   (princ (strcat "\n当前[宽:" (at-interior:pipe-fmt (at-interior:pipe-width)) " 弯头:" (at-interior:pipe-elbow-text) " 封头:" (at-interior:pipe-cap-text) " 方式:" (at-interior:pipe-offset-text) " 角度:" (if (at-interior:pipe-angle-lock) "开" "关") "] 拾取起点 [S宽度 D弯头 F封头 Q方式 A中心线 E锁定] <回车退出>:"))
   (at-interior:pi-status nil) (princ)
)
(defun at-interior:pi-prompt-tip ()
   (princ (strcat "\n>> 宽度:" (at-interior:pipe-fmt (at-interior:pipe-width)) "  弯头:" (at-interior:pipe-elbow-text) "  封头:" (at-interior:pipe-cap-text) "  中心线:" (at-interior:pipe-cl-text) "  方式:" (at-interior:pipe-offset-text) "  角度吸附:" (if (at-interior:pipe-angle-lock) "开" "关")))
   (princ "\n   左键拾取；右键/ESC结束；S宽 D弯头 F封头 Q方式 A中心线 E角度：")
   (at-interior:pi-status nil) (princ)
)

;;============================================================
;; 拾取循环 (带动态实体文字追踪)
;;============================================================
(defun at-interior:pi-pick (/ pts gr code pt done hasStart snp halfW base snap-res cur-deg step dist ang txt-ent ed h tp new-txt)
   (setq pts nil done nil hasStart nil)

   ;; 创建动态跟随的临时文字实体
   (setq txt-ent (entmakex (list '(0 . "TEXT")
                                 '(100 . "AcDbEntity")
                                 '(100 . "AcDbText")
                                 (cons 10 (list 0.0 0.0 0.0))
                                 (cons 40 10.0)
                                 (cons 1 "")
                                 (cons 62 1)
                                 (cons 72 1)
                                 (cons 73 2)
                                 (cons 11 (list 0.0 0.0 0.0))
                           )))

   (at-interior:pi-prompt-start)
   (while (not done)
      (setq gr (grread T 7 0))
      (if gr
          (progn
             (setq code (car gr))
             (cond
                ;; ---- 鼠标移动 ----
                ((= code 5)
                 (if hasStart
                     (progn
                        (setq pt (cadr gr))
                        (if (listp pt)
                            (progn
                               (setq snp (osnap pt "_end,_mid,_int,_cen,_nea"))
                               (setq cur-deg nil)
                               (if snp
                                   (setq pt snp)
                                   (if (at-interior:pipe-angle-lock)
                                       (progn
                                          (setq snap-res (at-interior:pipe-snap (last pts) pt))
                                          (setq pt (car snap-res))
                                          (setq cur-deg (cadr snap-res))
                                       )
                                   )
                               )
                               (setq base (last pts))
                               (setq halfW (/ (at-interior:pipe-width) 2.0))
                               (redraw)
                               (at-interior:pi-preview (append pts (list pt)) halfW)

                               ;; 罗盘追踪线
                               (if (and (at-interior:pipe-angle-lock) (not snp) pt)
                                   (progn
                                     (grdraw base pt 1)
                                     (setq dist 0.0 step 400.0)
                                     (setq ang (angle base pt))
                                     (while (< dist 50000.0)
                                         (grdraw (polar base ang dist) (polar base ang (+ dist 200.0)) 3)
                                         (setq dist (+ dist step))
                                     )
                                   )
                               )

                               ;; 实时更新鼠标跟随文字
                               (if (and txt-ent (entget txt-ent))
                                   (progn
                                      (setq ed (entget txt-ent))
                                      (setq h (* (getvar "VIEWSIZE") 0.015))
                                      (setq tp (polar pt (* -0.25 pi) (* h 2.5)))
                                      (setq ed (subst (cons 10 (list (car tp) (cadr tp) 0.0)) (assoc 10 ed) ed))
                                      (setq ed (subst (cons 11 (list (car tp) (cadr tp) 0.0)) (assoc 11 ed) ed))
                                      (setq ed (subst (cons 40 h) (assoc 40 ed) ed))
                                      (setq new-txt (if cur-deg (strcat "  " (rtos cur-deg 2 0) "°  ") ""))
                                      (setq ed (subst (cons 1 new-txt) (assoc 1 ed) ed))
                                      (entmod ed)
                                      (entupd txt-ent)
                                   )
                               )

                               (at-interior:pi-status cur-deg)
                            )
                        )
                     )
                     (at-interior:pi-status nil)
                 )
                )
                ;; ---- 左键 ----
                ((= code 3)
                 (setq pt (cadr gr))
                 (if (listp pt)
                     (progn
                        (setq snp (osnap pt "_end,_mid,_int,_cen,_nea"))
                        (if snp
                            (setq pt snp)
                            (if (and (at-interior:pipe-angle-lock) hasStart) (setq pt (car (at-interior:pipe-snap (last pts) pt)))))
                        (if (not hasStart)
                            (progn
                               (setq pts (list pt))
                               (setq hasStart T)
                               (redraw)
                               (at-interior:pi-prompt-tip)
                            )
                            (if (> (distance (last pts) pt) 1e-6)
                                (progn
                                   (setq pts (append pts (list pt)))
                                   (redraw)
                                )
                            )
                        )
                     )
                 )
                )
                ;; ---- 右键 / ESC ----
                ((or (= code 25) (= code 11)) (setq done T))
                ;; ---- 键盘输入 ----
                ((= code 2)
                 (cond
                    ((or (= (cadr gr) 27) (= (cadr gr) 13) (= (cadr gr) 32)) (setq done T))
                    ((or (= (cadr gr) 83) (= (cadr gr) 115)) ; S
                     (at-interior:pi-set-width)
                     (if (and hasStart pt) (progn (redraw) (at-interior:pi-preview (append pts (list pt)) (/ (at-interior:pipe-width) 2.0))))
                     (if hasStart (at-interior:pi-prompt-tip) (at-interior:pi-prompt-start)))
                    ((or (= (cadr gr) 68) (= (cadr gr) 100)) ; D
                     (at-interior:pi-set-elbow)
                     (if (and hasStart pt) (progn (redraw) (at-interior:pi-preview (append pts (list pt)) (/ (at-interior:pipe-width) 2.0))))
                     (if hasStart (at-interior:pi-prompt-tip) (at-interior:pi-prompt-start)))
                    ((or (= (cadr gr) 65) (= (cadr gr) 97)) ; A
                     (at-interior:pi-toggle-centerline)
                     (if hasStart (at-interior:pi-prompt-tip) (at-interior:pi-prompt-start)))
                    ((or (= (cadr gr) 70) (= (cadr gr) 102)) ; F
                     (at-interior:pi-toggle-cap)
                     (if hasStart (at-interior:pi-prompt-tip) (at-interior:pi-prompt-start)))
                    ((or (= (cadr gr) 81) (= (cadr gr) 113)) ; Q
                     (at-interior:pi-toggle-offset)
                     (if (and hasStart pt) (progn (redraw) (at-interior:pi-preview (append pts (list pt)) (/ (at-interior:pipe-width) 2.0))))
                     (if hasStart (at-interior:pi-prompt-tip) (at-interior:pi-prompt-start)))
                    ((or (= (cadr gr) 69) (= (cadr gr) 101)) ; E
                     (at-interior:pi-toggle-angle)
                     (if (and hasStart pt) (progn (redraw) (at-interior:pi-preview (append pts (list pt)) (/ (at-interior:pipe-width) 2.0))))
                     (if hasStart (at-interior:pi-prompt-tip) (at-interior:pi-prompt-start)))
                    (t nil)
                 )
                )
             )
          )
          (setq done T)
      )
   )
   (vl-catch-all-apply 'grtext (list -1 ""))
   (if (and txt-ent (entget txt-ent))
       (entdel txt-ent)
   )
   (redraw)
   pts
)

;;============================================================
;; 最终绘制
;;============================================================
(defun at-interior:pi-draw (pts ss / halfW geo Ls Rs Cs Ls-pts Ls-bulges Rs-pts Rs-bulges Cs-pts Cs-bulges n i)
   (setq halfW (/ (at-interior:pipe-width) 2.0))
   (setq geo (at-interior:pi-offsets pts halfW))
   (setq Ls (car geo) Rs (cadr geo) Cs (caddr geo))
   (setq Ls-pts (car Ls) Ls-bulges (cadr Ls) Rs-pts (car Rs) Rs-bulges (cadr Rs) Cs-pts (car Cs) Cs-bulges (cadr Cs))

   (if (>= (length Ls-pts) 2) (at-interior:pi-pline Ls-pts Ls-bulges nil ss))
   (if (>= (length Rs-pts) 2) (at-interior:pi-pline Rs-pts Rs-bulges nil ss))

   (if (and (>= (length Ls-pts) 2) (>= (length Rs-pts) 2))
       (progn
          (if (= (at-interior:pipe-cap-style) 0)
              (progn
                 (at-interior:pipe-cap (car Rs-pts) (car Ls-pts) ss)
                 (at-interior:pipe-cap (last Ls-pts) (last Rs-pts) ss)
              )
              (progn
                 (at-interior:pipe-line (car Rs-pts) (car Ls-pts) ss)
                 (at-interior:pipe-line (last Ls-pts) (last Rs-pts) ss)
              )
          )
       )
   )

   (if (and Ls-pts Rs-pts)
       (progn
          (setq n (length Ls-pts) i 1)
          (while (< i (1- n))
             (if (and (nth i Ls-pts) (nth i Rs-pts))
                 (at-interior:pipe-line (nth i Ls-pts) (nth i Rs-pts) ss))
             (setq i (1+ i))
          )
       )
   )
   (at-interior:pi-centerline Cs-pts Cs-bulges ss)
)

;;============================================================
;; 参数重置 / AI 入口 / 交互入口
;;============================================================

(defun at-interior:pipe-reset ()
  "把双线管参数恢复默认值。"
  "T"
  "(at-interior:pipe-reset)"
  (@:set-config '@interior:pipe-width 100.0)
  (@:set-config '@interior:pipe-centerline 1)
  (@:set-config '@interior:pipe-offset-mode 0)
  (@:set-config '@interior:pipe-elbow-radius 0.0)
  (@:set-config '@interior:pipe-cap-style 0)
  (@:set-config '@interior:pipe-angle-lock 1)
  (princ "\n>> 双线管参数已恢复默认。")
  T)

(defun at-interior:ai-pipe-double (pts width opts
                                   / ss oldw oldc oldo olde oldcap
                                     oldlock oldlay r res)
  "AI 入口：由点表生成双线管（无 grread、无交互），返回图元表。
pts: 中心线点表（>=2 点）；width: 管宽（nil=当前配置）；
opts: alist，可含 centerline/offset-mode/elbow-radius/cap-style/layer。
示例: (at-interior:ai-pipe-double '((0 0)(2000 0)(2000 1500)) 100 nil)"
  "ename 表或 nil"
  "(at-interior:ai-pipe-double '((0 0)(2000 0)) 100 nil)"
  (if (or (null pts) (< (length pts) 2))
      (progn (princ "\n至少需要两个中心线点。") nil)
      (progn
        (setq oldw (at-interior:pipe-width)
              oldc (at-interior:pipe-centerline)
              oldo (at-interior:pipe-offset-mode)
              olde (at-interior:pipe-elbow-radius)
              oldcap (at-interior:pipe-cap-style)
              oldlock (at-interior:pipe-angle-lock)
              oldlay (getvar "CLAYER"))
        (if (numberp width) (@:set-config '@interior:pipe-width width))
        (if (assoc "centerline" opts)
            (@:set-config '@interior:pipe-centerline
                          (if (cdr (assoc "centerline" opts)) 1 0)))
        (if (numberp (cdr (assoc "offset-mode" opts)))
            (@:set-config '@interior:pipe-offset-mode
                          (cdr (assoc "offset-mode" opts))))
        (if (numberp (cdr (assoc "elbow-radius" opts)))
            (@:set-config '@interior:pipe-elbow-radius
                          (cdr (assoc "elbow-radius" opts))))
        (if (numberp (cdr (assoc "cap-style" opts)))
            (@:set-config '@interior:pipe-cap-style
                          (cdr (assoc "cap-style" opts))))
        (if (and (= 'str (type (cdr (assoc "layer" opts))))
                 (/= "" (cdr (assoc "layer" opts))))
            (setvar "CLAYER" (cdr (assoc "layer" opts))))
        (setq ss (ssadd))
        (setq r (vl-catch-all-apply
                  (function (lambda () (at-interior:pi-draw pts ss)))
                  nil))
        (setq res (if (vl-catch-all-error-p r)
                      nil
                      (pickset:to-list ss)))
        ;; 恢复配置与当前层
        (@:set-config '@interior:pipe-width oldw)
        (@:set-config '@interior:pipe-centerline (if oldc 1 0))
        (@:set-config '@interior:pipe-offset-mode oldo)
        (@:set-config '@interior:pipe-elbow-radius olde)
        (@:set-config '@interior:pipe-cap-style oldcap)
        (@:set-config '@interior:pipe-angle-lock (if oldlock 1 0))
        (setvar "CLAYER" oldlay)
        (if res
            (progn (princ (strcat "\n双线管已生成，" (itoa (length res))
                                  " 个图元。"))
                   res)
            (progn (princ "\n双线管生成失败。") nil)))))

(defun at-interior:pipe-double (/ *error* oldScm pts ss n)
  "交互入口：动态拾取点生成双线管（S/D/F/Q/A/E 切换参数）。"
  "ename 表或 nil"
  "(at-interior:pipe-double)"
  (defun *error* (msg)
    (if oldScm (setvar "shortcutmenu" oldScm))
    (if old (setvar "osmode" old))
    (princ (strcat "\n" msg)))
  (princ "\n==== 启动一键管道 ====")
  (setq oldScm (getvar "shortcutmenu"))
  (setvar "shortcutmenu" 0)
  (setq old (getvar "osmode"))
  (setq pts (at-interior:pi-pick))
  (if (and pts (>= (length pts) 2))
      (progn
        (setvar "osmode" 0)
        (setq ss (ssadd))
        (at-interior:pi-draw pts ss)
        (setq n (sslength ss))
        (if (> n 0)
            (if (vl-catch-all-error-p
                  (vl-catch-all-apply 'vl-cmdf
                                      (list "_.-group" "_c" "*" "" ss "")))
                (princ "\n(成组失败，可手动 GROUP)")
                (princ (strcat "\n已生成管道并成组，含 " (itoa n) " 个对象。"))))
        (setq pts (pickset:to-list ss)))
      (setq pts nil))
  (setvar "osmode" old)
  (setvar "shortcutmenu" oldScm)
  (princ "\n==== 一键管道结束 ====")
  (princ)
  pts)

(defun c:gd ()
  "命令入口：一键双线管道。"
  (at-interior:pipe-double)
  (princ))

;;============================================================
;; c:gdcap
;;============================================================
(defun c:gdcap (/ p1 p2 old ss)
   (setq old (getvar "osmode"))
   (setq p1 (getpoint "\n封头第一点<回车退出>:"))
   (while p1
      (setq p2 (getpoint p1 "\n封头第二点:"))
      (if p2
          (progn
             (setvar "osmode" 0)
             (setq ss (ssadd))
             (at-interior:pipe-cap p1 p2 ss)
             (if (> (sslength ss) 0) (command "_.-group" "_c" "*" "" ss ""))
             (setvar "osmode" old)
          )
      )
      (setq p1 (getpoint "\n封头第一点<回车退出>:"))
   )
   (princ)
)

;; ============ 单线管（补充） ============

(defun at-interior:ai-pipe-single (pts width layer / lay e dxf p)
  "单线管：按点表画带宽度的单线管道（LWPOLYLINE 全局宽度）。
   pts 点表（>=2），width 管径（可选），layer 图层（可选）。
   返回 ename，失败 nil。"
  "ename 或 nil"
  "(at-interior:ai-pipe-single '((0 0) (3000 0) (3000 2000)) 100 nil)"
  (if (or (null pts) (< (length pts) 2))
      (progn (princ "at-interior:ai-pipe-single: 点不足") nil)
      (progn
        (setq lay (if (and (eq 'str (type layer)) (/= layer ""))
                      layer
                      (if (null at-interior:ensure-layer)
                          (getvar "clayer")
                          (at-interior:ensure-layer "PIPE" 4))))
        (setq dxf (list '(0 . "LWPOLYLINE")
                        '(100 . "AcDbEntity")
                        (cons 8 lay)
                        '(100 . "AcDbPolyline")
                        (cons 90 (length pts))
                        '(70 . 0)))
        (if (and (numberp width) (> width 0))
            (setq dxf (append dxf (list (cons 43 width)))))
        (foreach p pts
          (setq dxf (append dxf (list (cons 10 (list (car p) (cadr p)))))))
        (setq e (entmakex dxf))
        e)))

(@:add-menus
 '(("管道单线"
    ("单线管" "(at-interior:pipe-single)"))))

(defun at-interior:pipe-single (/ pts w res)
  (setq pts (list (getpoint "\n起点: ")))
  (while (setq res (getpoint (car pts) "\n下一点(回车结束): "))
    (setq pts (cons res pts)))
  (if (>= (length pts) 2)
      (progn
        (setq w (getdist "\n管径 <100>: "))
        (at-interior:ai-pipe-single (reverse pts) (if w w 100.0) nil)))
  (princ))

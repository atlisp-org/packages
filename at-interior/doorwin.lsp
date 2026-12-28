;;; ============================================================
;;; at-interior/doorwin.lsp — 门窗平面/剖面符号
;;;   mfpm  门窗平面符号（门/窗/组合）
;;;   mfdb  门窗剖面（立面）符号（门/窗/组合）
;;; AI 入口：at-interior:ai-mfpm / at-interior:ai-mfdb
;;; ============================================================

(@:add-menus
  '(("装修工具"
     ("门窗平面" "(at-interior:mfpm)")
     ("门窗剖面" "(at-interior:mfdb)"))))

;;; ---------------------------------------------------------------
;;; 内部辅助：平面/剖面符号图元
;;; ---------------------------------------------------------------

(defun mi-draw-win-plan (p1 p2 v n hw frame / fw p1i p2i ents)
  "辅助：窗平面符号（外框+内框+双玻璃线），返回图元表。"
  (setq fw (- hw frame)
        p1i (mi-off (mi-off p1 (mi-scale v frame))
                    (mi-scale n (- fw)))
        p2i (mi-off (mi-off p2 (mi-scale v (- frame)))
                    (mi-scale n fw)))
  (setq ents
        (list
         (mi-rect (mi-off p1 (mi-scale n (- hw)))
                  (mi-off p2 (mi-scale n (- hw)))
                  (* 2.0 hw) 0)
         (mi-rect p1i p2i (* 2.0 fw) 0)
         (mi-line (mi-off p1 (mi-scale n 10.0))
                  (mi-off p2 (mi-scale n 10.0)))
         (mi-line (mi-off p1 (mi-scale n -10.0))
                  (mi-off p2 (mi-scale n -10.0)))))
  (vl-remove nil ents))

(defun mi-draw-door-plan (p1 p2 n hw side / w u tip ents)
  "辅助：门平面符号（门垛线+门扇+开启弧），返回图元表。"
  (setq w (mi-len (mi-vec p1 p2))
        u (mi-perp (mi-vec p1 p2) side)
        tip (mi-off p1 (mi-scale u w)))
  (setq ents
        (list
         (mi-line (mi-off p1 (mi-scale n hw))
                  (mi-off p1 (mi-scale n (- hw))))
         (mi-line (mi-off p2 (mi-scale n hw))
                  (mi-off p2 (mi-scale n (- hw))))
         (mi-line p1 tip)
         (if (= side 0)
             (mi-arc p1 w p2 tip)
             (mi-arc p1 w tip p2))))
  (vl-remove nil ents))

(defun mi-draw-win-elev (p1 p2 v u sill height frame
                         / fw in-w in-h p1i p2i m1 m2 ents)
  "辅助：窗剖面/立面符号（外框+内框+玻璃分格线），返回图元表。"
  (setq fw (- height (* 2.0 frame))
        in-w (- (mi-len (mi-vec p1 p2)) (* 2.0 frame))
        p1i (mi-off (mi-off p1 (mi-scale v frame))
                    (mi-scale u (+ sill frame)))
        p2i (mi-off (mi-off p2 (mi-scale v (- frame)))
                    (mi-scale u (+ sill frame))))
  (if (or (<= fw 0.0) (<= in-w 0.0))
      nil
      (progn
        (setq in-h fw
              m1 (mi-off p1i (mi-scale v (/ in-w 2.0)))
              m2 (mi-off p1i (mi-scale u (/ in-h 2.0)))
              ents
              (list
               (mi-rect (mi-off p1 (mi-scale u sill))
                        (mi-off p2 (mi-scale u sill))
                        height 0)
               (mi-rect p1i p2i in-h 0)
               ;; 竖向中梃
               (mi-line m1 (mi-off m1 (mi-scale u in-h)))
               ;; 水平玻璃分格线
               (mi-line m2 (mi-off m2 (mi-scale v in-w)))))
        (vl-remove nil ents))))

(defun mi-draw-door-elev (p1 p2 v u height frame
                          / fw in-w p1i p2i a b hy)
  "辅助：门剖面/立面符号（外框+门扇+拉手），返回图元表。"
  (setq in-w (- (mi-len (mi-vec p1 p2)) (* 2.0 frame))
        fw (- height (* 2.0 frame)))
  (if (or (<= fw 0.0) (<= in-w 0.0))
      nil
      (progn
        (setq p1i (mi-off (mi-off p1 (mi-scale v frame))
                          (mi-scale u frame))
              p2i (mi-off (mi-off p2 (mi-scale v (- frame)))
                          (mi-scale u frame)))
        (setq a (mi-off p1i (mi-scale v (* 0.85 in-w)))
              b (mi-off a (mi-scale v 80.0))
              hy (min 1000.0 (* 0.45 height))
              a (mi-off a (mi-scale u (- hy 100.0)))
              b (mi-off b (mi-scale u (- hy 100.0))))
        (vl-remove nil
                   (list
                    (mi-rect p1 p2 height 0)
                    (mi-rect p1i p2i fw 0)
                    (mi-line a b))))))

;;; ---------------------------------------------------------------
;;; 门窗平面
;;; ---------------------------------------------------------------

(defun at-interior:ai-mfpm (p1 p2 typ wall-thk side
                            / w v n hw frame split p3 ents)
  "AI 入口：门窗平面符号（门/窗/组合），返回图元表。
  p1 p2: 门窗洞口两端点（沿墙线）；typ: \"door\" 门 / \"window\" 窗
  （缺省）/ \"combo\" 门+侧窗组合；wall-thk: 墙厚（缺省 200）；
  side: 门开启侧 0 左（缺省）/ 1 右。
  画法：窗=外框+内框+双玻璃线；门=门垛线+门扇+90° 开启弧；
  组合=门扇+侧窗（门宽取 900 与总宽一半的较小值）。尺寸无效返回 nil。
  示例: (at-interior:ai-mfpm '(0 0) '(1500 0) \"window\" 200 0)"
  "图元表或 nil"
  "(at-interior:ai-mfpm p1 p2 \"window\" 200 0)"
  (if (or (null p1) (null p2))
      (progn (princ "\n缺少起点或终点") nil)
      (progn
        (or wall-thk (setq wall-thk 200.0))
        (or side (setq side 0))
        (setq w (mi-len (mi-vec p1 p2)))
        (if (or (<= w 0.1)
                (not (numberp wall-thk))
                (<= wall-thk 0.0))
            (progn (princ "\n门窗尺寸无效：长度需>0、墙厚需>0") nil)
            (progn
              (setq typ (cond ((and (stringp typ)
                                    (= (strcase typ) "DOOR")) "door")
                              ((and (stringp typ)
                                    (= (strcase typ) "COMBO")) "combo")
                              (t "window")))
              (mi-ensure-layer "mi-mf" 8 nil)
              (setvar "CLAYER" "mi-mf")
              (setq v   (mi-norm (mi-vec p1 p2))
                    n   (mi-perp (mi-vec p1 p2) 0)
                    hw  (/ wall-thk 2.0)
                    frame (min 50.0 (* wall-thk 0.25)))
              (setq ents
                    (cond
                      ((= typ "door")
                       (mi-draw-door-plan p1 p2 n hw side))
                      ((= typ "combo")
                       (setq split (min 900.0 (* 0.5 w))
                             p3    (mi-off p1 (mi-scale v split)))
                       (append
                        (mi-draw-door-plan p1 p3 n hw side)
                        (mi-draw-win-plan p3 p2 v n hw frame)))
                      (t
                       (mi-draw-win-plan p1 p2 v n hw frame))))
              (vl-remove nil ents))))))

(defun at-interior:mfpm (/ p1 p2 kw typ thk side res)
  "交互：门窗平面（洞口起点→终点→类型→墙厚→开启侧）。"
  "图元表或 nil"
  "(at-interior:mfpm)"
  (setq p1 (getpoint "\n门窗洞口起点: "))
  (if p1
      (progn
        (setq p2 (getpoint p1 "\n门窗洞口终点: "))
        (if p2
            (progn
              (initget "D W C")
              (setq kw (getkword "\n类型 [门(D)/窗(W)/组合(C)] <窗>: "))
              (setq typ (cond ((and kw (= (strcase kw) "D")) "door")
                              ((and kw (= (strcase kw) "C")) "combo")
                              (t "window")))
              (setq thk (getreal "\n墙厚 <200>: "))
              (setq side (mi-get-side))
              (command "_.UNDO" "Begin")
              (setq res (at-interior:ai-mfpm p1 p2 typ thk side))
              (command "_.UNDO" "End")
              (princ))))))

;;; ---------------------------------------------------------------
;;; 门窗剖面（立面）
;;; ---------------------------------------------------------------

(defun at-interior:ai-mfdb (p1 p2 typ height sill
                            / w v u frame split p3 ents)
  "AI 入口：门窗剖面/立面符号（门/窗/组合），返回图元表。
  p1 p2: 洞口底边两端点；typ: \"door\" 门 / \"window\" 窗（缺省）/
  \"combo\" 门+侧窗组合；height: 门窗高度（窗缺省 1500，门/组合
  缺省 2100）；sill: 窗台高（窗缺省 900，门/组合缺省 0）。
  画法：窗=外框+内框+中梃+水平分格线；门=外框+门扇+拉手；
  组合=左侧门+右侧窗（窗顶与门顶齐平）。尺寸无效返回 nil。
  示例: (at-interior:ai-mfdb '(0 0) '(1500 0) \"window\" 1500 900)"
  "图元表或 nil"
  "(at-interior:ai-mfdb p1 p2 \"window\" 1500 900)"
  (if (or (null p1) (null p2))
      (progn (princ "\n缺少起点或终点") nil)
      (progn
        (setq w (mi-len (mi-vec p1 p2)))
        (setq typ (cond ((and (stringp typ)
                              (= (strcase typ) "DOOR")) "door")
                        ((and (stringp typ)
                              (= (strcase typ) "COMBO")) "combo")
                        (t "window")))
        (cond ((= typ "door")
               (or height (setq height 2100.0))
               (or sill (setq sill 0.0)))
              ((= typ "combo")
               (or height (setq height 2100.0))
               (or sill (setq sill 900.0)))
              (t
               (or height (setq height 1500.0))
               (or sill (setq sill 900.0))))
        (if (or (<= w 0.1)
                (not (numberp height)) (<= height 0.0)
                (not (numberp sill)) (< sill 0.0))
            (progn (princ "\n门窗尺寸无效：长度/高度需>0、窗台高不能为负") nil)
            (if (and (not (= typ "door")) (>= sill height))
                (progn (princ "\n窗台高需小于门窗高度") nil)
                (progn
                  (mi-ensure-layer "mi-mf" 8 nil)
                  (setvar "CLAYER" "mi-mf")
                  (setq v     (mi-norm (mi-vec p1 p2))
                        u     (mi-perp (mi-vec p1 p2) 0)
                        frame (min 50.0 (* 0.15 w) (* 0.15 height)))
                  (setq ents
                        (cond
                          ((= typ "door")
                           (mi-draw-door-elev p1 p2 v u height frame))
                          ((= typ "combo")
                           (setq split (min 900.0 (* 0.5 w))
                                 p3    (mi-off p1 (mi-scale v split)))
                           (append
                            (mi-draw-door-elev p1 p3 v u height frame)
                            (mi-draw-win-elev p3 p2 v u sill
                                              (- height sill) frame)))
                          (t
                           (mi-draw-win-elev p1 p2 v u sill
                                             height frame))))
                  (vl-remove nil ents)))))))

(defun at-interior:mfdb (/ p1 p2 kw typ h s res)
  "交互：门窗剖面（洞口底边→类型→高度→窗台高）。"
  "图元表或 nil"
  "(at-interior:mfdb)"
  (setq p1 (getpoint "\n门窗洞口底边起点: "))
  (if p1
      (progn
        (setq p2 (getpoint p1 "\n门窗洞口底边终点: "))
        (if p2
            (progn
              (initget "D W C")
              (setq kw (getkword "\n类型 [门(D)/窗(W)/组合(C)] <窗>: "))
              (setq typ (cond ((and kw (= (strcase kw) "D")) "door")
                              ((and kw (= (strcase kw) "C")) "combo")
                              (t "window")))
              (setq h (getreal "\n门窗高度 <按类型默认>: ")
                    s (getreal "\n窗台高 <窗900/门0>: "))
              (command "_.UNDO" "Begin")
              (setq res (at-interior:ai-mfdb p1 p2 typ h s))
              (command "_.UNDO" "End")
              (princ))))))

(defun c:mfpm () "门窗平面。" (at-interior:mfpm) (princ))
(defun c:mfdb () "门窗剖面。" (at-interior:mfdb) (princ))

(princ)

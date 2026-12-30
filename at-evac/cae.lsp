;;; ============================================================
;;; at-evac/cae.lsp — CAE 场景对比、t² 火灾烟气增长模型与报告/演示
;;; 定位：方案级 CAE 自检/演示，非 CFD/性能化设计认证模型。
;;; ============================================================

(if (null entity:make-lwpolyline) (require 'entity:*))

(defun at-evac:alist-set (lst key val / out hit x)
  "设置 alist 字符串键 key 的值，返回新 alist。"
  "alist"
  "(at-evac:alist-set '((\"a\" . 1)) \"a\" 2)"
  (setq out nil hit nil)
  (foreach x lst
    (if (and (not hit) (listp x) (stringp (car x))
             (= (strcase (car x)) (strcase key)))
      (progn (setq out (cons (cons key val) out) hit T))
      (setq out (cons x out))
    )
  )
  (if (not hit) (setq out (cons (cons key val) out)))
  (reverse out)
)

;; ============================================================
;; t² 火灾增长 + 简化烟气层模型（非 CFD）
;; ============================================================

(defun at-evac:fire-hrr (tt alpha peak / h)
  "t² 火灾热释放速率（kW）；tt 秒，alpha kW/s²，peak 为峰值上限 kW。"
  "实数"
  "(at-evac:fire-hrr 10.0 0.0117 2500.0)"
  (if (or (null tt) (not (numberp tt)) (< tt 0.0)) (setq tt 0.0))
  (if (or (null alpha) (not (numberp alpha)) (<= alpha 0.0))
    (setq alpha 0.0117))
  (if (or (null peak) (not (numberp peak)) (<= peak 0.0))
    (setq peak 2500.0))
  (setq h (* alpha tt tt))
  (if (> h peak) peak h)
)

(defun at-evac:smoke-layer-fraction (tt alpha peak rate exhaust area height
                                      / tpeak prod eff f)
  "简化烟气层充满度 0~1（t² 火 + 体积产烟 − 排烟；非 CFD）。"
  "实数"
  "(at-evac:smoke-layer-fraction 10.0 0.0117 2500.0 0.002778 0.0 600.0 3.0)"
  (cond
    ((or (null tt) (not (numberp tt)) (<= tt 0.0)) 0.0)
    ((or (null area) (not (numberp area)) (<= area 0.0)) 0.0)
    ((or (null height) (not (numberp height)) (<= height 0.0)) 0.0)
    (t
      (if (or (null alpha) (not (numberp alpha)) (<= alpha 0.0)) (setq alpha 0.0117))
      (if (or (null peak) (not (numberp peak)) (<= peak 0.0)) (setq peak 2500.0))
      (if (or (null rate) (not (numberp rate)) (<= rate 0.0)) (setq rate (/ 1.0 360.0)))
      (if (or (null exhaust) (not (numberp exhaust)) (< exhaust 0.0)) (setq exhaust 0.0))
      (setq tpeak (sqrt (/ (float peak) (float alpha))))
      (if (<= tt tpeak)
        (setq prod (/ (* rate alpha tt tt tt) 3.0))
        (setq prod (* rate (+ (/ (* alpha tpeak tpeak tpeak) 3.0)
                              (* peak (- tt tpeak))))))
      (setq eff (- prod (* exhaust tt)))
      (if (< eff 0.0) (setq eff 0.0))
      (setq f (/ eff (* area height)))
      (cond ((> f 1.0) 1.0)
            ((< f 0.0) 0.0)
            (t f))))
)

(defun at-evac:grid-floor-area (grid / cs units walk row n)
  "由网格可步行单元估算房间面积（m²）。"
  "实数"
  "(at-evac:grid-floor-area grid)"
  (setq cs (cdr (assoc "cs" grid))
        units (if (numberp (cdr (assoc "units" grid)))
                (cdr (assoc "units" grid)) 1000.0)
        walk (cdr (assoc "walk" grid))
        n 0)
  (if (and (numberp cs) (> cs 0.0) walk)
    (progn
      (foreach row walk
        (foreach v row
          (if (= v 1) (setq n (1+ n)))) )
      (/ (* n cs cs) (* units units))
    )
    0.0
  )
)

(defun at-evac:smoke-growth-slices (grid source
                                     / fire t0 dur slice alpha peak height
                                     exhaust rate spread maxr vis co temp
                                     ambient falloff area nx ny cs units
                                     tt tf layer rad slices iy ix cx cy d rf sev
                                     rv rc rt vrows crows trows vrow crow trow)
  "从 t² 火灾源生成烟雾时间片（烟气层下沉 + 径向扩散 + 排烟折减，非 CFD）。
source 键：point / t0 / duration / slice / alpha(kW/s²) / peak-hrr(kW) /
ceiling-height(m) / smoke-rate(m³/s/kW) / exhaust(m³/s) / spread-speed(m/s) /
max-radius(图形单位) / visibility(m) / co(ppm) / temp(°C) / ambient-temp / falloff。
返回与 smoke 相同的 slices 结构，可直接给 grid 仿真使用。"
  "时间片表或 nil"
  "(at-evac:smoke-growth-slices grid source)"
  (setq fire (cdr (assoc "point" source)))
  (if (or (null fire) (null grid))
    (progn (princ "\nat-evac: 火源或网格无效。") nil)
    (progn
      (setq t0 (if (numberp (cdr (assoc "t0" source))) (cdr (assoc "t0" source)) 0.0)
            dur (if (numberp (cdr (assoc "duration" source)))
                  (cdr (assoc "duration" source)) 180.0)
            slice (if (and (numberp (cdr (assoc "slice" source)))
                           (> (cdr (assoc "slice" source)) 0.0))
                    (cdr (assoc "slice" source)) 10.0)
            alpha (if (numberp (cdr (assoc "alpha" source)))
                    (cdr (assoc "alpha" source)) 0.0117)
            peak (if (numberp (cdr (assoc "peak-hrr" source)))
                   (cdr (assoc "peak-hrr" source)) 2500.0)
            height (if (numberp (cdr (assoc "ceiling-height" source)))
                     (cdr (assoc "ceiling-height" source)) 3.0)
            exhaust (if (numberp (cdr (assoc "exhaust" source)))
                      (cdr (assoc "exhaust" source)) 0.0)
            rate (if (numberp (cdr (assoc "smoke-rate" source)))
                   (cdr (assoc "smoke-rate" source)) (/ 1.0 360.0))
            spread (if (numberp (cdr (assoc "spread-speed" source)))
                     (cdr (assoc "spread-speed" source)) 1.0)
            maxr (if (numberp (cdr (assoc "max-radius" source)))
                   (cdr (assoc "max-radius" source)) 100000.0)
            vis (if (numberp (cdr (assoc "visibility" source)))
                  (cdr (assoc "visibility" source)) 1.5)
            co (if (numberp (cdr (assoc "co" source)))
                 (cdr (assoc "co" source)) 1200.0)
            temp (if (numberp (cdr (assoc "temp" source)))
                   (cdr (assoc "temp" source)) 80.0)
            ambient (if (numberp (cdr (assoc "ambient-temp" source)))
                      (cdr (assoc "ambient-temp" source)) 20.0)
            falloff (if (assoc "falloff" source)
                      (cdr (assoc "falloff" source)) T)
            area (at-evac:grid-floor-area grid)
            nx (cdr (assoc "nx" grid))
            ny (cdr (assoc "ny" grid))
            cs (cdr (assoc "cs" grid))
            units (if (numberp (cdr (assoc "units" grid)))
                    (cdr (assoc "units" grid)) 1000.0))
      (if (or (<= area 0.0) (null nx) (null ny))
        (progn (princ "\nat-evac: 网格面积或尺寸无效。") nil)
        (progn
          (setq tt t0 slices nil)
          (while (<= tt (+ t0 dur))
            (setq tf (max 0.0 (- tt t0))
                  layer (at-evac:smoke-layer-fraction tf alpha peak rate exhaust area height)
                  rad (* spread tf units)
                  vrows nil crows nil trows nil iy 0)
            (while (< iy ny)
              (setq ix 0 vrow nil crow nil trow nil)
              (while (< ix nx)
                (setq cx (+ (cdr (assoc "x0" grid)) (* (+ ix 0.5) cs))
                      cy (+ (cdr (assoc "y0" grid)) (* (+ iy 0.5) cs))
                      d (at-evac:pt-dist fire (list cx cy))
                      rf (if (and (> maxr 0.0) (< d maxr))
                         (- 1.0 (/ d maxr)) 0.0)
                      sev 0.0)
                (if (and (> layer 0.0) (<= d rad))
                  (progn
                    (setq sev (min 1.0 (* (min 1.0 (* layer 3.0))
                                        (if falloff
                                          (+ 0.20 (* 0.80 rf))
                                          1.0))))
                  )
                )
                (if (> sev 0.02)
                  (setq rv (+ vis (* (- 1.0 sev) 6.0))
                        rc (* co sev)
                        rt (+ ambient (* (- temp ambient) sev)))
                  (setq rv 999.0 rc 0.0 rt 20.0)
                )
                (setq vrow (cons rv vrow) crow (cons rc crow) trow (cons rt trow))
                (setq ix (1+ ix))
              )
              (setq vrows (cons (reverse vrow) vrows)
                    crows (cons (reverse crow) crows)
                    trows (cons (reverse trow) trows))
              (setq iy (1+ iy))
            )
            (setq slices
              (append slices
                (list (list (cons "time" tt)
                            (cons "visibility" (reverse vrows))
                            (cons "co" (reverse crows))
                            (cons "temp" (reverse trows))))))
            (setq tt (+ tt slice))
          )
          slices
        )
      )
    )
  )
)

;; ============================================================
;; 场景对比 / HTML 报告
;; ============================================================

(defun at-evac:metric-str (res key / v)
  "从结果 alist 取指标并转字符串；缺失返回 —。"
  "字符串"
  "(at-evac:metric-str res \"evac-time\")"
  (if (assoc key res)
    (progn
      (setq v (cdr (assoc key res)))
      (cond
        ((null v) "—")
        ((and (numberp v) (= v (fix v))) (itoa (fix v)))
        ((numberp v) (at-evac:fmt v))
        (t (vl-princ-to-string v))))
    "—")
)

(defun at-evac:ai-compare (scenarios / rows results item name params res)
  "运行多场景对比，返回 ((\"rows\" . 二维表) (\"results\" . ((名称 . 结果) ...))).
scenarios: 场景列表，每项为 ((\"name\" . 名称) (\"params\" . 参数alist))。"
  "结果 alist 或 nil：返回 ((\"rows\" . 二维表) (\"results\" . ((名称 . 结果alist) ...)))；rows 首行为表头、每个场景一行（仿真失败记 FAILED），results 仅含仿真成功的场景；scenarios 为空或 nil 时返回 nil。"
  "(at-evac:ai-compare (list (list (cons \"name\" \"A\") (cons \"params\" nil))))"
  (if (null scenarios)
    (progn (princ "\nat-evac: 场景列表为空。") nil)
    (progn
      (setq rows
        (list
          (list "场景" "总人数" "已疏散" "不可达" "总疏散时间s"
                "平均时间s" "最大队列" "烟雾暴露" "失能"
                "烟封锁" "最低能见度m" "最高COppm"))
        results nil)
      (foreach item scenarios
        (setq name (at-evac:param item "name" "场景")
              params (cdr (assoc "params" item))
              res (at-evac:ai-simulate params))
        (if (null res)
          (setq rows (append rows (list (list name "FAILED" "—" "—" "—" "—" "—"
                                              "—" "—" "—" "—" "—"))))
          (progn
            (setq results (append results (list (cons name res)))
                  rows
                    (append rows
                      (list
                        (list name
                              (at-evac:metric-str res "total")
                              (at-evac:metric-str res "evacuated")
                              (at-evac:metric-str res "unreachable-count")
                              (at-evac:metric-str res "evac-time")
                              (at-evac:metric-str res "avg-time")
                              (at-evac:metric-str res "max-queue")
                              (at-evac:metric-str res "smoke-exposed")
                              (at-evac:metric-str res "incapacitated")
                              (at-evac:metric-str res "smoke-blocked")
                              (at-evac:metric-str res "min-visibility")
                              (at-evac:metric-str res "max-co"))))))
        )
      )
      (list (cons "rows" rows) (cons "results" results))
    )
  )
)

(defun at-evac:compare-csv (scenarios file / cmp rows)
  "运行场景对比并写 CSV；返回二维表。"
  "二维表或 nil"
  "(at-evac:compare-csv scenarios \"d:/evac-compare.csv\")"
  (setq cmp (at-evac:ai-compare scenarios))
  (if cmp
    (progn
      (setq rows (cdr (assoc "rows" cmp)))
      (if (and file (/= file "")) (at-evac:csv-save rows file))
      rows)
    nil)
)

(defun at-evac:open-write-utf8 (file / fp r)
  "以 UTF-8 打开文件写模式；不支持时回退默认编码。"
  "文件句柄或 nil"
  "(at-evac:open-write-utf8 \"d:/a.html\")"
  (setq r (vl-catch-all-apply 'open (list file "w" "utf8")))
  (if (vl-catch-all-error-p r)
    (setq fp (open file "w"))
    (setq fp r))
  fp
)

(defun at-evac:html-escape (s / v i n ch out)
  "HTML/XML 文本转义。"
  "字符串"
  "(at-evac:html-escape \"a&b\")"
  (setq v (if (stringp s) s (vl-princ-to-string s))
        n (strlen v) i 1 out "")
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

(defun at-evac:write-html-report (title cmp file /
                                  fp rows results row i val maxevac y w bar s c)
  "把 ai-compare 结果写为 HTML/SVG 对比报告；成功返回文件路径。"
  "字符串或 nil"
  "(at-evac:write-html-report \"对比\" cmp \"d:/report.html\")"
  (if (or (null cmp) (null file) (= file ""))
    (progn (princ "\nat-evac: 报告数据或路径为空。") nil)
    (progn
      (setq fp (at-evac:open-write-utf8 file))
      (if (null fp)
        (progn (princ (strcat "\nat-evac: 无法写入 " file)) nil)
        (progn
          (setq rows (cdr (assoc "rows" cmp))
                results (cdr (assoc "results" cmp)))
          (write-line "<!doctype html><html lang=\"zh-CN\"><head><meta charset=\"utf-8\">" fp)
          (write-line (strcat "<title>" (at-evac:html-escape title) "</title>") fp)
          (write-line "<style>body{font-family:system-ui,'Segoe UI',sans-serif;background:#0f172a;color:#e2e8f0;margin:24px;line-height:1.5}h1{font-size:24px}h2{font-size:18px;margin-top:28px}table{border-collapse:collapse;width:100%;font-size:13px}th,td{border:1px solid #334155;padding:6px 9px;text-align:left}th{background:#1e293b}.note{color:#94a3b8;font-size:13px}.chart{background:#111c33;border:1px solid #334155;border-radius:8px;padding:12px}</style></head><body>" fp)
          (write-line (strcat "<h1>" (at-evac:html-escape title) "</h1>") fp)
          (write-line "<p class=\"note\">at-evac 方案级 CAE 仿真对比 · 非 CFD / 非认证模型，结果用于方案比较与教学演示。</p>" fp)
          (write-line "<h2>方案指标对比</h2>" fp)
          (write-line "<table>" fp)
          (setq i 0)
          (foreach row rows
            (setq s "<tr>")
            (foreach c row
              (setq s (strcat s (if (= i 0) "<th>" "<td>")
                              (at-evac:html-escape
                                (if (stringp c) c (vl-princ-to-string c)))
                              (if (= i 0) "</th>" "</td>")))
            )
            (write-line (strcat s "</tr>") fp)
            (setq i (1+ i))
          )
          (write-line "</table>" fp)
          (setq maxevac 1.0)
          (foreach row (cdr rows)
            (setq val (atof (nth 4 row)))
            (if (> val maxevac) (setq maxevac val))
          )
          (write-line "<h2>总疏散时间对比(s)</h2>" fp)
          (write-line "<div class=\"chart\">" fp)
          (write-line (strcat "<svg width=\"760\" height=\""
                              (itoa (+ 40 (* 46 (length (cdr rows)))))
                              "\" role=\"img\">") fp)
          (setq i 0)
          (foreach row (cdr rows)
            (setq val (atof (nth 4 row))
                  y (+ 20 (* i 46))
                  w (* 500.0 (/ val maxevac))
                  bar (max 1.0 w))
            (write-line (strcat " <text x=\"0\" y=\"" (itoa (+ y 20))
                                "\" fill=\"#cbd5e1\" font-size=\"13\">"
                                (at-evac:html-escape (car row)) "</text>") fp)
            (write-line (strcat " <rect x=\"220\" y=\"" (itoa y)
                                "\" width=\"" (at-evac:fmt bar)
                                "\" height=\"24\" rx=\"4\" fill=\"#38bdf8\"/>") fp)
            (write-line (strcat " <text x=\"" (itoa (+ 230 (fix bar)))
                                "\" y=\"" (itoa (+ y 18))
                                "\" fill=\"#e2e8f0\" font-size=\"13\">"
                                (at-evac:fmt val) " s</text>") fp)
            (setq i (1+ i))
          )
          (write-line "</svg></div>" fp)
          (write-line "<h2>场景假设</h2><ul>" fp)
          (foreach pair results
            (write-line (strcat "<li><b>" (at-evac:html-escape (car pair))
                                "</b>：网格 CA 仿真，烟雾为 t² 火+烟气层近似模型。</li>") fp)
          )
          (write-line "</ul></body></html>" fp)
          (close fp)
          (princ (strcat "\nat-evac: 已生成 CAE 对比报告 " file))
          file
        )
      )
    )
  )
)

(defun at-evac:html-report (title scenarios file / cmp)
  "运行场景对比并写 HTML 报告；返回文件路径。"
  "字符串或 nil"
  "(at-evac:html-report \"酒店中庭\" scenarios \"d:/report.html\")"
  (setq cmp (at-evac:ai-compare scenarios))
  (if cmp
    (at-evac:write-html-report title cmp file)
    nil)
)

;; ============================================================
;; 综合 CAE 演示：酒店中庭/大空间 3 场景对比
;; ============================================================

(defun at-evac:ai-cae-demo (report-file /
                            boundary ob1 ob2 exits1 exits2 sources smoke0 smoke8
                            p1 p2 p3 scenarios cmp html rows results)
  "一键生成 CAE 对比演示：40×20m 大空间 + 隔墙 + t² 火灾烟气 + 16 人。
对比 3 个场景：单出口基线 / 双出口 / 双出口+排烟。
report-file 非空时写 HTML 报告，nil 或空串时不写报告文件。"
  "结果 alist 或 nil：((\"rows\" . 二维表)
(\"results\" . ((场景名 . 结果alist) ...))
(\"report\" . HTML文件路径或nil)
(\"geometry\" . ((\"boundary\" . ename) (\"obstacles\" . ename列表) (\"exits\" . 出口列表))))；
rows 首行为表头、3 个场景各一行，results 仅含仿真成功的场景，
report 在 report-file 为空或写报告失败时为 nil；场景对比失败返回 nil。"
  "(at-evac:ai-cae-demo nil)"
  (setq boundary (entity:make-lwpolyline
                  '((0 0) (40000 0) (40000 20000) (0 20000)) nil 0 1 nil)
        ob1 (entity:make-lwpolyline
             '((9000 0) (10200 0) (10200 7000) (9000 7000)) nil 0 1 nil)
        ob2 (entity:make-lwpolyline
             '((9000 13000) (10200 13000) (10200 20000) (9000 20000)) nil 0 1 nil)
        exits1 (list (list (cons "name" "E1")
                           (cons "point" '(40000.0 10000.0 0.0))
                           (cons "capacity" 1.3)))
        exits2 (append exits1
                       (list (list (cons "name" "E2")
                                   (cons "point" '(0.0 10000.0 0.0))
                                   (cons "capacity" 1.3))))
        sources (list (list (cons "point" '(3000.0 10000.0 0.0))
                            (cons "count" 4))
                      (list (cons "point" '(26000.0 16000.0 0.0))
                            (cons "count" 4))
                      (list (cons "point" '(26000.0 5000.0 0.0))
                            (cons "count" 4)))
        smoke0 (list (cons "point" '(32000.0 10000.0 0.0))
                     (cons "model" "t2")
                     (cons "t0" 0.0) (cons "duration" 120.0)
                     (cons "slice" 10.0)
                     (cons "alpha" 0.5) (cons "peak-hrr" 5000.0)
                     (cons "ceiling-height" 3.0)
                     (cons "smoke-rate" 0.025)
                     (cons "exhaust" 0.0)
                     (cons "spread-speed" 2.0)
                     (cons "max-radius" 20000.0)
                     (cons "visibility" 1.5)
                     (cons "co" 1200.0) (cons "temp" 80.0)
                     (cons "ambient-temp" 20.0)
                     (cons "falloff" T))
        smoke8 (at-evac:alist-set smoke0 "exhaust" 6.0))
  (setq p1 (list (cons "boundary" (list boundary))
                 (cons "obstacles" (list ob1 ob2))
                 (cons "exits" exits1)
                 (cons "sources" sources)
                 (cons "mode" "grid")
                 (cons "grid-size" 1000.0)
                 (cons "grid-max-cells" 5000)
                 (cons "grid-dt" 1.0)
                 (cons "cell-capacity" 2)
                 (cons "max-time" 180.0)
                 (cons "pre-move" 5.0)
                 (cons "speed" 1.2)
                 (cons "smoke-source" smoke0)))
  (setq p2 (at-evac:alist-set p1 "exits" exits2)
        p3 (at-evac:alist-set (at-evac:alist-set p2 "smoke-source" smoke8)
                              "mode" "grid"))
  (setq scenarios
        (list
          (list (cons "name" "基线·单出口+火灾") (cons "params" p1))
          (list (cons "name" "双出口+火灾") (cons "params" p2))
          (list (cons "name" "双出口+排烟6m³/s") (cons "params" p3))))
  (setq cmp (at-evac:ai-compare scenarios))
  (if (null cmp)
    nil
    (progn
      (setq rows (cdr (assoc "rows" cmp))
            results (cdr (assoc "results" cmp))
            html nil)
      (if (and report-file (stringp report-file) (/= report-file ""))
        (setq html (at-evac:write-html-report
                    "酒店中庭 CAE 疏散对比演示" cmp report-file)))
      (at-evac:print-result (cdr (car results)))
      (list (cons "rows" rows)
            (cons "results" results)
            (cons "report" html)
            (cons "geometry" (list (cons "boundary" boundary)
                                   (cons "obstacles" (list ob1 ob2))
                                   (cons "exits" exits2))))))
  )

(defun at-evac:cae-demo (/ path res prefix first-res)
  "交互命令：运行 CAE 三场景对比演示，生成 HTML 报告并绘制基线结果。"
  "alist 或 nil"
  "(at-evac:cae-demo)"
  (setq prefix (getvar "DWGPREFIX"))
  (if (and (stringp prefix) (/= prefix ""))
    (setq path (strcat prefix "at-evac-cae-demo.html"))
    (setq path (vl-filename-mktemp "at-evac-cae" ".html")))
  (setq res (at-evac:ai-cae-demo path))
  (if res
    (progn
      (setq first-res (cdr (car (cdr (assoc "results" res)))))
      (if first-res
        (progn
          (at-evac:draw-smoke first-res 30.0 nil)
          (at-evac:draw-agents first-res 30.0 (list (cons "radius" 250.0)))
          (at-evac:draw-report first-res '(0 -3000 0) 500.0)))
      (princ (strcat "\nat-evac: CAE 演示报告: " (cdr (assoc "report" res))))
      res)
    nil)
)


(princ "\n;; at-evac CAE 扩展已加载。\n")
(princ)

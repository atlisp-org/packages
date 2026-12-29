;; boundary/test.lsp — 纯逻辑自测（不点选、不绘图）
;; 用法（CAD 中）:
;;   (load "boundary/test.lsp")
;;   (boundary:test-run)
;; 返回值：T 全部通过 / nil 有失败。

(setq boundary:*test-pass* 0
      boundary:*test-fail* 0
      boundary:*test-fails* nil)

(defun boundary:test-check (name cond)
  "记录单条自测结果。"
  (if cond
      (progn (setq boundary:*test-pass* (1+ boundary:*test-pass*)) T)
      (progn
        (setq boundary:*test-fail* (1+ boundary:*test-fail*)
              boundary:*test-fails* (cons name boundary:*test-fails*))
        (princ (strcat "\n  [FAIL] " name))
        nil)))

(defun boundary:test-run ()
  "运行 boundary 包纯逻辑自测，返回 T 全部通过 / nil 有失败。"
  (setq boundary:*test-pass* 0
        boundary:*test-fail* 0
        boundary:*test-fails* nil)
  (princ "\n=== boundary 纯逻辑自测 ===")
  (boundary:test-check "blk-filter 正常构造"
    (equal (list '(0 . "insert") (cons 2 "gc124"))
           (boundary:blk-filter "gc124")))
  (boundary:test-check "blk-filter 空块名返回 nil"
    (and (null (boundary:blk-filter nil))
         (null (boundary:blk-filter ""))))
  (boundary:test-check "entity-layer-filter 正常构造"
    (equal (list (cons 0 "lwpolyline") (cons 8 "tmp-boundary"))
           (boundary:entity-layer-filter "lwpolyline" "tmp-boundary")))
  (boundary:test-check "entity-layer-filter 空值返回 nil"
    (and (null (boundary:entity-layer-filter nil "tmp-boundary"))
         (null (boundary:entity-layer-filter "hatch" nil))
         (null (boundary:entity-layer-filter "" "tmp-boundary"))))
  (boundary:test-check "默认配置与 README 一致"
    (and (equal "gc124" (@::get-config 'boundary:blkname))
         (equal "tmp-boundary" (@::get-config 'boundary:layer))
         (equal 2 (@::get-config 'boundary:color))))
  (princ (strcat "\n结果: " (itoa boundary:*test-pass*) " 通过 / "
                 (itoa boundary:*test-fail*) " 失败"))
  (if (not (zerop boundary:*test-fail*))
      (progn (princ "\n失败项: ")
             (foreach x (reverse boundary:*test-fails*) (princ (strcat x " ")))))
  (zerop boundary:*test-fail*))

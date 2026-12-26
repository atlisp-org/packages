;;; at-digital/privacy.lsp — 数据分级与脱敏导出（security-level / redact-*）
;;; 约定：public/internal/confidential；confidential 默认脱敏全部文本与属性值；
;;; redact-tags / redact-layers 支持分号或逗号分隔的通配模式。

(defun at-digital:--priv-list (v / s res cur i n c)
  "把字符串(分号/逗号分隔)或列表规范为字符串列表。"
  "字符串列表"
  "(at-digital:--priv-list \"A;B,C\")"
  (cond
    ((null v) nil)
    ((listp v) v)
    ((stringp v)
     (setq s v n (strlen s) i 1 cur "" res nil)
     (while (<= i n)
       (setq c (substr s i 1))
       (if (or (= c ";") (= c ","))
           (progn
             (setq cur (vl-string-trim " \t" cur))
             (if (/= cur "") (setq res (cons cur res)))
             (setq cur ""))
           (setq cur (strcat cur c)))
       (setq i (1+ i)))
     (setq cur (vl-string-trim " \t" cur))
     (if (/= cur "") (setq res (cons cur res)))
     (reverse res))
    (t nil)))

(defun at-digital:--priv-opt (opts key default)
  "取隐私相关选项（大小写不敏感，字符串/符号键）。"
  "任意值"
  "(at-digital:--priv-opt nil \"security-level\" nil)"
  (at-digital:--opt opts key default))

(defun at-digital:--priv-enabled-p (opts / lvl)
  "是否启用脱敏/分级导出。"
  "T / nil"
  "(at-digital:--priv-enabled-p '((\"security-level\" . \"confidential\")))"
  (setq lvl (at-digital:--priv-opt opts "security-level" nil))
  (or (and lvl (/= lvl ""))
      (at-digital:--priv-opt opts "redact-text" nil)
      (at-digital:--priv-opt opts "redact-tags" nil)
      (at-digital:--priv-opt opts "redact-layers" nil)))

(defun at-digital:--priv-mask-attrs (attrs tags mask-all / out tag val hit p)
  "脱敏属性表：MASK-ALL 或 TAG 匹配 REDACT-TAGS 时值改为 ***。"
  "alist"
  "(at-digital:--priv-mask-attrs nil nil nil)"
  (foreach a attrs
    (setq tag (vl-princ-to-string (car a))
          val (cdr a)
          hit mask-all)
    (if (not hit)
        (foreach pat tags
          (if (and (null hit) (at-digital:--wild-p tag pat)) (setq hit T))))
    (setq out (cons (cons (car a) (if hit "***" val)) out)))
  (reverse out))

(defun at-digital:--priv-mask-record (rec opts lvl tags layers mask-text / typ layer txt att hit)
  "对单条图元记录脱敏，返回新记录。"
  "alist"
  "(at-digital:--priv-mask-record nil nil nil nil nil nil)"
  (setq typ (cdr (assoc "type" rec))
        layer (cdr (assoc "layer" rec))
        hit nil)
  (foreach pat layers
    (if (and (null hit) layer (at-digital:--wild-p layer pat)) (setq hit T)))
  (if hit
      (setq rec (at-digital:--assoc-set rec "layer" "REDACTED")))
  (if (member typ '("TEXT" "MTEXT"))
      (progn
        (setq txt (cdr (assoc "text" rec)))
        (if (or mask-text (equal lvl "confidential"))
            (if (and (not (null txt)) (/= txt ""))
                (setq rec (at-digital:--assoc-set rec "text" "***"))))))
  (if (assoc "attributes" rec)
      (progn
        (setq att (cdr (assoc "attributes" rec)))
        (setq rec (at-digital:--assoc-set
                   rec "attributes"
                   (at-digital:--priv-mask-attrs att tags (equal lvl "confidential"))))))
  rec)

(defun at-digital:--assoc-set (alist key val / out pair)
  "设置字符串键 alist 的键值（存在替换，不存在追加），返回新 alist。"
  "alist"
  "(at-digital:--assoc-set nil \"a\" 1)"
  (setq out nil)
  (foreach pair alist
    (setq out (cons (if (equal (car pair) key) (cons key val) pair) out)))
  (setq out (reverse out))
  (if (assoc key out)
      out
      (append out (list (cons key val)))))

(defun at-digital:apply-privacy (rec opts / lvl tags layers mask-text out layers2 ents e nredact hit l b)
  "对 ai-extract 结果应用分级/脱敏；未指定隐私选项时原样返回。
返回 rec，附加 privacy 字段（level/redacted）。
影响：layers（过滤/重命名匹配图层）、blocks/xref path（confidential 清空外部路径）、
entities（text/attributes/layer 脱敏）、text_stats（confidential 清空样本）。
不修改图纸。"
  "alist"
  "(at-digital:apply-privacy nil nil)"
  (if (not (at-digital:--priv-enabled-p opts))
      rec
      (progn
        (setq lvl (at-digital:--priv-opt opts "security-level" "internal")
              tags (at-digital:--priv-list (at-digital:--priv-opt opts "redact-tags" nil))
              layers (at-digital:--priv-list (at-digital:--priv-opt opts "redact-layers" nil))
              mask-text (at-digital:--priv-opt opts "redact-text" nil)
              nredact 0)
        (if (and (stringp lvl) (= (strcase lvl) "CONFIDENTIAL"))
            (setq mask-text T))
        ;; 图层表：移除匹配敏感模式的图层记录
        (setq layers2 nil)
        (foreach l (cdr (assoc "layers" rec))
          (setq hit nil)
          (foreach pat layers
            (if (and (null hit) (at-digital:--wild-p (cdr (assoc "name" l)) pat)) (setq hit T)))
          (if hit (setq nredact (1+ nredact))
              (setq layers2 (cons l layers2))))
        (setq rec (at-digital:--assoc-set rec "layers" (reverse layers2)))
        ;; 块/Xref 路径脱敏
        (setq out nil)
        (foreach b (cdr (assoc "blocks" rec))
          (if (equal lvl "confidential")
              (setq b (at-digital:--assoc-set b "path" "")))
          (setq out (cons b out)))
        (setq rec (at-digital:--assoc-set rec "blocks" (reverse out)))
        ;; 图元记录
        (setq ents (cdr (assoc "entities" rec)) out nil)
        (foreach e ents
          (setq out (cons (at-digital:--priv-mask-record e opts lvl tags layers mask-text) out)))
        (setq rec (at-digital:--assoc-set rec "entities" (reverse out)))
        ;; 文字统计：confidential 清空样本/字体名亦保留统计
        (if (equal lvl "confidential")
            (progn
              (setq out (cdr (assoc "text_stats" rec)))
              (if out
                  (setq rec (at-digital:--assoc-set rec "text_stats"
                                                    (at-digital:--assoc-set out "samples" nil))))))
        (at-digital:--assoc-set rec "privacy"
                               (list (cons "level" lvl)
                                     (cons "redacted" nredact)
                                     (cons "mask_text" (if mask-text T nil)))))))

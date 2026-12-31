;; ============================================================
;; at-elec/elec-interlock.lsp — 电气联锁离线状态机校验（EQ-P2-1）
;; 功能：
;;   1) 规则/动作 alist 描述控制逻辑，离线模拟急停、漏保跳闸、
;;      超温锁存、正反转互锁、换向延时等工况；
;;   2) 每步输出 outcome（OK / DENIED_TRIP / INTERLOCK_REVERSAL /
;;      INTERLOCK_DELAY / ESTOP_PRESSED / LEAKAGE_ACTIVE / OVERTEMP_ACTIVE）
;;      与输出状态快照，最终输出用例结论；
;;   3) 非法规则/动作返回结构化错误（status="error" + error.code），
;;      不抛异常、不弹模态框，不影响既有命令行为。
;; AI 无交互入口：
;;   @elec:interlock-simulate / @elec:ai-interlock-simulate
;;   @elec:ai-interlock-run-case / @elec:ai-interlock-selftest
;; 与 scripts/validate_electrical_interlock.py 共用同一夹具语义：
;;   tests/fixtures/interlock/cases.json
;; ============================================================

(defun @elec:interlock-aget (al key default / p)
  "读取字符串键 alist 字段，缺失返回 default。"
  "任意"
  "(@elec:interlock-aget '((\"a\" . 1)) \"a\" 0) => 1"
  (setq p (assoc key al))
  (if p (cdr p) default))

(defun @elec:interlock-set (al key val / old)
  "设置字符串键 alist 字段，返回新 alist。"
  "alist"
  "(@elec:interlock-set nil \"a\" 1)"
  (setq old (assoc key al))
  (if old
      (subst (cons key val) old al)
    (append al (list (cons key val)))))

(defun @elec:interlock-boolp (v)
  "值是否为 T/nil 布尔语义。"
  "T 或 nil"
  "(@elec:interlock-boolp T)"
  (if (eq v T) T (if (null v) T nil)))

(defun @elec:interlock-default-rules ()
  "默认联锁规则（字符串键 alist）。"
  "alist"
  "(@elec:interlock-default-rules)"
  (list (cons "direction_change_delay_ms" 200)
        (cons "estop_latch" T)
        (cons "leakage_latch" T)
        (cons "overtemp_latch" T)
        (cons "reset_requires_conditions_clear" T)
        (cons "estop_reset_requires_release" T)))

(defun @elec:interlock-bool-rules ()
  "规则中布尔类型键列表。"
  "字符串列表"
  "(@elec:interlock-bool-rules)"
  '("estop_latch" "leakage_latch" "overtemp_latch"
    "reset_requires_conditions_clear" "estop_reset_requires_release"))

(defun @elec:interlock-actions ()
  "允许的状态机动作名列表。"
  "字符串列表"
  "(@elec:interlock-actions)"
  '("forward" "reverse" "stop" "reset" "estop" "estop_release"
    "leakage_trip" "leakage_clear" "overtemp" "overtemp_clear" "tick"))

(defun @elec:interlock-error (code msg idx act)
  "构造结构化错误结果 alist。"
  "alist"
  "(@elec:interlock-error \"UNKNOWN_ACTION\" \"未知动作\" 1 \"x\")"
  (list (cons "status" "error")
        (cons "error" (list (cons "code" code)
                            (cons "message" msg)
                            (cons "index" idx)
                            (cons "action" (if (stringp act) act ""))))
        (cons "steps" nil)
        (cons "violations" nil)
        (cons "final" nil)
        (cons "step_count" 0)))

(defun @elec:interlock-merge-rules (rules / defs out bad err key val)
  "校验并合并规则 alist，返回 (规则alist . 错误alist)。"
  "点对 (rules . error)"
  "(@elec:interlock-merge-rules nil)"
  (setq defs (@elec:interlock-default-rules)
        out defs
        bad nil
        err nil)
  (cond
    ((null rules) nil)
    ((not (listp rules))
     (setq bad T
           err (list (cons "code" "BAD_RULES")
                     (cons "message" "rules 必须为 alist")
                     (cons "index" 0)
                     (cons "action" ""))))
    (t
     (foreach p rules
       (if (and (not bad) (not (listp p)))
           (setq bad T
                 err (list (cons "code" "BAD_RULE")
                           (cons "message" "规则项必须为字符串键 alist")
                           (cons "index" 0)
                           (cons "action" ""))))
       (if (and (not bad) (not (stringp (car p))))
           (setq bad T
                 err (list (cons "code" "BAD_RULE")
                           (cons "message" "规则项必须为字符串键 alist")
                           (cons "index" 0)
                           (cons "action" ""))))
       (if (not bad)
           (progn
             (setq key (car p) val (cdr p))
             (cond
               ((null (assoc key defs))
                (setq bad T
                      err (list (cons "code" "UNKNOWN_RULE")
                                (cons "message" (strcat "未知规则: " key))
                                (cons "index" 0)
                                (cons "action" key))))
               ((= key "direction_change_delay_ms")
                (if (not (and (numberp val) (>= val 0)))
                    (setq bad T
                          err (list (cons "code" "BAD_RULE_VALUE")
                                    (cons "message" "direction_change_delay_ms 必须为非负数")
                                    (cons "index" 0)
                                    (cons "action" key)))))
               (t
                (if (not (@elec:interlock-boolp val))
                    (setq bad T
                          err (list (cons "code" "BAD_RULE_VALUE")
                                    (cons "message" (strcat key " 必须为布尔值"))
                                    (cons "index" 0)
                                    (cons "action" key))))))
             (if (not bad)
                 (setq out (@elec:interlock-set out key val))))))))
  (cons out err))

(defun @elec:interlock-normalize-actions (actions / out err idx item act ms known)
  "校验并规范化动作列表，返回 (动作清单 . 错误alist)。
   动作项可为动作名字符串，或 (("action" . "tick") ("ms" . 250)) alist。"
  "点对 (normalized . error)"
  "(@elec:interlock-normalize-actions '("forward" "stop"))"
  (setq out nil err nil idx 0
        known (@elec:interlock-actions))
  (cond
    ((null actions) nil)
    ((not (listp actions))
     (setq err (list (cons "code" "BAD_ACTIONS")
                     (cons "message" "actions 必须为列表")
                     (cons "index" 0)
                     (cons "action" ""))))
    (t
     (foreach item actions
       (setq idx (1+ idx))
       (if (null err)
           (progn
             (cond
               ((stringp item)
                (setq act item ms nil))
               ((and (listp item)
                     (stringp (@elec:interlock-aget item "action" nil)))
                (setq act (@elec:interlock-aget item "action" "")
                      ms (@elec:interlock-aget item "ms" nil)))
               (t
                (setq act "" ms nil
                      err (list (cons "code" "BAD_ACTION")
                                (cons "message" "动作项必须为动作名字符串或含 action 的 alist")
                                (cons "index" idx)
                                (cons "action" "")))))
             (if (null err)
                 (cond
                   ((not (member act known))
                    (setq err (list (cons "code" "UNKNOWN_ACTION")
                                    (cons "message" (strcat "未知动作: " act))
                                    (cons "index" idx)
                                    (cons "action" act))))
                   ((= act "tick")
                    (if (not (and (numberp ms) (>= ms 0)))
                        (setq err (list (cons "code" "BAD_ACTION_VALUE")
                                        (cons "message" "tick 需要非负数值 ms")
                                        (cons "index" idx)
                                        (cons "action" act)))
                      (setq out (append out (list (list act ms))))))
                   (t
                    (setq out (append out (list (list act nil))))))))))))
  (cons out err))

(defun @elec:interlock-trip-p (estop-p estop-l leak-a leak-l over-a over-l)
  "计算总跳闸/故障状态。"
  "T 或 nil"
  "(@elec:interlock-trip-p nil T nil nil nil nil) => T"
  (if (or estop-p estop-l leak-a leak-l over-a over-l) T nil))

(defun @elec:interlock-step (act ms st / fwd rev estop-p estop-l leak-a leak-l
                             over-a over-l tm last-stop last-dir delay ok code
                             msg trip)
  "执行单步动作，返回 (新状态alist . 步骤结果alist)。
   状态字段：motor_fwd/motor_rev/trip/alarm/estop_pressed/estop_latched/
   leakage_active/leakage_latched/overtemp_active/overtemp_latched/time_ms/
   last_stop_time_ms/last_dir。"
  "点对 (state . step)"
  "(@elec:interlock-step \"stop\" nil state)"
  (setq fwd (@elec:interlock-aget st "motor_fwd" nil)
        rev (@elec:interlock-aget st "motor_rev" nil)
        estop-p (@elec:interlock-aget st "estop_pressed" nil)
        estop-l (@elec:interlock-aget st "estop_latched" nil)
        leak-a (@elec:interlock-aget st "leakage_active" nil)
        leak-l (@elec:interlock-aget st "leakage_latched" nil)
        over-a (@elec:interlock-aget st "overtemp_active" nil)
        over-l (@elec:interlock-aget st "overtemp_latched" nil)
        tm (@elec:interlock-aget st "time_ms" 0)
        last-stop (@elec:interlock-aget st "last_stop_time_ms" -1)
        last-dir (@elec:interlock-aget st "last_dir" "")
        delay (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                    "direction_change_delay_ms" 200)
        ok T code "OK" msg "")
  (cond
    ((member act '("forward" "reverse"))
     (cond
       ((@elec:interlock-trip-p estop-p estop-l leak-a leak-l over-a over-l)
        (setq ok nil code "DENIED_TRIP" msg "故障/急停/跳闸锁存中，禁止启动"))
       ((if (= act "forward") rev fwd)
        (setq ok nil code "INTERLOCK_REVERSAL" msg "正反转互锁：反向运行中禁止直接换向"))
       ((and (not (= last-dir ""))
             (not (= last-dir act))
             (>= last-stop 0)
             (< (- tm last-stop) delay))
        (setq ok nil code "INTERLOCK_DELAY" msg "换向延时未到，禁止反向启动"))
       ((= act "forward")
        (setq fwd T rev nil last-dir "forward"))
       (t
        (setq rev T fwd nil last-dir "reverse"))))
    ((= act "stop")
     (if (or fwd rev) (setq last-stop tm))
     (setq fwd nil rev nil code "OK"))
    ((= act "estop")
     (setq estop-p T)
     (if (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                   "estop_latch" T) T)
         (setq estop-l T))
     (if (or fwd rev) (setq last-stop tm))
     (setq fwd nil rev nil code "ESTOP_TRIP"))
    ((= act "estop_release")
     (setq estop-p nil)
     (if (not (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                         "estop_latch" T) T))
         (setq estop-l nil))
     (setq code "ESTOP_RELEASE"))
    ((= act "leakage_trip")
     (setq leak-a T)
     (if (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                   "leakage_latch" T) T)
         (setq leak-l T))
     (if (or fwd rev) (setq last-stop tm))
     (setq fwd nil rev nil code "LEAKAGE_TRIP"))
    ((= act "leakage_clear")
     (setq leak-a nil)
     (if (not (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                         "leakage_latch" T) T))
         (setq leak-l nil))
     (setq code "LEAKAGE_CLEAR"))
    ((= act "overtemp")
     (setq over-a T)
     (if (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                   "overtemp_latch" T) T)
         (setq over-l T))
     (if (or fwd rev) (setq last-stop tm))
     (setq fwd nil rev nil code "OVERTEMP_TRIP"))
    ((= act "overtemp_clear")
     (setq over-a nil)
     (if (not (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                         "overtemp_latch" T) T))
         (setq over-l nil))
     (setq code "OVERTEMP_CLEAR"))
    ((= act "tick")
     (setq tm (+ tm ms) code "OK"))
    ((= act "reset")
     (cond
       ((and estop-p
             (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                       "estop_reset_requires_release" T) T))
        (setq ok nil code "ESTOP_PRESSED" msg "急停按钮未复位，禁止复位故障"))
       ((and over-a
             (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                       "reset_requires_conditions_clear" T) T))
        (setq ok nil code "OVERTEMP_ACTIVE" msg "超温条件未消除，禁止复位"))
       ((and leak-a
             (eq (@elec:interlock-aget (@elec:interlock-aget st "rules" nil)
                                       "reset_requires_conditions_clear" T) T))
        (setq ok nil code "LEAKAGE_ACTIVE" msg "漏保故障未消除，禁止复位"))
       (t
        (setq estop-l nil leak-l nil over-l nil code "RESET_OK"))))
    (t
     (setq ok nil code "UNKNOWN_ACTION" msg (strcat "未知动作: " act))))
  (setq trip (@elec:interlock-trip-p estop-p estop-l leak-a leak-l over-a over-l))
  (setq fwd (if fwd T nil)
        rev (if rev T nil)
        estop-p (if estop-p T nil)
        estop-l (if estop-l T nil)
        leak-a (if leak-a T nil)
        leak-l (if leak-l T nil)
        over-a (if over-a T nil)
        over-l (if over-l T nil))
  ;; 物理互锁硬保证：任何时刻两个方向输出不得同时为真。
  (if (and fwd rev)
      (progn (setq ok nil code "INTERLOCK_CONFLICT" msg "互锁冲突：双方向输出被强制断开"
                   fwd nil rev nil)))
  (setq st (@elec:interlock-set st "motor_fwd" fwd)
        st (@elec:interlock-set st "motor_rev" rev)
        st (@elec:interlock-set st "trip" trip)
        st (@elec:interlock-set st "alarm" trip)
        st (@elec:interlock-set st "estop_pressed" estop-p)
        st (@elec:interlock-set st "estop_latched" estop-l)
        st (@elec:interlock-set st "leakage_active" leak-a)
        st (@elec:interlock-set st "leakage_latched" leak-l)
        st (@elec:interlock-set st "overtemp_active" over-a)
        st (@elec:interlock-set st "overtemp_latched" over-l)
        st (@elec:interlock-set st "time_ms" tm)
        st (@elec:interlock-set st "last_stop_time_ms" last-stop)
        st (@elec:interlock-set st "last_dir" last-dir))
  (cons st (list (cons "ok" ok)
                 (cons "code" code)
                 (cons "message" msg)
                 (cons "motor_fwd" fwd)
                 (cons "motor_rev" rev)
                 (cons "trip" trip))))

(defun @elec:interlock-snapshot (st / trip)
  "提取对外状态快照（去掉内部 rules 字段）。"
  "alist"
  "(@elec:interlock-snapshot state)"
  (setq trip (@elec:interlock-aget st "trip" nil))
  (list (cons "motor_fwd" (@elec:interlock-aget st "motor_fwd" nil))
        (cons "motor_rev" (@elec:interlock-aget st "motor_rev" nil))
        (cons "running" (if (or (@elec:interlock-aget st "motor_fwd" nil)
                                (@elec:interlock-aget st "motor_rev" nil)) T nil))
        (cons "trip" trip)
        (cons "alarm" trip)
        (cons "estop_pressed" (@elec:interlock-aget st "estop_pressed" nil))
        (cons "estop_latched" (@elec:interlock-aget st "estop_latched" nil))
        (cons "leakage_active" (@elec:interlock-aget st "leakage_active" nil))
        (cons "leakage_latched" (@elec:interlock-aget st "leakage_latched" nil))
        (cons "overtemp_active" (@elec:interlock-aget st "overtemp_active" nil))
        (cons "overtemp_latched" (@elec:interlock-aget st "overtemp_latched" nil))
        (cons "time_ms" (@elec:interlock-aget st "time_ms" 0))
        (cons "last_stop_time_ms" (@elec:interlock-aget st "last_stop_time_ms" -1))
        (cons "last_dir" (@elec:interlock-aget st "last_dir" ""))))

(defun @elec:interlock-simulate (rules actions / merged err norm st steps viol i
                                 item res act ms ok code msg snap st0)
  "离线运行联锁状态机，返回结果 alist。
   结果含 status(ok/error)、error、steps、violations、final、step_count。
   rules 为规则 alist（nil 取默认）；actions 为动作名字符串列表或
   含 action/ms 的 alist 列表。非法输入返回 status=error 结构化错误。"
  "alist"
  "(@elec:interlock-simulate nil '(\"forward\" \"estop\"))"
  (setq merged (@elec:interlock-merge-rules rules)
        err (cdr merged))
  (if err
      (@elec:interlock-error (@elec:interlock-aget err "code" "BAD_RULES")
                             (@elec:interlock-aget err "message" "规则非法")
                             (@elec:interlock-aget err "index" 0)
                             (@elec:interlock-aget err "action" ""))
    (progn
      (setq norm (@elec:interlock-normalize-actions actions)
            err (cdr norm))
      (if err
          (@elec:interlock-error (@elec:interlock-aget err "code" "BAD_ACTIONS")
                                 (@elec:interlock-aget err "message" "动作非法")
                                 (@elec:interlock-aget err "index" 0)
                                 (@elec:interlock-aget err "action" ""))
        (progn
          (setq st0 (list (cons "motor_fwd" nil)
                          (cons "motor_rev" nil)
                          (cons "trip" nil)
                          (cons "alarm" nil)
                          (cons "estop_pressed" nil)
                          (cons "estop_latched" nil)
                          (cons "leakage_active" nil)
                          (cons "leakage_latched" nil)
                          (cons "overtemp_active" nil)
                          (cons "overtemp_latched" nil)
                          (cons "time_ms" 0)
                          (cons "last_stop_time_ms" -1)
                          (cons "last_dir" "")
                          (cons "rules" (car merged)))
                st st0
                steps nil
                viol nil
                i 0)
          (foreach item (car norm)
            (setq i (1+ i)
                  act (car item)
                  ms (cadr item)
                  res (@elec:interlock-step act ms st)
                  st (car res)
                  ok (@elec:interlock-aget (cdr res) "ok" nil)
                  code (@elec:interlock-aget (cdr res) "code" "")
                  msg (@elec:interlock-aget (cdr res) "message" "")
                  snap (@elec:interlock-snapshot st))
            (setq steps
                  (append steps
                          (list (list (cons "index" i)
                                      (cons "action" act)
                                      (cons "ok" (if ok T nil))
                                      (cons "code" code)
                                      (cons "message" msg)
                                      (cons "motor_fwd" (@elec:interlock-aget snap "motor_fwd" nil))
                                      (cons "motor_rev" (@elec:interlock-aget snap "motor_rev" nil))
                                      (cons "trip" (@elec:interlock-aget snap "trip" nil))))))
            (if (not ok)
                (setq viol
                      (append viol
                              (list (list (cons "index" i)
                                          (cons "action" act)
                                          (cons "code" code)
                                          (cons "message" msg)))))))
          (list (cons "status" "ok")
                (cons "error" nil)
                (cons "steps" steps)
                (cons "violations" viol)
                (cons "violation_count" (length viol))
                (cons "step_count" i)
                (cons "final" (@elec:interlock-snapshot st))))))))

(defun @elec:ai-interlock-simulate (rules actions)
  "AI 无交互入口：离线运行联锁状态机并返回结果 alist。"
  "alist"
  "(@elec:ai-interlock-simulate nil '(\"forward\" \"estop\" \"reset\"))"
  (@elec:interlock-simulate rules actions))

(defun @elec:interlock-check-expect (res expect / fails got want i step st
                                     key fv)
  "校验模拟结果与期望 alist，返回失败信息列表（空表示通过）。
   expect 支持 status / outcomes / final / violations 键。"
  "字符串列表"
  "(@elec:interlock-check-expect res '(("outcomes" . ("OK"))))"
  (setq fails nil)
  (if expect
      (progn
        (if (assoc "status" expect)
            (if (not (= (@elec:interlock-aget res "status" "")
                        (@elec:interlock-aget expect "status" "ok")))
                (setq fails (cons "status 不匹配" fails))))
        (if (assoc "outcomes" expect)
            (progn
              (setq got nil i 0)
              (foreach step (@elec:interlock-aget res "steps" nil)
                (setq got (append got (list (@elec:interlock-aget step "code" ""))))
                (setq i (1+ i)))
              (if (not (equal got (@elec:interlock-aget expect "outcomes" nil)))
                  (setq fails (cons (strcat "outcomes 不匹配: got="
                                            (vl-princ-to-string got))
                                    fails)))))
        (if (assoc "violations" expect)
            (progn
              (setq got nil)
              (foreach step (@elec:interlock-aget res "violations" nil)
                (setq got (append got (list (@elec:interlock-aget step "code" "")))))
              (if (not (equal got (@elec:interlock-aget expect "violations" nil)))
                  (setq fails (cons (strcat "violations 不匹配: got="
                                            (vl-princ-to-string got))
                                    fails)))))
        (if (assoc "final" expect)
            (progn
              (setq st (@elec:interlock-aget res "final" nil))
              (foreach p (@elec:interlock-aget expect "final" nil)
                (setq key (car p)
                      want (cdr p)
                      fv (@elec:interlock-aget st key 'MISSING))
                (cond
                  ((eq fv 'MISSING)
                   (setq fails (cons (strcat "final 缺少字段: " key) fails)))
                  ((@elec:interlock-boolp want)
                   (if (not (eq fv want))
                       (setq fails (cons (strcat "final." key " 不匹配") fails))))
                  ((not (equal fv want))
                   (setq fails (cons (strcat "final." key " 不匹配") fails)))))))))
  (reverse fails))

(defun @elec:ai-interlock-run-case (case / cid cat rules actions expect res fails)
  "运行单条夹具用例 alist（id/category/rules/actions/expect），返回用例结论 alist。
   status=error 表示夹具/输入非法；pass 为 T/nil。"
  "alist"
  "(@elec:ai-interlock-run-case '((\"id\" . \"c1\") (\"actions\" . (\"forward\"))))"
  (setq cid (@elec:interlock-aget case "id" "")
        cat (@elec:interlock-aget case "category" "normal")
        rules (@elec:interlock-aget case "rules" nil)
        actions (@elec:interlock-aget case "actions" 'MISSING)
        expect (@elec:interlock-aget case "expect" nil))
  (if (eq actions 'MISSING)
      (list (cons "id" cid)
            (cons "category" cat)
            (cons "status" "error")
            (cons "pass" nil)
            (cons "failures" (list "缺少 actions"))
            (cons "error" (list (cons "code" "MISSING_ACTIONS")
                                (cons "message" "用例缺少 actions"))))
    (progn
      (setq res (@elec:interlock-simulate rules actions))
      (if (= (@elec:interlock-aget res "status" "") "error")
          (list (cons "id" cid)
                (cons "category" cat)
                (cons "status" "error")
                (cons "pass" nil)
                (cons "failures" (list (@elec:interlock-aget
                                        (@elec:interlock-aget res "error" nil)
                                        "message" "输入非法")))
                (cons "error" (@elec:interlock-aget res "error" nil)))
        (progn
          (setq fails (@elec:interlock-check-expect res expect))
          (list (cons "id" cid)
                (cons "category" cat)
                (cons "status" "ok")
                (cons "pass" (if fails nil T))
                (cons "failures" fails)
                (cons "outcomes"
                      (mapcar '(lambda (s) (@elec:interlock-aget s "code" ""))
                              (@elec:interlock-aget res "steps" nil)))
                (cons "violations" (@elec:interlock-aget res "violations" nil))
                (cons "final" (@elec:interlock-aget res "final" nil))))))))

(defun @elec:ai-interlock-selftest (/ cases results pass fail fails c)
  "内置联锁状态机自测（正常/异常/边界/非法输入），返回统计 alist。"
  "alist"
  "(@elec:ai-interlock-selftest)"
  (setq cases
        (list
         ;; 正常
         (list (cons "id" "normal-start-stop")
               (cons "category" "normal")
               (cons "actions" '("forward" "stop"))
               (cons "expect" (list (cons "outcomes" '("OK" "OK"))
                                    (cons "final" '(("motor_fwd" . nil) ("motor_rev" . nil)
                                                    ("trip" . nil))))))
         (list (cons "id" "normal-estop-reset-run")
               (cons "category" "normal")
               (cons "actions" '("forward" "estop" "estop_release" "reset" "forward"))
               (cons "expect" (list (cons "outcomes"
                                          '("OK" "ESTOP_TRIP" "ESTOP_RELEASE" "RESET_OK" "OK"))
                                    (cons "final" '(("motor_fwd" . T) ("motor_rev" . nil)
                                                    ("trip" . nil))))))
         ;; 异常
         (list (cons "id" "abnormal-estop-latch")
               (cons "category" "abnormal")
               (cons "actions" '("forward" "estop" "forward" "estop_release" "forward"))
               (cons "expect" (list (cons "outcomes"
                                          '("OK" "ESTOP_TRIP" "DENIED_TRIP" "ESTOP_RELEASE"
                                            "DENIED_TRIP"))
                                    (cons "final" '(("motor_fwd" . nil) ("motor_rev" . nil)
                                                    ("trip" . T) ("estop_latched" . T))))))
         (list (cons "id" "abnormal-leakage-trip")
               (cons "category" "abnormal")
               (cons "actions" '("forward" "leakage_trip" "reset" "leakage_clear" "reset" "forward"))
               (cons "expect" (list (cons "outcomes"
                                          '("OK" "LEAKAGE_TRIP" "LEAKAGE_ACTIVE" "LEAKAGE_CLEAR"
                                            "RESET_OK" "OK"))
                                    (cons "final" '(("motor_fwd" . T) ("trip" . nil))))))
         (list (cons "id" "abnormal-overtemp-latch")
               (cons "category" "abnormal")
               (cons "actions" '("forward" "overtemp" "overtemp_clear" "forward" "reset" "forward"))
               (cons "expect" (list (cons "outcomes"
                                          '("OK" "OVERTEMP_TRIP" "OVERTEMP_CLEAR" "DENIED_TRIP"
                                            "RESET_OK" "OK"))
                                    (cons "final" '(("motor_fwd" . T) ("trip" . nil))))))
         (list (cons "id" "abnormal-reverse-interlock")
               (cons "category" "abnormal")
               (cons "actions" '("forward" "reverse"))
               (cons "expect" (list (cons "outcomes" '("OK" "INTERLOCK_REVERSAL"))
                                    (cons "final" '(("motor_fwd" . T) ("motor_rev" . nil))))))
         (list (cons "id" "abnormal-reset-blocked")
               (cons "category" "abnormal")
               (cons "actions" '("estop" "reset" "estop_release" "reset"))
               (cons "expect" (list (cons "outcomes"
                                          '("ESTOP_TRIP" "ESTOP_PRESSED" "ESTOP_RELEASE" "RESET_OK"))
                                    (cons "final" '(("trip" . nil) ("estop_latched" . nil))))))
         ;; 边界
         (list (cons "id" "boundary-reversal-delay-exact")
               (cons "category" "boundary")
               (cons "actions" (list "forward" "stop"
                                     (list (cons "action" "tick") (cons "ms" 200))
                                     "reverse"))
               (cons "expect" (list (cons "outcomes" '("OK" "OK" "OK" "OK"))
                                    (cons "final" '(("motor_fwd" . nil) ("motor_rev" . T)
                                                    ("trip" . nil))))))
         (list (cons "id" "boundary-reversal-delay-short")
               (cons "category" "boundary")
               (cons "actions" (list "forward" "stop"
                                     (list (cons "action" "tick") (cons "ms" 50))
                                     "reverse"))
               (cons "expect" (list (cons "outcomes" '("OK" "OK" "OK" "INTERLOCK_DELAY"))
                                    (cons "final" '(("motor_fwd" . nil) ("motor_rev" . nil)
                                                    ("trip" . nil))))))
         (list (cons "id" "boundary-tick-exact-200")
               (cons "category" "boundary")
               (cons "actions" (list "forward" "stop"
                                     (list (cons "action" "tick") (cons "ms" 199))
                                     "reverse"
                                     (list (cons "action" "tick") (cons "ms" 1))
                                     "reverse"))
               (cons "expect" (list (cons "outcomes"
                                          '("OK" "OK" "OK" "INTERLOCK_DELAY" "OK" "OK"))
                                    (cons "final" '(("motor_fwd" . nil) ("motor_rev" . T)
                                                    ("trip" . nil))))))))
  (setq pass 0 fail 0 fails nil)
  (foreach c cases
    (setq results (@elec:ai-interlock-run-case c))
    (if (@elec:interlock-aget results "pass" nil)
        (setq pass (1+ pass))
      (setq fail (1+ fail)
            fails (cons (cons (@elec:interlock-aget results "id" "")
                              (@elec:interlock-aget results "failures" nil))
                        fails))))
  ;; 非法输入必须返回结构化错误
  (setq results (@elec:interlock-simulate nil '("bogus")))
  (if (and (= (@elec:interlock-aget results "status" "") "error")
           (= (@elec:interlock-aget (@elec:interlock-aget results "error" nil) "code" "")
              "UNKNOWN_ACTION"))
      (setq pass (1+ pass))
    (setq fail (1+ fail) fails (cons "非法动作未报错" fails)))
  (setq results (@elec:interlock-simulate '(("bad_rule" . 1)) nil))
  (if (and (= (@elec:interlock-aget results "status" "") "error")
           (= (@elec:interlock-aget (@elec:interlock-aget results "error" nil) "code" "")
              "UNKNOWN_RULE"))
      (setq pass (1+ pass))
    (setq fail (1+ fail) fails (cons "非法规则未报错" fails)))
  (setq results (@elec:interlock-simulate nil (list (list (cons "action" "tick")
                                                          (cons "ms" -1)))))
  (if (and (= (@elec:interlock-aget results "status" "") "error")
           (= (@elec:interlock-aget (@elec:interlock-aget results "error" nil) "code" "")
              "BAD_ACTION_VALUE"))
      (setq pass (1+ pass))
    (setq fail (1+ fail) fails (cons "非法 tick 未报错" fails)))
  (list (cons "pass" pass)
        (cons "fail" fail)
        (cons "fails" (reverse fails))
        (cons "case_count" (+ (length cases) 3))))

(princ)

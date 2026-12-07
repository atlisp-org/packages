;;; ============================================================
;;; at-evac/sim.lsp — 事件驱动出口排队与指标
;;; 依据：packages/docs/feature-plan-20261208-evacuation.md §6.4~6.5
;;; 首版不跑时间步：到达时间排序后按出口能力顺序服务。
;;; ============================================================
(vl-load-com)

(defun at-evac:fmt (x)
  "把值转成报告字符串。"
  "字符串"
  "(at-evac:fmt 33.333) => \"33.33\""
  (cond ((null x) "")
        ((stringp x) x)
        ((numberp x) (rtos x 2 2))
        (t (vl-princ-to-string x))))

(defun at-evac:list-set (lst idx val / i out x)
  "设置列表第 idx 项（0 起）。"
  "列表"
  "(at-evac:list-set '(a b c) 1 'x) => (a x c)"
  (setq i 0 out nil)
  (foreach x lst
    (setq out (cons (if (= i idx) val x) out) i (1+ i)))
  (reverse out))

(defun at-evac:insert-agent (a lst / x)
  "按 arrival 升序插入一个人员（稳定）。"
  "列表"
  "(at-evac:insert-agent agent agents)"
  (cond
    ((null lst) (list a))
    ((< (cdr (assoc "arrival" a)) (cdr (assoc "arrival" (car lst))))
     (cons a lst))
    (t (cons (car lst) (at-evac:insert-agent a (cdr lst))))))

(defun at-evac:sort-agents (lst / out a)
  "按 arrival 稳定排序。"
  "列表"
  "(at-evac:sort-agents agents)"
  (setq out nil)
  (foreach a lst
    (setq out (at-evac:insert-agent a out)))
  out)

(defun at-evac:insert-num (x lst)
  "数字升序插入。"
  "列表"
  "(at-evac:insert-num 2 '(1 3)) => (1 2 3)"
  (cond
    ((null lst) (list x))
    ((<= x (car lst)) (cons x lst))
    (t (cons (car lst) (at-evac:insert-num x (cdr lst))))))

(defun at-evac:sort-nums (lst / out x)
  "数字升序排序。"
  "列表"
  "(at-evac:sort-nums '(3 1 2)) => (1 2 3)"
  (setq out nil)
  (foreach x lst
    (setq out (at-evac:insert-num x out)))
  out)

(defun at-evac:median (nums / s n)
  "中位数。"
  "实数"
  "(at-evac:median '(1 2 3)) => 2.0"
  (setq s (at-evac:sort-nums nums) n (length s))
  (cond
    ((= n 0) 0.0)
    ((= (rem n 2) 1) (float (nth (/ (1- n) 2) s)))
    (t (/ (+ (float (nth (1- (/ n 2)) s))
             (float (nth (/ n 2) s))) 2.0))))

(defun at-evac:run-queues (agents exits threshold
                           / m by i a idx ex group free interval
                           start wait arrival processed count maxwait
                           maxq name cap per-exit all evac-time times
                           avg bottlenecks)
  "事件驱动出口排队。agents 每人含 exit/arrival；exits 含 name/capacity。
返回 evacuated/evac-time/avg-time/median-time/max-queue/per-exit/bottlenecks/agents。"
  "alist"
  "(at-evac:run-queues agents exits 5)"
  (setq m (length exits) by nil i 0)
  (while (< i m)
    (setq by (append by (list nil)) i (1+ i)))
  ;; 分组
  (foreach a agents
    (setq idx (cdr (assoc "exit" a)))
    (if (and (numberp idx) (< idx m))
        (setq by (at-evac:list-set by idx (cons a (nth idx by))))))
  (setq per-exit nil all nil evac-time 0.0 maxq 0)
  (setq i 0)
  (foreach ex exits
    (setq name (cdr (assoc "name" ex))
          cap (cdr (assoc "capacity" ex))
          interval (if (and (numberp cap) (> cap 0.0)) (/ 1.0 cap) 0.0)
          group (at-evac:sort-agents (reverse (nth i by)))
          free 0.0 count 0 maxwait 0.0 processed nil)
    (foreach a group
      (setq arrival (cdr (assoc "arrival" a))
            start (if (> arrival free) arrival free)
            wait (- start arrival)
            free (+ start interval)
            count (1+ count))
      (if (> wait maxwait) (setq maxwait wait))
      (setq a (append a (list (cons "start" start)
                              (cons "exit-time" free)
                              (cons "wait" wait)
                              (cons "exit-name" name))))
      (setq processed (cons a processed)))
    (setq maxq (if (> interval 0.0) (fix (+ (/ maxwait interval) 0.999)) 0))
    (setq per-exit (append per-exit (list (list name count free maxq))))
    (setq all (append all (reverse processed)))
    (if (> free evac-time) (setq evac-time free))
    (setq i (1+ i)))
  ;; 指标
  (setq times nil)
  (foreach a all
    (setq times (cons (cdr (assoc "exit-time" a)) times)))
  (setq times (at-evac:sort-nums times))
  (setq avg (if times (/ (apply '+ times) (float (length times))) 0.0))
  (setq maxq 0)
  (foreach row per-exit
    (if (> (nth 3 row) maxq) (setq maxq (nth 3 row))))
  (setq bottlenecks nil)
  (foreach row per-exit
    (if (> (nth 3 row) threshold)
        (setq bottlenecks (append bottlenecks
                                  (list (list (car row) "出口排队" (nth 3 row)))))))
  (list (cons "evacuated" (length all))
        (cons "evac-time" evac-time)
        (cons "avg-time" avg)
        (cons "median-time" (at-evac:median times))
        (cons "max-queue" maxq)
        (cons "per-exit" per-exit)
        (cons "bottlenecks" bottlenecks)
        (cons "agents" all)))

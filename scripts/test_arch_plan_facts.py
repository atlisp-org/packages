#!/usr/bin/env python3
"""Offline regression for at-arch drawing-facts review/diff enhancement (DV-P1-2).

Extracts the pure AutoLISP block from at-arch/arch-plan.lsp (marked
ARCH-PLAN-FACTS-PURE-BEGIN/END), runs it under GNU CLISP with a tiny AutoLISP
compatibility shim, and checks:
- per-object confidence / source_link / source_handles annotation;
- missing source link and low-confidence objects enter review_items;
- configurable review threshold;
- coverage / confidence stats (overall + by_type) and legacy field compatibility;
- ai-arch-plan-check diff details (missing / extra / attribute + evidence handle),
  recall/precision metrics, diff_counts, merged review_items and old fields;
- schema accepts the new optional fields.

Run: python3 scripts/test_arch_plan_facts.py
"""
from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SOURCE = ROOT / "at-arch" / "arch-plan.lsp"
SCHEMA = ROOT / "docs" / "schemas" / "atlisp.drawing-facts.v1.schema.json"
EXAMPLE = ROOT / "docs" / "schemas" / "examples" / "atlisp.drawing-facts.v1.json"


def load_validator():
    spec = importlib.util.spec_from_file_location(
        "validate_schemas", ROOT / "scripts" / "validate_schemas.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod.validate


PRELUDE = r'''
(setf *read-default-float-format* 'double-float)
(shadow '(= /= assoc member subst float))
(defmacro while (test &body body) `(do () ((not ,test)) ,@body))
(defmacro foreach (var lst &body body) `(dolist (,var ,lst) ,@body))
(defun = (a b)
  (if (and (stringp a) (stringp b)) (string= a b) (cl:= a b)))
(defun /= (a b) (not (= a b)))
(defun float (x) (coerce x 'double-float))
(defun assoc (key alist) (cl:assoc key alist :test #'cl:equal))
(defun member (item lst) (cl:member item lst :test #'cl:equal))
(defun subst (new old tree) (cl:subst new old tree :test #'cl:equal))
(shadow '(mapcar))
(defun mapcar (fn lst &rest more)
  (let ((f (if (and (consp fn) (cl:equal (car fn) 'lambda))
               (coerce fn 'function)
               fn)))
    (apply #'cl:mapcar f lst more)))
(defun vl-string-search (pat s)
  (if (and (stringp pat) (stringp s)) (cl:search pat s :test #'char=) nil))
(defun strcase (s) (string-upcase s))
(defun strlen (s) (length s))
(defun substr (s start &optional len)
  (let* ((i (1- start)) (end (if len (+ i len) nil)))
    (subseq s i end)))
(defun strcat (&rest parts)
  (apply #'concatenate 'string (mapcar (lambda (x) (if x x "")) parts)))
(defun ascii (s) (char-code (char s 0)))
(defun vl-princ-to-string (v) (format nil "~A" v))
(defun vl-string-trim (chars s) (string-trim chars s))
(defun itoa (n) (format nil "~D" (truncate n)))
(defun atoi (s) (parse-integer (string-trim " " s) :junk-allowed t))
(defun fix (n) (truncate n))
(defun atof (s)
  (handler-case
      (let* ((*read-default-float-format* 'double-float)
             (v (read-from-string (string-trim " " s))))
        (if (numberp v) (float v) 0.0))
    (error () 0.0)))
'''

SHIM = r'''
(defvar *failures* nil)
(defvar *checks* 0)
(defun check (name got expected)
  (setq *checks* (1+ *checks*))
  (if (cl:equal got expected)
      (format t "  PASS ~A~%" name)
      (progn
        (push name *failures*)
        (format t "  FAIL ~A: got ~S expected ~S~%" name got expected))))
(defun check-true (name got)
  (setq *checks* (1+ *checks*))
  (if got
      (format t "  PASS ~A~%" name)
      (progn
        (push name *failures*)
        (format t "  FAIL ~A: got ~S~%" name got))))
(defun check-near (name got expected tol)
  (setq *checks* (1+ *checks*))
  (if (and (numberp got) (<= (abs (- got expected)) tol))
      (format t "  PASS ~A~%" name)
      (progn
        (push name *failures*)
        (format t "  FAIL ~A: got ~S expected ~S~%" name got expected))))
(defun aget (alist key) (cdr (cl:assoc key alist :test #'cl:equal)))
(defun find-diff (diffs typ status key &aux hit)
  (foreach d diffs
    (if (and (null hit)
             (cl:equal (aget d "type") typ)
             (cl:equal (aget d "status") status)
             (cl:equal (aget d "key") key))
        (setq hit d)))
  hit)
(defun has-reason (reviews reason &aux hit)
  (foreach r reviews
    (if (cl:equal (aget r "reason") reason) (setq hit t)))
  hit)
'''


def lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def lisp_val(v) -> str:
    if v is None:
        return "nil"
    if v is True:
        return "t"
    if v is False:
        return "nil"
    if isinstance(v, (int, float)):
        return repr(float(v)) if isinstance(v, float) else str(v)
    if isinstance(v, str):
        return lisp_str(v)
    if isinstance(v, list):
        return "(" + " ".join(lisp_val(x) for x in v) + ")"
    raise TypeError(f"unsupported: {v!r}")


def lisp_expr(v) -> str:
    if isinstance(v, list) and v and all(isinstance(x, tuple) for x in v):
        return "(list " + " ".join(
            f"(cons {lisp_str(k)} {lisp_expr(val)})" for k, val in v) + ")"
    if isinstance(v, list):
        return "(list " + " ".join(lisp_expr(x) for x in v) + ")"
    if isinstance(v, str):
        return lisp_str(v)
    if v is None:
        return "nil"
    if v is True:
        return "t"
    if v is False:
        return "nil"
    if isinstance(v, (int, float)):
        return repr(float(v)) if isinstance(v, float) else str(v)
    raise TypeError(f"unsupported: {v!r}")


def build_facts():
    return [
        ("schema", "atlisp.drawing-facts.v1"),
        ("summary", [
            ("entity_count", 8), ("room_count", 2), ("door_count", 2),
            ("window_count", 2), ("axis_count", 2),
        ]),
        ("rooms", [
            [("id", "R1"), ("name", "办公室"), ("handle", "1A")],
            [("id", "R2"), ("name", "会议室"), ("handle", "1B")],
        ]),
        ("doors", [
            [("id", "D1"), ("code", "M1021"), ("width", 1000.0),
             ("height", 2100.0), ("handle", "2A")],
            [("id", "D2"), ("code", "M1022"), ("width", 0.0),
             ("height", 2100.0), ("handle", "2B")],
        ]),
        ("windows", [
            [("id", "W1"), ("code", "C1515"), ("width", 1500.0),
             ("height", 1500.0), ("handle", "3A")],
            [("id", "W2"), ("code", "C1212"), ("width", 1200.0),
             ("height", 1200.0), ("handle", "3B")],
        ]),
        ("axes", [
            [("label", "1"), ("direction", "vertical"), ("coordinate", 0.0),
             ("handle", "4A")],
            [("label", ""), ("direction", "horizontal"), ("coordinate", 3300.0),
             ("handle", "4B")],
        ]),
        ("source_links", [
            [("handle", "1A"), ("source", ["P", "A-101"])],
            [("handle", "1B"), ("source", ["", ""])],
            [("handle", "2A"), ("source", ["P", "A-101"])],
            [("handle", "2B"), ("source", ["P", "A-101"])],
            [("handle", "3A"), ("source", ["P", "A-101"])],
            [("handle", "3B"), ("source", ["P", "A-101"])],
            [("handle", "4A"), ("source", ["P", "A-101"])],
            [("handle", "4B"), ("source", ["P", "A-101"])],
        ]),
    ]


def build_clean_spec():
    return [
        ("project", "P"),
        ("sheet", "A-101"),
        ("rooms", [
            [("id", "R1"), ("name", "办公室")],
            [("id", "R2"), ("name", "会议室")],
        ]),
        ("doors", [
            [("code", "M1021"), ("width", 1000.0), ("height", 2100.0)],
            [("code", "M1022"), ("height", 2100.0)],
        ]),
        ("windows", [
            [("code", "C1515"), ("width", 1500.0), ("height", 1500.0)],
            [("code", "C1212"), ("width", 1200.0), ("height", 1200.0)],
        ]),
    ]


def build_diff_spec():
    return [
        ("project", "P"),
        ("sheet", "A-101"),
        ("rooms", [
            [("id", "R1"), ("name", "办公室")],
            [("id", "R9"), ("name", "储藏")],
        ]),
        ("doors", [
            [("code", "M1021"), ("width", 900.0), ("height", 2100.0)],
            [("code", "M1030"), ("width", 900.0), ("height", 2100.0)],
        ]),
        ("windows", [
            [("code", "C1515"), ("width", 1500.0), ("height", 1500.0)],
            [("code", "C9999"), ("width", 900.0), ("height", 900.0)],
        ]),
    ]


CHECKS = r'''
(setq *facts* (setq *f0* FACT0) *spec-clean* SPECCLEAN *spec-diff* SPECDIFF)
(setq *enriched* (ap-plan-enrich-facts *facts* 0.7))
(setq rooms (ap-plan-pget *enriched* "rooms" nil)
      doors (ap-plan-pget *enriched* "doors" nil)
      windows (ap-plan-pget *enriched* "windows" nil)
      axes (ap-plan-pget *enriched* "axes" nil)
      r1 (car rooms) r2 (cadr rooms) d1 (car doors) d2 (cadr doors)
      a1 (car axes) a2 (cadr axes)
      reviews (ap-plan-pget *enriched* "review_items" nil)
      stats (ap-plan-pget *enriched* "confidence_stats" nil)
      cov (ap-plan-pget *enriched* "coverage" nil)
      summary (ap-plan-pget *enriched* "summary" nil))

;; 1) object confidence / source link / source handles
(check-near "r1 confidence" (ap-plan-pget r1 "confidence" -1) 1.0 1e-9)
(check "r1 source_link" (ap-plan-pget r1 "source_link" nil) "P|A-101||")
(check "r1 source_handles" (ap-plan-pget r1 "source_handles" nil) '("1A"))
(check-near "r2 missing-source confidence" (ap-plan-pget r2 "confidence" -1) 0.65 1e-9)
(check "r2 source_link nil" (ap-plan-pget r2 "source_link" "x") nil)
(check-near "d1 confidence" (ap-plan-pget d1 "confidence" -1) 1.0 1e-9)
(check-near "d2 missing-width confidence" (ap-plan-pget d2 "confidence" -1) 0.65 1e-9)
(check-near "a2 missing-label confidence" (ap-plan-pget a2 "confidence" -1) 0.65 1e-9)
(check "legacy room fields kept" (ap-plan-pget r1 "name" nil) "办公室")
(check "source_links old source field kept" (ap-plan-pget (car (ap-plan-pget *enriched* "source_links" nil)) "source" nil) '("P" "A-101"))

;; 2) review_items: missing source + low confidence, unified shape
(check "review count" (length reviews) 3)
(check-true "review missing-source-link" (has-reason reviews "missing-source-link"))
(check-true "review low-confidence" (has-reason reviews "low-confidence"))
(foreach rv reviews
  (check-true "review path string" (stringp (ap-plan-pget rv "path" "")))
  (check-true "review kind string" (stringp (ap-plan-pget rv "kind" "")))
  (check-true "review reason string" (stringp (ap-plan-pget rv "reason" "")))
  (check-true "review confidence number" (numberp (ap-plan-pget rv "confidence" nil)))
  (check-true "review suggestion string" (stringp (ap-plan-pget rv "suggestion" ""))))

;; 3) coverage / confidence stats + legacy summary fields
(check "coverage object_count" (ap-plan-pget cov "object_count" -1) 8)
(check "coverage source_linked" (ap-plan-pget cov "source_linked" -1) 7)
(check "coverage source_missing" (ap-plan-pget cov "source_missing" -1) 1)
(check-near "coverage ratio" (ap-plan-pget cov "source_coverage" -1) 0.875 1e-9)
(check-near "confidence mean" (ap-plan-pget stats "mean" -1) 0.87 1e-9)
(check-near "confidence min" (ap-plan-pget stats "min" -1) 0.65 1e-9)
(check-near "confidence max" (ap-plan-pget stats "max" -1) 1.0 1e-9)
(check "confidence low_count" (ap-plan-pget stats "low_count" -1) 3)
(check-near "review_threshold" (ap-plan-pget *enriched* "review_threshold" -1) 0.7 1e-9)
(check "summary old field kept" (ap-plan-pget summary "room_count" nil) 2)
(check "summary review_count" (ap-plan-pget summary "review_count" nil) 3)
(check-near "summary confidence_mean" (ap-plan-pget summary "confidence_mean" -1) 0.87 1e-9)
(check-near "summary source_coverage" (ap-plan-pget summary "source_coverage" -1) 0.875 1e-9)
(setq rbt nil)
(foreach bt (ap-plan-pget cov "by_type" nil)
  (if (cl:equal (ap-plan-pget bt "name" "") "rooms") (setq rbt bt)))
(check "by_type rooms count" (ap-plan-pget rbt "count" -1) 2)
(check "by_type rooms source_linked" (ap-plan-pget rbt "source_linked" -1) 1)
(check-near "by_type rooms coverage" (ap-plan-pget rbt "source_coverage" -1) 0.5 1e-9)

;; 4) configurable threshold: 0.5 suppresses low-confidence (missing source remains)
(setq *enriched-05* (ap-plan-enrich-facts *facts* 0.5))
(setq reviews-05 (ap-plan-pget *enriched-05* "review_items" nil)
      stats-05 (ap-plan-pget *enriched-05* "confidence_stats" nil))
(check "threshold 0.5 review count" (length reviews-05) 1)
(check "threshold 0.5 reason" (ap-plan-pget (car reviews-05) "reason" "") "missing-source-link")
(check "threshold 0.5 low_count" (ap-plan-pget stats-05 "low_count" -1) 0)

;; 5) check: clean spec matches, old fields compatible, facts reviews carried
(setq *chk-ok* (ap-plan-check *spec-clean* *facts* 0.9 0.7))
(check "clean ok" (ap-plan-pget *chk-ok* "ok" nil) t)
(check-near "clean recall" (ap-plan-pget *chk-ok* "recall" -1) 1.0 1e-9)
(check-near "clean precision" (ap-plan-pget *chk-ok* "precision" -1) 1.0 1e-9)
(check-near "clean threshold" (ap-plan-pget *chk-ok* "threshold" -1) 0.9 1e-9)
(check "clean diffs nil" (ap-plan-pget *chk-ok* "diffs" 'x) nil)
(check "clean mismatches nil" (ap-plan-pget *chk-ok* "mismatches" 'x) nil)
(check "clean metrics names" (mapcar '(lambda (m) (ap-plan-pget m "name" "")) (ap-plan-pget *chk-ok* "metrics" nil)) '("rooms" "doors" "windows"))
(check "clean metric matched" (ap-plan-pget (car (ap-plan-pget *chk-ok* "metrics" nil)) "matched" -1) 2)
(check "clean review_items carried" (length (ap-plan-pget *chk-ok* "review_items" nil)) 3)
(check-true "clean confidence_stats present" (numberp (ap-plan-pget (ap-plan-pget *chk-ok* "confidence_stats" nil) "mean" nil)))
(check-near "clean source_coverage" (ap-plan-pget *chk-ok* "source_coverage" -1) 0.875 1e-9)

;; 6) check: missing/extra/attribute diffs with handles + review_items
(setq *chk* (ap-plan-check *spec-diff* *facts* 0.9 0.7))
(setq diffs (ap-plan-pget *chk* "diffs" nil)
      cnts (ap-plan-pget *chk* "diff_counts" nil))
(check "diff ok nil" (ap-plan-pget *chk* "ok" 'x) nil)
(check-near "diff recall" (ap-plan-pget *chk* "recall" -1) 0.5 1e-9)
(check-near "diff precision" (ap-plan-pget *chk* "precision" -1) 0.5 1e-9)
(check "diff total" (length diffs) 7)
(check "diff missing count" (ap-plan-pget cnts "missing" -1) 3)
(check "diff extra count" (ap-plan-pget cnts "extra" -1) 3)
(check "diff attribute count" (ap-plan-pget cnts "attribute" -1) 1)
(check "mismatches count" (length (ap-plan-pget *chk* "mismatches" nil)) 7)

(setq d-miss (find-diff diffs "room" "missing" "R9")
      d-extra (find-diff diffs "room" "extra" "R2")
      d-attr (find-diff diffs "door" "attribute" "M1021")
      d-extra-win (find-diff diffs "window" "extra" "C1212"))
(check-true "missing diff exists" d-miss)
(check "missing diff message" (ap-plan-pget d-miss "message" "") "room R9 missing")
(check "missing diff handle nil" (ap-plan-pget d-miss "handle" 'x) nil)
(check-true "extra diff exists" d-extra)
(check "extra diff evidence handle" (ap-plan-pget d-extra "handle" nil) "1B")
(check "extra diff source_handles" (ap-plan-pget d-extra "source_handles" nil) '("1B"))
(check "extra window evidence handle" (ap-plan-pget d-extra-win "handle" nil) "3B")
(check-true "attribute diff exists" d-attr)
(check "attribute diff handle" (ap-plan-pget d-attr "handle" nil) "2A")
(check "attribute diff key" (ap-plan-pget d-attr "key" nil) "M1021")
(setq fld (car (ap-plan-pget d-attr "fields" nil)))
(check "attribute field name" (ap-plan-pget fld "field" "") "width")
(check-near "attribute expected" (ap-plan-pget fld "expected" -1) 900.0 1e-9)
(check-near "attribute actual" (ap-plan-pget fld "actual" -1) 1000.0 1e-9)
(check "metric counts rooms" (ap-plan-pget (car (ap-plan-pget *chk* "metrics" nil)) "missing" -1) 1)
(check "metric counts rooms extra" (ap-plan-pget (car (ap-plan-pget *chk* "metrics" nil)) "extra" -1) 1)
(setq doors-m (cadr (ap-plan-pget *chk* "metrics" nil)))
(check "metric counts doors attr" (ap-plan-pget doors-m "attribute_mismatches" -1) 1)

(setq crev (ap-plan-pget *chk* "review_items" nil))
(check "diff review_items count" (length crev) 10)
(check-true "review reason missing" (has-reason crev "missing"))
(check-true "review reason extra" (has-reason crev "extra"))
(check-true "review reason attribute-mismatch" (has-reason crev "attribute-mismatch"))
(check-true "review reason missing-source-link carried" (has-reason crev "missing-source-link"))
(setq attr-rv nil)
(foreach rv crev
  (if (and (cl:equal (ap-plan-pget rv "kind" "") "door")
           (cl:equal (ap-plan-pget rv "reason" "") "attribute-mismatch"))
      (setq attr-rv rv)))
(check "attribute review handle" (ap-plan-pget attr-rv "handle" nil) "2A")
(check-near "attribute review confidence" (ap-plan-pget attr-rv "confidence" -1) 1.0 1e-9)

;; 7) configurable review threshold via plan-check argument
(setq *chk-05* (ap-plan-check *spec-diff* *facts* 0.9 0.5))
(check-near "check review_threshold 0.5" (ap-plan-pget *chk-05* "review_threshold" -1) 0.5 1e-9)
(check "check threshold 0.5 review count" (length (ap-plan-pget *chk-05* "review_items" nil)) 8)
(check "check threshold 0.5 low_count" (ap-plan-pget (ap-plan-pget *chk-05* "confidence_stats" nil) "low_count" -1) 0)
(check-near "check threshold 0.5 coverage ratio" (ap-plan-pget *chk-05* "source_coverage" -1) 0.875 1e-9)

;; 8) configurable scoring threshold still affects ok for clean facts
(setq *chk-diff-th* (ap-plan-check *spec-diff* *facts* 0.4 0.7))
(check-near "threshold override stored" (ap-plan-pget *chk-diff-th* "threshold" -1) 0.4 1e-9)
(check "attr mismatch still prevents ok" (ap-plan-pget *chk-diff-th* "ok" 'x) nil)

(format t "~%SUMMARY checks=~D failures=~D~%" *checks* (length *failures*))
(if *failures* (error "arch-plan facts checks failed"))
'''


def translate_pure_block(text: str) -> str:
    start = text.index(";; ARCH-PLAN-FACTS-PURE-BEGIN")
    end = text.index(";; ARCH-PLAN-FACTS-PURE-END")
    block = text[start:end]
    block = block.replace("at-arch:", "ap-")
    import re
    def fix_defun(m):
        head, params = m.group(1), m.group(2)
        if "/" in params:
            left, right = params.split("/", 1)
            params = left.rstrip() + " &aux " + right.strip()
        return f"(defun {head} ({params})"
    return re.sub(r"\(defun\s+([^\s()]+)\s*\(([^()]*)\)", fix_defun, block)


def run_clisp():
    text = SOURCE.read_text(encoding="utf-8")
    code = translate_pure_block(text)
    fixture = (
        f"(setq FACT0 {lisp_expr(build_facts())})\n"
        f"(setq SPECCLEAN {lisp_expr(build_clean_spec())})\n"
        f"(setq SPECDIFF {lisp_expr(build_diff_spec())})\n"
    )
    checks = (CHECKS.replace("FACT0", lisp_expr(build_facts()))
                    .replace("SPECCLEAN", lisp_expr(build_clean_spec()))
                    .replace("SPECDIFF", lisp_expr(build_diff_spec())))
    src = PRELUDE + "\n" + code + "\n" + SHIM + "\n" + fixture + "\n" + checks
    with tempfile.TemporaryDirectory() as td:
        p = Path(td) / "arch_plan_facts_test.lisp"
        p.write_text(src, encoding="utf-8")
        proc = subprocess.run(
            ["clisp", "-q", "-q", "-q", "-x", f'(load "{p.as_posix()}")'],
            capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        print(proc.stdout)
        print(proc.stderr)
        raise SystemExit(f"CLISP arch-plan facts test failed (rc={proc.returncode})")
    print(proc.stdout.strip())


def validate_contracts():
    validate = load_validator()
    schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
    example = json.loads(EXAMPLE.read_text(encoding="utf-8"))
    errs = validate(example, schema, "$")
    if errs:
        raise SystemExit(f"base drawing-facts example invalid: {errs[:5]}")
    enriched = dict(example)
    enriched["review_items"] = [{
        "path": "rooms[0]", "kind": "room", "handle": "1A",
        "source_handles": ["1A"], "reason": "low-confidence",
        "confidence": 0.65, "suggestion": "人工复核",
    }]
    enriched["confidence_stats"] = {
        "count": 1, "mean": 1.0, "min": 1.0, "max": 1.0,
        "low_count": 0, "threshold": 0.7,
    }
    enriched["coverage"] = {
        "object_count": 1, "source_linked": 1, "source_missing": 0,
        "source_coverage": 1.0, "threshold": 0.7,
        "by_type": [{
            "name": "rooms", "type": "room", "count": 1,
            "source_linked": 1, "source_missing": 0, "source_coverage": 1.0,
            "confidence_mean": 1.0, "low_confidence": 0,
        }],
    }
    enriched["review_threshold"] = 0.7
    errs = validate(enriched, schema, "$")
    if errs:
        raise SystemExit(f"enriched drawing-facts example invalid: {errs[:5]}")
    print("  PASS schema accepts new optional review/coverage/confidence fields")


if __name__ == "__main__":
    print("=== arch-plan facts offline checks ===")
    run_clisp()
    validate_contracts()
    print("OK: arch-plan facts review/diff offline checks passed")

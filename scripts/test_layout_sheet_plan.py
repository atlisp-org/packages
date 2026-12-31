#!/usr/bin/env python3
"""Offline regression for at-layout sheet-plan confidence/evidence/review (DV-P1-1).

Extracts the pure AutoLISP block from at-layout/sheet-plan.lsp, runs it under
SBCL through an AutoLISP compatibility shim, and checks:
- high-confidence block frame evidence (attribute hits + handle chain);
- low-confidence fallback text frame (slash-line bare evidence) and review;
- missing name/scale candidate reviews with low confidence;
- candidate-conflict (multiple candidate values) penalty + review;
- duplicate number + same-number differing name/scale reviews and penalties;
- legacy atlisp.sheet-plan.v1 schema example + new optional field validation;
- static guard that detect keeps old fields and records all review reasons.

Run: python3 scripts/test_layout_sheet_plan.py
"""
from __future__ import annotations

import importlib.util
import json
import re
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SHEET_PLAN = ROOT / "at-layout" / "sheet-plan.lsp"
SCHEMA = ROOT / "docs" / "schemas" / "atlisp.sheet-plan.v1.schema.json"
EXAMPLE = ROOT / "docs" / "schemas" / "examples" / "atlisp.sheet-plan.v1.json"


def load_validator():
    spec = importlib.util.spec_from_file_location(
        "validate_schemas", ROOT / "scripts" / "validate_schemas.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod.validate


PRELUDE = r'''
(setf *read-default-float-format* 'double-float)
(shadow '(= /= assoc member))
(defmacro while (test &body body) `(do () ((not ,test)) ,@body))
(defmacro foreach (var lst &body body) `(dolist (,var ,lst) ,@body))
(defun = (a b)
  (if (and (stringp a) (stringp b)) (string= a b) (cl:= a b)))
(defun /= (a b) (not (= a b)))
(defun assoc (key alist) (cl:assoc key alist :test #'cl:equal))
(defun member (item lst) (cl:member item lst :test #'cl:equal))
(defun vl-string-search (pat s)
  (if (and (stringp pat) (stringp s)) (cl:search pat s :test #'char=) nil))
(defun vl-remove (item lst) (remove item lst :test #'cl:equal))
(defun strcase (s) (string-upcase s))
(defun strlen (s) (length s))
(defun substr (s start &optional len)
  (let* ((i (1- start)) (end (if len (+ i len) nil)))
    (subseq s i end)))
(defun strcat (&rest parts)
  (apply #'concatenate 'string (mapcar (lambda (x) (if x x "")) parts)))
(defun ascii (s) (char-code (char s 0)))
(defun chr (n) (string (code-char n)))
(defun vl-princ-to-string (v) (format nil "~A" v))
(defun vl-string-trim (chars s) (string-trim chars s))
(defun itoa (n) (format nil "~D" (truncate n)))
(defun fix (n) (truncate n))
(defun rtos (n mode prec)
  (declare (ignore mode prec))
  (let ((v (float n)))
    (if (= v (truncate v))
        (format nil "~D" (truncate v))
        (string-right-trim "0" (format nil "~F" v)))))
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
'''


def lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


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


def build_fixtures():
    block_items = [
        ["图号", "ID-01", 10.0, 0.0, "A1"],
        ["图名", "室内平面图", 10.0, 20.0, "A2"],
        ["比例", "1:50", 10.0, 40.0, "A3"],
    ]
    low_text_items = [
        ["", "ID-09/走廊立面图/1:100", 0.0, 0.0, "C1"],
    ]
    partial_items = [
        ["图号", "ID-03", 0.0, 0.0, "D1"],
        ["备注", "待补充", 0.0, 20.0, "D2"],
    ]
    conflict_items = [
        ["图号", "ID-01", 0.0, 0.0, "E1"],
        ["图号", "ID-02", 0.0, 10.0, "E2"],
        ["图名", "图A", 0.0, 20.0, "E3"],
        ["比例", "1:50", 0.0, 30.0, "E4"],
    ]
    return block_items, low_text_items, partial_items, conflict_items


CHECKS = r'''
;; 1) 高置信属性块图框
(setq parsed (sp--sp-parse-items *block-items*)
      bnum (nth 0 parsed) bname (nth 1 parsed) bsc (nth 2 parsed)
      bwits (nth 4 parsed) bcands (nth 5 parsed))
(check "block number" bnum "ID-01")
(check "block name" bname "室内平面图")
(check "block scale" bsc "1:50")
(check "block witness number via" (aget (aget bwits "number") "via") "attribute")
(check "block witness number tag" (aget (aget bwits "number") "tag") "图号")
(check "block witness number text" (aget (aget bwits "number") "text") "ID-01")
(check "block witness handle" (aget (aget bwits "number") "handle") "A1")
(check "block no candidate conflict" (sp--sp-conflict-fields bcands) '())
(setq bconf (sp--sp-confidence "block" bwits))
(check-near "block high confidence" bconf 0.95 1e-6)
(setq bev (sp--sp-evidence "block" "A0" bwits))
(check "block evidence source" (aget bev "source") "block")
(check "block evidence handle" (aget bev "handle") "A0")
(check "block evidence handles" (aget bev "handles") '("A0" "A1" "A2" "A3"))
(check "block evidence number value" (aget (aget bev "number") "value") "ID-01")
(setq bsheet (list (cons "number" bnum) (cons "name" bname) (cons "scale" bsc)
                   (cons "confidence" bconf) (cons "evidence" bev)))
(setq fin (sp--sp-finalize-sheets (list bsheet)))
(check "high confidence no reviews" (cadr fin) nil)
(check-near "high confidence kept" (aget (car (car fin)) "confidence") bconf 1e-6)

;; 2) 低置信兜底文字图框（组合行 slash 证据）
(setq parsed (sp--sp-parse-items *low-text-items*)
      lnum (nth 0 parsed) lname (nth 1 parsed) lsc (nth 2 parsed)
      lwits (nth 4 parsed))
(check "low text number" lnum "ID-09")
(check "low text name" lname "走廊立面图")
(check "low text scale" lsc "1:100")
(check "low text via slash" (aget (aget lwits "number") "via") "slash")
(setq lconf (sp--sp-confidence "text" lwits))
(check-true "low text low confidence" (< lconf 0.7))
(setq lev (sp--sp-evidence "text" "C1" lwits))
(check "low text evidence source" (aget lev "source") "text")
(check "low text evidence handle" (aget lev "handle") "C1")
(setq lsheet (list (cons "number" lnum) (cons "name" lname) (cons "scale" lsc)
                   (cons "confidence" lconf) (cons "evidence" lev)))
(setq fin (sp--sp-finalize-sheets (list lsheet)))
(check "low confidence review count" (length (cadr fin)) 1)
(check "low confidence reason" (aget (car (cadr fin)) "reason") "low-confidence")
(check "low confidence path" (aget (car (cadr fin)) "path") "sheets[ID-09].confidence")
(check "low confidence handle" (aget (car (cadr fin)) "handle") "C1")

;; 3) 缺图名/缺比例低置信候选
(setq parsed (sp--sp-parse-items *partial-items*)
      pnum (nth 0 parsed) pname (nth 1 parsed) psc (nth 2 parsed)
      pwits (nth 4 parsed))
(check "partial number" pnum "ID-03")
(check "partial missing name" pname nil)
(check "partial missing scale" psc nil)
(check-true "partial strong evidence" (sp--sp-wits-strong-p pwits))
(setq pconf (sp--sp-confidence "block" pwits))
(check-true "partial low confidence" (< pconf 0.7))
(setq rname (sp--sp-candidate-review "D0" pnum "block" "name" "missing-name" pconf pwits)
      rscale (sp--sp-candidate-review "D0" pnum "block" "scale" "missing-scale" pconf pwits))
(check "missing-name reason" (aget rname "reason") "missing-name")
(check "missing-name path" (aget rname "path") "sheet_candidates[ID-03].name")
(check "missing-name confidence" (aget rname "confidence") pconf)
(check-true "missing-name has suggestion" (stringp (aget rname "suggestion")))
(check "missing-name evidence handle" (aget (aget rname "evidence") "handle") "D0")
(check "missing-scale reason" (aget rscale "reason") "missing-scale")
(check "missing-scale path" (aget rscale "path") "sheet_candidates[ID-03].scale")
(check "missing-scale field" (aget rscale "field") "scale")

;; 4) 多候选冲突（同一图框两个不同图号）
(setq parsed (sp--sp-parse-items *conflict-items*)
      cnum (nth 0 parsed) cwits (nth 4 parsed) ccands (nth 5 parsed)
      cfields (sp--sp-conflict-fields ccands)
      cconf (sp--sp-floor (- (sp--sp-confidence "block" cwits) (* 0.1 (length cfields)))))
(check "conflict number first wins" cnum "ID-01")
(check "conflict fields" cfields '("number"))
(check-true "conflict penalty" (< cconf 0.95))
(check "number candidates" (aget ccands "number") '("ID-01" "ID-02"))
(setq crev (sp--sp-conflict-reviews "sheets" "E0" cnum "block" ccands cconf))
(check "conflict review count" (length crev) 1)
(check "conflict review reason" (aget (car crev) "reason") "candidate-conflict")
(check "conflict review field" (aget (car crev) "field") "number")
(check "conflict review path" (aget (car crev) "path") "sheets[ID-01].number")
(check "conflict review source" (aget (car crev) "source") "block")

;; 5) 重复图号 + 同号异图名比例冲突
(setq e1 (sp--sp-evidence "block" "F1" bwits)
      e2 (sp--sp-evidence "block" "F2" bwits)
      s1 (list (cons "number" "ID-05") (cons "name" "平面图") (cons "scale" "1:50")
               (cons "confidence" 0.95) (cons "evidence" e1))
      s2 (list (cons "number" "ID-05") (cons "name" "平面图") (cons "scale" "1:50")
               (cons "confidence" 0.95) (cons "evidence" e2)))
(setq fin (sp--sp-finalize-sheets (list s1 s2)))
(setq rv1 (cadr fin))
(check "dup same reviews count" (length rv1) 2)
(check "dup reason" (aget (car rv1) "reason") "duplicate-number")
(check-near "dup confidence penalized" (aget (car (car fin)) "confidence") 0.8 1e-6)
(setq s3 (list (cons "number" "ID-05") (cons "name" "不同图名") (cons "scale" "1:100")
               (cons "confidence" 0.95) (cons "evidence" e2)))
(setq fin (sp--sp-finalize-sheets (list s1 s3)))
(setq rv2 (cadr fin))
(check "dup conflict reviews count" (length rv2) 6)
(setq reasons (mapcar (lambda (rv) (aget rv "reason")) rv2))
(check-true "dup conflict has duplicate-number" (if (member "duplicate-number" reasons) t nil))
(check-true "dup conflict has candidate-conflict" (if (member "candidate-conflict" reasons) t nil))
(check-near "dup conflict confidence penalized" (aget (car (car fin)) "confidence") 0.7 1e-6)

;; 6) 证据空输入保护
(check "empty parse returns nil fields" (car (sp--sp-parse-items nil)) nil)
(check "empty witnesses evidence" (aget (sp--sp-evidence "text" "H1" nil) "handles") '("H1"))

(format t "~%SUMMARY checks=~D failures=~D~%" *checks* (length *failures*))
(if *failures* (sb-ext:exit :code 1) (sb-ext:exit :code 0))
'''


def translate_pure_block(text: str) -> str:
    start = text.index(";; PURE-BEGIN")
    end = text.index(";; PURE-END")
    block = text[start:end]
    block = block.replace("@layout:--sp", "sp--sp")
    block = block.replace("@layout:", "sp-")

    def fix_defun(m):
        head, params = m.group(1), m.group(2)
        if "/" in params:
            left, right = params.split("/", 1)
            params = left.rstrip() + " &aux " + right.strip()
        return f"(defun {head} ({params})"

    return re.sub(r"\(defun\s+([^\s()]+)\s*\(([^()]*)\)", fix_defun, block)


def run_sbcl():
    text = SHEET_PLAN.read_text(encoding="utf-8")
    code = translate_pure_block(text)
    block_items, low_text_items, partial_items, conflict_items = build_fixtures()
    fixture = (
        f"(setq *block-items* {lisp_expr(block_items)})\n"
        f"(setq *low-text-items* {lisp_expr(low_text_items)})\n"
        f"(setq *partial-items* {lisp_expr(partial_items)})\n"
        f"(setq *conflict-items* {lisp_expr(conflict_items)})\n"
    )
    src = PRELUDE + "\n" + code + "\n" + SHIM + "\n" + fixture + "\n" + CHECKS
    with tempfile.TemporaryDirectory() as td:
        p = Path(td) / "sheet_plan_test.lisp"
        p.write_text(src, encoding="utf-8")
        proc = subprocess.run(
            ["sbcl", "--noinform", "--disable-debugger", "--non-interactive",
             "--load", str(p)],
            capture_output=True, text=True, timeout=50)
    if proc.returncode != 0:
        print(proc.stdout)
        print(proc.stderr)
        raise SystemExit(f"SBCL sheet-plan test failed (rc={proc.returncode})")
    return proc.stdout


def find_review(reviews, reason, handle):
    for r in reviews:
        if r.get("reason") == reason and r.get("handle") == handle:
            return r
    return None


def validate_contracts():
    validate = load_validator()
    schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
    example = json.loads(EXAMPLE.read_text(encoding="utf-8"))
    errs = validate(example, schema, "$")
    if errs:
        raise SystemExit("legacy schema example invalid: " + "; ".join(errs))

    props = schema.get("properties", {})
    for key in ("confidence", "evidence"):
        if key not in props.get("sheets", {}).get("items", {}).get("properties", {}):
            raise SystemExit(f"schema missing sheet optional field: {key}")
    if "review_items" not in props:
        raise SystemExit("schema missing review_items")

    # New detect-plan record with confidence/evidence/review_items validates.
    plan = json.loads(json.dumps(example))
    plan.update({
        "schema": "atlisp.sheet-plan.v1",
        "ok": True,
        "source": "drawing",
        "rule": example,
        "missing_frame": None,
        "learned_offsets": [],
        "sheets": [
            {
                "number": "ID-01", "name": "室内平面图", "scale": "1:50",
                "layout": "A2-ID-01", "source": "block",
                "confidence": 0.95,
                "evidence": {
                    "source": "block",
                    "handle": "A0",
                    "handles": ["A0", "A1", "A2", "A3"],
                    "number": {"value": "ID-01", "text": "ID-01", "tag": "图号",
                               "via": "attribute", "handle": "A1"},
                    "name": {"value": "室内平面图", "text": "室内平面图", "tag": "图名",
                             "via": "attribute", "handle": "A2"},
                    "scale": {"value": "1:50", "text": "1:50", "tag": "比例",
                              "via": "attribute", "handle": "A3"},
                },
                "offsets": [{"number": [10.0, 0.0]}],
            }
        ],
        "review_items": [
            {
                "path": "sheet_candidates[ID-03].name",
                "kind": "sheet",
                "handle": "D0",
                "number": "ID-03",
                "reason": "missing-name",
                "confidence": 0.65,
                "suggestion": "图框缺少图名，请补充图名属性/文字或人工复核",
                "field": "name",
                "source": "block",
                "evidence": {"source": "block", "handle": "D0", "handles": ["D0"]},
            },
            {
                "path": "sheets[ID-09].confidence",
                "kind": "sheet",
                "handle": "C1",
                "number": "ID-09",
                "reason": "low-confidence",
                "confidence": 0.59,
                "suggestion": "识别置信度较低，请复核图框图号/图名/比例",
            },
        ],
    })
    errs = validate(plan, schema, "$")
    if errs:
        raise SystemExit("new detect-plan record invalid against schema: " + "; ".join(errs))

    # Negative guards: invalid confidence and unknown review reason must fail.
    bad = json.loads(json.dumps(plan))
    bad["sheets"][0]["confidence"] = 1.5
    if not any("confidence" in e for e in validate(bad, schema, "$")):
        raise SystemExit("self-test: confidence > 1 not rejected")
    bad = json.loads(json.dumps(plan))
    bad["review_items"][0]["reason"] = "unknown-reason"
    if not any("reason" in e for e in validate(bad, schema, "$")):
        raise SystemExit("self-test: unknown review reason not rejected")

    src = SHEET_PLAN.read_text(encoding="utf-8")
    for key in ('"schema"', '"ok"', '"sheets"', '"rule"', '"source"',
                '"missing_frame"', '"learned_offsets"', '"review_items"',
                '"confidence"', '"evidence"'):
        if f'(cons {key}' not in src:
            raise SystemExit(f"legacy/required output field missing: {key}")
    for reason in ('"missing-name"', '"missing-scale"', '"duplicate-number"',
                   '"candidate-conflict"', '"low-confidence"'):
        if reason not in src:
            raise SystemExit(f"review reason missing in source: {reason}")
    for via in ('"attribute"', '"label"', '"slash"', '"bare"', '"provided"'):
        if via not in src:
            raise SystemExit(f"evidence via missing in source: {via}")
    if '"atlisp.sheet-plan.v1"' not in src:
        raise SystemExit("schema id atlisp.sheet-plan.v1 missing")
    print("  PASS legacy schema example still valid")
    print("  PASS schema optional confidence/evidence/review_items present")
    print("  PASS new detect-plan record validates against schema")
    print("  PASS negative schema guards reject bad confidence/reason")
    print("  PASS legacy detect fields and review reasons present in source")


def main():
    print("== at-layout sheet-plan offline regression ==")
    out = run_sbcl()
    print(out.rstrip())
    print("== contract / compatibility ==")
    validate_contracts()
    if "SUMMARY" not in out:
        raise SystemExit("missing SBCL summary")
    print("== PASS ==")


if __name__ == "__main__":
    main()

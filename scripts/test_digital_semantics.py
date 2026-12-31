#!/usr/bin/env python3
"""Offline regression for at-digital semantic fact derivation (DV-P0-1).

Extracts the pure AutoLISP semantics block from at-digital/extract.lsp, runs it
under SBCL through a tiny AutoLISP compatibility shim, and checks:
- rooms/doors/windows/grids derivation from synthetic primitive records;
- evidence fields (handle/layer/bbox/area/room/width/confidence/source_handles);
- conservative review_items for missing name/width/room/axis label;
- legacy atlisp.digital.v1 contract compatibility (schema example + required fields);
- schema validation of a semantics-bearing record.

Run: python3 scripts/test_digital_semantics.py
"""
from __future__ import annotations

import importlib.util
import json
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
EXTRACT = ROOT / "at-digital" / "extract.lsp"
SCHEMA = ROOT / "docs" / "schemas" / "atlisp.digital.v1.schema.json"
EXAMPLE = ROOT / "docs" / "schemas" / "examples" / "atlisp.digital.v1.json"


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
'''


def lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def lisp_val(v) -> str:
    """Emit a quoted data literal."""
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
    if isinstance(v, tuple) and len(v) == 2:
        k, val = v
        return f"({lisp_str(k)} . {lisp_val(val)})"
    raise TypeError(f"unsupported: {v!r}")


def lisp_expr(v) -> str:
    """Emit an evaluated expression for fixture records (alists as dotted pairs)."""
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


def prim_dict(typ, handle, layer, **kw):
    out = [("type", typ), ("handle", handle), ("layer", layer)]
    for k, v in kw.items():
        if v is None:
            continue
        out.append((k, v))
    return out


def build_prims():
    return [
        # room 1 with name "办公室" (numeric area text must be ignored)
        prim_dict("LWPOLYLINE", "1D0", "A-WALL",
                  bbox=[0, 0, 6000, 4000],
                  points=[[0, 0], [6000, 0], [6000, 4000], [0, 4000]],
                  closed=True, area=24000000.0),
        prim_dict("TEXT", "1D1", "A-ROOM-NAME", text="办公室", pos=[3000, 2000]),
        prim_dict("TEXT", "1D2", "A-AREA", text="24.0 m²", pos=[4000, 1000]),
        # room 2 without name -> review
        prim_dict("LWPOLYLINE", "1D3", "ROOM",
                  bbox=[10000, 0, 14000, 4000],
                  points=[[10000, 0], [14000, 0], [14000, 4000], [10000, 4000]],
                  closed=True, area=16000000.0),
        # door by block code M1021, width from block name, inside room 1
        prim_dict("INSERT", "1B1", "A-DOOR", block="M1021",
                  pos=[1000, 0], bbox=[1000, 0, 2000, 0], attributes=[]),
        # window by layer + attribute width, inside room 1
        prim_dict("INSERT", "1B2", "A-WINDOW", block="C1515",
                  pos=[4000, 0], bbox=[4000, 0, 5500, 0],
                  attributes=[("宽度", "1500")]),
        # door with layer only, no width and outside rooms -> 2 reviews
        prim_dict("INSERT", "1B3", "DOOR", block="DOOR-X",
                  pos=[20000, 0], bbox=[20000, 0, 20900, 0], attributes=[]),
        # door missing width, inside room 1
        prim_dict("INSERT", "1B4", "A-DOOR", block="DOOR-NOWIDTH",
                  pos=[500, 500], bbox=[500, 500, 1400, 500], attributes=[]),
        # unclassified block must not be invented as door/window
        prim_dict("INSERT", "1C0", "0", block="CHAIR",
                  pos=[2000, 2000], bbox=[2000, 2000, 2500, 2500], attributes=[]),
        # vertical grid with axis label "1"
        prim_dict("LINE", "1E0", "A-GRID",
                  points=[[0, -1000], [0, 5000]], bbox=[0, -1000, 0, 5000]),
        prim_dict("TEXT", "1E1", "A-GRID", text="1", pos=[-200, -1000]),
        # horizontal grid without label -> review, not invented name
        prim_dict("LINE", "1E2", "A-GRID",
                  points=[[0, 0], [6000, 0]], bbox=[0, 0, 6000, 0]),
        # non-grid line must be ignored
        prim_dict("LINE", "1F0", "0", points=[[0, 0], [6000, 0]],
                  bbox=[0, 0, 6000, 0]),
    ]


CHECKS = r'''
(setq *sem* (ad-derive-semantics *prims*))
(setq rooms (aget *sem* "rooms")
      doors (aget *sem* "doors")
      windows (aget *sem* "windows")
      grids (aget *sem* "grids")
      reviews (aget *sem* "review_items")
      counts (aget *sem* "counts"))
(check "schema" (aget *sem* "schema") "atlisp.digital.semantics.v1")
(check "counts.rooms" (aget counts "rooms") 2)
(check "counts.doors" (aget counts "doors") 3)
(check "counts.windows" (aget counts "windows") 1)
(check "counts.grids" (aget counts "grids") 2)
(check "counts.review_items" (aget counts "review_items") 5)

(setq r1 (car rooms) r2 (cadr rooms))
(check "room1 id" (aget r1 "id") "R1")
(check "room1 name from non-numeric text" (aget r1 "name") "办公室")
(check "room1 type" (aget r1 "type") "room")
(check "room1 handle" (aget r1 "handle") "1D0")
(check "room1 layer" (aget r1 "layer") "A-WALL")
(check "room1 bbox" (aget r1 "bbox") '(0 0 6000 4000))
(check-near "room1 area" (aget r1 "area") 24000000.0 1e-6)
(check "room1 source_handles" (aget r1 "source_handles") '("1D0" "1D1"))
(check-true "room1 confidence" (>= (aget r1 "confidence") 0.9))
(check "room2 id" (aget r2 "id") "R2")
(check "room2 name missing not invented" (aget r2 "name") "")
(check-true "room2 low confidence" (< (aget r2 "confidence") 0.7))
(check "room2 source_handles" (aget r2 "source_handles") '("1D3"))

(setq d1 (car doors) d2 (cadr doors))
(check "door1 handle" (aget d1 "handle") "1B1")
(check "door1 type" (aget d1 "type") "M1021")
(check "door1 layer" (aget d1 "layer") "A-DOOR")
(check-near "door1 width from block name" (aget d1 "width") 1000.0 1e-6)
(check "door1 width_source" (aget d1 "width_source") "block_name")
(check "door1 room association" (aget d1 "room") "办公室")
(check "door1 source_handles" (aget d1 "source_handles") '("1B1"))
(check-true "door1 confidence" (>= (aget d1 "confidence") 0.8))
(check "door2 unassigned room" (aget d2 "room") nil)
(check "door2 handle" (aget d2 "handle") "1B3")
(check "door2 missing width omitted" (aget d2 "width") nil)
(check "door2 source_handles" (aget d2 "source_handles") '("1B3"))
(setq d3 (nth 2 doors))
(check "door3 id" (aget d3 "id") "D3")
(check "door3 missing width omitted" (aget d3 "width") nil)
(check "door3 unassigned room inside room1" (aget d3 "room") "办公室")

(setq w1 (car windows))
(check "window1 handle" (aget w1 "handle") "1B2")
(check "window1 type" (aget w1 "type") "C1515")
(check-near "window1 width from attribute" (aget w1 "width") 1500.0 1e-6)
(check "window1 width_source" (aget w1 "width_source") "attribute")
(check "window1 room association" (aget w1 "room") "办公室")
(check-true "window1 confidence" (>= (aget w1 "confidence") 0.85))

(setq g1 (car grids) g2 (cadr grids))
(check "grid1 name" (aget g1 "name") "1")
(check "grid1 direction" (aget g1 "direction") "vertical")
(check-near "grid1 coordinate" (aget g1 "coordinate") 0.0 1e-9)
(check "grid1 handle" (aget g1 "handle") "1E0")
(check "grid1 source_handles" (aget g1 "source_handles") '("1E0" "1E1"))
(check "grid2 name missing not invented" (aget g2 "name") "")
(check "grid2 direction" (aget g2 "direction") "horizontal")
(check-true "grid2 low confidence" (< (aget g2 "confidence") 0.7))

;; review_item shape + coverage
(foreach rv reviews
  (check-true "review has path" (stringp (aget rv "path")))
  (check-true "review has kind" (stringp (aget rv "kind")))
  (check-true "review has reason" (stringp (aget rv "reason")))
  (check-true "review has handle" (stringp (aget rv "handle")))
  (check-true "review has confidence" (numberp (aget rv "confidence")))
  (check-true "review has suggestion" (stringp (aget rv "suggestion"))))
(setq reasons (mapcar (lambda (rv) (aget rv "reason")) reviews))
(check-true "review missing-name" (if (member "missing-name" reasons) t nil))
(check-true "review missing-width" (if (member "missing-width" reasons) t nil))
(check-true "review unassigned-room" (if (member "unassigned-room" reasons) t nil))
(check-true "review missing-axis-label" (if (member "missing-axis-label" reasons) t nil))

;; conservative: unknown block CHAIR and non-grid line 1F0 absent
(setq all-handles nil)
(foreach x (append rooms doors windows grids)
  (foreach h (aget x "source_handles") (setq all-handles (cons h all-handles))))
(check-true "chair block not invented" (if (member "1C0" all-handles) nil t))
(check-true "plain line not grid" (if (member "1F0" all-handles) nil t))

;; empty input yields empty collections without errors
(setq empty (ad-derive-semantics nil))
(check "empty rooms" (aget empty "rooms") nil)
(check "empty review_items" (aget empty "review_items") nil)
(check "empty counts rooms" (aget (aget empty "counts") "rooms") 0)

(format t "~%SUMMARY checks=~D failures=~D~%" *checks* (length *failures*))
(if *failures* (sb-ext:exit :code 1) (sb-ext:exit :code 0))
'''


def translate_semantics_block(text: str) -> str:
    start = text.index(";; SEMANTICS-BEGIN")
    end = text.index(";; SEMANTICS-END")
    block = text[start:end]
    block = block.replace("at-digital:", "ad-")
    import re
    def fix_defun(m):
        head, params = m.group(1), m.group(2)
        if "/" in params:
            left, right = params.split("/", 1)
            params = left.rstrip() + " &aux " + right.strip()
        return f"(defun {head} ({params})"
    return re.sub(r"\(defun\s+([^\s()]+)\s*\(([^()]*)\)", fix_defun, block)


def run_sbcl():
    text = EXTRACT.read_text(encoding="utf-8")
    code = translate_semantics_block(text)
    prims = build_prims()
    fixture = f"(setq *prims* {lisp_expr(prims)})\n"
    src = PRELUDE + "\n" + code + "\n" + SHIM + "\n" + fixture + "\n" + CHECKS
    with tempfile.TemporaryDirectory() as td:
        p = Path(td) / "sem_test.lisp"
        p.write_text(src, encoding="utf-8")
        proc = subprocess.run(
            ["sbcl", "--noinform", "--disable-debugger", "--non-interactive",
             "--load", str(p)],
            capture_output=True, text=True, timeout=50)
    if proc.returncode != 0:
        print(proc.stdout)
        print(proc.stderr)
        raise SystemExit(f"SBCL semantics test failed (rc={proc.returncode})")
    return proc.stdout


def validate_contracts():
    validate = load_validator()
    schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
    example = json.loads(EXAMPLE.read_text(encoding="utf-8"))
    errs = validate(example, schema, "$")
    if errs:
        raise SystemExit("legacy schema example invalid: " + "; ".join(errs))
    # legacy fields still present in extract.lsp ai-extract output
    src = EXTRACT.read_text(encoding="utf-8")
    for key in ('"schema"', '"generated"', '"drawing"', '"count"', '"summary"',
                '"layers"', '"blocks"', '"xrefs"', '"title"', '"dimensions"',
                '"text_stats"', '"quality"', '"entities"'):
        if f'(cons {key}' not in src:
            raise SystemExit(f"legacy ai-extract field missing: {key}")
    if '"atlisp.digital.v1"' not in src:
        raise SystemExit("schema id atlisp.digital.v1 missing")
    # new semantics record validates against updated schema
    semantics = {
        "schema": "atlisp.digital.semantics.v1",
        "rooms": [{
            "id": "R1", "name": "办公室", "type": "room", "handle": "1D0",
            "layer": "A-WALL", "bbox": [0, 0, 6000, 4000],
            "area": 24000000.0, "confidence": 0.9,
            "source_handles": ["1D0", "1D1"]}],
        "doors": [{
            "id": "D1", "name": "M1021", "type": "M1021", "handle": "1B1",
            "layer": "A-DOOR", "bbox": [1000, 0, 2000, 0],
            "width": 1000, "width_source": "block_name", "room": "办公室",
            "confidence": 0.85, "source_handles": ["1B1"]}],
        "windows": [],
        "grids": [{
            "id": "G1", "name": "1", "type": "grid", "direction": "vertical",
            "coordinate": 0, "handle": "1E0", "layer": "A-GRID",
            "bbox": [0, -1000, 0, 5000], "confidence": 0.85,
            "source_handles": ["1E0", "1E1"]}],
        "review_items": [{
            "path": "semantics.grids[1].name", "kind": "grid",
            "handle": "1E2", "reason": "missing-axis-label",
            "confidence": 0.5, "suggestion": "补充轴号"}],
        "counts": {"rooms": 1, "doors": 1, "windows": 0, "grids": 1,
                   "review_items": 1},
    }
    full = dict(example)
    full["semantics"] = semantics
    full["review_items"] = semantics["review_items"]
    errs = validate(full, schema, "$")
    if errs:
        raise SystemExit("semantics record invalid against schema: " + "; ".join(errs))
    print("  PASS legacy schema example still valid")
    print("  PASS legacy ai-extract fields present in source")
    print("  PASS semantics-bearing record validates against schema")


def main():
    print("== at-digital semantics offline regression ==")
    out = run_sbcl()
    print(out.rstrip())
    print("== contract / compatibility ==")
    validate_contracts()
    if "SUMMARY" not in out:
        raise SystemExit("missing SBCL summary")
    print("== PASS ==")


if __name__ == "__main__":
    main()

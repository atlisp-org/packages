#!/usr/bin/env python3
"""Validate docs/schemas/examples/*.json against docs/schemas/*.schema.json.
Standard-library only validator for the JSON Schema subset used by @lisp schemas.
Exit 0 = all valid; exit 1 = validation errors.
"""
import json, sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SCHEMAS = ROOT / "docs" / "schemas"
EXAMPLES = SCHEMAS / "examples"

def type_ok(v, t):
    if isinstance(t, list):
        return any(type_ok(v, x) for x in t)
    return {
        "object": isinstance(v, dict),
        "array": isinstance(v, list),
        "string": isinstance(v, str),
        "integer": isinstance(v, int) and not isinstance(v, bool),
        "number": isinstance(v, (int, float)) and not isinstance(v, bool),
        "boolean": isinstance(v, bool),
        "null": v is None,
    }.get(t, False)

def validate(v, s, path="$"):
    errs = []
    if "const" in s and v != s["const"]:
        errs.append(f"{path}: expected const {s['const']!r}, got {v!r}")
    if "enum" in s and v not in s["enum"]:
        errs.append(f"{path}: expected one of {s['enum']!r}, got {v!r}")
    if "type" in s and not type_ok(v, s["type"]):
        errs.append(f"{path}: expected type {s['type']!r}, got {type(v).__name__}")
        return errs
    if isinstance(v, dict):
        for k in s.get("required", []):
            if k not in v:
                errs.append(f"{path}: missing required property {k!r}")
        props = s.get("properties", {})
        for k, val in v.items():
            if k in props:
                errs += validate(val, props[k], f"{path}.{k}")
            elif s.get("additionalProperties") is False:
                errs.append(f"{path}: unexpected property {k!r}")
    if isinstance(v, list) and "items" in s:
        for i, item in enumerate(v):
            errs += validate(item, s["items"], f"{path}[{i}]")
    if isinstance(v, (int, float)) and not isinstance(v, bool):
        if "minimum" in s and v < s["minimum"]:
            errs.append(f"{path}: {v} < minimum {s['minimum']}")
        if "maximum" in s and v > s["maximum"]:
            errs.append(f"{path}: {v} > maximum {s['maximum']}")
    return errs

def main():
    if not SCHEMAS.is_dir():
        print("缺少 docs/schemas", file=sys.stderr); return 1
    schemas = {}
    for p in sorted(SCHEMAS.glob("*.schema.json")):
        try:
            schemas[p.name[:-len(".schema.json")]] = json.loads(p.read_text(encoding="utf-8"))
        except Exception as e:
            print(f"FAIL schema {p.name}: {e}"); return 1
    fails = []
    examples = sorted(EXAMPLES.glob("*.json")) if EXAMPLES.is_dir() else []
    for p in examples:
        name = p.stem
        if name not in schemas:
            fails.append(f"{p.name}: no matching schema"); continue
        try:
            data = json.loads(p.read_text(encoding="utf-8"))
        except Exception as e:
            fails.append(f"{p.name}: invalid JSON: {e}"); continue
        errs = validate(data, schemas[name], "$")
        if errs:
            fails += [f"{p.name}: {e}" for e in errs]
    if fails:
        print("SCHEMA VALIDATION FAILED:", file=sys.stderr)
        for f in fails: print(" -", f, file=sys.stderr)
        return 1
    print(f"OK: {len(schemas)} schemas, {len(examples)} examples validated")
    return 0

if __name__ == "__main__":
    raise SystemExit(main())

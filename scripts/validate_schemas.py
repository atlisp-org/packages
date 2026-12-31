#!/usr/bin/env python3
"""Validate docs/schemas/examples/*.json against docs/schemas/*.schema.json.
Standard-library only validator for the JSON Schema subset used by @lisp schemas.
Project-manifest examples additionally verify canonical model/sheet hashes, entity
handles and file SHA256 so tampering is detected offline.

Exit 0 = all valid; exit 1 = validation errors.
Usage:
  python3 scripts/validate_schemas.py
  python3 scripts/validate_schemas.py --self-test
  python3 scripts/validate_schemas.py --manifest path/to/atlisp.project-manifest.v1.json
"""
import argparse
import hashlib
import json
import re
import shutil
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SCHEMAS = ROOT / "docs" / "schemas"
EXAMPLES = SCHEMAS / "examples"
MANIFEST_SCHEMA = "atlisp.project-manifest.v1"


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
    if isinstance(v, str):
        if "minLength" in s and len(v) < s["minLength"]:
            errs.append(f"{path}: string length {len(v)} < minLength {s['minLength']}")
        if "maxLength" in s and len(v) > s["maxLength"]:
            errs.append(f"{path}: string length {len(v)} > maxLength {s['maxLength']}")
        if "pattern" in s:
            try:
                if re.search(s["pattern"], v) is None:
                    errs.append(f"{path}: string {v!r} does not match pattern {s['pattern']!r}")
            except re.error as e:
                errs.append(f"{path}: invalid schema pattern {s['pattern']!r}: {e}")
    if isinstance(v, dict):
        for k in s.get("required", []):
            if k not in v:
                errs.append(f"{path}: missing required property {k!r}")
        if "minProperties" in s and len(v) < s["minProperties"]:
            errs.append(f"{path}: object has {len(v)} properties < minProperties {s['minProperties']}")
        props = s.get("properties", {})
        for k, val in v.items():
            if k in props:
                errs += validate(val, props[k], f"{path}.{k}")
            elif s.get("additionalProperties") is False:
                errs.append(f"{path}: unexpected property {k!r}")
    if isinstance(v, list):
        if "minItems" in s and len(v) < s["minItems"]:
            errs.append(f"{path}: array has {len(v)} items < minItems {s['minItems']}")
        if "maxItems" in s and len(v) > s["maxItems"]:
            errs.append(f"{path}: array has {len(v)} items > maxItems {s['maxItems']}")
        if s.get("uniqueItems"):
            seen = {}
            for i, item in enumerate(v):
                key = json.dumps(item, sort_keys=True, ensure_ascii=False, separators=(",", ":"))
                if key in seen:
                    errs.append(f"{path}[{i}]: duplicate item (same as {path}[{seen[key]}])")
                else:
                    seen[key] = i
        if "items" in s:
            for i, item in enumerate(v):
                errs += validate(item, s["items"], f"{path}[{i}]")
    if isinstance(v, (int, float)) and not isinstance(v, bool):
        if "minimum" in s and v < s["minimum"]:
            errs.append(f"{path}: {v} < minimum {s['minimum']}")
        if "maximum" in s and v > s["maximum"]:
            errs.append(f"{path}: {v} > maximum {s['maximum']}")
    return errs


def canonical_json(obj):
    """Canonical JSON bytes used for all manifest hashes."""
    return json.dumps(obj, sort_keys=True, ensure_ascii=False, separators=(",", ":")).encode("utf-8")


def sha256_canonical(obj):
    return hashlib.sha256(canonical_json(obj)).hexdigest()


def _resolve_under(base_dir, rel_path, label, errs):
    if not isinstance(rel_path, str) or not rel_path:
        errs.append(f"{label}: path must be a non-empty string")
        return None
    if Path(rel_path).is_absolute():
        errs.append(f"{label}: path must be relative to manifest directory, got {rel_path!r}")
        return None
    base = Path(base_dir).resolve()
    target = (base / rel_path).resolve()
    try:
        target.relative_to(base)
    except ValueError:
        errs.append(f"{label}: path escapes manifest directory: {rel_path!r}")
        return None
    return target


def _load_json(path, label, errs):
    try:
        return json.loads(Path(path).read_text(encoding="utf-8"))
    except FileNotFoundError:
        errs.append(f"{label}: file not found: {path}")
    except Exception as e:
        errs.append(f"{label}: invalid JSON in {path}: {e}")
    return None


def verify_manifest(manifest, base_dir):
    """Verify a project-manifest against files under base_dir.

    Checks:
      - every files[] entry exists with declared size + SHA256;
      - model.model_hash and top-level model_hash equal SHA256(canonical_json(project_model));
      - each sheet content_hash equals SHA256(canonical_json(sheet from sheet-graph));
      - titleblock_hash (if present) matches the sheet titleblock;
      - entity handles/types/layers are bound and match sheet-graph entities;
      - sheet_graph.project_model_ref.model_hash matches the manifest model hash.
    """
    errs = []
    if not isinstance(manifest, dict):
        return ["$: manifest must be an object"]
    base_dir = Path(base_dir)

    for i, f in enumerate(manifest.get("files", []) or []):
        label = f"$.files[{i}]"
        if not isinstance(f, dict):
            errs.append(f"{label}: expected object")
            continue
        rel = f.get("path")
        target = _resolve_under(base_dir, rel, f"{label}.path", errs)
        if target is None:
            continue
        if not target.is_file():
            errs.append(f"{label}.path: file not found: {rel}")
            continue
        data = target.read_bytes()
        if f.get("size") != len(data):
            errs.append(
                f"{label}.size: tamper/mismatch for {rel}: declared {f.get('size')} != actual {len(data)}"
            )
        actual_sha = hashlib.sha256(data).hexdigest()
        if f.get("sha256") != actual_sha:
            errs.append(
                f"{label}.sha256: tamper/mismatch for {rel}: declared {f.get('sha256')} != actual {actual_sha}"
            )

    model_actual = None
    model = manifest.get("model")
    if isinstance(model, dict):
        rel = model.get("path")
        target = _resolve_under(base_dir, rel, "$.model.path", errs)
        if target is not None:
            spec = _load_json(target, "$.model.path", errs)
            if isinstance(spec, dict):
                if spec.get("schema") != "atlisp.design-spec.v2":
                    errs.append(f"$.model.path: expected schema 'atlisp.design-spec.v2', got {spec.get('schema')!r}")
                pm = spec.get("project_model")
                if not isinstance(pm, dict):
                    errs.append("$.model.path: missing project_model object")
                else:
                    model_actual = sha256_canonical(pm)
                    if model.get("id") != pm.get("id"):
                        errs.append(
                            f"$.model.id: declared {model.get('id')!r} != project_model.id {pm.get('id')!r}"
                        )
                    if model.get("model_hash") != model_actual:
                        errs.append(
                            f"$.model.model_hash: tamper/mismatch: declared {model.get('model_hash')} != actual {model_actual}"
                        )
            if not errs and not isinstance(spec, dict):
                pass
    if model_actual is not None and manifest.get("model_hash") != model_actual:
        errs.append(
            f"$.model_hash: tamper/mismatch: declared {manifest.get('model_hash')} != actual {model_actual}"
        )

    graph_rel = None
    graph = None
    graph_sheets = {}
    if isinstance(manifest.get("sheet_graph"), dict):
        graph_rel = manifest["sheet_graph"].get("path")
        gtarget = _resolve_under(base_dir, graph_rel, "$.sheet_graph.path", errs)
        if gtarget is not None:
            graph = _load_json(gtarget, "$.sheet_graph.path", errs)
            if isinstance(graph, dict):
                if graph.get("schema") != "atlisp.sheet-graph.v1":
                    errs.append(
                        f"$.sheet_graph.path: expected schema 'atlisp.sheet-graph.v1', got {graph.get('schema')!r}"
                    )
                for idx, gs in enumerate(graph.get("sheets", []) or []):
                    if isinstance(gs, dict) and isinstance(gs.get("id"), str):
                        if gs["id"] in graph_sheets:
                            errs.append(f"$.sheet_graph.path.sheets[{idx}].id: duplicate sheet id {gs['id']!r}")
                        graph_sheets[gs["id"]] = gs
                ref = graph.get("project_model_ref")
                if isinstance(ref, dict) and model_actual is not None:
                    if ref.get("model_hash") != model_actual:
                        errs.append(
                            f"$.sheet_graph.path.project_model_ref.model_hash: tamper/mismatch: "
                            f"declared {ref.get('model_hash')} != actual {model_actual}"
                        )
                    if isinstance(model, dict) and ref.get("project_id") != model.get("id"):
                        errs.append(
                            f"$.sheet_graph.path.project_model_ref.project_id: "
                            f"declared {ref.get('project_id')!r} != model.id {model.get('id')!r}"
                        )

    graph_cache = {}
    for i, ms in enumerate(manifest.get("sheets", []) or []):
        label = f"$.sheets[{i}]"
        if not isinstance(ms, dict):
            errs.append(f"{label}: expected object")
            continue
        sheet_id = ms.get("sheet_id")
        rel = ms.get("path") or graph_rel
        target = _resolve_under(base_dir, rel, f"{label}.path", errs)
        if target is None:
            continue
        if target not in graph_cache:
            graph_cache[target] = _load_json(target, f"{label}.path", errs)
        doc = graph_cache[target]
        if not isinstance(doc, dict):
            continue
        sheet = None
        if doc is graph:
            sheet = graph_sheets.get(sheet_id)
        else:
            for gs in doc.get("sheets", []) or []:
                if isinstance(gs, dict) and gs.get("id") == sheet_id:
                    sheet = gs
                    break
        if sheet is None:
            errs.append(f"{label}.sheet_id: sheet {sheet_id!r} not found in {rel}")
            continue
        actual_hash = sha256_canonical(sheet)
        if ms.get("content_hash") != actual_hash:
            errs.append(
                f"{label}.content_hash: tamper/mismatch for sheet {sheet_id!r}: "
                f"declared {ms.get('content_hash')} != actual {actual_hash}"
            )
        if "titleblock_hash" in ms and isinstance(sheet.get("titleblock"), dict):
            tb_hash = sha256_canonical(sheet["titleblock"])
            if ms.get("titleblock_hash") != tb_hash:
                errs.append(
                    f"{label}.titleblock_hash: tamper/mismatch for sheet {sheet_id!r}: "
                    f"declared {ms.get('titleblock_hash')} != actual {tb_hash}"
                )
        for field in ("number", "name", "kind"):
            if field in ms and sheet.get(field) != ms.get(field):
                errs.append(
                    f"{label}.{field}: declared {ms.get(field)!r} != sheet-graph {sheet.get(field)!r}"
                )
        g_entities = {}
        for ge in sheet.get("entities", []) or []:
            if isinstance(ge, dict) and isinstance(ge.get("handle"), str):
                h = ge["handle"].upper()
                if h in g_entities:
                    errs.append(f"{label}.entities: duplicate handle {ge['handle']!r} in sheet-graph")
                g_entities[h] = ge
        m_entities = {}
        for j, me in enumerate(ms.get("entities", []) or []):
            if not isinstance(me, dict) or not isinstance(me.get("handle"), str):
                errs.append(f"{label}.entities[{j}]: missing handle")
                continue
            h = me["handle"].upper()
            if h in m_entities:
                errs.append(f"{label}.entities[{j}].handle: duplicate handle {me['handle']!r}")
            m_entities[h] = me
            ge = g_entities.get(h)
            if ge is None:
                errs.append(
                    f"{label}.entities[{j}].handle: handle {me['handle']!r} not bound to sheet {sheet_id!r}"
                )
                continue
            if me.get("type") != ge.get("type"):
                errs.append(
                    f"{label}.entities[{j}].type: declared {me.get('type')!r} != sheet-graph {ge.get('type')!r}"
                )
            if "layer" in me and me.get("layer") != ge.get("layer"):
                errs.append(
                    f"{label}.entities[{j}].layer: declared {me.get('layer')!r} != sheet-graph {ge.get('layer')!r}"
                )
        missing = sorted(set(g_entities) - set(m_entities))
        if missing:
            errs.append(
                f"{label}.entities: missing handles present in sheet-graph: {', '.join(missing)}"
            )
    return errs


def _run_examples(schemas):
    fails = []
    manifest_checked = 0
    examples = sorted(EXAMPLES.glob("*.json")) if EXAMPLES.is_dir() else []
    for p in examples:
        name = p.stem
        if name not in schemas:
            fails.append(f"{p.name}: no matching schema")
            continue
        try:
            data = json.loads(p.read_text(encoding="utf-8"))
        except Exception as e:
            fails.append(f"{p.name}: invalid JSON: {e}")
            continue
        errs = validate(data, schemas[name], "$")
        if name == MANIFEST_SCHEMA:
            manifest_checked += 1
            errs += verify_manifest(data, p.parent)
        if errs:
            fails += [f"{p.name}: {e}" for e in errs]
    return fails, len(examples), manifest_checked


def _self_test(schemas):
    """Regression guards: missing fields are locatable; manifest tampering is rejected."""
    fails = []
    if MANIFEST_SCHEMA not in schemas:
        return ["self-test: missing project-manifest schema"]
    example = EXAMPLES / "atlisp.project-manifest.v1.json"
    if not example.is_file():
        return ["self-test: missing project-manifest example"]

    # 1) Missing required nested field must report an exact JSON path.
    bad_spec = json.loads((EXAMPLES / "atlisp.design-spec.v2.json").read_text(encoding="utf-8"))
    del bad_spec["project_model"]["spaces"][0]["name"]
    errs = validate(bad_spec, schemas["atlisp.design-spec.v2"], "$")
    want = "$.project_model.spaces[0]: missing required property 'name'"
    if want not in errs:
        fails.append(f"self-test missing-field locator failed; expected {want!r}, got {errs[:3]!r}")

    bad_graph = json.loads((EXAMPLES / "atlisp.sheet-graph.v1.json").read_text(encoding="utf-8"))
    del bad_graph["sheets"][0]["frame"]["handle"]
    errs = validate(bad_graph, schemas["atlisp.sheet-graph.v1"], "$")
    want2 = "$.sheets[0].frame: missing required property 'handle'"
    if want2 not in errs:
        fails.append(f"self-test missing-field locator failed; expected {want2!r}, got {errs[:3]!r}")
    bad_graph_handle = json.loads((EXAMPLES / "atlisp.sheet-graph.v1.json").read_text(encoding="utf-8"))
    bad_graph_handle["sheets"][0]["entities"][0]["handle"] = "NOT-A-HANDLE"
    errs = validate(bad_graph_handle, schemas["atlisp.sheet-graph.v1"], "$")
    if not any("$.sheets[0].entities[0].handle" in e for e in errs):
        fails.append("self-test handle pattern locator failed")

    # 2) Tamper tests on a temporary copy of manifest fixtures.
    with tempfile.TemporaryDirectory(prefix="atlisp-schema-selftest-") as td:
        tmp = Path(td) / "examples"
        shutil.copytree(EXAMPLES, tmp)
        man_path = tmp / "atlisp.project-manifest.v1.json"
        man = json.loads(man_path.read_text(encoding="utf-8"))

        # 2a) Declared sheet content_hash tampered in manifest.
        t = json.loads(json.dumps(man))
        t["sheets"][0]["content_hash"] = ("0" if t["sheets"][0]["content_hash"][0] != "0" else "1") + t["sheets"][0]["content_hash"][1:]
        errs = verify_manifest(t, tmp)
        if not any("$.sheets[0].content_hash" in e for e in errs):
            fails.append(f"self-test sheet content_hash tamper not detected: {errs[:3]!r}")

        # 2b) Partial entity handle binding tampered in manifest.
        t = json.loads(json.dumps(man))
        t["sheets"][0]["entities"][0]["handle"] = "FFFFFF"
        errs = verify_manifest(t, tmp)
        if not any("$.sheets[0].entities[0].handle" in e for e in errs):
            fails.append(f"self-test entity handle tamper not detected: {errs[:3]!r}")

        # 2c) Drawing fixture file byte tampered.
        fixture = tmp / "fixtures" / "office-suite.dxf"
        fixture.write_bytes(fixture.read_bytes() + b"\n")
        errs = verify_manifest(man, tmp)
        if not any("$.files[2].sha256" in e for e in errs):
            fails.append(f"self-test file SHA256 tamper not detected: {errs[:3]!r}")
        fixture.write_bytes(fixture.read_bytes()[:-1])

        # 2d) Sheet-graph sheet content tampered (content_hash + file sha must fail).
        gpath = tmp / "atlisp.sheet-graph.v1.json"
        graph = json.loads(gpath.read_text(encoding="utf-8"))
        graph["sheets"][0]["name"] = "封面-被篡改"
        gpath.write_text(json.dumps(graph, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
        errs = verify_manifest(man, tmp)
        if not any("content_hash" in e for e in errs) or not any("$.files[1].sha256" in e for e in errs):
            fails.append(f"self-test sheet-graph content tamper not detected: {errs[:4]!r}")

        # 2e) project_model tampered.
        spath = tmp / "atlisp.design-spec.v2.json"
        spec = json.loads(spath.read_text(encoding="utf-8"))
        spec["project_model"]["name"] = "被篡改项目"
        spath.write_text(json.dumps(spec, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
        errs = verify_manifest(man, tmp)
        if not any("$.model.model_hash" in e for e in errs) or not any("$.files[0].sha256" in e for e in errs):
            fails.append(f"self-test project_model tamper not detected: {errs[:4]!r}")

    return fails


def main(argv=None):
    ap = argparse.ArgumentParser(description="Validate @lisp schema examples and project manifests")
    ap.add_argument("--self-test", action="store_true", help="run missing-field and manifest tamper regression guards")
    ap.add_argument("--manifest", help="validate a standalone project-manifest file (schema + hash verification)")
    args = ap.parse_args(argv)

    if not SCHEMAS.is_dir():
        print("缺少 docs/schemas", file=sys.stderr)
        return 1
    schemas = {}
    for p in sorted(SCHEMAS.glob("*.schema.json")):
        try:
            schemas[p.name[:-len(".schema.json")]] = json.loads(p.read_text(encoding="utf-8"))
        except Exception as e:
            print(f"FAIL schema {p.name}: {e}")
            return 1

    if args.manifest:
        p = Path(args.manifest).resolve()
        if MANIFEST_SCHEMA not in schemas:
            print(f"FAIL: missing schema {MANIFEST_SCHEMA}", file=sys.stderr)
            return 1
        try:
            data = json.loads(p.read_text(encoding="utf-8"))
        except Exception as e:
            print(f"FAIL {p}: invalid JSON: {e}", file=sys.stderr)
            return 1
        errs = validate(data, schemas[MANIFEST_SCHEMA], "$") + verify_manifest(data, p.parent)
        if errs:
            print("MANIFEST VALIDATION FAILED:", file=sys.stderr)
            for e in errs:
                print(" -", e, file=sys.stderr)
            return 1
        print(f"OK: manifest {p.name} validated (model/sheet/entity/file hashes verified)")
        return 0

    fails, n_examples, manifest_checked = _run_examples(schemas)
    if args.self_test:
        fails += [f"self-test: {e}" for e in _self_test(schemas)]
    if fails:
        print("SCHEMA VALIDATION FAILED:", file=sys.stderr)
        for f in fails:
            print(" -", f, file=sys.stderr)
        return 1
    suffix = f" (manifests verified: {manifest_checked})" if manifest_checked else ""
    if args.self_test:
        suffix += " [self-test OK]"
    print(f"OK: {len(schemas)} schemas, {n_examples} examples validated{suffix}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

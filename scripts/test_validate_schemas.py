#!/usr/bin/env python3
"""Unit tests for schema validation + project-manifest tamper detection."""
import copy
import importlib.util
import json
import shutil
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SCHEMAS = ROOT / "docs" / "schemas"
EXAMPLES = SCHEMAS / "examples"

spec = importlib.util.spec_from_file_location("validate_schemas", ROOT / "scripts" / "validate_schemas.py")
vs = importlib.util.module_from_spec(spec)
spec.loader.exec_module(vs)


def load_schema(name):
    return json.loads((SCHEMAS / f"{name}.schema.json").read_text(encoding="utf-8"))


class ValidateSchemasTest(unittest.TestCase):
    def test_new_contracts_exist_and_validate(self):
        for name in ("atlisp.design-spec.v2", "atlisp.sheet-graph.v1", "atlisp.project-manifest.v1"):
            self.assertTrue((SCHEMAS / f"{name}.schema.json").is_file(), name)
            self.assertTrue((EXAMPLES / f"{name}.json").is_file(), name)
        self.assertEqual(vs.main([]), 0)

    def test_sheet_kinds_cover_required_samples(self):
        graph = json.loads((EXAMPLES / "atlisp.sheet-graph.v1.json").read_text(encoding="utf-8"))
        kinds = {s["kind"] for s in graph["sheets"]}
        for required in ("cover", "catalog", "plan", "elevation", "section", "schedule"):
            self.assertIn(required, kinds)
        for sheet in graph["sheets"]:
            self.assertIn("titleblock", sheet)
            self.assertIn("frame", sheet)
            self.assertTrue(sheet["frame"]["handle"])

    def test_missing_field_is_locatable(self):
        data = json.loads((EXAMPLES / "atlisp.design-spec.v2.json").read_text(encoding="utf-8"))
        del data["project_model"]["spaces"][0]["name"]
        errs = vs.validate(data, load_schema("atlisp.design-spec.v2"), "$")
        self.assertIn("$.project_model.spaces[0]: missing required property 'name'", errs)

    def test_manifest_valid(self):
        manifest = json.loads((EXAMPLES / "atlisp.project-manifest.v1.json").read_text(encoding="utf-8"))
        self.assertEqual(vs.verify_manifest(manifest, EXAMPLES), [])

    def test_manifest_detects_tampering(self):
        with tempfile.TemporaryDirectory(prefix="atlisp-schema-test-") as td:
            tmp = Path(td) / "examples"
            shutil.copytree(EXAMPLES, tmp)
            manifest = json.loads((tmp / "atlisp.project-manifest.v1.json").read_text(encoding="utf-8"))

            bad = copy.deepcopy(manifest)
            bad["model_hash"] = "0" * 64
            self.assertTrue(any("$.model_hash" in e for e in vs.verify_manifest(bad, tmp)))

            bad = copy.deepcopy(manifest)
            bad["sheets"][0]["content_hash"] = "f" * 64
            self.assertTrue(any("$.sheets[0].content_hash" in e for e in vs.verify_manifest(bad, tmp)))

            bad = copy.deepcopy(manifest)
            bad["sheets"][0]["entities"][0]["handle"] = "FFFFFF"
            self.assertTrue(any("entities[0].handle" in e for e in vs.verify_manifest(bad, tmp)))

            drawing = tmp / "fixtures" / "office-suite.dxf"
            drawing.write_bytes(drawing.read_bytes() + b"tamper\n")
            errs = vs.verify_manifest(manifest, tmp)
            self.assertTrue(any("$.files[2].sha256" in e for e in errs))

    def test_self_test_guards(self):
        self.assertEqual(vs._self_test({n: load_schema(n) for n in (
            "atlisp.design-spec.v2", "atlisp.sheet-graph.v1", "atlisp.project-manifest.v1")}), [])


if __name__ == "__main__":
    unittest.main()

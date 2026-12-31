#!/usr/bin/env python3
"""Unit tests for PDF → PNG delivery rendering (EQ-P2-2)."""
import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SCRIPT = ROOT / "scripts" / "render_pdf_pages.py"
FIXTURE = ROOT / "tests" / "fixtures" / "pdf" / "render-fixture.pdf"
PNG_SIGNATURE = b"\x89PNG\r\n\x1a\n"

spec = importlib.util.spec_from_file_location("render_pdf_pages", SCRIPT)
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)


def make_pdf(pages):
    """Build a minimal valid PDF with solid-color pages of given point sizes."""
    objs = []

    def add(body):
        objs.append(body)
        return len(objs)

    catalog = add(None)
    pages_obj = add(None)
    page_ids = []
    for w, h in pages:
        content = f"0.2 0.4 0.8 rg 10 10 {w - 20} {h - 20} re f\n".encode()
        cid = add(b"<< /Length %d >>\nstream\n" % len(content)
                  + content + b"endstream")
        pid = add((f"<< /Type /Page /Parent {pages_obj} 0 R "
                   f"/MediaBox [0 0 {w} {h}] /Contents {cid} 0 R >>").encode())
        page_ids.append(pid)
    objs[catalog - 1] = (
        f"<< /Type /Catalog /Pages {pages_obj} 0 R >>").encode()
    kids_str = " ".join(f"{p} 0 R" for p in page_ids)
    objs[pages_obj - 1] = (
        f"<< /Type /Pages /Kids [{kids_str}] /Count {len(page_ids)} >>").encode()
    out = bytearray(b"%PDF-1.4\n")
    offsets = [0]
    for i, body in enumerate(objs, 1):
        offsets.append(len(out))
        out += f"{i} 0 obj\n".encode() + body + b"\nendobj\n"
    xref = len(out)
    out += f"xref\n0 {len(objs) + 1}\n".encode()
    out += b"0000000000 65535 f \n"
    for off in offsets[1:]:
        out += f"{off:010d} 00000 n \n".encode()
    out += (f"trailer\n<< /Size {len(objs) + 1} /Root {catalog} 0 R >>\n"
            f"startxref\n{xref}\n%%EOF\n").encode()
    return bytes(out)


class RenderPdfPagesTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = Path(self.tmp.name)

    def tearDown(self):
        self.tmp.cleanup()

    def _available(self):
        return mod.available_backends()

    def test_fixture_pages_and_dimensions(self):
        backends = self._available()
        self.assertTrue(backends, "no PDF render backend installed")
        for backend in backends:
            with self.subTest(backend=backend):
                out = self.dir / f"out-{backend}"
                res = mod.render_pdf(FIXTURE, out, backend=backend)
                self.assertEqual(res["status"], "ok")
                self.assertEqual(res["backend"], backend)
                self.assertEqual(res["page_count"], 2)
                self.assertEqual(res["rendered_count"], 2)
                dims = [(p["page"], p["width"], p["height"]) for p in res["pages"]]
                self.assertEqual(dims, [(1, 200, 100), (2, 120, 60)])
                for item in res["pages"]:
                    data = Path(item["path"]).read_bytes()
                    self.assertTrue(data.startswith(PNG_SIGNATURE))
                    self.assertEqual(len(data), item["size_bytes"])
                    self.assertEqual(Path(item["path"]).name,
                                     f"render-fixture-p{item['page']:04d}.png")

    def test_scale_and_dpi_dimensions(self):
        backend = self._available()[0]
        res = mod.render_pdf(FIXTURE, self.dir / "scale2", pages=[1],
                             scale=2, backend=backend)
        self.assertEqual((res["pages"][0]["width"], res["pages"][0]["height"]),
                         (400, 200))
        res = mod.render_pdf(FIXTURE, self.dir / "dpi144", pages="2",
                             scale=None, dpi=144, backend=backend)
        self.assertEqual((res["pages"][0]["width"], res["pages"][0]["height"]),
                         (240, 120))
        self.assertEqual(res["dpi"], 144)
        self.assertEqual(res["selector"], [2])

    def test_default_output_dir_and_naming(self):
        backend = self._available()[0]
        pdf = self.dir / "sample.pdf"
        pdf.write_bytes(make_pdf([(90, 40)]))
        res = mod.render_pdf(pdf, backend=backend)
        expected_dir = self.dir / "sample_pages"
        self.assertEqual(Path(res["output_dir"]), expected_dir)
        self.assertTrue((expected_dir / "sample-p0001.png").is_file())
        self.assertEqual((res["pages"][0]["width"], res["pages"][0]["height"]),
                         (90, 40))

    def test_page_selection(self):
        self.assertEqual(mod.parse_pages(None, 5), [1, 2, 3, 4, 5])
        self.assertEqual(mod.parse_pages("all", 3), [1, 2, 3])
        self.assertEqual(mod.parse_pages("1,3-5", 5), [1, 3, 4, 5])
        self.assertEqual(mod.parse_pages("2,1,2", 3), [2, 1])
        self.assertEqual(mod.parse_pages([3, 1], 3), [3, 1])
        for bad in ("0", "3-2", "a", "1,,2", "1-", "", 123):
            with self.subTest(bad=bad):
                with self.assertRaises(mod.RenderError) as ctx:
                    mod.parse_pages(bad, 3)
                self.assertIn(ctx.exception.code, ("BAD_PAGES", "PAGE_OUT_OF_RANGE"))
        with self.assertRaises(mod.RenderError) as ctx:
            mod.parse_pages("4", 3)
        self.assertEqual(ctx.exception.code, "PAGE_OUT_OF_RANGE")
        with self.assertRaises(mod.RenderError) as ctx:
            mod.parse_pages("1-4", 3)
        self.assertEqual(ctx.exception.code, "PAGE_OUT_OF_RANGE")
        with self.assertRaises(mod.RenderError) as ctx:
            mod.parse_pages([1], 0)
        self.assertEqual(ctx.exception.code, "CORRUPT_PDF")
        with self.assertRaises(mod.RenderError) as ctx:
            mod.parse_pages(["1"], 3)
        self.assertEqual(ctx.exception.code, "BAD_PAGES")

    def test_invalid_scale_and_arguments(self):
        backend = self._available()[0]
        cases = [
            (dict(scale=0), "BAD_ARGUMENT"),
            (dict(scale=-1), "BAD_ARGUMENT"),
            (dict(scale=float("nan")), "BAD_ARGUMENT"),
            (dict(scale=float("inf")), "BAD_ARGUMENT"),
            (dict(scale=100), "BAD_ARGUMENT"),
            (dict(scale=1, dpi=96), "BAD_ARGUMENT"),
            (dict(scale=None, dpi=0), "BAD_ARGUMENT"),
            (dict(backend="bogus"), "BAD_ARGUMENT"),
        ]
        for kwargs, code in cases:
            with self.subTest(kwargs=kwargs):
                opts = {"backend": backend}
                opts.update(kwargs)
                with self.assertRaises(mod.RenderError) as ctx:
                    mod.render_pdf(FIXTURE, self.dir / "bad", **opts)
                self.assertEqual(ctx.exception.code, code)

    def test_missing_and_empty_and_corrupt_inputs(self):
        backend = self._available()[0]
        with self.assertRaises(mod.RenderError) as ctx:
            mod.render_pdf(self.dir / "nope.pdf", backend=backend)
        self.assertEqual(ctx.exception.code, "FILE_NOT_FOUND")

        empty = self.dir / "empty.pdf"
        empty.write_bytes(b"")
        with self.assertRaises(mod.RenderError) as ctx:
            mod.render_pdf(empty, backend=backend)
        self.assertEqual(ctx.exception.code, "EMPTY_FILE")

        notpdf = self.dir / "not.pdf"
        notpdf.write_bytes(b"hello world")
        with self.assertRaises(mod.RenderError) as ctx:
            mod.render_pdf(notpdf, backend=backend)
        self.assertEqual(ctx.exception.code, "CORRUPT_PDF")

        truncated = self.dir / "broken.pdf"
        truncated.write_bytes(b"%PDF-1.4\n1 0 obj\n<< /Type /Catalog >>\n")
        with self.assertRaises(mod.RenderError) as ctx:
            mod.render_pdf(truncated, backend=backend)
        self.assertEqual(ctx.exception.code, "CORRUPT_PDF")

        with self.assertRaises(mod.RenderError) as ctx:
            mod.render_pdf(self.dir, backend=backend)
        self.assertEqual(ctx.exception.code, "NOT_A_FILE")

    def test_bad_output_dir(self):
        backend = self._available()[0]
        blocker = self.dir / "blocker"
        blocker.write_text("x", encoding="utf-8")
        with self.assertRaises(mod.RenderError) as ctx:
            mod.render_pdf(FIXTURE, blocker, backend=backend)
        self.assertEqual(ctx.exception.code, "BAD_OUTPUT_DIR")

    def test_missing_dependency_is_structured(self):
        old_find_spec = mod._find_spec
        try:
            mod._find_spec = lambda name: None
            with self.assertRaises(mod.RenderError) as ctx:
                mod.render_pdf(FIXTURE, self.dir / "nodep")
            self.assertEqual(ctx.exception.code, "MISSING_DEPENDENCY")
            payload = ctx.exception.as_dict()
            self.assertEqual(payload["status"], "error")
            self.assertIn("pypdfium2", payload["error"]["message"])
            self.assertIn("PyMuPDF", payload["error"]["message"])
            # explicit backend also reports missing dependency
            with self.assertRaises(mod.RenderError) as ctx2:
                mod.render_pdf(FIXTURE, self.dir / "nodep2", backend="fitz")
            self.assertEqual(ctx2.exception.code, "MISSING_DEPENDENCY")
            self.assertIn("fitz", ctx2.exception.details.get("missing", []))
        finally:
            mod._find_spec = old_find_spec

    def test_partial_failure_cleans_created_files(self):
        backend = self._available()[0]
        out = self.dir / "partial"
        calls = {"n": 0}
        attr = "_render_pypdfium2" if backend == "pypdfium2" else "_render_fitz"
        original = getattr(mod, attr)

        def flaky(pdf_path, out_path, page_no, scale):
            calls["n"] += 1
            if calls["n"] == 2:
                raise RuntimeError("boom")
            return original(pdf_path, out_path, page_no, scale)

        setattr(mod, attr, flaky)
        try:
            with self.assertRaises(mod.RenderError) as ctx:
                mod.render_pdf(FIXTURE, out, backend=backend)
            self.assertEqual(ctx.exception.code, "RENDER_FAILED")
            self.assertEqual(list(out.glob("*.png")), [])
        finally:
            setattr(mod, attr, original)

    def test_cli_json_success_and_error(self):
        backend = self._available()[0]
        out = self.dir / "cli"
        proc = subprocess.run(
            [sys.executable, str(SCRIPT), str(FIXTURE), "--out-dir", str(out),
             "--pages", "2", "--backend", backend, "--json"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=30)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        payload = json.loads(proc.stdout)
        self.assertEqual(payload["status"], "ok")
        self.assertEqual(payload["rendered_count"], 1)
        self.assertEqual((payload["pages"][0]["width"],
                          payload["pages"][0]["height"]), (120, 60))

        bad = self.dir / "bad.pdf"
        bad.write_bytes(b"")
        proc = subprocess.run(
            [sys.executable, str(SCRIPT), str(bad), "--json"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=30)
        self.assertEqual(proc.returncode, 1)
        payload = json.loads(proc.stdout)
        self.assertEqual(payload["status"], "error")
        self.assertEqual(payload["error"]["code"], "EMPTY_FILE")

        proc = subprocess.run(
            [sys.executable, str(SCRIPT), str(FIXTURE), "--out-dir", str(self.dir / "h")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=30)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("OK backend=", proc.stdout)


if __name__ == "__main__":
    unittest.main()

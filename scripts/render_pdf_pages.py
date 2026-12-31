#!/usr/bin/env python3
"""Render PDF pages to PNG for delivery visual inspection (EQ-P2-2).

Backend preference: pypdfium2 (with Pillow), then PyMuPDF (fitz).
Pillow alone cannot rasterize PDF; missing dependencies return a structured
error instead of crashing with an ImportError traceback.

Usage:
  python3 scripts/render_pdf_pages.py input.pdf --out-dir /tmp/pages
  python3 scripts/render_pdf_pages.py input.pdf --pages 1,3-5 --scale 2
  python3 scripts/render_pdf_pages.py input.pdf --dpi 150 --json

Scale is relative to 72 dpi (1.0 => 72 dpi). --dpi is an alternative to --scale.
Page numbers are 1-based; default renders all pages. Output files are named
``<pdf-stem>-p0001.png``.
"""
from __future__ import annotations

import argparse
import importlib.util
import json
import math
import os
import sys
from pathlib import Path

MAX_SCALE = 50.0
PNG_SIGNATURE = b"\x89PNG\r\n\x1a\n"

BACKEND_MODULES = {
    "pypdfium2": ("pypdfium2", "PIL"),
    "fitz": ("fitz",),
}


class RenderError(Exception):
    """Structured rendering error with a stable machine-readable code."""

    def __init__(self, code: str, message: str, details: dict | None = None):
        super().__init__(message)
        self.code = code
        self.message = message
        self.details = details or {}

    def as_dict(self) -> dict:
        return {
            "status": "error",
            "error": {
                "code": self.code,
                "message": self.message,
                "details": self.details,
            },
            "pages": [],
        }


def _find_spec(name: str):
    try:
        return importlib.util.find_spec(name)
    except (ImportError, ValueError):
        return None


def _has_module(name: str) -> bool:
    return _find_spec(name) is not None


def backend_status() -> dict:
    """Report availability of known backends without importing them."""
    status = {}
    for name, modules in BACKEND_MODULES.items():
        missing = [m for m in modules if not _has_module(m)]
        status[name] = {"available": not missing, "missing": missing}
    return status


def available_backends() -> list[str]:
    return [name for name in ("pypdfium2", "fitz")
            if backend_status()[name]["available"]]


def select_backend(preferred: str = "auto") -> str:
    if preferred not in ("auto", "pypdfium2", "fitz"):
        raise RenderError(
            "BAD_ARGUMENT",
            f"未知渲染后端: {preferred}（可选 auto/pypdfium2/fitz）",
            {"backend": preferred})
    status = backend_status()
    if preferred == "auto":
        for name in ("pypdfium2", "fitz"):
            if status[name]["available"]:
                return name
        raise RenderError(
            "MISSING_DEPENDENCY",
            "缺少 PDF 渲染依赖：请安装 pypdfium2 + Pillow 或 PyMuPDF (fitz)；"
            "仅安装 Pillow 不能直接解析 PDF",
            {"backends": status})
    if not status[preferred]["available"]:
        need = " + ".join(BACKEND_MODULES[preferred])
        raise RenderError(
            "MISSING_DEPENDENCY",
            f"渲染后端 {preferred} 缺少依赖: {need}",
            {"backend": preferred, "missing": status[preferred]["missing"]})
    return preferred


def parse_pages(spec, page_count: int) -> list[int]:
    """Parse 1-based page selection (None => all pages).

    Accepts list/tuple of ints or a string like "1,3-5". Returns ordered,
    de-duplicated 1-based page numbers.
    """
    if page_count <= 0:
        raise RenderError("CORRUPT_PDF", "PDF 不含任何页面", {"page_count": page_count})
    if spec is None or spec == "all":
        return list(range(1, page_count + 1))
    items: list = []
    if isinstance(spec, str):
        for chunk in spec.split(","):
            chunk = chunk.strip()
            if not chunk:
                raise RenderError("BAD_PAGES", f"页码表达式含空项: {spec!r}",
                                  {"pages": spec})
            if "-" in chunk:
                parts = chunk.split("-")
                if len(parts) != 2 or not parts[0].strip().isdigit() \
                        or not parts[1].strip().isdigit():
                    raise RenderError("BAD_PAGES", f"无法解析页码范围: {chunk!r}",
                                      {"pages": spec})
                start, end = int(parts[0]), int(parts[1])
                if start < 1 or end < start:
                    raise RenderError("BAD_PAGES", f"非法页码范围: {chunk!r}",
                                      {"pages": spec})
                items.extend(range(start, end + 1))
            else:
                if not chunk.isdigit():
                    raise RenderError("BAD_PAGES", f"无法解析页码: {chunk!r}",
                                      {"pages": spec})
                items.append(int(chunk))
    elif isinstance(spec, (list, tuple)):
        for value in spec:
            if isinstance(value, bool) or not isinstance(value, int):
                raise RenderError("BAD_PAGES", f"页码必须为整数: {value!r}",
                                  {"pages": spec})
            items.append(value)
    else:
        raise RenderError("BAD_PAGES", "pages 必须为页码列表或 '1,3-5' 字符串",
                          {"pages": type(spec).__name__})
    if not items:
        raise RenderError("BAD_PAGES", "未指定任何页码", {"pages": spec})
    out: list[int] = []
    seen = set()
    for page in items:
        if page < 1 or page > page_count:
            raise RenderError(
                "PAGE_OUT_OF_RANGE",
                f"页码 {page} 超出范围（共 {page_count} 页）",
                {"page": page, "page_count": page_count})
        if page not in seen:
            seen.add(page)
            out.append(page)
    return out


def validate_scale(scale, dpi) -> tuple[float, float | None, float]:
    """Return (effective_scale, dpi_or_None, input_scale)."""
    if scale is not None and dpi is not None:
        raise RenderError("BAD_ARGUMENT", "--scale 与 --dpi 不能同时指定")
    if dpi is not None:
        if isinstance(dpi, bool) or not isinstance(dpi, (int, float)) \
                or not math.isfinite(dpi) or dpi <= 0:
            raise RenderError("BAD_ARGUMENT", f"dpi 必须为正数: {dpi!r}", {"dpi": dpi})
        eff = float(dpi) / 72.0
        input_scale = eff
    else:
        if scale is None:
            scale = 1.0
        if isinstance(scale, bool) or not isinstance(scale, (int, float)) \
                or not math.isfinite(scale) or scale <= 0:
            raise RenderError("BAD_ARGUMENT", f"scale 必须为正数: {scale!r}",
                              {"scale": scale})
        eff = float(scale)
        input_scale = float(scale)
        dpi = None
    if eff > MAX_SCALE:
        raise RenderError("BAD_ARGUMENT",
                          f"渲染倍率过大（上限 {MAX_SCALE}）: {eff:.2f}",
                          {"scale": eff})
    return eff, dpi, input_scale


def _output_path(output_dir: Path, stem: str, page: int) -> Path:
    return output_dir / f"{stem}-p{page:04d}.png"


def _check_png(path: Path) -> int:
    try:
        data = path.read_bytes()
    except OSError as exc:
        raise RenderError("WRITE_FAILED", f"无法读取渲染结果: {path} ({exc})")
    if not data.startswith(PNG_SIGNATURE) or len(data) < 24:
        raise RenderError("RENDER_FAILED", f"渲染输出不是有效 PNG: {path}")
    return len(data)


def _render_pypdfium2(pdf_path: str, out_path: Path, page_no: int,
                      scale: float) -> tuple[int, int]:
    import pypdfium2 as pdfium  # type: ignore

    pdf = None
    try:
        pdf = pdfium.PdfDocument(pdf_path)
        page = pdf[page_no - 1]
        bitmap = page.render(scale=scale)
        image = bitmap.to_pil()
        width, height = image.size
        image.save(str(out_path), format="PNG")
        return int(width), int(height)
    finally:
        if pdf is not None:
            try:
                pdf.close()
            except Exception:
                pass


def _render_fitz(pdf_path: str, out_path: Path, page_no: int,
                 scale: float) -> tuple[int, int]:
    import fitz  # type: ignore

    doc = None
    try:
        doc = fitz.open(pdf_path)
        if getattr(doc, "needs_pass", False):
            raise RenderError("ENCRYPTED_PDF", "PDF 已加密，无法渲染",
                              {"page": page_no})
        page = doc.load_page(page_no - 1)
        matrix = fitz.Matrix(scale, scale)
        pix = page.get_pixmap(matrix=matrix, alpha=False)
        pix.save(str(out_path))
        return int(pix.width), int(pix.height)
    finally:
        if doc is not None:
            try:
                doc.close()
            except Exception:
                pass


def _page_count(backend: str, pdf_path: str) -> int:
    try:
        if backend == "pypdfium2":
            import pypdfium2 as pdfium  # type: ignore
            pdf = pdfium.PdfDocument(pdf_path)
            try:
                return len(pdf)
            finally:
                pdf.close()
        import fitz  # type: ignore
        doc = fitz.open(pdf_path)
        try:
            if getattr(doc, "needs_pass", False):
                raise RenderError("ENCRYPTED_PDF", "PDF 已加密，无法渲染")
            return int(doc.page_count)
        finally:
            doc.close()
    except RenderError:
        raise
    except Exception as exc:
        raise RenderError("CORRUPT_PDF", f"无法解析 PDF: {exc}",
                          {"input": pdf_path})


def render_pdf(pdf_path: str | os.PathLike, output_dir: str | os.PathLike | None = None,
               pages=None, scale: float | None = 1.0, dpi: float | None = None,
               backend: str = "auto") -> dict:
    """Render selected PDF pages to PNG files and return a result dict.

    Raises RenderError (with .code/.message) for bad input, missing dependencies,
    corrupt/empty PDFs and render failures.
    """
    src = Path(pdf_path)
    if not src.exists():
        raise RenderError("FILE_NOT_FOUND", f"PDF 文件不存在: {src}",
                          {"input": str(src)})
    if not src.is_file():
        raise RenderError("NOT_A_FILE", f"输入不是文件: {src}", {"input": str(src)})
    try:
        size = src.stat().st_size
    except OSError as exc:
        raise RenderError("IO_ERROR", f"无法读取输入文件: {exc}", {"input": str(src)})
    if size == 0:
        raise RenderError("EMPTY_FILE", f"PDF 文件为空: {src}", {"input": str(src)})
    try:
        with src.open("rb") as fh:
            head = fh.read(1024)
    except OSError as exc:
        raise RenderError("IO_ERROR", f"无法读取输入文件: {exc}", {"input": str(src)})
    if b"%PDF-" not in head:
        raise RenderError("CORRUPT_PDF", f"文件不是有效 PDF（缺少 %PDF 头）: {src}",
                          {"input": str(src)})

    eff_scale, dpi_value, input_scale = validate_scale(scale, dpi)
    chosen = select_backend(backend)
    page_count = _page_count(chosen, str(src))
    selected = parse_pages(pages, page_count)

    if output_dir is None:
        out_dir = src.parent / f"{src.stem}_pages"
    else:
        out_dir = Path(output_dir)
    if out_dir.exists() and not out_dir.is_dir():
        raise RenderError("BAD_OUTPUT_DIR", f"输出路径不是目录: {out_dir}",
                          {"output_dir": str(out_dir)})
    try:
        out_dir.mkdir(parents=True, exist_ok=True)
    except OSError as exc:
        raise RenderError("BAD_OUTPUT_DIR", f"无法创建输出目录: {out_dir} ({exc})",
                          {"output_dir": str(out_dir)})

    rendered: list[dict] = []
    created: list[Path] = []
    renderer = _render_pypdfium2 if chosen == "pypdfium2" else _render_fitz
    try:
        for page_no in selected:
            target = _output_path(out_dir, src.stem, page_no)
            if target in created:
                continue
            try:
                width, height = renderer(str(src), target, page_no, eff_scale)
            except RenderError:
                raise
            except Exception as exc:
                raise RenderError(
                    "RENDER_FAILED",
                    f"渲染第 {page_no} 页失败: {exc}",
                    {"page": page_no, "backend": chosen})
            created.append(target)
            size_bytes = _check_png(target)
            rendered.append({
                "page": page_no,
                "path": str(target),
                "width": width,
                "height": height,
                "size_bytes": size_bytes,
            })
    except Exception:
        for path in created:
            try:
                path.unlink()
            except OSError:
                pass
        raise

    return {
        "status": "ok",
        "backend": chosen,
        "input": str(src),
        "output_dir": str(out_dir),
        "page_count": page_count,
        "selector": selected,
        "rendered_count": len(rendered),
        "scale": input_scale,
        "effective_scale": eff_scale,
        "dpi": dpi_value,
        "pages": rendered,
        "errors": [],
    }


def _build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="PDF → PNG 交付目检渲染（pypdfium2 / PyMuPDF）")
    parser.add_argument("input", help="输入 PDF 路径")
    parser.add_argument("--out-dir", dest="out_dir", default=None,
                        help="输出目录（默认 <pdf目录>/<文件名>_pages）")
    parser.add_argument("--pages", default="all",
                        help="页码，如 1,3-5（默认 all）")
    parser.add_argument("--scale", type=float, default=None,
                        help="缩放倍率（相对 72dpi，默认 1.0）")
    parser.add_argument("--dpi", type=float, default=None,
                        help="目标 DPI（与 --scale 二选一）")
    parser.add_argument("--backend", default="auto",
                        choices=("auto", "pypdfium2", "fitz"),
                        help="渲染后端（默认 auto）")
    parser.add_argument("--json", action="store_true",
                        help="以 JSON 输出结构化结果/错误")
    return parser


def main(argv=None) -> int:
    args = _build_parser().parse_args(argv)
    try:
        scale = args.scale if args.scale is not None else (None if args.dpi is not None else 1.0)
        result = render_pdf(
            args.input,
            output_dir=args.out_dir,
            pages=args.pages,
            scale=scale,
            dpi=args.dpi,
            backend=args.backend,
        )
    except RenderError as exc:
        payload = exc.as_dict()
        if args.json:
            print(json.dumps(payload, ensure_ascii=False))
        else:
            print(f"错误[{exc.code}]: {exc.message}", file=sys.stderr)
        return 1
    except Exception as exc:  # pragma: no cover - defensive last resort
        err = RenderError("INTERNAL_ERROR", f"未预期错误: {exc}")
        if args.json:
            print(json.dumps(err.as_dict(), ensure_ascii=False))
        else:
            print(f"错误[{err.code}]: {err.message}", file=sys.stderr)
        return 1
    if args.json:
        print(json.dumps(result, ensure_ascii=False))
    else:
        print(f"OK backend={result['backend']} pages={result['rendered_count']}"
              f"/{result['page_count']} -> {result['output_dir']}")
        for item in result["pages"]:
            print(f"  p{item['page']}: {item['width']}x{item['height']} {item['path']}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

#!/bin/bash
# Build FAS for one package or all packages via atlispcc.
# Usage: scripts/build_fas.sh [pkg|all] [outdir]
set -u
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PKG="${1:-all}"
OUT="${2:-}"
COMPILER="$ROOT/../atlispcc"
run() {
  if command -v atlispcc >/dev/null 2>&1; then
    atlispcc "$@"
  elif [ -d "$COMPILER" ]; then
    (cd "$COMPILER" && python3 -m compiler.cli "$@")
  else
    echo "atlispcc not found (pip install atlispcc)"; exit 2
  fi
}
build_one() {
  local p="$1"
  local args=(project "$ROOT/$p" --json)
  [ -n "$OUT" ] && args+=(-o "$OUT")
  echo "== $p"
  run "${args[@]}"
}
if [ "$PKG" = "all" ]; then
  for d in "$ROOT"/*/; do
    [ -f "$d/pkg.lsp" ] && build_one "$(basename "$d")"
  done
else
  build_one "$PKG"
fi

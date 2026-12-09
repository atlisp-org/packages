#!/bin/bash
# validate-all.sh - Batch validation for all @lisp packages
# Usage: ./validate-all.sh [package_name] [--no-project] [--no-audit]
# 默认：逐包 lint + 跨文件 project 分析（重复定义等）+ 全仓审计。

set -u

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
LINT_BIN="$SCRIPT_DIR/../atlisp-lint/bin/atlisp-lint"
ERRORS=0
WARNINGS=0
PROJECT=1
AUDIT=1
PKG=""

for arg in "$@"; do
  case "$arg" in
    --no-project) PROJECT=0 ;;
    --no-audit) AUDIT=0 ;;
    --help|-h)
      echo "Usage: $0 [package_name] [--no-project] [--no-audit]"; exit 0 ;;
    *) PKG="$arg" ;;
  esac
done

if [ ! -f "$LINT_BIN" ]; then
  echo "ERROR: atlisp-lint not found at $LINT_BIN"
  exit 1
fi

lint_pkg() {
  local pkg="$1"
  local output
  output=$(node "$LINT_BIN" --src "$SCRIPT_DIR/$pkg" --project 2>&1)
  local e w
  e=$(echo "$output" | grep -c "^错误:" || true)
  w=$(echo "$output" | grep -c "^警告:" || true)
  ERRORS=$((ERRORS + e))
  WARNINGS=$((WARNINGS + w))
  if [ "$e" -gt 0 ]; then
    echo "$output"
  elif [ -n "$PKG" ] && [ "$w" -gt 0 ]; then
    echo "$output"
  fi
}

if [ -n "$PKG" ]; then
  echo "=== Validating package: $PKG ==="
  if [ ! -d "$SCRIPT_DIR/$PKG" ]; then
    echo "ERROR: Package '$PKG' not found"
    exit 1
  fi
  lint_pkg "$PKG"
else
  echo "=== Validating all packages ==="
  for dir in "$SCRIPT_DIR"/*/; do
    pkg=$(basename "$dir")
    [ ! -f "$dir/pkg.lsp" ] && continue
    echo "--- $pkg ---"
    lint_pkg "$pkg"
  done
fi

if [ "$AUDIT" -eq 1 ]; then
  echo ""
  echo "=== Manifest / duplicate / namespace audit ==="
  if ! python3 "$SCRIPT_DIR/scripts/audit_packages.py"; then
    ERRORS=$((ERRORS + 1))
  fi
fi

echo ""
echo "=== Summary ==="
echo "  Errors:   $ERRORS"
echo "  Warnings: $WARNINGS"

if [ "$ERRORS" -gt 0 ]; then
  echo "  STATUS:   FAILED"
  exit 1
else
  echo "  STATUS:   PASSED"
  exit 0
fi

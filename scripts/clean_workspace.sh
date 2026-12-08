#!/bin/bash
# Remove rebuildable/ignored workspace artifacts. Requires --yes for large dirs.
set -u
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
YES=0
[ "${1:-}" = "--yes" ] && YES=1
rm -rf "$ROOT"/tmp-* 2>/dev/null
rm -f "$ROOT"/*.dxf 2>/dev/null
if [ -d "$ROOT/at-sidebar/net" ]; then
  if [ "$YES" -eq 1 ]; then
    du -sh "$ROOT/at-sidebar/net" 2>/dev/null
    rm -rf "$ROOT/at-sidebar/net"
    echo "removed at-sidebar/net (rebuild with at-sidebar/build-matrix.ps1)"
  else
    echo "at-sidebar/net exists (large build output); rerun with --yes to remove"
  fi
fi
echo "workspace cleanup done"

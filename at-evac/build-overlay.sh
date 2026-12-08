#!/usr/bin/env bash
# 构建 at-evac 的 AutoCAD 瞬态叠加层（AutoCAD 2021-2024 / net48）。
# 产物：net/2021-2024/at-evac-AutoCAD.dll
set -euo pipefail
cd "$(dirname "$0")"
DOTNET="${DOTNET:-dotnet}"
"$DOTNET" restore at-evac-AutoCAD.csproj \
  --source "${NUGET_SOURCE:-https://api.nuget.org/v3/index.json}"
"$DOTNET" build at-evac-AutoCAD.csproj -c Release --no-restore

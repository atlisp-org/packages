#!/usr/bin/env bash
# 兼容旧入口：构建 AutoCAD 2021-2024 / net48。
set -euo pipefail
cd "$(dirname "$0")"
DOTNET="${DOTNET:-dotnet}"
"$DOTNET" restore at-runtime-AutoCAD.csproj \
  --source "${NUGET_SOURCE:-https://api.nuget.org/v3/index.json}"
"$DOTNET" build at-runtime-AutoCAD.csproj -c Release -f net48 --no-restore

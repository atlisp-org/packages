#!/usr/bin/env bash
# at-runtime 版本矩阵构建。
#   ./build-matrix.sh
#   NUGET_SOURCE=https://api.nuget.org/v3/index.json ./build-matrix.sh
#   DOTNET10=/tmp/dotnet10/dotnet ./build-matrix.sh
# 产物：
#   2021-2024  net/2021-2024/at-runtime-AutoCAD.dll  net48
#   2025-2026  net/2025-2026/at-runtime-AutoCAD.dll  net8.0-windows
#   2027       net/2027/at-runtime-AutoCAD.dll       net10.0-windows
set -euo pipefail
cd "$(dirname "$0")"
DOTNET="${DOTNET:-dotnet}"
DOTNET10="${DOTNET10:-dotnet}"
SOURCE="${NUGET_SOURCE:-https://api.nuget.org/v3/index.json}"

build() {
  local tfm="$1" ver="$2" out="$3" sdk="$4"
  echo "==== at-runtime $out / $tfm ===="
  "$sdk" restore at-runtime-AutoCAD.csproj --source "$SOURCE" \
    -p:TargetFramework="$tfm" -p:AutoCadNetVersion="$ver" || return 1
  "$sdk" build at-runtime-AutoCAD.csproj -c Release -f "$tfm" --no-restore \
    -p:TargetFramework="$tfm" -p:AutoCadNetVersion="$ver" || return 1
}

build net48 24.3.0 2021-2024 "$DOTNET"

if ! "$DOTNET10" --version | grep -q '^10\.'; then
  echo "⚠ 未找到 .NET 10 SDK，尝试用 .NET 9 构建 net8 档" >&2
fi
build net8.0-windows 25.0.0 2025-2026 "$DOTNET" || \
  echo "✗ net8 档构建失败（需要 Windows targeting pack / .NET 9+）" >&2

if "$DOTNET10" --version | grep -q '^10\.'; then
  build net10.0-windows 26.0.0 2027 "$DOTNET10" || \
    echo "✗ net10 档构建失败" >&2
else
  echo "⚠ 跳过 net10 档（需要 .NET 10 SDK，设置 DOTNET10 指定）" >&2
fi

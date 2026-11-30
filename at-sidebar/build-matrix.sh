#!/usr/bin/env bash
# at-sidebar 版本矩阵构建（Linux/macOS/Windows bash）
#
#   ./build-matrix.sh
#   NUGET_SOURCE=https://nuget.azure.cn/v3/index.json ./build-matrix.sh
#   DOTNET10=/tmp/dotnet10/dotnet ./build-matrix.sh
#
# 产物：net/<系列>/at-sidebar-AutoCAD.dll
#   2021-2024  net48              AutoCAD.NET 24.3.0
#   2025-2026  net8.0-windows     AutoCAD.NET 25.0.0
#   2027       net10.0-windows    AutoCAD.NET 26.0.0
#
# 依赖：
#   - .NET SDK 9+（net48/net8）；net10 需要 .NET SDK 10（用 DOTNET10 指定）
#   - net48 在非 Windows 主机靠 Microsoft.NETFramework.ReferenceAssemblies 包
#   - NuGet 源：默认用 nuget.org；国内/离线环境用 NUGET_SOURCE 覆盖
#   - 若 .NET 报 UntrustedRoot，设置 SSL_CERT_FILE/SSL_CERT_DIR 指向系统 CA
#
# 已知上游问题：AutoCAD.NET 25.0.0 的 nuspec 依赖
#   AutoCAD.NET.Core [25.0.0-V058]（公共源缺失）。csproj 已对
#   net8.0-windows 直接引用 AutoCAD.NET.Core 25.0.0，NU1608 为预期警告。
set -euo pipefail
cd "$(dirname "$0")"

DOTNET="${DOTNET:-dotnet}"
DOTNET10="${DOTNET10:-dotnet}"
NUGET_SOURCE="${NUGET_SOURCE:-https://api.nuget.org/v3/index.json}"
LOCAL_NUGET_SOURCE="${LOCAL_NUGET_SOURCE:-}"

SOURCES=(--source "$NUGET_SOURCE")
if [[ -n "$LOCAL_NUGET_SOURCE" ]]; then
  SOURCES+=(--source "$LOCAL_NUGET_SOURCE")
fi

build() {
  local tfm="$1" ver="$2" define="$3" out="$4" sdk="$5"
  echo "==== at-sidebar $out / $tfm / AutoCAD.NET $ver ===="
  "$sdk" restore at-sidebar-AutoCAD.csproj "${SOURCES[@]}" \
    -p:TargetFramework="$tfm" -p:AutoCadNetVersion="$ver" -p:UseWindowsForms=true || return 1
  "$sdk" build at-sidebar-AutoCAD.csproj -c Release -f "$tfm" --no-restore \
    -p:DefineConstants="$define" -p:AutoCadNetVersion="$ver" \
    -p:UseWindowsForms=true -p:EnableWindowsTargeting=true -o "net/$out" || return 1
  if [[ ! -f "net/$out/at-sidebar-AutoCAD.dll" ]]; then
    echo "✗ 缺少 net/$out/at-sidebar-AutoCAD.dll" >&2
    exit 1
  fi
}

if [[ "${SKIP_NET48:-0}" != "1" ]]; then
  build net48 24.3.0 ACAD2021 2021-2024 "$DOTNET"
fi

if [[ "${SKIP_NET8:-0}" != "1" ]]; then
  build net8.0-windows 25.0.0 ACAD2025 2025-2026 "$DOTNET" \
    || { echo "✗ 2025-2026 档构建失败（见上方 restore/build 输出）" >&2; exit 1; }
fi

if ! "$DOTNET10" --version | grep -q '^10\.'; then
  echo "⚠ DOTNET10 不是 .NET 10 SDK（当前 $("$DOTNET10" --version)），跳过 2027 档" >&2
else
  build net10.0-windows 26.0.0 ACAD2027 2027 "$DOTNET10"
fi

echo "完成：net/2021-2024、net/2025-2026、net/2027（取决于跳过的档）"

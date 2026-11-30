# at-sidebar 版本矩阵构建（借鉴 AutoCAD-CS 的 package-compat.ps1）
#
# AutoCAD 三个运行时族不能共用一个 DLL：
#   2021-2024  net48        AutoCAD.NET 24.3.0
#   2025-2026  net8.0-windows AutoCAD.NET 25.0.0
#   2027       net10.0-windows AutoCAD.NET 26.0.0
#
# 产物：net/<系列>/at-sidebar-AutoCAD.dll，由 at-sidebar.lsp 按 ACADVER 选择。
#
# 用法（Windows + .NET SDK + Autodesk SDK 环境）：
#   powershell -ExecutionPolicy Bypass -File build-matrix.ps1
#   powershell ... -File build-matrix.ps1 -Family 2021-2024
#   powershell ... -File build-matrix.ps1 -Out D:\dist\net
#
# Linux/国内网络：用 build-matrix.sh，支持 NUGET_SOURCE / DOTNET10 / SSL_CERT_FILE。
# 已知上游问题：AutoCAD.NET 25.0.0 依赖 AutoCAD.NET.Core 25.0.0-V058，
# 公共源可能没有；可安装 Autodesk 2025 SDK 或用 -AutoCadNet25 指定可用版本。
#
# 注意：AutoCAD.NET 25.0.0 / 26.0.0 的 NuGet 版本号如与实际 SDK 不符，
# 用 -AutoCadNet25 / -AutoCadNet26 覆盖。
param(
    [ValidateSet('all', '2021-2024', '2025-2026', '2027')]
    [string]$Family = 'all',
    [string]$Out = 'net',
    [string]$AutoCadNet24 = '24.3.0',
    [string]$AutoCadNet25 = '25.0.0',
    [string]$AutoCadNet26 = '26.0.0'
)

$ErrorActionPreference = 'Stop'
$project = Join-Path $PSScriptRoot 'at-sidebar-AutoCAD.csproj'
if (-not (Test-Path -LiteralPath $project)) { throw "missing project: $project" }

$matrix = @(
    @{ Family = '2021-2024'; Tfm = 'net48';           Define = 'ACAD2021'; Net = $AutoCadNet24 },
    @{ Family = '2025-2026'; Tfm = 'net8.0-windows';  Define = 'ACAD2025'; Net = $AutoCadNet25 },
    @{ Family = '2027';      Tfm = 'net10.0-windows'; Define = 'ACAD2027'; Net = $AutoCadNet26 }
)

foreach ($m in $matrix) {
    if ($Family -ne 'all' -and $Family -ne $m.Family) { continue }
    $dir = Join-Path $PSScriptRoot (Join-Path $Out $m.Family)
    New-Item -ItemType Directory -Force -Path $dir | Out-Null
    Write-Host "==== at-sidebar $($m.Family) / $($m.Tfm) / AutoCAD.NET $($m.Net) ===="
    dotnet build $project -c Release -f $m.Tfm `
        -p:DefineConstants=$($m.Define) `
        -p:AutoCadNetVersion=$($m.Net) `
        -p:UseWindowsForms=true `
        -o $dir
    if ($LASTEXITCODE) { throw "build failed: $($m.Family)" }
    $dll = Join-Path $dir 'at-sidebar-AutoCAD.dll'
    if (-not (Test-Path -LiteralPath $dll)) { throw "missing at-sidebar-AutoCAD.dll in $dir" }
    Write-Host "OK $($m.Family) -> $dll"
}

Write-Host "Done. at-sidebar.lsp 会按 ACADVER 选择 net/<系列>/at-sidebar-AutoCAD.dll。"

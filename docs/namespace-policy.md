# 命名空间策略（2026-12-08）

## 目标

- 新代码：**一个包一个主命名空间**，与包目录一致；禁止裸全局函数。
- 历史代码：允许在审计白名单中保留旧前缀，但不得新增。

## 核心包（core）

`at-*`、`base`、`dev-tools`、`dim-leader`、`at-validate`。

允许前缀：

| 包 | 主前缀 | 兼容别名 |
|---|---|---|
| at-block | `at-block:` | `@block:` |
| at-text | `at-text:` | `@text:` |
| at-layer | `at-layer:` | `@layer:` |
| at-layout | `at-layout:` | `@layout:` |
| at-arch | `at-arch:` | `@arch:` |
| at-3d | `at-3d:` | `@3d:` |
| at-math | `at-math:` | `@math:`、`@m:` |
| at-select | `at-select:` | `@select:` |
| at-dim | `at-dim:` | `@dim:` |
| at-cnc | `at-cnc:` | `@cnc:` |
| at-color | `at-color:` | `GL:`、`@color:` |
| at-hvac | `at-hvac:` | `hvac:`、`@hvac:` |
| at-interior | `at-interior:` | `@interior:`、`mi*`（历史） |
| at-structure | `at-structure:` | `@structure:`、`QYD:`、`MJ:`、`concrete:` |
| at-text | `at-text:` | `@text:`、`getbox`（历史） |

裸函数白名单（历史兼容）：`at-block` 的 `mxm/mxv/trp`、`at-dim` 的 `Lsort/getmxy/getxx`、`at-lab` 的 `array-circle/split-dwg`、`at-select` 的 `boundarypath2pts/interself-p`、`at-session` 的 `align-str`、`at-nlp` 的 `dxf-pair`、`at-pm` 的 `replace-xtsjy`。

`base` 因承载老运行时兼容函数，暂不参与命名空间审计，但仍参与重复/清单/编码检查。

## vendor / lab

- vendor：第三方封装（block-view、structure-tools、psk-tools、agan-* 等），不强制 AI 入口/命名空间/PLAN 完整度。
- lab：实验包（aigc、ocr、networkx、svg2dxf 等），不进入公共面板，不要求稳定性。

分层结果见 `scripts/package-tiers.json` 与 `docs/packages.md`。

## 强制方式

- `scripts/audit_packages.py`：core 包的裸函数/异前缀会告警；活跃重复定义直接 error。
- `atlisp-lint --project`：`duplicate_defun` 设为 error。
- CI：`.github/workflows/packages.yml` 跑审计与 project lint。

## 迁移建议

1. 新增函数必须用主前缀；旧别名保留但不扩展。
2. 提取到 lib 的通用函数统一用 `geometry:`、`string:`、`compat:` 等库命名空间。
3. 包内 `-extra`/`-extra2` 文件按领域改名（如 `dim-extra` → `dim-overlay`），分步进行。

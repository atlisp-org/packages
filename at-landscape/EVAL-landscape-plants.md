# 与 landscape-plants 包合并评估

- 评估日期：2026-12-28
- 对应 PLAN：`PLAN.md` P2「与 landscape-plants 包合并评估」
- 结论：**不合并**。两包定位与契约不同，保持独立包 + 按块名/图元互操作即可；满足触发条件后再评估。

## 1. 现状对比

| 维度 | `at-landscape` | `landscape-plants` |
|---|---|---|
| 定位 | 景观绘图命令集（灌木边缘线、立面草、苗木标注/统计、铺装、路线里程、界址点、测绘、河道/铁路等） | XXLH 园林植物设计插件加载器（菜单「园林绿化 → 园林植物」） |
| 分层 / 版本 | core / 0.1.4 | vendor / 0.0.4 |
| 源码形态 | 7 个 `.lsp`，约 1898 行，95 个 `defun`，全部可读可 lint | 2 个 `.lsp`（18 行、1 个 `defun`）+ 编译文件 `xxlh.vls`（约 51 KB），核心逻辑不可读 |
| 对外入口 | `at-landscape:*`、`@land:*` 交互命令 + 全部 `ai-*` 无交互入口（16 个） | 仅 `landscape-plants:xxlh` → `@:load-vlx "landscape-plants/xxlh.vlx" c:xxlh`，无 AI 入口 |
| 依赖 | `base` | `base` |
| 资源 | `shrub-names.txt`、`tree-names.txt` | 编译插件 `xxlh.vls` / 清单声明 `xxlh.vlx`（当前仓库缺 `.vlx`，审计报 `FILES entry missing`，见 `scripts/audit_packages.py`） |
| 命名空间 / 菜单 | `at-landscape:`、`@land:`；菜单「迷你景观」「景观面积」「景观2」等 | `landscape-plants:`；菜单「园林绿化 → 园林植物」 |
| 代码重叠 | — | 0 个同名函数、0 个同名命令、0 个共同菜单项，无 require/调用关系 |

## 2. 合并的障碍与风险

1. **授权与来源**：`landscape-plants` 属第三方署名包（`PLAN-INDEX.md` 标注「需原作者确认」），`pkg.lsp` 中 `:TIER vendor`、`:OPENSOURCE 0`。把它并入 core 包属于再分发/归属变更，未经原作者确认不能做。
2. **源码不可审计**：核心是二进制编译模块 `xxlh.vls`，无法通过仓库的 UTF-8 源码、`atlisp-lint`、命名空间与 docstring 契约检查；并入后 core 包的 lint/审计覆盖率会下降。
3. **清单与运行契约不同**：`landscape-plants` 当前按包名目录加载 `landscape-plants/xxlh.vlx`，并入 `at-landscape` 需改加载路径、菜单、发布清单和已安装用户的命令/入口，属于破坏性变更。
4. **分层与依赖成本**：vendor 插件并入 core 会改变安装包体积、发布等级与失败面（VLX 依赖 CAD 版本/兼容性）；两者目前都只依赖 `base`，独立安装成本低。
5. **功能并不重叠**：`landscape-plants` 是植物图块/种植设计插件，`at-landscape` 是参数化绘图与统计命令，没有可消除的重复实现。

## 3. 互操作现状（无需合并即可协作）

- `at-landscape` 的苗木标注/统计（`ai-plant-text`、`ai-mm-list`、`ai-tree-line`）只依赖图元类型、块名和图层，不依赖任何特定图块库；用 XXLH 插入的植物块可直接被统计、标注和沿线布置。
- 两包使用各自命名空间和菜单，可同时安装，无符号冲突。
- `at-landscape` 不 `require` 或启动加载 `landscape-plants`，保持按需安装、互不拖累。

## 4. 结论与后续触发条件

**决定**：维持两个独立包，不合并源码、不迁移 VLX、不删除 `landscape-plants`。本次评估不修改任何运行代码，既有 `at-landscape` 接口与菜单契约保持不变。

出现以下全部条件时再重新评估合并：

- 原作者确认授权并开放可维护源码（非仅二进制 VLX）；
- 分层/发布策略允许第三方园林图块库进入 core 包；
- 需要共享图块库资源，且两包同时安装率/维护成本数据支持合并；
- 届时先修好 `landscape-plants` 清单资源缺失（`xxlh.vlx` vs `xxlh.vls`）与加载路径兼容，再迁移菜单和命令别名。

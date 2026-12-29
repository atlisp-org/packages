# DosLib

DosLib 扩展工具。根据 CAD 运行环境自动下载匹配的 ARX 文件，无需下载全部文件。

## 函数列表

| 函数名 | 参数 | 说明 |
|--------|------|------|
| `doslib:load` | 无 | 自动检测并加载 DosLib ARX 库文件 |

## 依赖

- **base** - @lisp 基础包
- **DosLib ARX** - 根据 CAD 版本和平台（x86/x64）自动下载

## 工作原理

1. 检测当前 CAD 版本号（acadver 前两位）
2. 检测系统架构（AMD64 或 x86）
3. 自动下载匹配的 `DOSLib{版本}{架构}.arx` 文件
4. 加载 ARX 到 CAD

## 已知限制

- 仅面向 Windows 上的 AutoCAD 系宿主：按 `acadver` 前两位与
  `PROCESSOR_ARCHITECTURE=AMD64` 拼出 `DOSLib{版本}{x64|}.arx`，其他平台/
  架构或非标准宿主可能找不到对应 ARX。
- 加载包时即自动执行 `(doslib:load)`，首次使用需联网下载匹配的 ARX；
  下载等待无超时与取消，断网或远端大小获取失败时可能报错或长时间等待。
- 只按文件字节大小判断是否需要更新，不做哈希/版本校验。
- 无菜单、无配置项、无 AI 入口函数；目前仅提供 `doslib:load`，重复加载
  未做幂等短路。

更完整的已知问题、扩展点与验证步骤见 [PLAN.md](PLAN.md)。

## 安装

```lisp
(@:package-install "doslib")
```

## 验证

```bash
# 在 packages 目录执行，0 error 为底线
node /home/vitalgg/atlisp/atlisp-lint/bin/atlisp-lint --file doslib/doslib.lsp --only-errors
python3 scripts/check_package_meta.py doslib
git -c core.whitespace=cr-at-eol diff --check
```

真机验证需在 Windows + 临时图纸中加载包，确认下载/复制/`arxload` 成功且
`(arx)` 含目标文件，详见 PLAN.md 的「测试说明」。

## 源文件

| 文件 | 说明 |
|------|------|
| `doslib.lsp` | 主程序源码 |
| `pkg.lsp` | 包清单 |

## 作者信息

- **作者**: VitalGG
- **邮箱**: vitalgg@gmail.com
- **版本**: 0.0.7
- **分类**: Lib
- **网站**: http://atlisp.cn

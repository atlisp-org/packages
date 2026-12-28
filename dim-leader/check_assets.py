"""校验 dim-leader 包目录测试资源归置（PLAN.md I15）。

I15 决策：两份真实输入底图作为受管资源保留并入库跟踪；其余实验产物
（布局另存图、CAD 锁文件、基准中间 json 等）一律由 .gitignore 忽略。

用法:
  python3 check_assets.py        # 全部通过退出 0，否则退出 1

检查项:
  1. 保留底图存在、非空，且已被 git 跟踪；
  2. 保留底图没有被 .gitignore 规则忽略（含 `--no-index` 显式核对）；
  3. 生成的 dwg/锁文件/中间产物样例确实命中忽略规则；
  4. 包目录不存在未被忽略也未跟踪的多余 dwg，且没有残留 CAD 锁文件。
"""
import os
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
RETAINED = ("高程点图_局部.dwg", "test.dwg")
IGNORED_SAMPLES = (
    "dim-leader-L0.dwg",
    "test-L8.dwg",
    "vltmp-L0.dwg",
    "Drawing1.dwg",
    "backup-test.dwg",
    "test.dwl",
    "test.dwl2",
    "data.json",
    "result_L0.json",
    "bench_src.json",
    "foo.dxf",
)


def git(*args, check=False):
    return subprocess.run(
        ["git", "-C", HERE, *args],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        check=check,
    )


def is_ignored(path, no_index=False):
    args = ["check-ignore", "-q"]
    if no_index:
        args.append("--no-index")
    return git(*args, path).returncode == 0


def is_tracked(path):
    return git("ls-files", "--error-unmatch", "--", path).returncode == 0


def main():
    errors = []

    for name in RETAINED:
        path = os.path.join(HERE, name)
        if not os.path.isfile(path) or os.path.getsize(path) == 0:
            errors.append(f"受管底图缺失或为空: {name}")
            continue
        if not is_tracked(name):
            errors.append(f"受管底图未入库跟踪: {name}")
        if is_ignored(name) or is_ignored(name, no_index=True):
            errors.append(f"受管底图被 .gitignore 忽略: {name}")

    for name in IGNORED_SAMPLES:
        if not is_ignored(name, no_index=True):
            errors.append(f"实验产物未被 .gitignore 忽略: {name}")

    for entry in sorted(os.listdir(HERE)):
        lower = entry.lower()
        if lower.endswith((".dwl", ".dwl2")):
            errors.append(f"残留 CAD 锁文件: {entry}")
        elif lower.endswith(".dwg") and entry not in RETAINED:
            if not is_ignored(entry) and not is_tracked(entry):
                errors.append(f"未忽略且未跟踪的多余 dwg: {entry}")

    if errors:
        for e in errors:
            print("FAIL:", e)
        return 1
    print("OK: I15 资产归置策略通过（快照底图受管入库，实验产物/锁文件已忽略）")
    return 0


if __name__ == "__main__":
    sys.exit(main())

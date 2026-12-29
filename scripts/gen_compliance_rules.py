#!/usr/bin/env python3
"""Generate docs/compliance-rules.json from real package rule sources.

Extracts rule IDs, violation codes, thresholds and source locations from:
  at-validate (rules/fire/governance/profiles), at-proxy, at-pm, at-bms, at-library

Usage:
  python3 scripts/gen_compliance_rules.py            # write registry
  python3 scripts/gen_compliance_rules.py --check    # compare (exit 1 if stale)
  python3 scripts/gen_compliance_rules.py --output -
"""
from __future__ import annotations

import argparse
import json
import re
import sys
from collections import Counter
from datetime import datetime
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
OUT = ROOT / "docs" / "compliance-rules.json"
SCHEMA = ROOT / "docs" / "schemas" / "atlisp.compliance-rule.v1.schema.json"
SCHEMA_ID = "atlisp.compliance-rule.v1"

_TEXT_CACHE = {}


def read(rel: str) -> str:
    if rel not in _TEXT_CACHE:
        path = ROOT / rel
        if not path.is_file():
            raise SystemExit(f"source file missing: {rel}")
        _TEXT_CACHE[rel] = path.read_text(encoding="utf-8", errors="ignore")
    return _TEXT_CACHE[rel]


def line_of(rel: str, anchor: str) -> int:
    text = read(rel)
    pos = text.find(anchor)
    if pos < 0:
        raise SystemExit(f"anchor not found in {rel}: {anchor!r}")
    return text.count("\n", 0, pos) + 1


def must_regex(pattern: str, text: str, desc: str, flags=re.S):
    m = re.search(pattern, text, flags)
    if not m:
        raise SystemExit(f"failed to extract {desc}: /{pattern}/")
    return m


def quoted_list(expr: str):
    return re.findall(r'"([^"]*)"', expr)


def slice_between(text: str, start: str, end: str) -> str:
    pos = text.find(start)
    if pos < 0:
        raise SystemExit(f"start marker not found: {start!r}")
    end_pos = text.find(end, pos + len(start))
    return text[pos:end_pos if end_pos > 0 else len(text)]


def lisp_rule_block(text: str, rule_type: str) -> str:
    marker = f'(("type" . "{rule_type}")'
    pos = text.find(marker)
    if pos < 0:
        raise SystemExit(f"rule type block not found: {rule_type}")
    nxt = text.find('(("type" . "', pos + len(marker))
    return text[pos:nxt if nxt > 0 else pos + 600]


def build_rules():
    rules = []

    def add(**kw):
        rules.append(kw)

    # ---------------- at-validate/rules.lsp (+ rules-sample.lsp) ----------------
    rules_text = read("at-validate/rules.lsp")
    sample_text = read("at-validate/rules-sample.lsp")
    default_block = slice_between(rules_text, "(defun at-validate:default-rules",
                                  "(defun at-validate:rules-load")
    th = must_regex(r'"text-height".*?"min"\s*\.\s*([0-9.]+).*?"max"\s*\.\s*([0-9.]+)',
                    default_block, "default text-height min/max")
    th_layers = must_regex(r'"text-height".*?"layers"\s*\.\s*\(([^)]*)\)',
                           default_block, "default text-height layers")
    bn = must_regex(r'"block-name".*?"mode"\s*\.\s*"([^"]+)".*?"patterns"\s*\.\s*\(([^)]*)\)',
                    default_block, "default block-name mode/patterns")
    ft = must_regex(r'"forbidden-text".*?"words"\s*\.\s*\(([^)]*)\)',
                    default_block, "default forbidden-text words")
    default_th = re.search(r'"text-height".*?"min"\s*\.\s*([0-9.]+).*?"max"\s*\.\s*([0-9.]+)',
                           default_block, re.S)
    # sample values (example-not-verified)
    s_th = must_regex(r'"text-height".*?"min"\s*\.\s*([0-9.]+).*?"max"\s*\.\s*([0-9.]+)',
                      sample_text, "rules-sample text-height")
    s_lw = must_regex(r'"lineweight".*?"value"\s*\.\s*([0-9.]+)',
                      sample_text, "rules-sample lineweight value")
    lw_scale = must_regex(r'\(\*\s*([0-9.]+)\s+v\)\)\)\s+([0-9.]+)',
                          rules_text, "lineweight scale/tolerance")
    title_sample = slice_between(sample_text, '"title-block"', ";; ---- 关系型规则示例")
    s_title_patterns = must_regex(r'"patterns"\s*\.\s*\(([^)]*)\)', title_sample,
                                  "title-block sample patterns")
    s_title_required = must_regex(r'"required"\s*\.\s*\(([^)]*)\)', title_sample,
                                  "title-block sample required")
    s_title_format = re.findall(r'\("([^"]+)"\s+(\d+)\s+(\d+)\s+"([^"]*)"\)', title_sample)
    if not s_title_format:
        raise SystemExit("failed to extract title-block sample format")

    add(id="TEXT-MIN", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:default-rules", line=line_of("at-validate/rules.lsp", '"TEXT-MIN"'),
        rule_type="text-height", code="TEXT-MIN",
        description="文字/标注字高小于下限 min（min<=0 不检查）",
        keys=["min", "max", "layers"],
        thresholds={"min": float(th.group(1)), "max": float(th.group(2)),
                    "layers": quoted_list(th_layers.group(1))},
        status="example-not-verified", needs_mapping=True,
        source="at-validate/rules.lsp at-validate:default-rules 规则引擎；阈值 min=2.5 取自 rules-sample.lsp（示例值，与候选规范条文部分吻合但适用条件需复核）；候选规范：GB/T 50001-2017 5.0.7（字母及数字字高不应小于2.5mm）、5.0.2 表5.0.2（文字字高系列）、GB/T 50786-2012 条文说明 5.1.3（电气标注字高）",
        notes="候选映射（待专业复核，规范阈值候选）：内置下限 min=2.5 来自 rules-sample.lsp 示例，与 GB/T 50001-2017 第5.0.7条“字母及数字的字高不应小于2.5mm”数值一致。但本规则按 text-height 对全部 TEXT/MTEXT/ATTRIB 统一套用 min=2.5，而候选条文存在适用差异：GB/T 50001-2017 5.0.2 表5.0.2 给出字高选用系列（汉字矢量字体 3.5、5、7、10、14、20mm；TrueType 字体及非汉字矢量字体 3、4、6、8、10、14、20mm），GB/T 50786-2012 条文说明 5.1.3 规定电气专业汉字标注字高不应小于3.0mm、其他专业文字标注字高不应小于2.5mm。因此 2.5mm 仅可直接对应字母及数字（或特定专业标注）的候选下限，用于汉字文字需按字体类型（3.5/3.0mm）与专业条件复核后再确定阈值或按图层/字体细分规则。")
    add(id="TEXT-MAX", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:default-rules", line=line_of("at-validate/rules.lsp", '"TEXT-MAX"'),
        rule_type="text-height", code="TEXT-MAX",
        description="文字/标注字高大于上限 max（max<=0 不检查）",
        keys=["min", "max", "layers"],
        thresholds={"min": float(s_th.group(1)), "max": float(s_th.group(2)),
                    "layers": quoted_list(th_layers.group(1))},
        status="example-not-verified", needs_mapping=True,
        source="at-validate/rules.lsp at-validate:default-rules 规则引擎；阈值 max=10.0 取自 rules-sample.lsp（示例值，待专业校核）；候选规范：GB/T 50001-2017 5.0.2 表5.0.2（文字字高系列）",
        notes="示例值，待专业校核：内置上限 max=10.0 来自 rules-sample.lsp，不是规范规定的绝对上限。候选 GB/T 50001-2017 5.0.2 表5.0.2 给出可选字高系列：汉字矢量字体 3.5、5、7、10、14、20mm，TrueType 字体及非汉字矢量字体 3、4、6、8、10、14、20mm，并规定字高大于 10mm 的文字宜采用 TrueType 字体、如需更大字高按倍数递增；该条并未将 10mm 规定为上限，14/20mm 亦在表列系列内。故内置 10.0 与候选条文不存在直接的最大值映射，若将本规则用于“不允许超过某字高”的场景，需按图纸比例与字体种类由专业人员复核后再确定阈值或改用“字高不在允许系列内”的校验。")
    add(id="BLOCK-DENY", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:default-rules", line=line_of("at-validate/rules.lsp", '"BLOCK-DENY"'),
        rule_type="block-name", code="BLOCK-DENY",
        description="块名命中禁用目录（mode=deny）时报错",
        keys=["mode", "patterns"],
        thresholds={"mode": bn.group(1), "patterns": quoted_list(bn.group(2))},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/rules.lsp at-validate:default-rules 规则引擎；patterns=(\"*禁用*\" \"*淘汰*\") 为内置示例值（待专业校核）；映射类型：项目治理规则（无直接国家强制条款），候选原则性参考：GB/T 50001-2017《房屋建筑制图统一标准》12.2 图库文件 12.2.1、12.2.2、12.7.2 及术语 2.0.13、条文说明 12.1.1",
        notes="示例值，待专业校核：内置 mode=deny 与 patterns（*禁用*、*淘汰*）来自 at-validate/rules.lsp 示例规则，属项目/院标制图治理约定，用于拦截命中禁用目录的块名；候选标准不能直接推出禁用词/命名清单（candidate-needs-professional-review）。候选国家标准仅提供原则性参考：GB/T 50001-2017 12.2.1 规定图库文件应根据建筑体系、部品部件等进行分类，并应便于识别、记忆、软件操作和检索；12.2.2 规定图库文件及文件夹宜按分类进行命名及目录分级；12.7.2 规定计算机辅助制图文件宜使用标准化的工程图库文件；术语 2.0.13 定义图库文件为可在多个工程中重复使用的计算机辅助制图文件；条文说明 12.1.1 举例说明图库文件（标准图、模板文件、通用参考图、详图、图例、图形数据库等）。上述条款为分类、命名与标准化使用的原则性/推荐性要求（12.2.1 为“应”，12.2.2、12.7.2 为“宜”），未规定具体禁用块名或通配模式，实际 patterns 清单须结合项目/院标命名与归档制度专业复核确定。")
    add(id="TEXT-FORBIDDEN", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:default-rules", line=line_of("at-validate/rules.lsp", '"TEXT-FORBIDDEN"'),
        rule_type="forbidden-text", code="TEXT-FORBIDDEN",
        description="TEXT/MTEXT/ATTRIB 文字包含禁用词时报错",
        keys=["words"],
        thresholds={"words": quoted_list(ft.group(1))},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/rules.lsp at-validate:default-rules 规则引擎；words=(\"待定\" \"待补充\") 为内置示例值（待专业校核）；映射类型：项目治理规则（无直接国家强制条款），候选原则性参考：GB/T 50001-2017《房屋建筑制图统一标准》5 字体 5.0.1、5.0.2、5.0.5、术语 2.0.3 及条文说明 12.6 工程图纸文件夹 12.6.2",
        notes="示例值，待专业校核：内置 words（待定、待补充）来自 at-validate/rules.lsp 默认规则示例，属项目/院标制图治理约定，用于拦截图纸文字中遗留的占位/待补充用词；规范不能直接推出禁用词清单（candidate-needs-professional-review）。候选国家标准仅提供原则性参考：GB/T 50001-2017 5.0.1 要求图纸上书写的文字、数字或符号应笔画清晰、字体端正、排列整齐，标点符号应清楚正确；5.0.2 给出文字字高选用系列；5.0.5 规定字母、数字宜优先采用 TrueType 字体中的 Roman 字型；术语 2.0.3 定义字体为文字的风格式样；条文说明 12.6.2 说明工程图纸文件夹用汉字、英文字母、数字和连字符“-”的组合均允许，仅规定汉字与英文字母不宜混用。上述条款未规定禁用词清单或词汇白名单，实际 words 清单须结合项目/院标文字与用语治理制度专业复核确定。")
    add(id="LAYER", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:check-rules", line=line_of("at-validate/rules.lsp", '(= rtype "layer-whitelist")'),
        rule_type="layer-whitelist", code="LAYER",
        description="图元图层不在允许清单（layers 通配）内时报错",
        keys=["layers"], thresholds={},
        status="implemented", source="at-validate/rules.lsp rules.lsp 规则引擎",
        notes="rules-sample.lsp 示例：0/DEFPOINTS/A-*/DIM-*/TEXT*/PUB-*")
    add(id="LAYER-MISSING", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:check-rules", line=line_of("at-validate/rules.lsp", '(= rtype "required-layers")'),
        rule_type="required-layers", code="LAYER-MISSING",
        description="缺少必需图层（layers 通配）",
        keys=["layers"], thresholds={},
        status="implemented", source="at-validate/rules.lsp rules.lsp 规则引擎",
        notes="rules-sample.lsp 示例：A-WALL/A-WINDOW/A-DOOR")
    add(id="LINEWEIGHT", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:check-rules", line=line_of("at-validate/rules.lsp", '(= rtype "lineweight")'),
        rule_type="lineweight", code="LINEWEIGHT",
        description="图元线宽（组码 370，0.01mm）与规定值不符（容差 1）",
        keys=["value"],
        thresholds={"value_mm": float(s_lw.group(1)),
                    "group_code_scale": float(lw_scale.group(1)),
                    "tolerance": float(lw_scale.group(2))},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/rules.lsp 引擎；value=0.25 来自 rules-sample.lsp（示例值，待专业校核）；候选规范：GB/T 50001-2017《房屋建筑制图统一标准》4.0.1（图线基本线宽 b 与线宽组）及其条文说明 4.0.1、4.0.3（同图纸同比例应选用相同线宽组）；GB/T 50104-2010《建筑制图标准》2.1.1（图线宽度按 GB/T 50001 选用，较简单图样可采用 b:0.25b 两种线宽组）",
        notes="示例值，待专业校核：value=0.25mm 来自 rules-sample.lsp，按 100 倍组码比较、容差 1（即 0.01mm）为规则引擎的示例判定参数。候选 GB/T 50001-2017 4.0.1 规定图线基本线宽 b 宜按图纸比例及性质从 1.4mm、1.0mm、0.7mm、0.5mm 系列选取，每个图样先选定基本线宽 b 再选用表4.0.1相应线宽组，并注明需缩微图纸不宜采用 0.18mm 及更细线宽、同一图纸各不同线宽组中的细线可统一采用较细线宽组的细线；其条文说明 4.0.1 指出线宽均指打印成品图纸线宽、取消了 0.35/0.25/0.18/0.13mm 的 b 值（因 0.25b 等不满足图线宽度不应小于 0.1mm），大/中/小比例图纸 b 宜分别选 1.4mm、1.0/0.7mm、0.5mm。4.0.3 规定同一张图纸内相同比例的各图样应选用相同线宽组。GB/T 50104-2010 2.1.1 规定线宽 b 按 GB/T 50001 选用，绘制较简单图样时可采用线宽比宜为 b:0.25b 的两种线宽组。候选条文未规定所有图元必须统一为 0.25mm，0.25mm 仅可能作为某一线宽组的 0.25b 分档出现；本规则为固定期望值校验，阈值应结合图纸比例、选定基本线宽 b 与图元用途（粗细线）由专业人员复核后配置，不能直接认定 0.25mm 为规范强制值，且组码 370 的 ±1（0.01mm）容差属引擎约定而非规范条文（candidate-needs-professional-review）。")
    add(id="TB-MISSING", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:check-rules", line=line_of("at-validate/rules.lsp", '"TB-MISSING"'),
        rule_type="title-block", code="TB-MISSING",
        description="未找到匹配的图框/标题栏块",
        keys=["patterns", "required", "format"],
        thresholds={"sample_patterns": quoted_list(s_title_patterns.group(1)),
                    "sample_required": quoted_list(s_title_required.group(1))},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/rules.lsp title-block 规则；示例阈值来自 rules-sample.lsp；规范原则/格式依据：GB/T 50001-2017《房屋建筑制图统一标准》3.2 标题栏 3.2.1 及其条文说明（需专业复核）",
        notes="示例值，待专业校核：sample_patterns 与 sample_required 来自 rules-sample.lsp，属示例清单。候选 GB/T 50001-2017 3.2.1 规定图纸中应有标题栏、图框线、幅面线、装订边线和对中标志，并给出横式/立式图纸的标题栏及装订边位置图式布置要求（国家标准只给原则/格式依据）；其条文说明指出标题栏内容划分仅为示意，给各设计单位以灵活性。候选条款未规定图框/标题栏块的具体命名模式 patterns（如 *图框*/TK-*/A0-* 等）或块内属性清单，具体命名通配与必填字段需结合院标/项目标准与专业出图要求复核确认（candidate-needs-professional-review）。")
    add(id="TB-EMPTY", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:check-rules", line=line_of("at-validate/rules.lsp", '"TB-EMPTY"'),
        rule_type="title-block", code="TB-EMPTY",
        description="标题栏/图框必填属性为空或缺失",
        keys=["patterns", "required", "format"],
        thresholds={"sample_required": quoted_list(s_title_required.group(1))},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/rules.lsp title-block 规则；示例阈值来自 rules-sample.lsp；规范原则/格式依据：GB/T 50001-2017《房屋建筑制图统一标准》3.2 标题栏 3.2.1 及其条文说明（需专业复核）",
        notes="示例值，待专业校核：sample_required 来自 rules-sample.lsp，属示例清单。候选 GB/T 50001-2017 3.2.1 仅规定图纸中应有标题栏、图框线、幅面线、装订边线和对中标志，并给出标题栏及装订边位置的图式布置要求（国家标准只给原则/格式依据）；其条文说明指出标题栏内容的划分仅为示意，给各设计单位以灵活性。候选条款未规定标题栏/图框内具体必填属性 tag 清单或“为空/缺失”的校验阈值，具体必填字段需结合院标/项目标准与专业出图要求复核确认（candidate-needs-professional-review）。")
    add(id="TB-FORMAT", package="at-validate", source_file="at-validate/rules.lsp",
        symbol="at-validate:check-rules", line=line_of("at-validate/rules.lsp", '"TB-FORMAT"'),
        rule_type="title-block", code="TB-FORMAT",
        description="标题栏属性长度或允许字符集不符合 format (tag min max chars)",
        keys=["patterns", "required", "format"],
        thresholds={"sample_format": [
            {"tag": t, "min": int(mn), "max": int(mx), "chars": ch}
            for t, mn, mx, ch in s_title_format]},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/rules.lsp title-block 规则；示例阈值来自 rules-sample.lsp；规范原则/格式依据：GB/T 50001-2017《房屋建筑制图统一标准》3.2 标题栏 3.2.1 及其条文说明 3.2.1/3.2.2、12.4 工程图纸编号 12.4.1，GB/T 50328-2014《建设工程文件归档规范》5.1.5（需专业复核）",
        notes="示例值，待专业校核：sample_format（各 tag 的 min/max/chars 长度与允许字符集）来自 rules-sample.lsp，属示例清单。候选 GB/T 50001-2017 3.2.1 规定图纸中应有标题栏、图框线、幅面线、装订边线和对中标志，并给出标题栏及装订边位置的图式布置要求；其条文说明 3.2.1 指出标题栏内容的划分仅为示意，给各设计单位以灵活性，3.2.2 说明增加附注栏及两个以上设计单位同时参与时可依次列出设计单位名称区，12.4.1 要求工程图纸编号标注于标题栏的图号区；GB/T 50328-2014 5.1.5 要求折叠图纸时使标题栏露在外面。国家标准只给原则/格式依据，候选条款未规定标题栏属性 tag 的具体长度上下限 min/max 或允许字符集 chars（如数字/字母/汉字清单），具体格式阈值需结合院标/项目标准与专业出图要求复核确认（candidate-needs-professional-review）。")

    # relation.lsp
    add(id="ATTR-REQUIRED", package="at-validate", source_file="at-validate/relation.lsp",
        symbol="at-validate:rel-attr-required", line=line_of("at-validate/relation.lsp", '"ATTR-REQUIRED"'),
        rule_type="attribute-required", code="ATTR-REQUIRED",
        description="匹配块必填属性缺失或为空",
        keys=["patterns", "required"], thresholds={},
        status="implemented", source="at-validate/relation.lsp 关系规则引擎")
    add(id="ATTR-DUPLICATE", package="at-validate", source_file="at-validate/relation.lsp",
        symbol="at-validate:rel-attr-unique", line=line_of("at-validate/relation.lsp", '"ATTR-DUPLICATE"'),
        rule_type="attribute-unique", code="ATTR-DUPLICATE",
        description="同标签值在匹配块中重复（空值忽略，从第 2 条起报）",
        keys=["patterns", "tags", "tag"], thresholds={},
        status="implemented", source="at-validate/relation.lsp 关系规则引擎")
    add(id="ATTR-FORMAT", package="at-validate", source_file="at-validate/relation.lsp",
        symbol="at-validate:rel-attr-format", line=line_of("at-validate/relation.lsp", '"ATTR-FORMAT"'),
        rule_type="attribute-format", code="ATTR-FORMAT",
        description="属性值字符长度（min/max，0=不限）或字符集 chars 不符",
        keys=["patterns", "tag", "min", "max", "chars"], thresholds={},
        status="implemented", source="at-validate/relation.lsp 关系规则引擎",
        notes="README 示例：min=4 max=12 chars=0-9A-Z-")
    add(id="REF-MISSING", package="at-validate", source_file="at-validate/relation.lsp",
        symbol="at-validate:rel-attr-ref", line=line_of("at-validate/relation.lsp", '"REF-MISSING"'),
        rule_type="attribute-ref", code="REF-MISSING",
        description="源块属性值未出现在目标块属性集合；required 非 nil 时空值也报",
        keys=["source-patterns", "source-tag", "target-patterns", "target-tag", "required"],
        thresholds={}, status="implemented", source="at-validate/relation.lsp 关系规则引擎")

    # ---------------- at-validate/fire.lsp ----------------
    fire_text = read("at-validate/fire.lsp")
    cats = {}
    for cat in ("住宅", "公共", "地下"):
        m = must_regex(r'"%s"\s*\(\s*"area"\s*\.\s*([0-9.]+)\)\s*\(\s*"egress"\s*\.\s*([0-9.]+)\)' % cat,
                       fire_text, f"fire rules {cat}")
        cats[cat] = (float(m.group(1)), float(m.group(2)))
    road = must_regex(r'"road"\s*\(\s*"width"\s*\.\s*([0-9.]+)\)\s*\(\s*"height"\s*\.\s*([0-9.]+)\)\s*\(\s*"radius"\s*\.\s*([0-9.]+)\)',
                      fire_text, "fire rules road")
    road_w, road_h, road_r = map(float, road.groups())
    fire_source = "at-validate/fire.lsp at-validate:fire-rules（示例-待校核）"
    add(id="FIRE-AREA", package="at-validate", source_file="at-validate/fire.lsp",
        symbol="at-validate:ai-fire-check", line=line_of("at-validate/fire.lsp", '"FIRE-AREA"'),
        rule_type="fire-area", code="FIRE-AREA",
        description="防火分区面积超过分建筑类别的上限（m²）",
        keys=["category", "fire-areas"],
        thresholds={"unit": "m2", "by_category": {k: v[0] for k, v in cats.items()}},
        status="example-not-verified", needs_mapping=True,
        source="at-validate/fire.lsp at-validate:fire-rules（示例值，待专业校核）；候选规范：GB50016-2014（2018年版）5.3.1 表5.3.1",
        notes="示例值，待专业校核：内置阈值 住宅2500/公共2500/地下1000 m² 为示例，待专业复核。候选 GB50016-2014（2018年版）5.3.1 表5.3.1 按耐火等级、建筑高度/层数规定不同防火分区最大允许建筑面积（注：设自动灭火系统可增加1.0倍，局部设置按局部面积1.0倍计；裙房与高层主体间设防火墙时裙房可按单、多层确定），候选未给出表内具体数值，需按适用建筑类别/耐火等级/工程条件核对后再写入阈值；其余候选 GB50987-2014 5.1.2、GB50630-2010 3.0.8、DBJ52-062-2013 3.4.2、GB50565-2010 6.3.1 属特定工程或地方条文，不直接替代本表。")
    add(id="FIRE-EGRESS", package="at-validate", source_file="at-validate/fire.lsp",
        symbol="at-validate:ai-fire-check", line=line_of("at-validate/fire.lsp", '"FIRE-EGRESS"'),
        rule_type="fire-egress", code="FIRE-EGRESS",
        description="疏散路径长度超过分建筑类别的上限（m）",
        keys=["category", "corridors"],
        thresholds={"unit": "m", "by_category": {k: v[1] for k, v in cats.items()}},
        status="example-not-verified", needs_mapping=True,
        source="at-validate/fire.lsp at-validate:fire-rules 阈值 住宅40.0/公共40.0/地下30.0m（示例-待校核）；候选规范：GB55037-2022 7.1.3（最大疏散距离确定原则）、GB50016-2014（2018年版）5.5.17 表5.5.17（公共建筑房间疏散门至最近安全出口直线距离）、GB51298-2018 5.1.10（地铁站厅/站台最大疏散距离不应大于50m）",
        notes="示例值，待专业校核：内置按类别阈值 住宅40/公共40/地下30 m 为示例，候选未给出与三类一一对应的数值表，不能直接认定一致。GB55037-2022 7.1.3 仅规定最大疏散距离应根据耐火等级、火灾危险性、空间高度、疏散楼梯（间）形式和使用人员特点等确定的原则，并规定房间内任一点至房间疏散门距离不应大于袋形走道两侧/尽端房间疏散门至最近安全出口的最大允许疏散距离（条文说明指出本条的房间不包括设有2个及以上安全出口的展览厅、营业厅、观众厅、开敞办公区、候车厅等类似场所及厂房车间/库房）。GB50016-2014（2018年版）5.5.17 第1款指向表5.5.17（候选未提供表内数值），并注明敞开式外廊+5m、开向敞开楼梯间时两楼梯间之间-5m/袋形走道-2m、全部设自动喷水灭火系统+25%。GB51298-2018 5.1.10 的50m仅适用于地铁站厅公共区和站台，不直接适用于住宅/公共/地下通用分类。需按适用建筑类别、耐火等级、建筑高度及工程条件核对表5.5.17数值后由专业复核再更新阈值。")
    add(id="FIRE-ROAD-W", package="at-validate", source_file="at-validate/fire.lsp",
        symbol="at-validate:ai-fire-check", line=line_of("at-validate/fire.lsp", '"FIRE-ROAD-W"'),
        rule_type="fire-road", code="FIRE-ROAD-W",
        description="消防车道宽度小于下限（m）",
        keys=["roads"], thresholds={"min_width_m": road_w},
        status="implemented", needs_mapping=False,
        source="at-validate/fire.lsp at-validate:fire-rules 阈值 4.0m；候选规范：GB50016-2014（2018年版）7.1.8 第1款（车道的净宽度和净空高度均不应小于4.0m）、GB50565-2010 4.3.4（消防车道净宽度不应小于4m，供大型消防车使用时不应小于6m）、GBT51452-2024 17.1.2（消防车道净宽度不应小于4.0m）",
        notes="候选规范阈值映射，需专业复核：内置阈值 4.0m 与候选 GB50016-2014（2018年版）7.1.8 第1款、GB50565-2010 4.3.4、GBT51452-2024 17.1.2 的一般消防车道净宽下限 4.0m/4m 一致。适用条件待核对：GB50565-2010 4.3.4 对供大型消防车使用的消防车道要求净宽不应小于6m，纺织工程等特定工程类别需按实际消防车类型/工程条件复核后采用；其余候选 7.1.5、7.1.7 未规定净宽数值。")
    add(id="FIRE-ROAD-H", package="at-validate", source_file="at-validate/fire.lsp",
        symbol="at-validate:ai-fire-check", line=line_of("at-validate/fire.lsp", '"FIRE-ROAD-H"'),
        rule_type="fire-road", code="FIRE-ROAD-H",
        description="消防车道净高小于下限（m）",
        keys=["roads"], thresholds={"min_height_m": road_h},
        status="implemented", needs_mapping=False,
        source="at-validate/fire.lsp at-validate:fire-rules 阈值 4.0m；候选规范：GB50016-2014（2018年版）7.1.8 第1款（消防车道净空高度不应小于4.0m）、GB50067-2014 4.3.3（穿过汽车库/修车库/停车场的消防车道净空高度不应小于4m）",
        notes="候选规范阈值映射，需专业复核：内置阈值 4.0m 与候选 GB50016-2014（2018年版）7.1.8 第1款、GB50067-2014 4.3.3 的 4.0m/4m 下限一致。适用条件待核对：GB50565-2010 4.3.4 对供大型消防车使用的消防车道要求净空高度不低于5m，特定工程类别（如纺织工程大型消防车、汽车库穿越车道等）需按实际建筑类别/工程条件复核后采用；其余候选 7.1.7、7.1.5 未规定净高数值。")
    add(id="FIRE-TURN", package="at-validate", source_file="at-validate/fire.lsp",
        symbol="at-validate:ai-fire-check", line=line_of("at-validate/fire.lsp", '"FIRE-TURN"'),
        rule_type="fire-road", code="FIRE-TURN",
        description="消防车道转弯半径小于下限（m，可由多段线 bulge 反算）",
        keys=["roads"], thresholds={"min_radius_m": road_r},
        status="example-not-verified", needs_mapping=True,
        source="at-validate/fire.lsp at-validate:fire-rules 阈值 12.0m；候选规范：GB50016-2014（2018年版）7.1.8 第2款（转弯半径应满足消防车转弯的要求）、南宁市建筑工程消防技术难点问题解答（南住建〔2022〕839号）1.8.1（高层≥12m、多层≥9m）、大连市建设工程消防设计审查验收技术指南（2023年版）1.1.8（多层/高层/超高层分别≥9m/12m/18m）",
        notes="示例值，待专业校核：内置单一下限 12.0m 为示例，与候选条文的数值/适用条件不完全一致。GB50016-2014（2018年版）7.1.8 第2款仅规定“转弯半径应满足消防车转弯的要求”，未给出具体数值（同条另有净宽/净高≥4.0m、距外墙不宜小于5m、坡度不宜大于8%，7.1.9 仅规定回车场面积 12m×12m/15m×15m/18m×18m）；地方技术指南给出按建筑高度/类别区分的下限（南宁 1.8.1：高层≥12m、多层≥9m；大连 1.1.8：多层/高层/超高层分别≥9m/12m/18m），并非全国统一强条。内置 12.0m 仅对应高层建筑情形的候选下限，用于多层/超高层或其他工程类别时需按适用条件由专业人员复核后再确定阈值。")

    # ---------------- at-validate/governance.lsp ----------------
    gov_text = read("at-validate/governance.lsp")
    layer_block = lisp_rule_block(gov_text, "layer-pattern")
    gov_layer_patterns = quoted_list(must_regex(r'"patterns"\s*\.\s*\(([^)]*)\)',
                                                layer_block, "gov layer patterns").group(1))
    gov_layer_required = quoted_list(must_regex(r'"required"\s*\.\s*\(([^)]*)\)',
                                                layer_block, "gov layer required").group(1))
    block_block = lisp_rule_block(gov_text, "block-library")
    gov_block_allow = quoted_list(must_regex(r'"allow"\s*\.\s*\(([^)]*)\)',
                                              block_block, "gov block allow").group(1))
    dim_block = lisp_rule_block(gov_text, "dim-style")
    gov_dim_styles = quoted_list(must_regex(r'"styles"\s*\.\s*\(([^)]*)\)',
                                             dim_block, "gov dim styles").group(1))
    title_block = lisp_rule_block(gov_text, "title-version")
    gov_title_patterns = quoted_list(must_regex(r'"patterns"\s*\.\s*\(([^)]*)\)',
                                                 title_block, "gov title patterns").group(1))
    gov_title_required = quoted_list(must_regex(r'"required"\s*\.\s*\(([^)]*)\)',
                                                 title_block, "gov title required").group(1))
    gov_version_chars = must_regex(r'"version-chars"\s*\.\s*"([^"]*)"',
                                   title_block, "gov version-chars").group(1)
    gov_date_min = int(must_regex(r'"date-min"\s*\.\s*(\d+)', title_block,
                                  "gov date-min").group(1))
    gov_date_max = int(must_regex(r'"date-max"\s*\.\s*(\d+)', title_block,
                                  "gov date-max").group(1))
    gov_version_tag = must_regex(r'"version-tag"\s+"([^"]+)"', gov_text,
                                 "gov version-tag").group(1)
    gov_date_tag = must_regex(r'"date-tag"\s+"([^"]+)"', gov_text,
                              "gov date-tag").group(1)
    ent_block = lisp_rule_block(gov_text, "entity-in-layer")
    gov_ent_types = quoted_list(must_regex(r'"types"\s*\.\s*\(([^)]*)\)',
                                            ent_block, "gov entity types").group(1))
    gov_ent_layers = quoted_list(must_regex(r'"layers"\s*\.\s*\(([^)]*)\)',
                                             ent_block, "gov entity layers").group(1))
    gov_weight_default = int(must_regex(r'@validate:governance-weight-default\s+(\d+)',
                                         gov_text, "governance weight default").group(1))
    gov_base_score = float(must_regex(r'\n\s+score\s+([0-9.]+)', gov_text,
                                      "governance base score").group(1))
    gov_sample_scale = int(must_regex(r'"scale"\s*\.\s*(\d+)',
                                      read("at-validate/governance-sample.lsp"),
                                      "governance sample scale").group(1))
    gov_source = "at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）"
    add(id="GOV-LAYER-NAME", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-LAYER-NAME"'),
        rule_type="layer-pattern", code="GOV-LAYER-NAME",
        description="图层名不符合命名模式 patterns",
        keys=["patterns", "required"],
        thresholds={"patterns": gov_layer_patterns, "required": gov_layer_required},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）；候选规范原则依据：GB/T 50001-2017《房屋建筑制图统一标准》13.0.1（图层命名组织原则与字符组合规定）、附录B B.0.1/B.0.3（通用/建筑专业图层名称列表，宜符合表列规定）、术语2.0.17（图层定义）、术语2.0.19（图层级协同）",
        notes="示例值，待专业校核：patterns=(\"0\" \"A-*\" \"DIM-*\" \"TEXT-*\" \"*\") 与 required=(\"0\") 来自 governance-default-rules 示例（governance-sample.lsp 同为示例），属项目/院标治理约定，且其中通配符 \"*\" 实际匹配任意图层名，示例清单本身不构成严格命名约束，待专业校核（candidate-needs-professional-review）。候选 GB/T 50001-2017 仅给出图层命名的原则与格式依据：13.0.1 规定图层宜按用途/设计阶段/专业属性和使用对象组织、名称宜使用汉字/英文字母/数字和连字符“-”组合但汉字与英文字母不得混用、同一工程使用统一命名格式且不应同时使用汉字和英文字母命名；附录B B.0.1、B.0.3 仅以“宜符合表列规定”给出通用及建筑专业常用图层名称列表；术语2.0.17、2.0.19 为图层与图层级协同定义。上述条款未强制规定必须使用 A-*/DIM-*/TEXT-* 前缀或给出可机器校验的命名模式清单，因此本规则不能直接冒充国家标准强条，具体 patterns/required 需结合院标/项目标准与专业出图惯例确认。")
    add(id="GOV-LAYER-MISSING", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-LAYER-MISSING"'),
        rule_type="layer-pattern", code="GOV-LAYER-MISSING",
        description="缺少 required 列出的必需图层",
        keys=["patterns", "required"],
        thresholds={"required": gov_layer_required},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）；候选规范原则/格式依据：GB/T 50001-2017《房屋建筑制图统一标准》附录B 常用图层名称列表 B.0.1（通用图层名称宜符合表B.0.1的规定）、B.0.3（建筑专业图层名称宜符合表B.0.3的规定）、B.0.4（结构专业图层名称宜符合表B.0.4的规定）、B.0.7（动力专业图层名称宜符合表B.0.7的规定）、B.0.8（电气专业图层名称宜符合表B.0.8的规定）",
        notes="示例值，待专业校核：required=(\"0\") 来自 governance-default-rules 示例（governance-sample.lsp 同为示例），属项目/院标治理约定，无直接国家强制条文（project-governance，candidate-needs-professional-review）。本规则映射为规范原则/格式依据（standard-principle）：候选 GB/T 50001-2017 附录B B.0.1、B.0.3、B.0.4、B.0.7、B.0.8 仅以“宜符合表列规定”给出通用及各专业（建筑/结构/动力/电气）常用图层名称列表，国家标准只给出图层命名与分类的格式框架，未强制规定必须存在哪些图层或给出可机器校验的必需图层清单，不能据此直接冒充国家标准强条；具体 required 必需图层清单需结合院标/项目标准与专业出图要求复核确认。")
    add(id="GOV-BLOCK-UNKNOWN", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-BLOCK-UNKNOWN"'),
        rule_type="block-library", code="GOV-BLOCK-UNKNOWN",
        description="块名不在 allow / at-library 图库 / 标准节点清单",
        keys=["patterns", "allow", "use-library"],
        thresholds={"patterns": ["*"], "allow": gov_block_allow, "use-library": False},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）；候选规范原则依据：GB/T 50001-2017《房屋建筑制图统一标准》12.2 图库文件 12.2.1（图库文件应根据建筑体系、部品部件等分类，并便于识别/记忆/软件操作和检索）、12.2.2（图库文件及文件夹宜按分类命名及目录分级）、12.7.2（计算机辅助制图文件宜使用标准化工程图库文件）、术语 2.0.13（图库文件定义：可在多个工程重复使用的计算机辅助制图文件）、条文说明 12.1.1（图库文件含标准图、模板文件、通用参考图、详图、图例、图形数据库等）",
        notes="示例值，待专业校核：patterns=(\"*\")、allow=(\"*\")（取自 governance-default-rules 示例，governance-sample.lsp 同为示例）与 use-library=nil 属项目/院标制图治理约定，无直接国家强制条文（候选映射性质 project-governance，candidate-needs-professional-review）。候选 GB/T 50001-2017 12.2.1、12.2.2 仅给出图库文件分类、命名与目录分级的原则性要求，12.7.2 仅以“宜”建议使用标准化工程图库文件，术语 2.0.13 与条文说明 12.1.1 为图库文件定义与范围说明，均未规定块名白名单、allow 模式清单或标准节点具体名单，不能据此直接推出禁用/允许块名清单；具体 allow、use-library 与标准节点清单需结合院标/项目标准及 at-library 图库复核确认。另注：示例 allow=(\"*\") 通配符实际匹配任意块名，按当前判定逻辑本示例不会报出未知块名，仅为占位示例；且 use-library 默认关闭，启用时需依赖 at-library:ai-audit-drawing 返回 standard-candidate/library 条目。")
    add(id="GOV-DIM-STYLE", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-DIM-STYLE"'),
        rule_type="dim-style", code="GOV-DIM-STYLE",
        description="标注样式不在允许清单 styles 内",
        keys=["styles", "scale"],
        thresholds={"styles": gov_dim_styles},
        status="example-not-verified", needs_mapping=True,
        source="at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）；候选规范原则依据：GB/T 50001-2017《房屋建筑制图统一标准》11.1.1、11.1.2、11.4.5、11.7.3、11.7.5（尺寸标注组成与格式原则）",
        notes="示例值，待专业校核：允许的标注样式清单 styles=(\"Standard\" \"DIM-*\") 来自 governance-default-rules 示例（governance-sample.lsp 同为示例），属项目/院标治理约定，待专业校核（candidate-needs-professional-review）。候选规范 GB/T 50001-2017 仅给出尺寸标注的原则与格式依据：11.1.1（图样上的尺寸应包括尺寸界线、尺寸线、尺寸起止符号和尺寸数字）、11.1.2（尺寸界线应用细实线绘制、与被注长度垂直、离开图样轮廓线不小于2mm、超出尺寸线2mm～3mm）、11.4.5（较小圆的直径尺寸可标注在圆外）、11.7.3/11.7.5（相同构造要素或相似构配件的简化标注），均未规定标注样式名称白名单或必须使用哪些 DIMSTYLE；因此本规则不能直接冒充国家标准强条，实际允许样式清单需结合院标/项目标准与出图惯例确认，并建议按不同图纸比例/专业分别配置。")
    add(id="GOV-DIM-SCALE", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-DIM-SCALE"'),
        rule_type="dim-style", code="GOV-DIM-SCALE",
        description="系统变量 DIMSCALE 与规则 scale 不一致",
        keys=["scale"],
        thresholds={"sample_scale": gov_sample_scale},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/governance.lsp governance-default-rules 引擎（示例值，不冒充规范强条）；scale=1 为 governance-sample.lsp 示例值（待专业校核）；项目/院标治理约定（project-governance，candidate-needs-professional-review）；候选规范原则/术语依据：GB/T 50001-2017《房屋建筑制图统一标准》6 比例 6.0.2（比例的符号应为“：”，比例应以阿拉伯数字表示）、6.0.3（比例宜注写在图名的右侧，字的基准线应取平，比例的字高宜比图名的字高小一号或二号）、6.0.5（一般情况下一个图样应选用一种比例，根据专业制图需要同一图样可选用两种比例）、6.0.6（特殊情况下可自选比例，除注出绘图比例外还应在适当位置绘制相应比例尺，需缩微图纸应绘制比例尺）、术语 2.0.4（比例 scale：图中图形与其实物相应要素的线性尺寸之比）",
        notes="示例值，待专业校核：本规则期望值 scale=1 来自 governance-sample.lsp 示例（内置 governance-default-rules 的 dim-style 示例仅含 styles，未含 scale），属项目/院标制图治理约定，无直接国家强制条文（project-governance，candidate-needs-professional-review）。规则检查 CAD 系统变量 DIMSCALE 与规则 scale 是否不一致（容差 1e-6）。候选 GB/T 50001-2017 6.0.2 仅规定比例符号与阿拉伯数字表达、6.0.3 仅规定比例注写位置与字高、6.0.5 仅规定一个图样宜选用一种比例（必要时可两种）、6.0.6 规定特殊自选比例需注出绘图比例并绘制比例尺、术语 2.0.4 定义比例为线性尺寸之比；上述候选条款均为制图表达/注写原则（standard-principle），未规定 DIMSCALE 系统变量取值或要求其与某数值一致，不能从国家规范直接推出具体 scale 阈值，实际期望比例需结合图纸比例、出图惯例与院标/项目标准复核定稿（candidate-needs-professional-review）。")
    add(id="GOV-TITLE-MISSING", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-TITLE-MISSING"'),
        rule_type="title-version", code="GOV-TITLE-MISSING",
        description="未找到图框块或图签必填字段为空",
        keys=["patterns", "required"],
        thresholds={"patterns": gov_title_patterns, "required": gov_title_required},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）；项目/院标治理约定（project-governance，candidate-needs-professional-review）；候选规范原则/格式依据：GB/T 50001-2017《房屋建筑制图统一标准》3.2 标题栏 3.2.1（图纸中应有标题栏、图框线、幅面线、装订边线和对中标志及横式/立式布置要求）、条文说明 3.2.1（标题栏内容划分仅为示意，给各设计单位以灵活性）、12.4 工程图纸编号 12.4.1（工程图纸编号标注于标题栏图号区）、3.1 图纸幅面 3.1.2（对中标志）、4.0.4（图框和标题栏线宽表4.0.4）",
        notes="示例值，待专业校核：patterns=(\"*图框*\" \"TK-*\")、required=(\"工程名称\" \"图号\" \"版次\" \"日期\") 来自 governance-default-rules 示例（governance-sample.lsp 同为示例）。本规则映射为规范原则/格式依据（standard-principle，candidate-needs-professional-review）：候选 GB/T 50001-2017 3.2.1 仅规定图纸中应有标题栏、图框线、幅面线、装订边线和对中标志并给出横式/立式布置图式，其条文说明 3.2.1 指出标题栏内容划分仅为示意并给设计单位灵活性，12.4.1 仅要求工程图纸编号标注于标题栏的图号区，3.1.2 与 4.0.4 分别涉及对中标志及图框/标题栏线宽；候选条款未规定图框块命名通配模式 patterns 或具体必填字段 tag 清单（如工程名称/图号/版次/日期）及“为空/缺失”的校验阈值，这些属项目/院标治理约定，无直接国家强制条文，不能直接冒充国家标准强条，具体 patterns/required 需结合院标/项目标准与专业出图要求复核确认。")
    add(id="GOV-TITLE-VERSION", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-TITLE-VERSION"'),
        rule_type="title-version", code="GOV-TITLE-VERSION",
        description="图签版次字段含 version-chars 之外的字符",
        keys=["version-tag", "version-chars"],
        thresholds={"version_tag": gov_version_tag, "version_chars": gov_version_chars},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）；项目/院标治理约定（project-governance，candidate-needs-professional-review）；候选规范原则依据：GB/T 50001-2017《房屋建筑制图统一标准》3.2 标题栏 3.2.1（标题栏及装订边位置布置）、条文说明 3.2.1（标题栏内容划分仅示意、给设计单位灵活性）、12.4 工程图纸编号 12.4.1（工程图纸编号标注于标题栏图号区）、条文说明 4.0.4（标题栏外框线及分格线协调）；GB/T 50328-2014《建设工程文件归档规范》5.1 立卷流程、原则和方法 5.1.5（图纸折叠后标题栏露在外面）",
        notes="示例值，待专业校核：version-tag=\"版次\"、version-chars 字符集（数字、大小写字母及 -_.）均来自 governance-default-rules 示例（governance-sample.lsp 同为示例）。本规则属项目/企业制图治理约定（project-governance），无直接国家强制条文，不能冒充国家标准强条：候选 GB/T 50001-2017 3.2.1 仅规定标题栏的位置布置，条文说明 3.2.1 说明标题栏内容划分仅为示意并给设计单位灵活性，12.4.1 仅要求工程图纸编号标注于标题栏图号区，条文说明 4.0.4 涉及标题栏外框线/分格线与幅面线协调，GB/T 50328-2014 5.1.5 仅规定折叠后标题栏露在外面；上述候选条款均未规定版次字段必须使用的字符集或命名格式，不能从国家规范直接推出 version-chars 清单，需专业复核（candidate-needs-professional-review）。")
    add(id="GOV-TITLE-DATE", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-TITLE-DATE"'),
        rule_type="title-version", code="GOV-TITLE-DATE",
        description="图签日期不符合 YYYYMMDD 或 YYYY-MM-DD 格式",
        keys=["date-tag"],
        thresholds={"date_tag": gov_date_tag, "date_min": gov_date_min,
                    "date_max": gov_date_max, "formats": ["YYYYMMDD", "YYYY-MM-DD"]},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）；项目/院标治理约定（project-governance，candidate-needs-professional-review）；候选规范原则依据：GB/T 50001-2017《房屋建筑制图统一标准》3.2 标题栏 3.2.1（标题栏及装订边位置布置）、条文说明 3.2.1（标题栏内容划分仅示意、给设计单位灵活性）、12.4 工程图纸编号 12.4.1（工程图纸编号标注于标题栏图号区）、条文说明 4.0.4（图框和标题栏线宽协调）、3.1 图纸幅面 3.1.2（对中标志）",
        notes="示例值，待专业校核：date-tag=\"日期\"、date-min=8、date-max=10 及格式 YYYYMMDD/YYYY-MM-DD 来自 governance-default-rules 示例（governance-sample.lsp 同为示例）。本规则属项目/企业制图治理约定（project-governance），无直接国家强制条文，不能冒充国家标准强条：候选 GB/T 50001-2017 3.2.1 仅规定图纸中标题栏/图框线/幅面线/装订边线/对中标志及横式/立式布置，条文说明 3.2.1 说明标题栏内容划分仅为示意并给设计单位灵活性，12.4.1 仅要求工程图纸编号标注于标题栏图号区，3.1.2 涉及对中标志，4.0.4 涉及图框和标题栏线宽；上述候选条款均未规定日期字段必须使用 YYYYMMDD 或 YYYY-MM-DD 格式，也不能从国家规范推出 date-min=8/date-max=10 的日期字段长度阈值，需专业复核（candidate-needs-professional-review）。")
    add(id="GOV-ENTITY-LAYER", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:check-governance-rule", line=line_of("at-validate/governance.lsp", '"GOV-ENTITY-LAYER"'),
        rule_type="entity-in-layer", code="GOV-ENTITY-LAYER",
        description="指定类型图元不在允许图层 layers 内",
        keys=["types", "layers"],
        thresholds={"types": gov_ent_types, "layers": gov_ent_layers},
        status="example-not-verified", needs_mapping=False,
        source="at-validate/governance.lsp governance-default-rules（示例值，不冒充规范强条）；项目/院标治理约定（project-governance，candidate-needs-professional-review）；候选规范原则依据：GB/T 50001-2017《房屋建筑制图统一标准》13 计算机辅助制图文件图层 13.0.1（图层组织与命名原则）、附录B B.0.1（通用图层名称宜符合表B.0.1）、术语2.0.17（图层定义）、术语2.0.19（图层级协同）、术语2.0.21（图层过滤器）",
        notes="示例值，待专业校核：types=(\"TEXT\" \"MTEXT\")、layers=(\"*\") 来自 governance-default-rules 示例（governance-sample.lsp 同为示例）。本规则属项目/企业制图治理约定（project-governance），无直接国家强制条文，不能冒充国家标准强条：候选 GB/T 50001-2017 13.0.1 仅规定图层宜按用途/设计阶段/专业属性和使用对象组织、名称宜使用汉字/英文字母/数字和连字符“-”组合且汉字与英文字母不得混用、同一工程使用统一命名格式并保持不变；附录B B.0.1 以“宜符合表B.0.1的规定”给出通用图层名称列表；术语2.0.17 定义图层为相关图形元素数据的一种组织结构（同层实体具统一颜色/线型/线宽/状态），术语2.0.19 为图层级协同定义，术语2.0.21 为图层过滤器定义。上述候选条款均未强制规定“TEXT/MTEXT 等指定类型图元必须位于哪些图层”，不能直接从国家规范推出类型→允许图层清单；需专业复核（candidate-needs-professional-review）。另注：示例 layers=(\"*\") 通配符实际匹配任意图层，按当前判定逻辑内置示例不会报出违规，仅为占位示例，实际允许图层清单需结合院标/项目标准配置。")
    add(id="GOV-SCORE", package="at-validate", source_file="at-validate/governance.lsp",
        symbol="at-validate:ai-governance-check", line=line_of("at-validate/governance.lsp", "score 100.0"),
        rule_type="scoring", description="治理评分 score = max(0, 100 - Σ 规则 weight)；weight 缺省取配置",
        keys=["weight"],
        thresholds={"base_score": gov_base_score, "weight_default": gov_weight_default,
                    "floor": 0},
        status="implemented", source="at-validate/governance.lsp ai-governance-check")

    # ---------------- at-validate/profiles.lsp ----------------
    prof_text = read("at-validate/profiles.lsp")
    profiles = [
        ("ARCH", "建筑", "A", "PROFILE-ARCH"),
        ("STRUCT", "结构", "S", "PROFILE-STRUCT"),
        ("MEP", "暖通", "H", "PROFILE-MEP"),
        ("ELEC", "电气", "E", "PROFILE-ELEC"),
        ("PLUMB", "给排水", "P", "PROFILE-PLUMB"),
    ]
    for key, zh, alias, rid in profiles:
        marker = f'("{key}" "{zh}"'
        pos = prof_text.find(marker)
        if pos < 0:
            raise SystemExit(f"profile branch not found: {marker}")
        nxt = prof_text.find("((member profile '(", pos + len(marker))
        branch = prof_text[pos:nxt if nxt > 0 else len(prof_text)]
        patterns = quoted_list(must_regex(r'"patterns"\s+\x27\(([^)]*)\)',
                                         branch, f"{key} patterns").group(1))
        required_lists = [quoted_list(x) for x in
                          re.findall(r'"required"\s+\x27\(([^)]*)\)', branch)]
        layer_lists = [quoted_list(x) for x in
                       re.findall(r'"layers"\s+\x27\(([^)]*)\)', branch)]
        styles = quoted_list(must_regex(r'"styles"\s+\x27\(([^)]*)\)',
                                       branch, f"{key} styles").group(1))
        src_quote = must_regex(r'"([^"]*专业示例包[^"]*)"', branch, f"{key} source label").group(1)
        rule_count = len(re.findall(r'\(list\s+\(cons "type"', branch))
        rule_source = f"at-validate/profiles.lsp（{src_quote}）"
        rule_notes = None
        if rid == "PROFILE-ARCH":
            rule_source = ("at-validate/profiles.lsp 专业示例规则包（profile-aggregate，"
                           "非规范结论；图层名称候选依据 GBT50001-2017 附录B B.0.3 建筑专业图层名称列表、"
                           "B.0.1 通用图层名称列表，需专业复核）")
            rule_notes = ("专业示例规则包由多条规则组合而成，应拆分为具体子规则分别映射到对应专业制图标准："
                          "6 项规则含 layer-pattern 图层命名、entity-in-layer 实体图层、dim-style 标注样式、"
                          "title-version 图签版本、block-library 块库；仅图层命名可关联 GBT50001-2017 附录B "
                          "B.0.3/B.0.1 的推荐性图层名称列表（原文为“宜符合”，非强制），"
                          "其余子规则（实体图层/标注样式/图签版本/块库及其阈值）无候选条文，"
                          "均为示例值，待专业校核。")
        elif rid == "PROFILE-STRUCT":
            rule_source = ("at-validate/profiles.lsp 专业示例规则包（profile-aggregate，"
                           "非规范结论；候选条文依据 GBT50105-2010《建筑结构制图标准》"
                           "2.0.3 图线、1.0.5 总则、1.0.2 适用范围、附录A 常用构件代号，"
                           "需专业复核）")
            rule_notes = ("专业示例规则包由多条规则组合而成，应拆分为具体子规则分别映射到对应专业制图标准："
                          "6 项规则含 layer-pattern 图层命名、entity-in-layer 实体图层、dim-style 标注样式、"
                          "title-version 图签版本、block-library 块库。候选条文 GBT50105-2010 "
                          "2.0.3（建筑结构专业制图应选用表2.0.3所示图线）、1.0.5（除本标准外尚应符合"
                          "国家现行有关标准）、1.0.2（适用于手工制图和计算机制图）、附录A（常用构件代号）"
                          "仅为原则性/制图范围/构件代号依据，未给出图层名 S-*/S-WALL 等、标注样式列表、"
                          "图签必填字段或块库阈值；候选中的 CJJT67-2015 4.1.3（风景园林图纸图签栏布局）"
                          "属其他专业，仅供图签栏格式参考。本包全部阈值（图层名、允许图层、标注样式列表、"
                          "图签必填字段、块库规则等）均为示例值，待专业校核"
                          "（candidate-needs-professional-review）。")
        elif rid == "PROFILE-MEP":
            rule_source = ("at-validate/profiles.lsp 专业示例规则包（profile-aggregate，"
                           "非规范结论；候选条文依据 GBT50114-2010《暖通空调制图标准》"
                           "2.1.1/2.1.4/2.1.5 图线与线型、4.1.3 图样一致性、3.3.1 设备图例，"
                           "需专业复核）")
            rule_notes = ("专业示例规则包由多条规则组合而成，应拆分为具体子规则分别映射到对应专业制图标准："
                          "6 项规则含 layer-pattern 图层命名、entity-in-layer 实体图层、dim-style 标注样式、"
                          "title-version 图签版本、block-library 块库。候选条文 GBT50114-2010 "
                          "2.1.1（线宽 b/线宽组按比例与类别确定）、2.1.4（同图不同线宽组细线可统一）、"
                          "2.1.5（线型及含义宜符合表2.1.5）、4.1.3（同一套图纸线宽组/图例/符号应一致）、"
                          "3.3.1（设备图例宜按表3.3.1采用）仅为原则性/图例依据，均为推荐性表述（宜），"
                          "未给出图层命名 H-*/H-DUCT 等、标注样式、图签版本或块库阈值；"
                          "本包全部阈值（图层名、允许图层、标注样式列表、图签必填字段等）为示例值，"
                          "待专业校核（candidate-needs-professional-review）。")
        elif rid == "PROFILE-ELEC":
            rule_source = ("at-validate/profiles.lsp 专业示例规则包（profile-aggregate，"
                           "非规范结论；候选条文依据 GBT50786-2012《建筑电气制图标准》"
                           "1.0.3/1.0.4 总则、3.1.5 图线、3.2.2 比例、5.4.4 系统图，"
                           "需专业复核）")
            rule_notes = ("专业示例规则包由多条规则组合而成，应拆分为具体子规则分别映射到对应专业制图标准："
                          "6 项规则含 layer-pattern 图层命名、entity-in-layer 实体图层、dim-style 标注样式、"
                          "title-version 图签版本、block-library 块库。候选条文 GBT50786-2012 "
                          "1.0.3（本标准适用于建筑电气专业计算机制图和手工制图方式绘制的图样）、"
                          "1.0.4（除本标准外尚应符合国家现行有关标准）、3.1.5（常用制图图线、线型及线宽宜符合表3.1.5）、"
                          "3.2.2（电气总平面图、电气平面图应按比例制图并标注制图比例）、"
                          "5.4.4（电气系统图宜标注设备、路由(回路)参照代号/编号并采用系统图形符号）"
                          "仅为适用范围/原则性/图线图例依据，均未给出图层命名 E-*/E-WIRE 等、"
                          "实体允许图层清单、标注样式列表、图签必填字段或块库规则等具体阈值；"
                          "本包全部阈值（图层名、允许图层、标注样式列表、图签必填字段等）均为示例值，"
                          "待专业校核（candidate-needs-professional-review）。")
        elif rid == "PROFILE-PLUMB":
            rule_source = ("at-validate/profiles.lsp 专业示例规则包（profile-aggregate，"
                           "非规范结论；候选条文依据 GBT50106-2010《建筑给水排水制图标准》"
                           "3.0.11 仪表图例、2.2.1 常用比例、1.0.5 总则、1.0.2/1.0.3 适用范围，"
                           "需专业复核）")
            rule_notes = ("专业示例规则包由多条规则组合而成，应拆分为具体子规则分别映射到对应专业制图标准："
                          "6 项规则含 layer-pattern 图层命名、entity-in-layer 实体图层、dim-style 标注样式、"
                          "title-version 图签版本、block-library 块库。候选条文 GBT50106-2010 "
                          "3.0.11（给水排水专业所用仪表的图例宜符合表3.0.11的要求）、"
                          "2.2.1（建筑给水排水专业制图常用的比例宜符合表2.2.1的规定）、"
                          "1.0.5（建筑给水排水专业制图除应符合本标准外尚应符合国家现行有关标准的规定）、"
                          "1.0.2（适用于计算机制图和手工制图方式绘制的图样）、"
                          "1.0.3（适用于新建/改建/扩建工程各阶段设计图、竣工图、总图、实测图及通用设计图/标准设计图）"
                          "仅为推荐性图例/比例/适用范围及总则原则依据（图例与比例原文为“宜”），"
                          "均未给出图层命名 P-*/W-PIPE 等、实体允许图层清单、标注样式列表、"
                          "图签必填字段或块库规则等具体阈值；本包全部阈值（图层名、允许图层、"
                          "标注样式列表、图签必填字段等）均为示例值，待专业校核"
                          "（candidate-needs-professional-review）。")
        add(id=rid, package="at-validate", source_file="at-validate/profiles.lsp",
            symbol="at-validate:governance-profile-rules",
            line=line_of("at-validate/profiles.lsp", marker),
            rule_type="governance-profile",
            description=f"{zh}专业示例规则包（{rule_count} 条规则）：图层/实体图层/标注样式/图签版本/块库",
            keys=["layer-pattern", "entity-in-layer", "dim-style", "title-version", "block-library"],
            thresholds={"rule_count": rule_count,
                        "layer_patterns": patterns,
                        "required_layers": required_lists[0] if required_lists else [],
                        "title_required": required_lists[1] if len(required_lists) > 1 else [],
                        "dim_styles": styles,
                        "entity_layers": layer_lists},
            status="example-not-verified", needs_mapping=True,
            source=rule_source,
            **({"notes": rule_notes} if rule_notes else {}))

    # ---------------- at-proxy/risk.lsp ----------------
    proxy_text = read("at-proxy/risk.lsp")
    ratio_high = float(must_regex(r'\(>\s*ratio\s+([0-9.]+)\)', proxy_text,
                                  "proxy risk ratio threshold").group(1))
    review_max = int(must_regex(r'@proxy:review-max\s+(\d+)', proxy_text,
                                "proxy review-max").group(1))
    known_types = must_regex(r'@proxy:known-types\s+"([^"]+)"', proxy_text,
                             "proxy known-types").group(1)
    add(id="at-proxy:risk-level", package="at-proxy", source_file="at-proxy/risk.lsp",
        symbol="at-proxy:--risk-level", line=line_of("at-proxy/risk.lsp", "(defun at-proxy:--risk-level"),
        rule_type="risk-level",
        description="代理解析风险等级：无代理/未知类型为 low；failed=0 且存在未知类型为 high；else failed/total>阈值 high，其余 medium",
        keys=["total", "failed", "unknown_entities"],
        thresholds={"levels": ["low", "medium", "high"],
                    "failed_ratio_high_gt": ratio_high,
                    "unknown_entities_high_gt": 0},
        status="implemented", source="at-proxy/risk.lsp at-proxy:--risk-level")
    add(id="at-proxy:review-list", package="at-proxy", source_file="at-proxy/risk.lsp",
        symbol="at-proxy:ai-risk-report", line=line_of("at-proxy/risk.lsp", "(defun at-proxy:ai-risk-report"),
        rule_type="proxy-review",
        description="failed/nontext 代理进入待审清单，清单最大条数受 @proxy:review-max 限制",
        keys=["review_list", "truncated"],
        thresholds={"review_max": review_max,
                    "reasons": ["decode-failed", "nontext-proxy"]},
        status="implemented", source="at-proxy/risk.lsp at-proxy:ai-risk-report + @proxy:review-max")
    add(id="at-proxy:unknown-types", package="at-proxy", source_file="at-proxy/risk.lsp",
        symbol="at-proxy:--unknown-entities",
        line=line_of("at-proxy/risk.lsp", "@proxy:known-types"),
        rule_type="entity-whitelist",
        description="不在已知实体类型白名单内的实体类型计入 unknown_entities",
        keys=["known-types"],
        thresholds={"known_types": [x.strip() for x in known_types.split(",") if x.strip()]},
        status="implemented", source="at-proxy/risk.lsp @proxy:known-types")

    # ---------------- at-pm/version.lsp ----------------
    pm_text = read("at-pm/version.lsp")
    pm_required = quoted_list(must_regex(r'"required"\s+\x27\(([^)]*)\)', pm_text,
                                         "pm required fields").group(1))
    pm_rev_max = int(must_regex(r'\(and\s+\(>\s+n\s+0\)\s+\(<=\s+n\s+(\d+)\)\)',
                                pm_text, "pm rev max length").group(1))
    pm_date_len = must_regex(r"\(member\s+n\s+'\(\s*(\d+)\s+(\d+)\s*\)\)",
                             pm_text, "pm date lengths").groups()
    pm_month = must_regex(r'\(atoi\s+\(substr\s+digits\s+5\s+2\)\)\s+(\d+)\)\s+\(<=\s+\(atoi\s+\(substr\s+digits\s+5\s+2\)\)\s+(\d+)\)',
                          pm_text, "pm date month range").groups()
    pm_day = must_regex(r'\(atoi\s+\(substr\s+digits\s+7\s+2\)\)\s+(\d+)\)\s+\(<=\s+\(atoi\s+\(substr\s+digits\s+7\s+2\)\)\s+(\d+)\)',
                        pm_text, "pm date day range").groups()
    pm_source = "at-pm/version.lsp at-pm:ai-revision-audit（atlisp.drawing-meta.v1）"
    for code, desc, keys, th_sp in [
        ("META-MISSING", "图框必填字段缺失或为空", ["required"],
         {"required": pm_required}),
        ("REV-FORMAT", "版次为空或格式非法（1-8 位字母/数字/-_.）", ["版次"],
         {"min_length": 1, "max_length": pm_rev_max, "chars": "A-Za-z0-9-_."}),
        ("DATE-FORMAT", "日期格式非法（YYYY-MM-DD / YYYY/MM/DD / YYYYMMDD 且月日有效）", ["日期"],
         {"lengths": [int(pm_date_len[0]), int(pm_date_len[1])],
          "separators": ["-", "/"],
          "month_min": int(pm_month[0]), "month_max": int(pm_month[1]),
          "day_min": int(pm_day[0]), "day_max": int(pm_day[1])}),
        ("DRAWING-NO-DUP", "图号重复", ["图号"], {"unique_field": "图号"}),
        ("REV-DUP", "同图号同版次重复", ["图号", "版次"], {"unique_pair": ["图号", "版次"]}),
    ]:
        add(id=code, package="at-pm", source_file="at-pm/version.lsp",
            symbol="at-pm:ai-revision-audit",
            line=line_of("at-pm/version.lsp", f'(@pm:--ver-viol "{code}"'),
            rule_type="drawing-meta", code=code, description=desc,
            keys=keys, thresholds=th_sp,
            status="implemented", source=pm_source)

    # ---------------- at-bms/extend.lsp ----------------
    bms_text = read("at-bms/extend.lsp")
    for code, desc in [
        ("BMS-ID-DUP", "设备编号重复"),
        ("BMS-NO-ROOM", "点位无房间归属"),
        ("BMS-NO-PROTOCOL", "有类型但缺协议或设备类型为未知"),
        ("BMS-UNKNOWN-TYPE", "未知设备类型"),
    ]:
        add(id=code, package="at-bms", source_file="at-bms/extend.lsp",
            symbol="at-bms:ai-validation",
            line=line_of("at-bms/extend.lsp", f'"{code}"'),
            rule_type="bms-validation", code=code, description=desc,
            keys=["ss", "opts"], thresholds={},
            status="implemented",
            source="at-bms/extend.lsp at-bms:ai-validation（atlisp.bms-validation.v1）")

    # ---------------- at-library ----------------
    lib_audit = read("at-library/audit.lsp")
    audit_max_suggest = int(must_regex(r'\*at-library:audit-max-suggest\*\s+(\d+)',
                                       lib_audit, "at-library audit max suggest").group(1))
    add(id="at-library:audit-status", package="at-library", source_file="at-library/audit.lsp",
        symbol="at-library:ai-audit-drawing",
        line=line_of("at-library/audit.lsp", "*at-library:audit-max-suggest*"),
        rule_type="block-audit",
        description="图块合规审查状态：standard-candidate（标准节点候选）/ library（图库符号）/ unknown（未入库，附最多 N 条图库建议）",
        keys=["status", "suggestions"],
        thresholds={"statuses": ["standard-candidate", "library", "unknown"],
                    "audit_max_suggest": audit_max_suggest},
        status="implemented", source="at-library/audit.lsp at-library:ai-audit-drawing")
    lib_reuse = read("at-library/reuse.lsp")
    dup_similarity = float(must_regex(r'"similarity"\s+([0-9.]+)', lib_reuse,
                                     "duplicate block similarity").group(1))
    add(id="at-library:duplicate-blocks", package="at-library",
        source_file="at-library/reuse.lsp", symbol="at-library:ai-duplicate-blocks",
        line=line_of("at-library/reuse.lsp", "(defun at-library:ai-duplicate-blocks"),
        rule_type="duplicate-block",
        description="按块定义结构签名（图元类型计数 + ATTDEF 标签集）识别同几何/同结构异名块",
        keys=["signature", "blocks", "similarity", "reason"],
        thresholds={"similarity": dup_similarity, "reason": "same-structure"},
        status="implemented", source="at-library/reuse.lsp at-library:ai-duplicate-blocks")

    return rules


def validate_registry(doc):
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    import validate_schemas  # local helper, standard library only
    schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
    return validate_schemas.validate(doc, schema, "$")


def build_registry():
    rules = build_rules()
    by_pkg = Counter(r["package"] for r in rules)
    by_status = Counter(r["status"] for r in rules)
    doc = {
        "schema": SCHEMA_ID,
        "generated": datetime.now().astimezone().isoformat(timespec="seconds"),
        "source": {
            "description": "从 packages 源码抽取的合规/治理规则资产：违规码、阈值、出处与校核状态；示例值不冒充规范强条。",
            "packages": sorted(by_pkg),
            "note": "由 scripts/gen_compliance_rules.py 生成；--check 可校验过期。",
        },
        "summary": {
            "rule_count": len(rules),
            "by_package": dict(sorted(by_pkg.items())),
            "by_status": dict(sorted(by_status.items())),
        },
        "rules": rules,
    }
    return doc


def normalize_for_check(doc):
    copy = json.loads(json.dumps(doc))
    copy.pop("generated", None)
    return copy


def dump(doc):
    return json.dumps(doc, ensure_ascii=False, indent=2) + "\n"


def main(argv=None):
    ap = argparse.ArgumentParser(description="Generate compliance rules registry")
    ap.add_argument("--output", default=str(OUT), help="输出路径（- 表示 stdout）")
    ap.add_argument("--check", action="store_true", help="比对现有 registry，过期时退出 1")
    args = ap.parse_args(argv)

    doc = build_registry()
    errors = validate_registry(doc)
    if errors:
        print("FAIL: generated registry violates schema:", file=sys.stderr)
        for e in errors[:20]:
            print(" -", e, file=sys.stderr)
        return 1

    if args.check:
        out_path = Path(args.output)
        if not out_path.is_file():
            print(f"FAIL: {out_path} 不存在，请先运行 gen_compliance_rules.py", file=sys.stderr)
            return 1
        try:
            existing = json.loads(out_path.read_text(encoding="utf-8"))
        except Exception as e:
            print(f"FAIL: 无法解析 {out_path}: {e}", file=sys.stderr)
            return 1
        if normalize_for_check(existing) == normalize_for_check(doc):
            print(f"OK: compliance rules registry 与源码一致 ({len(doc['rules'])} rules)")
            return 0
        print("STALE: docs/compliance-rules.json 与源码不一致，请重新运行 "
              "python3 scripts/gen_compliance_rules.py", file=sys.stderr)
        old_ids = {r.get("id") for r in existing.get("rules", [])}
        new_ids = {r["id"] for r in doc["rules"]}
        for rid in sorted(new_ids - old_ids):
            print(f"  + {rid}", file=sys.stderr)
        for rid in sorted(old_ids - new_ids):
            print(f"  - {rid}", file=sys.stderr)
        if old_ids == new_ids:
            print("  same rule ids but thresholds/metadata changed", file=sys.stderr)
        return 1

    content = dump(doc)
    if args.output == "-":
        sys.stdout.write(content)
    else:
        out_path = Path(args.output)
        out_path.parent.mkdir(parents=True, exist_ok=True)
        out_path.write_text(content, encoding="utf-8")
        print(f"wrote {out_path} ({len(doc['rules'])} rules, "
              f"packages={list(doc['summary']['by_package'])})")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

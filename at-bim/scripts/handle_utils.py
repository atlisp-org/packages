#!/usr/bin/env python3
"""DWG 句柄回填纯逻辑辅助（不依赖 ifcopenshell，便于单测）。"""
from __future__ import annotations


def legacy_handle_props(existing_props, new_handle):
    """返回保留旧句柄所需的属性更新字典。

    当前 `1-建筑.dwg` 的 DXFOUT 句柄会随重新保存变化（如旧 `41B6` →
    当前 `5175`）。把 `TianzhengHandle`/`DWGHandle` 更新为当前句柄时，
    若旧句柄不同则写入 `LegacyHandle`，既不丢历史映射，也不会让联动 DXF
    继续引用当前 DXFOUT 中不存在的句柄。
    """
    new = str(new_handle or '').strip()
    if not new:
        return {}
    existing = existing_props or {}
    old = str(existing.get('TianzhengHandle')
              or existing.get('DWGHandle') or '').strip()
    if not old or old.upper() == new.upper():
        return {}
    # 已有 LegacyHandle 时不覆盖，保留最初的历史句柄（如 41B6）。
    if str(existing.get('LegacyHandle') or '').strip():
        return {}
    return {'LegacyHandle': old}

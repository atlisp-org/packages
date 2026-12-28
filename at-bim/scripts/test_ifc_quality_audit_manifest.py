#!/usr/bin/env python3
"""ifc_quality_audit manifest/报告接入的纯逻辑单测（不需要 IFC 模型）。"""
from __future__ import annotations

import importlib.util
import unittest
from pathlib import Path

SCRIPT = Path(__file__).resolve().parent / 'ifc_quality_audit.py'
spec = importlib.util.spec_from_file_location('ifc_quality_audit', SCRIPT)
audit = importlib.util.module_from_spec(spec)
spec.loader.exec_module(audit)


def sample_result(ok=False):
    rules = [
        {'id': 'IFC-GUID-01', 'severity': 'P0', 'category': '标识',
         'title': '产品 GlobalId 非空且唯一', 'status': 'PASS',
         'evidence': 'products=10'},
        {'id': 'IFC-SLAB-01', 'severity': 'P1', 'category': '楼地面',
         'title': '每层存在楼地面 IfcSlab', 'status': 'PASS' if ok else 'FAIL',
         'evidence': 'slabs=1'},
        {'id': 'IFC-MAP-01', 'severity': 'P1', 'category': 'DWG 映射',
         'title': 'DWG↔IFC 映射完整', 'status': 'UNKNOWN',
         'evidence': '未提供 --map 映射表'},
    ]
    return {
        'format': 'at-bim-ifc-audit-v1',
        'ifc': '/tmp/arch.ifc',
        'ok': ok,
        'summary': {'passed': 2 if ok else 1, 'failed': 0 if ok else 1,
                    'unknown': 1, 'p0_p1_fail': 0 if ok else 1},
        'rules': rules,
        'issues': [r for r in rules if r['status'] == 'FAIL'],
        'manual_unknown': [r for r in rules if r['status'] == 'UNKNOWN'],
        'report': '## IFC 质量审查 · arch.ifc\n\n- 规则：PASS 1 / FAIL 1\n',
    }


class IfcAuditManifestTest(unittest.TestCase):
    def test_build_findings_maps_severity_and_suggestion(self):
        findings = audit.build_findings(sample_result(ok=False))

        self.assertEqual(len(findings), 1)
        self.assertEqual(findings[0]['severity'], 'medium')
        self.assertEqual(findings[0]['category'], '楼地面')
        self.assertEqual(findings[0]['affected'], '/tmp/arch.ifc')
        self.assertIn('IFC-SLAB-01', findings[0]['description'])
        self.assertTrue(findings[0]['suggestion'])

    def test_merge_creates_manifest_when_absent(self):
        merged = audit.merge_ifc_audit_manifest(
            None, sample_result(ok=False), generated_at='2026-12-27T00:00:00.000Z')

        self.assertEqual(merged['schemaVersion'], 1)
        self.assertEqual(merged['generatedAt'], '2026-12-27T00:00:00.000Z')
        self.assertFalse(merged['ok'])
        self.assertEqual(merged['auditStatus'], 'issues')
        self.assertEqual(merged['drawing']['path'], '/tmp/arch.ifc')
        self.assertEqual(merged['ifcAudit']['format'], 'at-bim-ifc-audit-v1')
        self.assertEqual(len(merged['ifcAudit']['findings']), 1)
        self.assertEqual([c['id'] for c in merged['checks']],
                         ['IFC-GUID-01', 'IFC-SLAB-01', 'IFC-MAP-01'])
        self.assertEqual([i['id'] for i in merged['issues']], ['IFC-SLAB-01'])
        self.assertEqual([u['id'] for u in merged['unknown']], ['IFC-MAP-01'])

    def test_merge_preserves_existing_fields_and_is_idempotent(self):
        existing = {
            'schemaVersion': 1,
            'generatedAt': '2026-12-18T02:03:04.005Z',
            'discipline': 'arch',
            'sheetType': 'plan',
            'supported': True,
            'ok': True,
            'auditStatus': 'passed',
            'project': {'name': 'P', 'code': 'P-01'},
            'drawing': {'name': '首层平面图.dwg', 'path': ''},
            'checks': [{'id': 'FRAME-01', 'status': 'PASS'}],
            'issues': [],
            'unknown': [],
        }
        merged = audit.merge_ifc_audit_manifest(existing, sample_result(ok=False))
        again = audit.merge_ifc_audit_manifest(merged, sample_result(ok=False))

        self.assertEqual(merged['project'], {'name': 'P', 'code': 'P-01'})
        self.assertEqual(merged['drawing']['name'], '首层平面图.dwg')
        self.assertEqual(merged['checks'][0]['id'], 'FRAME-01')
        self.assertFalse(merged['ok'])
        self.assertEqual(merged['auditStatus'], 'issues')
        # 重复合并不产生重复的 IFC-* 项
        ids = [c['id'] for c in again['checks']]
        self.assertEqual(ids.count('IFC-SLAB-01'), 1)
        self.assertEqual(again, merged)

    def test_merge_ok_audit_keeps_passed_status(self):
        existing = {'ok': True, 'auditStatus': 'passed', 'checks': [], 'issues': [], 'unknown': []}
        merged = audit.merge_ifc_audit_manifest(existing, sample_result(ok=True))

        self.assertTrue(merged['ok'])
        self.assertEqual(merged['auditStatus'], 'passed')
        self.assertEqual(merged['issues'], [])

    def test_report_section_includes_findings_and_manifest_note(self):
        section = audit.format_deep_audit_section(
            sample_result(ok=False), 'C:/tmp/manifest.json')

        self.assertIn('## IFC 质量审查', section)
        self.assertIn('### IFC 审查问题清单', section)
        self.assertIn('IFC-SLAB-01', section)
        self.assertIn('IFC 审查 manifest：C:/tmp/manifest.json', section)
        self.assertTrue(section.endswith('\n'))


if __name__ == '__main__':
    unittest.main()

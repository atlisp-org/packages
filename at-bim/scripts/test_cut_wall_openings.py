#!/usr/bin/env python3
"""cut_wall_openings.py 的纯逻辑/几何单测（临时生成 IFC 夹具，无需外部模型）。"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import tempfile
import unittest
from pathlib import Path

with contextlib.redirect_stdout(io.StringIO()):
    import ifcopenshell
    import ifcopenshell.geom as geom
    import ifcopenshell.guid as guid

SCRIPT = Path(__file__).resolve().parent / 'cut_wall_openings.py'
spec = importlib.util.spec_from_file_location('cut_wall_openings', SCRIPT)
cut = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cut)


def _polyline(model, pts):
    cart = [model.create_entity('IfcCartesianPoint', (float(x), float(y)))
            for x, y in pts]
    return model.create_entity('IfcPolyline', cart + [cart[0]])


def _extruded_shape(model, ctx, pts, depth, z=0.0, name='E'):
    curve = _polyline(model, pts)
    profile = model.create_entity(
        'IfcArbitraryClosedProfileDef', ProfileType='AREA',
        ProfileName=name, OuterCurve=curve)
    pos = model.create_entity(
        'IfcAxis2Placement3D',
        Location=model.create_entity('IfcCartesianPoint', (0.0, 0.0, z)))
    direction = model.create_entity('IfcDirection', (0.0, 0.0, 1.0))
    solid = model.create_entity(
        'IfcExtrudedAreaSolid', SweptArea=profile, Position=pos,
        ExtrudedDirection=direction, Depth=float(depth))
    rep = model.create_entity(
        'IfcShapeRepresentation', ContextOfItems=ctx,
        RepresentationIdentifier='Body', RepresentationType='SweptSolid',
        Items=[solid])
    return model.create_entity(
        'IfcProductDefinitionShape', Representations=[rep])


def _pfs_shape(model, ctx, x0, x1, y0, y1, height):
    coords = [
        (x0, y0, 0.0), (x1, y0, 0.0), (x1, y1, 0.0), (x0, y1, 0.0),
        (x0, y0, height), (x1, y0, height), (x1, y1, height), (x0, y1, height),
    ]
    pt_list = model.create_entity('IfcCartesianPointList3D', CoordList=coords)
    faces = [
        model.create_entity('IfcIndexedPolygonalFace', CoordIndex=(1, 2, 3, 4)),
        model.create_entity('IfcIndexedPolygonalFace', CoordIndex=(5, 8, 7, 6)),
        model.create_entity('IfcIndexedPolygonalFace', CoordIndex=(1, 5, 6, 2)),
        model.create_entity('IfcIndexedPolygonalFace', CoordIndex=(2, 6, 7, 3)),
        model.create_entity('IfcIndexedPolygonalFace', CoordIndex=(3, 7, 8, 4)),
        model.create_entity('IfcIndexedPolygonalFace', CoordIndex=(4, 8, 5, 1)),
    ]
    pfs = model.create_entity(
        'IfcPolygonalFaceSet', Coordinates=pt_list, Faces=faces)
    rep = model.create_entity(
        'IfcShapeRepresentation', ContextOfItems=ctx,
        RepresentationIdentifier='Body', RepresentationType='Tessellation',
        Items=[pfs])
    return model.create_entity(
        'IfcProductDefinitionShape', Representations=[rep])


def _fixture(path, wall='extruded', openings=('door', 'window')):
    """生成最小 IFC4 夹具：一面墙 + 洞口盒（可选门/窗）+ IfcRelVoidsElement。"""
    m = ifcopenshell.file(schema='IFC4')
    person = m.create_entity('IfcPerson')
    org = m.create_entity('IfcOrganization', Name='Test')
    po = m.create_entity(
        'IfcPersonAndOrganization', ThePerson=person, TheOrganization=org)
    app = m.create_entity(
        'IfcApplication', ApplicationDeveloper=org, Version='1',
        ApplicationFullName='test', ApplicationIdentifier='test')
    owner = m.create_entity(
        'IfcOwnerHistory', OwningUser=po, OwningApplication=app,
        ChangeAction='ADDED', CreationDate=0)
    units = [
        m.create_entity('IfcSIUnit', UnitType='LENGTHUNIT', Name='METRE'),
        m.create_entity('IfcSIUnit', UnitType='AREAUNIT', Name='SQUARE_METRE'),
        m.create_entity('IfcSIUnit', UnitType='VOLUMEUNIT', Name='CUBIC_METRE'),
    ]
    ua = m.create_entity('IfcUnitAssignment', Units=units)
    origin = m.create_entity('IfcCartesianPoint', (0.0, 0.0, 0.0))
    axis = m.create_entity('IfcAxis2Placement3D', Location=origin)
    ctx = m.create_entity(
        'IfcGeometricRepresentationContext', ContextIdentifier=None,
        ContextType='Model', CoordinateSpaceDimension=3, Precision=1e-5,
        WorldCoordinateSystem=axis, TrueNorth=None)
    sub = m.create_entity(
        'IfcGeometricRepresentationSubContext', ContextIdentifier='Body',
        ContextType='Model', ParentContext=ctx, TargetView='MODEL_VIEW')
    proj = m.create_entity(
        'IfcProject', GlobalId=guid.new(), OwnerHistory=owner, Name='Test',
        UnitsInContext=ua)
    site_pl = m.create_entity(
        'IfcLocalPlacement',
        RelativePlacement=m.create_entity('IfcAxis2Placement3D', Location=origin))
    site = m.create_entity(
        'IfcSite', GlobalId=guid.new(), OwnerHistory=owner, Name='Site',
        ObjectPlacement=site_pl)
    bldg_pl = m.create_entity(
        'IfcLocalPlacement', PlacementRelTo=site_pl,
        RelativePlacement=m.create_entity('IfcAxis2Placement3D', Location=origin))
    bldg = m.create_entity(
        'IfcBuilding', GlobalId=guid.new(), OwnerHistory=owner, Name='Bldg',
        ObjectPlacement=bldg_pl)
    st_pl = m.create_entity(
        'IfcLocalPlacement', PlacementRelTo=bldg_pl,
        RelativePlacement=m.create_entity('IfcAxis2Placement3D', Location=origin))
    storey = m.create_entity(
        'IfcBuildingStorey', GlobalId=guid.new(), OwnerHistory=owner, Name='L1',
        ObjectPlacement=st_pl, Elevation=0.0)
    for parent, child in ((proj, site), (site, bldg), (bldg, storey)):
        m.create_entity(
            'IfcRelAggregates', GlobalId=guid.new(), OwnerHistory=owner,
            RelatingObject=parent, RelatedObjects=[child])

    wall_pts = [(0.0, 0.0), (4.0, 0.0), (4.0, 0.2), (0.0, 0.2)]
    wall_pts2 = [(0.0, 0.0), (2.0, 0.0), (2.0, 0.2), (0.0, 0.2)]
    if wall == 'tessellation':
        wall_shape = _pfs_shape(m, sub, 0.0, 2.0, 0.0, 0.2, 3.0)
        wpts = wall_pts2
    else:
        wall_shape = _extruded_shape(m, sub, wall_pts, 3.0, name='W')
        wpts = wall_pts
    wpl = m.create_entity(
        'IfcLocalPlacement', PlacementRelTo=st_pl,
        RelativePlacement=m.create_entity('IfcAxis2Placement3D', Location=origin))
    wall_prod = m.create_entity(
        'IfcWall', GlobalId=guid.new(), OwnerHistory=owner, Name='W1',
        ObjectPlacement=wpl, Representation=wall_shape)
    m.create_entity(
        'IfcRelContainedInSpatialStructure', GlobalId=guid.new(),
        OwnerHistory=owner, RelatingStructure=storey,
        RelatedElements=[wall_prod])

    defs = {
        'door': ((1.0, -0.05), (2.0, -0.05), (2.0, 0.25), (1.0, 0.25), 0.0, 2.1),
        'window': ((2.5, -0.05), (3.5, -0.05), (3.5, 0.25), (2.5, 0.25), 0.9, 1.5),
        'small': ((0.5, -0.05), (1.5, -0.05), (1.5, 0.25), (0.5, 0.25), 0.0, 2.1),
    }
    for kind in openings:
        d = defs[kind]
        pts = [(x, y) for x, y in d[:4]]
        sill, h = d[4], d[5]
        op_shape = _extruded_shape(m, sub, pts, h, name='O')
        opl = m.create_entity(
            'IfcLocalPlacement', PlacementRelTo=st_pl,
            RelativePlacement=m.create_entity(
                'IfcAxis2Placement3D',
                Location=m.create_entity('IfcCartesianPoint', (0.0, 0.0, sill))))
        opening = m.create_entity(
            'IfcOpeningElement', GlobalId=guid.new(), OwnerHistory=owner,
            Name='O-' + kind, ObjectPlacement=opl, Representation=op_shape,
            PredefinedType='OPENING')
        m.create_entity(
            'IfcRelVoidsElement', GlobalId=guid.new(), OwnerHistory=owner,
            RelatingBuildingElement=wall_prod, RelatedOpeningElement=opening)
    m.write(path)
    return wall_prod.GlobalId, wpts


def _wall_volume_without_voids(path):
    """去掉 IfcRelVoidsElement 后用 IfcOpenShell 三角网独立量墙实体体积。"""
    m = ifcopenshell.open(path)
    for rel in list(m.by_type('IfcRelVoidsElement')):
        m.remove(rel)
    settings = geom.settings()
    settings.set('use-world-coords', True)
    total = 0.0
    for sh in geom.iterator(settings, m, include=m.by_type('IfcWall')):
        v = sh.geometry.verts
        f = sh.geometry.faces
        vol = 0.0
        for i in range(0, len(f), 3):
            a, b, c = f[i], f[i + 1], f[i + 2]
            ax, ay, az = v[a * 3:a * 3 + 3]
            bx, by, bz = v[b * 3:b * 3 + 3]
            cx, cy, cz = v[c * 3:c * 3 + 3]
            vol += (ax * (by * cz - bz * cy)
                    - ay * (bx * cz - bz * cx)
                    + az * (bx * cy - by * cx)) / 6.0
        total += abs(vol)
    return total


class CutWallOpeningsTest(unittest.TestCase):
    def test_cut_door_and_window_physically_and_preserve_relations(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = str(Path(tmp) / 'model.ifc')
            wall_gid, _ = _fixture(path)
            m0 = ifcopenshell.open(path)
            opening_gids = sorted(o.GlobalId for o in m0.by_type('IfcOpeningElement'))
            before = _wall_volume_without_voids(path)
            self.assertAlmostEqual(before, 2.4, places=6)

            stats = cut.process_file(path)
            self.assertTrue(stats['changed'])
            self.assertTrue(stats['written'])
            self.assertEqual(stats['walls_cut'], 1)
            self.assertEqual(stats['openings_overlapping'], 2)
            self.assertAlmostEqual(stats['volume_before'], 2.4, places=6)
            self.assertAlmostEqual(stats['volume_after'], 1.68, places=6)

            after = _wall_volume_without_voids(path)
            self.assertAlmostEqual(after, 1.68, places=6)

            m1 = ifcopenshell.open(path)
            self.assertEqual(
                [w.GlobalId for w in m1.by_type('IfcWall')], [wall_gid])
            self.assertEqual(
                sorted(o.GlobalId for o in m1.by_type('IfcOpeningElement')),
                opening_gids)
            self.assertEqual(len(m1.by_type('IfcRelVoidsElement')), 2)
            rep = m1.by_type('IfcWall')[0].Representation.Representations[0]
            self.assertGreater(len(rep.Items), 1)
            self.assertEqual(rep.RepresentationType, 'SweptSolid')

            check = cut.process_file(path, check=True)
            self.assertTrue(check['ok'])
            self.assertEqual(check['walls_uncut'], 0)

    def test_idempotent(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = str(Path(tmp) / 'model.ifc')
            _fixture(path)
            cut.process_file(path)
            vol1 = _wall_volume_without_voids(path)
            stats2 = cut.process_file(path)
            self.assertFalse(stats2['changed'])
            self.assertFalse(stats2['written'])
            self.assertEqual(stats2['walls_unchanged'], 1)
            vol2 = _wall_volume_without_voids(path)
            self.assertAlmostEqual(vol1, vol2, places=9)

    def test_check_detects_uncut_model(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = str(Path(tmp) / 'model.ifc')
            _fixture(path, openings=('door',))
            stats = cut.process_file(path, check=True)
            self.assertFalse(stats['ok'])
            self.assertEqual(stats['walls_uncut'], 1)
            self.assertEqual(stats['openings_overlapping'], 1)
            self.assertFalse(stats['written'])

    def test_tessellation_wall_converted_and_cut(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = str(Path(tmp) / 'tess.ifc')
            _fixture(path, wall='tessellation', openings=('small',))
            before = _wall_volume_without_voids(path)
            self.assertAlmostEqual(before, 1.2, places=6)
            stats = cut.process_file(path)
            self.assertEqual(stats['walls_cut'], 1)
            after = _wall_volume_without_voids(path)
            self.assertAlmostEqual(after, 0.78, places=6)
            m = ifcopenshell.open(path)
            rep = m.by_type('IfcWall')[0].Representation.Representations[0]
            self.assertEqual(rep.RepresentationType, 'SweptSolid')
            self.assertGreater(len(rep.Items), 1)


if __name__ == '__main__':
    unittest.main()

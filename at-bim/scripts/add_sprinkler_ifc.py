#!/usr/bin/env python3
"""向已有 IFC 追加 3-给排水.dwg 的喷淋系统（喷头 + 红色喷淋管道）。

用法:
  python3 scripts/add_sprinkler_ifc.py \
    --sprinkler sprinkler-plans.json \
    --align-world 5144.6325973 -611.9572374 \
    ../3d-viewer/models/fire-protection.ifc ../3d-viewer/models/arch-mep.ifc
"""
import argparse
import os
import sys

sys.path.insert(0, os.path.dirname(__file__))
import build_multidiscipline_ifc as B
import ifcopenshell.util.placement as placement
from ifcopenshell.util.representation import get_context


def add_file(path, data, align_world):
    model, targets = B.floor_targets(path)
    axw, ayw = align_world
    for t in targets.values():
        M = placement.get_local_placement(t['storey'].ObjectPlacement)
        t['align'] = (axw - float(M[0, 3]), ayw - float(M[1, 3]))
    ctx = B.get_context(model, 'Model', 'Body', 'MODEL_VIEW') or B.get_context(model, 'Model')
    n = B.add_sprinkler_system(model, targets, ctx, data)
    model.write(path)
    print(f'{path}: sprinkler elements = {n}', flush=True)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--sprinkler', default=os.path.join(os.path.dirname(__file__), '..', 'sprinkler-plans.json'))
    ap.add_argument('--align-world', nargs=2, type=float, default=(5144.6325973, -611.9572374))
    ap.add_argument('ifcs', nargs='+')
    args = ap.parse_args()
    data = B.load_sprinkler_plans(args.sprinkler)
    for path in args.ifcs:
        add_file(path, data, args.align_world)


if __name__ == '__main__':
    main()

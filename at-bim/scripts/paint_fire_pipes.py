#!/usr/bin/env python3
"""把 IFC 中的消防管道（IfcPipeSegment，源图层含消防/喷淋）涂成红色。

用法:
  python3 scripts/paint_fire_pipes.py \
    /path/to/fire-protection.ifc /path/to/arch-mep.ifc

颜色写入 IfcSurfaceStyle + IfcStyledItem，web-ifc / 模型镜直接读取 placed.color。
"""
import sys
import ifcopenshell
import ifcopenshell.api.style as style_api
import ifcopenshell.util.element as eu


FIRE_WORDS = ('消防', '喷淋', '防火', '消火栓')


def is_fire_layer(layer):
    return any(w in (layer or '') for w in FIRE_WORDS)


def source_layer(prod):
    try:
        psets = eu.get_psets(prod)
    except Exception:
        return ''
    for vals in psets.values():
        if isinstance(vals, dict) and vals.get('SourceLayer'):
            return str(vals['SourceLayer'])
    return ''


def paint(path):
    model = ifcopenshell.open(path)
    style = style_api.add_style(model, name='FirePipeRed')
    style_api.add_surface_style(
        model, style=style, ifc_class='IfcSurfaceStyleShading',
        attributes={'SurfaceColour': {'Red': 1.0, 'Green': 0.0, 'Blue': 0.0},
                    'Transparency': 0.0})
    n = 0
    for prod in model.by_type('IfcPipeSegment'):
        if not is_fire_layer(source_layer(prod)):
            continue
        rep_shape = getattr(prod, 'Representation', None)
        if not rep_shape:
            continue
        for rep in getattr(rep_shape, 'Representations', []) or []:
            style_api.assign_representation_styles(
                model, shape_representation=rep, styles=[style],
                replace_previous_same_type_style=True)
        n += 1
    model.write(path)
    print(f'{path}: fire pipes painted red = {n}')


def main():
    if len(sys.argv) < 2:
        raise SystemExit('usage: paint_fire_pipes.py <ifc> [<ifc> ...]')
    for path in sys.argv[1:]:
        paint(path)


if __name__ == '__main__':
    main()

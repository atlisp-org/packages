(@::def-pkg '((:NAME . "at-bim")
        (:TIER . "core")
        (:FULL-NAME . "@lisp BIM")
        (:AUTHOR . "VitalGG")
        (:EMAIL . "vitalgg@gmail.com")
        (:VERSION . "0.8.0")
        (:LOCALE . "CHS")
        (:CATEGORY . "建筑工程")
        (:REQUIRED . "base")
        (:OPENSOURCE . 0)
        (:DESCRIPTION . "BIM 三维建模：由二维图生成带语义的墙/柱/梁/板/门窗/楼梯/房间，支持楼层、属性集、工程量与 IFC4 导出。已落地 M0 基础设施（能力探测、环境管理、构件语义存取）、墙的三维建模（斜接轮廓、闭合环）、柱/梁/板/楼梯、墙上开洞（门窗）、楼层与显隐、双线识别、柱/梁/轴网/门窗块识别、模型自检/碰撞、属性集与类型模板、工程量明细表、JSON 导入/导出、IFC4 导出（多楼层、任意轮廓、洞口、门窗填充、IfcSpace、测量原点、属性集），以及天正 TCH_* DXF 的自动楼层分析与墙/柱/门窗洞/房间导入，天正 T3 导出 DXF 的 WALL 双线墙识别（补齐南北向墙），楼地面（FLOOR/IfcSlab）、逐层对齐点，当前/外部 DWG 一键导出 IFC（DXFOUT/AccoreConsole + TCH/T3 自动识别），T3 柱/门窗块洞口、标准 IfcElementQuantity，IfcDoorType/IfcWindowType，导入构件默认材质，T3 共线墙缺口推断洞口、圆/多段线柱，墙体 IfcMaterialLayerSet，ARC/LWPOLYLINE bulge 弧墙近似，多层墙体材料构造，批量 DXF/DWG→IFC（文件/目录），T3 图层材质映射，ROOM 图层房间边界 → IfcSpace，以及墙体材料层交互配置。BOM 工程量清单（按楼层/类别/规格/截面/材质汇总数量与单量/总量，支持 TSV/CSV 导出）。上下层结构栅格自动对齐（柱心/墙轴线/门窗洞口投票，导入默认 AUTO，历史模型可 ai-level-align-fix 一键修复）。")
        (:URL . "http://atlisp.cn")
        (:FILES "at-bim"
            "geom"
            "elem"
            "wall"
            "opening"
            "recog-wall"
            "recog-stru"
            "level"
            "pset"
            "clip"
            "material"
            "material-map"
            "rebar"
            "mep"
            "check"
            "ifc-write"
            "ifc-core"
            "io"
            "schedule"
            "elev"
            "space-views"
            "json-in"
            "dxf"
            "dxf-t3"
            "dxf-mep"
            "dwg"
            "progress"
            "clash-report"
            "model-diff"
            "compat"
            "interop-selftest")))

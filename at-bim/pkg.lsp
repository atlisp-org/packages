(@::def-pkg '((:NAME . "at-bim")
        (:FULL-NAME . "@lisp BIM")
        (:AUTHOR . "VitalGG")
        (:EMAIL . "vitalgg@gmail.com")
        (:VERSION . "0.3.0")
        (:LOCALE . "chs")
        (:CATEGORY . "建筑工程")
        (:REQUIRED . "base")
        (:OPENSOURCE . 0)
        (:DESCRIPTION . "BIM 三维建模：由二维图生成带语义的墙/柱/梁/板/门窗/楼梯，支持楼层、属性集、工程量与 IFC 导出。已落地 M0 基础设施（能力探测、环境管理、构件语义存取）、墙的三维建模（斜接轮廓、闭合环）、柱/梁/板/楼梯、墙上开洞（门窗）、楼层与显隐、双线识别、柱/梁/轴网/门窗块识别、模型自检/碰撞、属性集与类型模板、工程量明细表、JSON 导入/导出与 IFC4 导出（多楼层、任意轮廓、洞口、门窗填充、属性集）。")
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
            "rebar"
            "mep"
            "check"
            "ifc-write"
            "ifc-core"
            "io"
            "elev"
            "json-in")))

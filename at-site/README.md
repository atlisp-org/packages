# at-site — 施工总平面布置（@lisp）

最小切片：塔吊平面示意、施工道路、围挡、临建/堆场、场地工程量统计与 `atlisp.site.v1` JSON。
坐标单位 mm；图层前缀 `SITE-CRANE/SITE-ROAD/SITE-ROAD-CENTER/SITE-FENCE/SITE-TEMP`。

## AI 调用（无交互）

| 函数 | 说明 |
|---|---|
| `(at-site:ai-tower-crane pt radius opts)` | 塔吊基础+覆盖圆+臂线+编号；返回 base/circle/arm/label；radius<=0 返回 nil |
| `(at-site:ai-site-road pts width opts)` | 双线路缘+中心线；返回 left/right/center |
| `(at-site:ai-site-fence pts opts)` | 围挡折线，可选长度标注 |
| `(at-site:ai-site-temp-area pt w h kind opts)` | 临建/堆场矩形+名称 |
| `(at-site:ai-site-quantities ss opts)` | 统计塔吊数/道路长度/围挡长度/临建面积 |
| `(at-site:ai-site-export path)` | 导出 `atlisp.site.v1` JSON |

示例：

```lisp
(at-site:ai-tower-crane '(0 0 0) 50000 '((\"id\" . \"TC-01\")))
(at-site:ai-site-road '((0 -10000) (60000 -10000)) 6000 nil)
(at-site:ai-site-fence '((-5000 -15000) (65000 -15000) (65000 15000)) '((\"height-label\" . T)))
(at-site:ai-site-temp-area '(40000 -5000 0) 6000 4000 \"堆场\" nil)
(at-site:ai-site-export \"/tmp/site.json\")
```

## 命令
`at-site:tower-crane` / `at-site:site-road` / `at-site:site-fence` / `at-site:site-temp` /
`at-site:site-stats`（菜单「@施工场地」）。

> 场地布置为示意/数据接口；塔吊选型、覆盖验算、道路与临建防火间距等须由项目专业负责人校核。

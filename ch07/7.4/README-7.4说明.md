# 7.4 师承网络 ERGM 脚本说明（74DW_ch07_师承网络ERGM_第四节.R）

本目录为第七章第四节「师承网络的结构与机制」的唯一数字出口。
正文之表、图与引述数字，一律以本目录 `_output` 下 CSV 为准；不得从正文反推数字。

---

## 一、数据（已放：`师承网络_141节点_节点边表.xlsx`）

- 默认文件名：`师承网络_141节点_节点边表.xlsx`，置于本目录之下。
- 实在结构（`excel_sheets` = `nodes | edges`）：
  - `nodes`：141 行 × 11 列 —— `id | label | 出生 | 卒年 | 类型 | （空列名） | 师父 | 弟子 | place | notes | 注解或其他`；
  - `edges`：145 行 × 6 列 —— `source | target | relation | Type | source_label | target_label`；
    `relation` 全为「为其师」，无重复、无自环，端点全在 `nodes$id` 内。
- **身份列名为 `类型`，非 `身份`**，故 `gl()` 候选已补 `类型／类别／category／type`。
- **节点表自带 `师父`／`弟子` 两列**（列其师其徒之名单），故判表逻辑改为：
  节点表＝「id 类列＋姓名类列，且不带 `source`／`target`」；边表＝「`source`／`target`（或 `from`／`to`）」。
  仅此一处曾把 nodes 判为边表，致端点误取长文本、`graph_from_data_frame` 遇 NA 而崩。
- **身份归一**：`类型` 值多带括号注（`僧人（华严宗四祖）`／`官员（宰相）`／`皇帝（唐代宗）`／
  天台宗九祖／祖师），按前缀归为僧人／官员／皇帝；括号内「澄观弟子」「道钦弟子」等系宗派注，不作身份。
  `类型` 为空者（本文件 53 人，其注解仅书「文档中无任何生平、身份相关信息」）：
  1. 先查 `身份补丁.csv`（可选文件，列 `id` 或 `label` ＋ `身份`，置于本目录），命中者以补丁为准；
  2. 其余暂按僧人计，并写 `tbl-s7-4-身份补注.csv`（53 行）备核。
- 现状口径（以文件 2026-11-17 12:55 版为准）：**僧人 105／官员 27／皇帝 9**。
  目标口径沿用旧稿之 **102／30／9**，尚缺 3 位官员补注；补足后重跑即自动改写全部表。
- 若列名不符，脚本报错停止并列出实际列名；按实际列名补 `gl()` 候选即可。
- 师承口径：若边表带关系类型列（`relationship_type`／`关系类型`／`关系`／`relation` 等），脚本只留
  「师徒／弟子／同门／师承／为其师」一类，其余关系子网不入本节；无该列则视为已净化的师承边表。
- 盲测校验：以 85 库全边表（746 条）试跑，关系类型过滤留 70 条、舍 676 条，去重后 38 条，与
  85 库师承子网一致。
- 冒烟测试所据为 85 库师承子网（85 节点／38 边），仅验证流程可跑通，**其数值不得入正文**。

先跑核验：

```powershell
Rscript --encoding=UTF-8 "74_00_数据核验.R" "<数据文件>"
```

核验脚本输出节点数、边数、密度、出／入度均值与最大、互惠、传递、澄观出／入／总度、
身份构成、澄观师父与弟子名单、总度 Top10，写 `tbl-s7-4-数据核验.csv`、`tbl-s7-4-总度Top10.csv`。

---

## 二、口径与模型

| 模型 | 设定 | 拟合 |
|---|---|---|
| M0 | edges | MPLE |
| M1 | edges + nodematch("身份") | MPLE |
| M2 | edges + nodeifactor("身份") | MPLE |
| M3 | edges + nodecov("is_monk") + nodecov("is_official") | MPLE |
| M4 | edges + nodematch + nodeifactor + gwodegree(0.5, fixed) | MPLE |
| M5 | edges + gwodegree(0.5, fixed) + gwidegree(0.5, fixed) | MPLE |
| M6 | edges + nodematch + nodeifactor（同质性稳健） | MPLE |

**为何一律 MPLE**：本网密度约 0.7%，含出／入度几何项的模型在 MCMLE 下采样极慢
（85 节点 38 边子网实测 15 分钟仍未收敛，ETA 反复 1—8 分）。七组一律 MPLE，AIC 始可同法比较。
M0—M3、M6 各项皆为二元独立项，此时 MPLE 即 MLE；M4／M5 含几何项，MPLE 为伪似然近似，
此点须在正文「> 注」中写明，不得径称 MLE。

- 种子 20261118；`windowsFonts(zh = windowsFont("SimSun"))`；`png(..., type="windows")`。
- `nodeifactor("身份")` 在某身份无入边时报「Observed statistic(s) … at their smallest
  attainable values，fixed at -Inf」，属预期，系数表照录 `-Inf`。

### GOF 为何要固定边数

MPLE 的 `edges` 系数不等于观测密度（本例 M5 之 edges 仅 −0.50，对应密度约 0.38，而实测 0.005），
**不加约束直接 simulate**，模拟网络会稠密到两千余条边，度分布对照失去意义（实测已证）。
故 GOF 一律以 `constraints = ~edges` 将模拟网络的边数钉在观测值上（本例 38 条），再比出度、入度、
测地距离、互惠对数——即「在同等边数之下，度与距离结构是否相符」。此点须写入正文「> 注」。

---

## 三、产出清单（20 CSV ＋ 7 PNG ＋ 1 RDS）

| 文件 | 内容 |
|---|---|
| `_output/tbl-s7-4-basic.csv` | 网络基本结构 14 项（节点、边、密度、出／入度均值与极值、互惠、传递、孤立占比、澄观度） |
| `_output/tbl-s7-4-identity.csv` | 身份分层 3 行（僧人／官员／皇帝之节点数、出／入度均值与标准差、极值） |
| `_output/tbl-s7-4-centrality.csv` | 中心性 Top 10（出度、入度、总度、中介、接近、度中心性） |
| `_output/tbl-s7-4-身份补注.csv` | 类型为空、暂按僧人计者之清单（供补 5 位官员） |
| `_output/tbl-s7-4-models.csv` | 七模型 AIC／BIC／LogLik／参数数／估计法 |
| `_output/tbl-s7-4-selection.csv` | M0—M5 之 ΔAIC 与模型权重（不含 M6） |
| `_output/tbl-s7-4-m1.csv`／`-m4.csv`／`-m5.csv` | 三组重点模型系数（估、SE、z、p、OR） |
| `_output/tbl-s7-4-all.csv` | 七模型系数宽表（9 参数 × 7 模型） |
| `_output/tbl-s7-4-robust.csv` | M1（仅同质性）与 M6（同质性兼接收者）之系数对照与差异 |
| `_output/tbl-s7-4-gof.csv` | GOF 四项（出度、入度、最短路径距离、互惠对数）之最大偏差处、观测、模拟域、ppp |
| `_output/tbl-s7-4-gof-outdegree.csv`／`-indegree.csv` | 度分布逐点对照 |
| `_output/tbl-s7-4-gof-distance.csv` | 测地距离分布逐点对照（末档为不可达） |
| `_output/tbl-s7-4-masters.csv` | 澄观十三师父（序号、ID、法号、身份、总度、宗派留空） |
| `_output/tbl-s7-4-disciples.csv` | 二十八弟子（另加「领域」：僧团传承／皇权皈依／官僚护法） |
| `_output/tbl-s7-4-disciple-dist.csv` | 弟子身份分布 |
| `_output/fits_s74.rds` | 七组 ergm 拟合对象（缓存，`REUSE=1` 免重估） |
| `_output/图表/fig-s7-4-topology.png` | 师承网络拓扑（只绘非孤立节点，孤立数标于副题） |
| `_output/图表/fig-s7-4-degree-dist.png` | 出度／入度分布（1×2） |
| `_output/图表/fig-s7-4-centrality-top15.png` | 总度 Top 15 横向条形 |
| `_output/图表/fig-s7-4-gof-best.png` | 基准模型 GOF 四格（出度、入度、距离、互惠对数） |
| `_output/图表/fig-s7-4-ego.png` | 澄观 ego 网络（师父蓝、澄观红、弟子绿） |
| `_output/图表/fig-s7-4-cumulative-adv.png` | 出度累积优势曲线（观测 vs 均等） |
| `_output/图表/fig-s7-4-identity-interaction.png` | 身份交互结构（师父身份 × 弟子身份） |

图题与副题一律以 `mtext` 分两行排布（`fig_head()`），副题置 `line = 0.6`，不复用 `title()`。

中心性表不列「特征向量中心性」：本网 81.6% 节点出度为 0、图含多个星状孤立分量，
`eigen_centrality` 在此退化为 0（澄观亦为 0），无解释力；改列归一化度中心性 `总度/(n−1)`。
接近中心性用 `closeness(normalized = TRUE)`，值为「可达范围内之贴近度」，非距离倒数之和。

---

## 四、环境变量与复现

- `REUSE=1`：复用 `_output/fits_s74.rds`，只重出表图；
- `R_GOF`：GOF 模拟次数（默认 100；速验用 15）；
- `EST_MAIN`：默认 `MPLE`；改 `MCMLE` 将极慢，慎用；
- `OUT_DIR`：改输出目录（隔离试跑用）。

```powershell
$env:OUT_DIR="<临时目录>"; $env:R_GOF="15"; $env:REUSE="0"
Rscript --encoding=UTF-8 "74DW_ch07_师承网络ERGM_第四节.R" "<数据文件>"
```

---

## 五、正文接线（已完成，2026-11-17）

第四节（`ch07-形成机制.qmd`）已整节重写并按真结果接线：数值一律 `read.csv(here::here("_code chapter/ch07/7.4/_output/…csv"))`，图一律 `knitr::include_graphics(here::here("…/_output/图表/…png"))`，正文不复手录任何数字。原 27 个硬编码 chunk 并为 26 个。

| 分节 | 表／图 label | 数据来源 |
|---|---|---|
| 一（一） | `tbl-s7-4-basic` | `tbl-s7-4-basic.csv` |
| 一（二） | `fig-s7-4-topology` | `图表/fig-s7-4-topology.png` |
| 一（三） | `tbl-s7-4-identity`、`fig-s7-4-degree-dist` | `tbl-s7-4-identity.csv`、`图表/fig-s7-4-degree-dist.png` |
| 一（四） | `tbl-s7-4-centrality`、`fig-s7-4-centrality-top15` | `tbl-s7-4-centrality.csv`、`图表/fig-s7-4-centrality-top15.png` |
| 二（二） | 引 `tbl-s7-4-all` | `tbl-s7-4-all.csv` |
| 三（一） | `tbl-s7-4-models`、`tbl-s7-4-selection` | `tbl-s7-4-models.csv`、`tbl-s7-4-selection.csv` |
| 三（二） | `tbl-s7-4-m5` | `tbl-s7-4-m5.csv` |
| 三（三） | `tbl-s7-4-m1` | `tbl-s7-4-m1.csv` |
| 三（四） | `tbl-s7-4-m4`、`tbl-s7-4-all` | `tbl-s7-4-m4.csv`、`tbl-s7-4-all.csv` |
| 三（五） | `tbl-s7-4-robust` | `tbl-s7-4-robust.csv`（小节题改为「同质性稳健性检验」） |
| 四（二） | `tbl-s7-4-gof`、`fig-s7-4-gof-best`、`tbl-s7-4-gof-outdegree`、`-indegree`、`-distance` | 同名 CSV／`图表/fig-s7-4-gof-best.png` |
| 五（一） | `tbl-s7-4-masters`、`fig-s7-4-ego`、`tbl-s7-4-disciples`、`tbl-s7-4-disciple-dist` | 同名 CSV／`图表/fig-s7-4-ego.png` |
| 五（二） | `fig-s7-4-cumulative-adv` | `图表/fig-s7-4-cumulative-adv.png` |
| 五（三） | `fig-s7-4-identity-interaction` | `图表/fig-s7-4-identity-interaction.png` |
| 六（一） | `tbl-s7-4-ergm-diwang` | 系数取自 `-m5.csv`／`-m1.csv`，诠释文句由正文所书 |
| 六（二） | `tbl-s7-4-diwang-levels` | AIC 取自 `-models.csv` |

随接线而改的实质判断（非仅换数）：

1. **GOF 结论反转**：出度、入度、距离三项 ppp 皆 0.00；互惠 ppp 1.00（观测与模拟同为 0，无可比）。旧稿「拟合极优良」之判已删，改判为「能复现零出度之众与单师之常，不能复现专授之寡与遍学之孤；同边数下观测网几于全通、模拟网四成孤悬」。
2. **gwodegree 重释**：观测加权出度 31.7，同密度随机网 108.1，故负号证「授徒者稀」（81.6% 不授），不证「富者愈富」。旧稿「大珠能摄多珠」之释已改，累积优势之证转由 `gwidegree`（4.9427）与累积曲线承担。
3. **主珠易位**：出度最大者为牛头忠（37），澄观为次（28）；澄观之「主」落于总度（41，1.08 倍于牛头忠）、中介中心性（0.0393，次位之十一倍）与入度（13，全网唯一遍学）。正文据实改述，不再称「澄观出度 37 为极值」。
4. **中心性改测度**：弃特征向量中心性（81.6% 出度为 0、多星状分量致全列为 0，澄观亦 0），改列归一化度中心性；接近中心性用 `closeness(normalized = TRUE)`，并注明宗密、无着之 1.000 系分量小所致。
5. **（五）小题改写**：原「MPLE 稳健性检验」改为「同质性稳健性检验」，表易为 `tbl-s7-4-robust`（M1 与 M6 对照），并注明 MPLE 与 MLE 于二元独立项下同值，不可作估法对照。
6. **（一）MCMC 诊断删除**：全 MPLE 无马尔可夫链，旧稿 Geweke／Lag／thinning 之数皆无所附，改为报告 GOF 模拟之 burnin／interval／nsim 与 `constraints = ~edges` 之由。
7. **同质性实义**：145 边之中为师者全为僧人，为徒者僧 107、官 27、帝 11；故 `nodematch` 在此为「僧人只受僧人」之单向同质，正文已辨明，不再作「同类相聚」读。

---

## 六、其余

- `_output` 下 `tbl-s7-4-数据核验.csv`、`tbl-s7-4-总度Top10.csv` 由 `74_00` 生成，与 `basic`／`centrality` 互为校验；
  两表不参与正文接线，仅作核验留档。
- 本目录无 `_run.log`；`fits_s74.rds` 与 CSV 一并留存，便于复现。
- 现状（2026-11-17 实测）：141 节点、145 边、密度 0.0073、互惠 0、传递 0.0078；澄观出 28、入 13、总度 41；
  总度首二位为澄观 41、牛头忠 38。旧稿「总度 50」「互惠 0.985」「传递 0.0105」及 M0—M6 之 AIC 皆与真数据不符，已随第五节接线整体替换。

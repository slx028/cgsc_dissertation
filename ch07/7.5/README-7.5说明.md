# 75DW_ch07 多阶网络 ERGM（第五节）说明

本目录专供 ch07 第五节「多阶网络形成机制的ERGM检验」之数字化改造：
正文一切数字与图，皆由本脚本一次跑出，正文只读 CSV、只 `include_graphics` PNG。

## 一、数据与口径

| 项 | 值 |
|---|---|
| 数据文件 | `D:/cgsc_dissertation/_data/多阶(1335n+2385e)边表.xlsx` |
| 节点表 | `nodes1335`（1335 行 × 4 列：`id` \| `label` \| `ego_layer` \| `data_source`） |
| 边表 | `edges2385`（2385 行 × 4 列：`id_source` \| `id_target` \| `source` \| `target`） |
| 层级 | 由 `ego_layer` 首字数字取整数：0-阶(澄观) 1／1-阶(直接) 84／2-阶(扩展) 386／3-阶(远端) 864 |
| 去重 | 重复边 0、自环 0、端点缺失 0 |
| 网络 | 1335 节点、2385 有向边、密度 0.001339 |

## 二、估计法：四模型一律 MPLE

原稿正文称「M1–2 完全收敛、M3–4 经 20 次迭代基本收敛」，并报 MCMC 标准误 4.856／3.881／9.546／4.93。
本轮实测结论：

1. `ergm` 4.12 的 `estimate` 只接受 `"MLE"`／`"MPLE"`／`"CD"`；「MCMLE」是 method 而非 estimate 取值。
2. 以 `estimate = "MLE"`（method = MCMLE）在 1335 节点／2385 边上试跑 M3（含 gwesp＋gwdsp），
   十余分钟未出首轮结果，全节不取。
3. M1（edges＋mutual）、M2（＋nodecov＋absdiff）皆为**二元独立项**，其 MPLE 与 MLE 数值等价，
   故 MPLE 对二者是精确估计；M3、M4 含几何项，MPLE 为伪似然近似（偏保守、有偏），
   其系数只作**方向与相对强弱**之参照，不作精确点估计。
4. 四模型同用 MPLE，AIC／BIC 同法可比，模型比较仍成立。

故本节删去 MCMC 收敛轨迹、ACF、Gelman-Rubin 三图及 MCMC 标准误，改以 GOF 模拟
（`constraints = ~edges` 钉边数）报告拟合优度。

## 三、脚本用法

```r
# 全量重跑
Rscript --encoding=UTF-8 "75DW_ch07_多阶网络ERGM_第五节.R"

# 复用已存拟合与模拟，只重出表图
REUSE=1 Rscript --encoding=UTF-8 "75DW_ch07_多阶网络ERGM_第五节.R"
```

环境变量：`OUT_DIR`（隔离输出目录）、`REUSE=1`、`R_GOF`（模拟次数，默认 100）、`EST`（默认 MPLE）。
四模型 MPLE 合计约 1 分钟，GOF 模拟 100 次约 3 分钟。

## 四、输出清单

`_output/`：11 个 CSV ＋ `fits_s75.rds`（四模型拟合）＋ `gof-sim.rds`（模拟统计与度分布）

| CSV | 内容 |
|---|---|
| `tbl-s7-5-basic.csv` | 网络描述统计 |
| `tbl-s7-5-layer.csv` | 层级×层级 边数与连边概率（16 行） |
| `tbl-s7-5-model1..4.csv` | 四模型各自系数表（估计、SE、z、p、OR） |
| `tbl-s7-5-coef-all.csv` | 系数宽表（参数×模型） |
| `tbl-s7-5-comparison.csv` | AIC／BIC／LogLik／ΔAIC／Akaike 权重 |
| `tbl-s7-5-or.csv` | 各模型全部系数之 OR 与释读 |
| `tbl-s7-5-hypothesis.csv` | 四命题（含 absdiff 辅助项）判定 |
| `tbl-s7-5-gof.csv` | 观测 vs 模拟（边数、密度、传递性、互惠、零出／零入度） |

`_output/图表/`：6 张 PNG（base R、SimSun、`png(type="windows")`）

`fig-s7-5-layer-heatmap.png`（层级连边概率热力图）／`-layer-decay.png`（各层出／入度箱线）／
`-coef.png`（四模型系数 95% CI）／`-gof.png`（传递性·互惠·出度·入度四格）／
`-aic.png`（ΔAIC）／`-mechanism.png`（四机制概念图）

## 五、正文接线表（第五节，ch07 行 2291 起）

| 旧 label | 新数据源 |
|---|---|
| `tbl-ergm-method`（行 2378） | 纯项名清单，无数字，可留静态 chunk |
| `tbl-network-desc`（行 2422） | `tbl-s7-5-basic.csv` |
| `tbl-model1-results`（行 2455） | `tbl-s7-5-model1.csv` |
| `tbl-model2-results`（行 2480） | `tbl-s7-5-model2.csv` |
| `tbl-model3-results`（行 2509） | `tbl-s7-5-model3.csv` |
| `tbl-model4-results`（行 2540） | `tbl-s7-5-model4.csv` |
| `tbl-model-comparison`（行 2573） | `tbl-s7-5-comparison.csv` |
| `tbl-odds-ratio`（行 2610） | `tbl-s7-5-or.csv` |
| `tbl-hypothesis-test`（行 2643） | `tbl-s7-5-hypothesis.csv` |
| `tbl-sim-validation`（行 2671） | `tbl-s7-5-gof.csv` |
| —（新增） | `tbl-s7-5-layer.csv`（层级矩阵，可作表或作图底稿） |

图：

| 旧 label | 处置 |
|---|---|
| `fig-ergm-mcmc-trace`（2696） | **删**（无马尔可夫链） |
| `fig-ergm-sim-distribution`（2704） | → `fig-s7-5-gof.png` |
| `fig-ergm-effect-decomp`（2718） | **删**（饼图占比系旧稿推算，无 R 依据） |
| `fig-ergm-layer-heatmap`（2727） | → `fig-s7-5-layer-heatmap.png` |
| `fig-ergm-complexity-tradeoff`（2743） | → `fig-s7-5-aic.png` |
| `fig-ergm-stability`（2752） | → `fig-s7-5-coef.png` |
| `fig-ergm-mechanism`（2761） | → `fig-s7-5-mechanism.png` |
| `fig-ergm-mcmc-acf`（2779） | **删**（无链） |
| `fig-ergm-gelman-rubin`（2788） | **删**（无链，且未跑多链） |
| —（新增） | `fig-s7-5-layer-decay.png` |

## 六、随数据改变之实质判断（正文须一并改）

1. **命题4 反转**：`gwdsp.OTP` 系数为 **＋0.0103（SE .00112，z 9.19，p 4.1e−20，OR 1.0103）**，
   为正且极显著，非旧稿之 −0.014。MPLE 下星型共享伙伴不但未被抑制，反而微增；
   「多中心韧性／反超级节点」不能据此项立论，须改判（或另立他证）。
2. **absdiff 转正且显著**：M2 **＋0.1348（z 4.13，p 3.6e−5）**、M4 **＋0.2084（z 6.24）**。
   旧稿「M2 不显著（0.015, p=.553）、M4 微显著（0.052）」二语皆废；跨层连接偏好实为稳健正效应。
3. **gwesp 大幅收窄**：M3 **0.2570（OR 1.293）**、M4 **0.2919（OR 1.339）**，非旧稿 1.357／0.752。
   三角闭合仍正向显著，但强度仅为「随机期望之 1.3 倍」，旧稿「2.12 倍／3.88 倍」须改。
4. **最优模型易位**：AIC 最低者为 **M3（27340.0）**，M4 为 27371.9（ΔAIC 31.9），
   M2 27480.8（Δ 140.8），M1 29696.3（Δ 2356.2）。旧稿「M4 最优（28984）」须改；
   且 M3 之 Akaike 权重近 1，模型比较一面倒。
5. **描述统计微差**：边 2385（旧 2383）、密度 0.001339（旧 0.001338）、
   互惠对 **351**（旧 350）、传递性 **0.0624**（旧 0.0847）、
   出度最大 **138（马祖道一）**、入度最大 **77（澄观）**（旧 76）、零出度节点 **59.6%**。
6. **GOF 由「拟合良好」改判「拟合不足」**：传递性观测 0.0624，模拟均值 0.0843
   ［0.0709, 0.0928］，ppp 0；互惠 351 vs 348.3［344, 353］，ppp .85（此项合）；
   零出度观测 .5955，模拟 .3476（ppp 1，模拟极少孤立点）；零入度观测 .1199，模拟 .3262（ppp 0）。
   即：钉边数之模拟网把边摊得更均匀，复现不了「六成节点只受不出」之漏斗形。
   旧稿「边数、密度、互惠差异＜2%、仅传递性低估 85%」之叙述须整体重写。
7. **层级矩阵**（观测，非模型推算；方向为「出发点→到达点」）：0阶→1阶 65 边（0.7738）、
   1阶→0阶 77 边（0.9167）、1阶→1阶 409 边（0.0587）、1阶→2阶 357 边（0.0110）、
   2阶→1阶 190 边（0.0059）、2阶→3阶 891 边（0.0027）、3阶→2阶 395 边（0.0012），余为 0。
   同层 410 边，跨层 1975 边（占 82.8%），其中由内而外 1313、由外而内 662。递增与回指不对称，
   正文不宜写「逐层递减 53%」之笼统语；`nodecov.layer`（−0.844，OR 0.430）只证
   「层级越高越少边」之总量关系。
8. **层级热力与概念图之数**：概念图内 OR 取自 M3；热力图之数为观测值，非「模型4推算」，
   旧稿「0阶→1阶 0.85、3阶→3阶 0.02」须以本表为准（3阶→3阶实为 0 边）。

## 七、已知限制

- M3／M4 之 gwesp、gwdsp 系数为 MPLE 近似；若日后须精确点估计，须以 MLE 重跑（本机十余分钟未出一轮，未验收敛）。
- `gof()` 不收 `constraints`，故 GOF 手写于脚本内；边数由 `constraints = ~edges` 钉死，
  故「边数」「密度」两行之 ppp 必为 1，不具判别力，仅供对照。
- 0阶仅 1 个节点，层级对角格（0阶→0阶）分母为 0，热力图该格记「—」。
- 层级为文献判定的 ego 距离，非连续测度；`nodecov` 视其为等距数值，此为本节既定口径。

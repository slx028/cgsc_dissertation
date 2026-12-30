# -*- coding: utf-8 -*-
# 澄观社会资本网络 · ERGM 对比图（总体网络与三维度最优模型）
# 数据来源：模块G输出 ERGM_总体网络_模型比较_整合版.csv / ERGM_三维度对比汇总_整合版.csv
# 生成 fig-ERGM对比.png（适配黑白打印：用灰阶与图案区分）
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei"]
plt.rcParams["axes.unicode_minus"] = False

OUT = r"D:\cgsc_dissertation\_code chapter\ch06\6.1\fig-ERGM对比.png"

# ---- 总体网络：三模型 AIC（数值来自权威 CSV） ----
overall_labels = ["A1: edges", "A2: +nodematch", "A3: +gwesp"]
overall_aic = [2301.04, 2302.78, 2302.78]   # 与 CSV 2301.042/2302.780/2302.780 一致
overall_best = "A1"                          # AIC 最小者

# ---- 三维度：最优模型 AIC（数值来自权威 CSV） ----
dim_labels = ["结构(STR)\nB3:+gwesp", "关系(REL)\nB3:+gwesp", "认知(COG)\nB2:+nodematch"]
dim_aic = [1738.19, 1126.24, 1413.91]        # 1738.191/1126.237/1413.910（固定种子2026复跑）

# ---- 绘图 ----
fig, axes = plt.subplots(1, 2, figsize=(11, 4.6), dpi=200)

# 左：总体网络
colors_overall = ["#404040", "#909090", "#D0D0D0"]   # 灰阶，最优者为深灰
bars1 = axes[0].barh(overall_labels, overall_aic, color=colors_overall, edgecolor="black")
axes[0].set_title("总体网络：ERGM 模型 AIC", fontsize=12)
axes[0].invert_yaxis()
for b, aic in zip(bars1, overall_aic):
    axes[0].text(aic + 8, b.get_y() + b.get_height() / 2,
                 f"{aic:.2f}", va="center", fontsize=10)
axes[0].set_xlim(0, overall_aic[0] + 140)
best_idx = overall_aic.index(min(overall_aic))
axes[0].text(overall_aic[best_idx] - 10, best_idx,
             "最优（AIC 最小）",
             va="center", ha="right", fontsize=9, fontweight="bold", color="white")
axes[0].set_xlabel("AIC（越小越好）", fontsize=10)

# 右：三维度最优模型
colors_dim = ["#404040", "#B0B0B0", "#808080"]
bars2 = axes[1].barh(dim_labels, dim_aic, color=colors_dim, edgecolor="black")
axes[1].set_title("三维度：ERGM 最优模型 AIC", fontsize=12)
axes[1].invert_yaxis()
for b, aic in zip(bars2, dim_aic):
    axes[1].text(aic + 8, b.get_y() + b.get_height() / 2,
                 f"{aic:.2f}", va="center", fontsize=10)
axes[1].set_xlim(0, max(dim_aic) + 150)
axes[1].set_xlabel("AIC（越小越好）", fontsize=10)

fig.suptitle("ERGM 模型选择对比（澄观社会资本网络，746 基准，2026-11-02）",
             fontsize=12, y=1.00)
fig.tight_layout(rect=[0, 0, 1, 0.95])
fig.savefig(OUT, bbox_inches="tight")
print("saved:", OUT)

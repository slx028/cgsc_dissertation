# -*- coding: utf-8 -*-
"""
fig4_four_periods_corrected.png —— 澄观四期社会资本演化与帝网隐喻

可复现要点
--------------
1. 数据来自 DW_CGSC_多版本数据库_v5_746.xlsx：
   - T5_352_P1_无向 … T8_352_P4_无向（352 口径、按期分表）
   - A2_节点表（85 节点）
   分期口径为“累积”：Pk 的图 = P1…Pk 全部关系叠加后的网络。
2. 度中心性 = 澄观在该期累积网络中的邻居数（degree）；
   中介中心性 = 同一累积网络中的 betweenness（无向、无权、非标准化）。
3. 打印旧版图上数字作对照，任何与数据不符之处都会被明确指出，不再沿用旧数。

用法：python draw_fig4_four_periods.py
"""
import os
from collections import OrderedDict

import openpyxl
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import networkx as nx

XLSX = r"D:/cgsc_dissertation/_code chapter/ch01/_input/DW_CGSC_多版本数据库_v5_746.xlsx"
OUT_PNG = r"D:/cgsc_dissertation/_code chapter/ch01/output/fig4_four_periods_corrected.png"
EGO = "MO00"

SIMSUN = r"C:/Windows/Fonts/simsun.ttc"
MSYH = r"C:/Windows/Fonts/msyh.ttc"

PERIODS = OrderedDict([
    ("P1", dict(sheet="T5_352_P1_无向", name="P1", label="求学游历期", span="(738-768)",
                metaph="帝网隐喻：\n“珠体初成”\n社会资本奠基",
                events=["游学五台、长安", "师承华严"])),
    ("P2", dict(sheet="T6_352_P2_无向", name="P2", label="政教建立期", span="(769-799)",
                metaph="帝网隐喻：\n“光色初照”\n政教边立",
                events=["住持大华严寺", "799年获清凉国师号"])),
    ("P3", dict(sheet="T7_352_P3_无向", name="P3", label="权威巅峰期", span="(800-810)",
                metaph="帝网隐喻：\n“重重交映”\n结构洞最大化",
                events=["住持总持寺", "获“徵统”地位"])),
    ("P4", dict(sheet="T8_352_P4_无向", name="P4", label="圆融扩散期", span="(811-839)",
                metaph="帝网隐喻：\n“影复现影”\n影响持续扩散",
                events=["晚年于弘法", "839年圆寂塔额"])),
])
# 旧版（2026-04-27 一次性产物）图上的数字，仅用于对照打印
OLD_BARS = [5, 35, 55, 69]
OLD_LINE = [0, 36590, 123000, 139493]


def fail(msg):
    raise RuntimeError(msg)


def read_sheet(wb, name):
    if name not in wb.sheetnames:
        fail(f"缺少工作表：{name}")
    ws = wb[name]
    rows = list(ws.iter_rows(values_only=True))
    if not rows:
        fail(f"工作表为空：{name}")
    return rows[0], rows[1:]


def main():
    if not os.path.exists(XLSX):
        fail(f"数据文件不存在：{XLSX}")
    for f in (SIMSUN, MSYH):
        if not os.path.exists(f):
            fail(f"字体不存在：{f}")
    from matplotlib import font_manager
    font_manager.fontManager.addfont(SIMSUN)
    font_manager.fontManager.addfont(MSYH)
    plt.rcParams["font.family"] = "SimSun"
    plt.rcParams["axes.unicode_minus"] = False

    wb = openpyxl.load_workbook(XLSX, read_only=True, data_only=True)
    _, node_rows = read_sheet(wb, "A2_节点表")
    ids = [r[0] for r in node_rows if r[0]]
    if EGO not in ids:
        fail(f"节点表缺少澄观 {EGO}")

    degs, bts, cum_edges, period_edges, avcl, globcl = [], [], [], [], [], []
    cum = []
    for k, cfg in PERIODS.items():
        _, erows = read_sheet(wb, cfg["sheet"])
        es = [(r[0], r[1]) for r in erows if r[0] and r[1]]
        for a, b in es:
            if a not in ids or b not in ids:
                fail(f"{k} 边端点不在节点表：{a}-{b}")
        period_edges.append(len(es))
        cum += es
        G = nx.Graph()
        G.add_nodes_from(ids)
        G.add_edges_from(cum)
        neigh = len(list(G.neighbors(EGO)))
        bt = nx.betweenness_centrality(G, normalized=False, weight=None)[EGO]
        degs.append(neigh)
        bts.append(bt)
        cum_edges.append(G.number_of_edges())
        # 聚类：平均聚类系数（各点局部聚类之均值）与全局传递性（三角形/三元组）
        avcl.append(nx.average_clustering(G))
        globcl.append(nx.transitivity(G))

    print("【四期累积口径】")
    for k, cfg, d, b, ce, pe, ac, gc in zip(PERIODS, PERIODS.values(), degs, bts,
                                            cum_edges, period_edges, avcl, globcl):
        dens = 2 * ce / (len(ids) * (len(ids) - 1))
        print(f"  {k} {cfg['label']}{cfg['span']}: 本期边 {pe:>3}｜累积边 {ce:>3}｜"
              f"密度 {dens:.4f}｜平均聚类 {ac:.4f}｜传递性 {gc:.4f}｜"
              f"度和 {d:>2}｜介中 {b:,.0f}")
    print(f"  终期与全网核对：累积边 {cum_edges[-1]}（应 = 352）、"
          f"度和 {degs[-1]}（应 = 84）、介中 {bts[-1]:,.0f}")
    if cum_edges[-1] != 352 or degs[-1] != 84:
        fail("终期累积口径与 352 口径全网不一致")
    print("\n【与旧版图上数字对照】")
    print(f"  旧柱（度和）：{OLD_BARS}  新：{degs}")
    print(f"  旧线（介中）：{[f'{v:,}' for v in OLD_LINE]}  新：{[f'{v:,.0f}' for v in bts]}")

    # ---------------- 绘图 ----------------
    fig, ax1 = plt.subplots(figsize=(15.86, 9.64), dpi=300)
    fig.subplots_adjust(left=0.075, right=0.905, top=0.845, bottom=0.385)
    ax1.set_facecolor("white")

    x = np.arange(len(PERIODS))
    bw = 0.42
    ax1.bar(x, degs, width=bw, color="#6a9fd8", edgecolor="#3f6f9f", linewidth=1.6,
            zorder=2, label="度中心性（估算）")
    ax1.set_xticks(x)
    ax1.set_xticklabels([f"{c['name']}\n{c['label']}\n{c['span']}"
                         for c in PERIODS.values()], fontsize=13.5)
    for tick in ax1.get_xticklabels():
        tick.set_linespacing(1.55)

    ax1.set_ylabel("度中心性（Degree）", fontsize=15, color="#2f5f8f")
    ax1.tick_params(axis="y", labelsize=13, colors="#2f5f8f")
    ax1.set_ylim(0, max(degs) * 1.22)
    ax1.set_xlim(-0.55, len(PERIODS) - 0.45)
    ax1.grid(axis="y", color="#dddddd", lw=0.8, zorder=0)
    ax1.set_axisbelow(True)

    ax2 = ax1.twinx()
    ax2.plot(x, bts, color="#c31620", lw=3.4, marker="o", markersize=13,
             markerfacecolor="#c31620", markeredgecolor="#7d0d14", zorder=5,
             label="中介中心性（估算）")
    ax2.set_ylabel("中介中心性（Betweenness）", fontsize=15, color="#8d1218")
    ax2.tick_params(axis="y", labelsize=13, colors="#8d1218")
    ax2.set_ylim(0, max(bts) * 1.25)

    # 数值标注：柱顶写度和，折线点下方写介中（避开期段说明）
    for xi, d in zip(x, degs):
        ax1.text(xi, d + max(degs) * 0.020, f"{d}", ha="center", va="bottom",
                 fontsize=12.5, color="#2f5f8f", zorder=6)
    for xi, b in zip(x, bts):
        dy = -26 if b > 0.2 * max(bts) else 16
        ax2.annotate(f"{b:,.0f}", (xi, b), textcoords="offset points", xytext=(0, dy),
                     ha="center", fontsize=11.5, color="#8d1218", zorder=6)

    # 期段事件：黄底小框，排在坐标轴下方（不压柱、不压折线）
    for xi, cfg in zip(x, PERIODS.values()):
        ax1.annotate("\n".join("• " + e for e in cfg["events"]),
                     xy=(xi, -0.215), xycoords=("data", "axes fraction"),
                     ha="center", va="top", fontsize=11.5, linespacing=1.75,
                     annotation_clip=False,
                     bbox=dict(boxstyle="round,pad=0.45", facecolor="#fff6c2",
                               edgecolor="#d9b23a", linewidth=1.1), zorder=3)

    # 帝网隐喻：四栏灰底说明，排在事件框之下
    for xi, cfg in zip(x, PERIODS.values()):
        ax1.annotate(cfg["metaph"], xy=(xi, -0.455), xycoords=("data", "axes fraction"),
                     ha="center", va="top", fontsize=11.5, linespacing=1.6,
                     annotation_clip=False,
                     bbox=dict(boxstyle="round,pad=0.45", facecolor="#f7f3e9",
                               edgecolor="#cccccc", linewidth=1.0), zorder=3)

    # 标题与口径说明
    fig.text(0.5, 0.955, "澄观四期社会资本演化与帝网隐喻", ha="center",
             va="center", fontsize=30, fontweight="bold", family="Microsoft YaHei")
    fig.text(0.5, 0.905,
             "累积口径：Pk = P1…Pk 全部关系叠加后的网络；度和=澄观同期邻居数，"
             "介中=同一网络的 betweenness（无向、无权、非标准化）",
             ha="center", va="center", fontsize=12.5, color="#555555")

    # 图例
    handles = [plt.Rectangle((0, 0), 1, 1, facecolor="#6a9fd8", edgecolor="#3f6f9f"),
               plt.Line2D([0], [0], color="#c31620", lw=3.2, marker="o", markersize=9)]
    ax1.legend(handles, ["度中心性（估算）", "中介中心性（估算）"], loc="upper left",
               bbox_to_anchor=(0.004, 0.995), fontsize=12, frameon=True, edgecolor="#888888")

    # 更正说明（正文不写，故不从图上输出；如需可取消下行注释）
    # fig.text(0.5, 0.045, "【更正说明】P2/P3 分界点为 799/800（原误 805/806）……", ...)

    fig.savefig(OUT_PNG, dpi=300, facecolor="white")
    plt.close(fig)
    print(f"\n【输出】{OUT_PNG}")


if __name__ == "__main__":
    main()

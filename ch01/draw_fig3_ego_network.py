# -*- coding: utf-8 -*-
"""
fig3_ego_network.png —— 澄观 Ego-Network 结构示意图（帝网"一珠映多珠"版）

可复现要点
--------------
1. 全部数字来自 DW_CGSC_多版本数据库_v5_746.xlsx，不在代码里写死：
   - A2_节点表      85 个节点及其 身份 / sect / specialty
   - R3_352_节点对去重  352 条不重复无向关系（= 84 条澄观直接关系 + 268 条邻居间关系）
   - E4_Ego汇总     阶数口径核对（1 阶 84 节点 84 边，2 阶 74 节点 268 边）
2. 六大模块由节点表字段按 priority 规则判定，逐节点结果落盘 output/fig3_ego_nodes.csv，
   供人工核对与修改（改映射不必改代码，只需要审这张表）。
3. 任一必需字段/行数核对失败即 RuntimeError 退出，不静默出图。

用法：python draw_fig3_ego_network.py
"""
import os
import sys
import csv
from collections import Counter

import openpyxl
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Circle, FancyBboxPatch, Rectangle
from matplotlib.lines import Line2D
import numpy as np
import networkx as nx

# --------------------------------------------------------------------------
XLSX = r"D:/cgsc_dissertation/_code chapter/ch01/_input/DW_CGSC_多版本数据库_v5_746.xlsx"
OUT_PNG = r"D:/cgsc_dissertation/_code chapter/ch01/output/fig3_ego_network.png"
OUT_CSV = r"D:/cgsc_dissertation/_code chapter/ch01/output/fig3_ego_nodes.csv"
EGO = "MO00"                      # 澄观在主数据表中的 id
EXPECT_NODES, EXPECT_EDGES = 85, 352
EXPECT_NEIGH = 84
EXPECT_SECOND_ORDER = (74, 268)   # E4_Ego汇总 给出的 2 阶口径

SIMSUN = r"C:/Windows/Fonts/simsun.ttc"
MSYH = r"C:/Windows/Fonts/msyh.ttc"

# 六大模块及其配色（与原图一致）
BUBBLES = [
    ("华严宗\n内部", "#f7c9c9", "#d98b8b"),
    ("律宗\n天台", "#f9d3d3", "#d98b8b"),
    ("禅宗\n人物", "#bfe6e6", "#4fb3b3"),
    ("译经\n密宗", "#cfe4f5", "#6fa8d6"),
    ("士大夫\n文人", "#d9efe4", "#5fa88a"),
    ("皇室\n官员", "#ffe9b3", "#d9a627"),
]
# 六个方位的角度（逆时针，从正上方开始：华严在上，律宗天台左上，禅宗右上，译经左下，士大夫下，皇室右下）
ANGLES = [90, 150, 30, 210, 270, 330]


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


def assign_bubble(ident, sect, spec, label):
    """按 priority 把 84 个邻居归入六大模块。规则顺序即优先级。"""
    if ident == "皇帝":
        return "皇室\n官员"
    if ident == "官员":
        return "士大夫\n文人"
    if spec in ("译经", "譯經") or sect in ("密宗", "广学诸宗", "三论宗"):
        return "译经\n密宗"
    if sect in ("律宗", "天台宗"):
        return "律宗\n天台"
    if sect in ("禅宗", "禪宗", "牛头宗", "净众宗") or (sect is None and "禅" in (label or "")):
        return "禅宗\n人物"
    # 净土宗 1 人（法照）：与澄观的关系为「同住五台华严寺」，随华严寺僧团归入华严宗内部
    if sect == "净土宗":
        return "华严宗\n内部"
    return "华严宗\n内部"


def main():
    if not os.path.exists(XLSX):
        fail(f"数据文件不存在：{XLSX}")
    for f in (SIMSUN, MSYH):
        if not os.path.exists(f):
            fail(f"字体不存在：{f}")
    matplotlib.font_manager.fontManager.addfont(SIMSUN)
    matplotlib.font_manager.fontManager.addfont(MSYH)
    plt.rcParams["font.family"] = "SimSun"
    plt.rcParams["axes.unicode_minus"] = False

    wb = openpyxl.load_workbook(XLSX, read_only=True, data_only=True)

    # ---- 1. 节点表 ---------------------------------------------------------
    _, node_rows = read_sheet(wb, "A2_节点表")
    nodes = {}
    for r in node_rows:
        if r[0] is None:
            continue
        nodes[r[0]] = dict(label=r[1], ident=r[3], birth=r[4], death=r[5],
                           spec=r[7], sect=r[10])
    if len(nodes) != EXPECT_NODES:
        fail(f"节点数 {len(nodes)} 与预期 {EXPECT_NODES} 不符")
    if EGO not in nodes:
        fail(f"节点表中缺少澄观 {EGO}")

    # ---- 2. 352 口径边表 ---------------------------------------------------
    _, edge_rows = read_sheet(wb, "R3_352_节点对去重")
    edges = []
    for r in edge_rows:
        if r[0] is None:
            continue
        a, b = r[0], r[1]
        if a not in nodes or b not in nodes:
            fail(f"边端点不在节点表中：{a}-{b}")
        edges.append((a, b))
    edges = list(dict.fromkeys([tuple(sorted(e)) for e in edges]))
    if len(edges) != EXPECT_EDGES:
        fail(f"352 口径唯一边数 {len(edges)} 与预期 {EXPECT_EDGES} 不符")

    G = nx.Graph()
    G.add_nodes_from(nodes)
    G.add_edges_from(edges)

    # ---- 3. 口径自检：1 阶邻居、2 阶邻居间边 -------------------------------
    neigh = sorted(G.neighbors(EGO)) if EGO in G else []
    if len(neigh) != EXPECT_NEIGH:
        fail(f"澄观一阶邻居 {len(neigh)} 与 E4_Ego汇总 的 {EXPECT_NEIGH} 不符")
    sub = G.subgraph(neigh)
    # E4_Ego汇总 的“2 阶节点数”指邻居中真正有邻居间关系者（另有若干邻居彼此无关系）
    n2_nodes = sum(1 for n in sub.nodes if sub.degree[n] > 0)
    n2_edges = sub.number_of_edges()
    if (n2_nodes, n2_edges) != EXPECT_SECOND_ORDER:
        fail(f"二阶口径 ({n2_nodes},{n2_edges}) 与 E4_Ego汇总 的 {EXPECT_SECOND_ORDER} 不符")

    _, ego_rows = read_sheet(wb, "E4_Ego汇总")
    e4 = {int(r[0]): (r[1], r[2]) for r in ego_rows if r[0] is not None}
    print("【E4_Ego汇总 口径核对】")
    for k in sorted(e4):
        print(f"  {k} 阶：{e4[k][0]} 节点 / {e4[k][1]} 边")
    if e4.get(1, (None, None))[0] != EXPECT_NEIGH:
        fail(f"E4 一阶节点数与预期 {EXPECT_NEIGH} 不符")
    print(f"  实际：1 阶邻居 {len(neigh)}，邻居间唯一边 {n2_edges}；"
          f"84 + 268 = {len(neigh) + n2_edges} = 全网 {G.number_of_edges()} 条")

    # ---- 4. 中心性（全 85 节点 352 边网络）----------------------------------
    deg = dict(G.degree())
    bt = nx.betweenness_centrality(G, normalized=False, weight=None)
    rk = lambda d, v: sum(1 for x in d.values() if x > d[v]) + 1
    d_cb, b_cb = deg[EGO], bt[EGO]
    r_d, r_b = rk(deg, EGO), rk(bt, EGO)

    # ---- 5. 模块归属与落盘 -------------------------------------------------
    rows_out = []
    for nid, info in nodes.items():
        if nid == EGO:
            continue
        bubble = assign_bubble(info["ident"], info["sect"], info["spec"], info["label"])
        rows_out.append(dict(id=nid, label=info["label"], 身份=info["ident"],
                             sect=info["sect"] or "", specialty=info["spec"] or "",
                             bubble=bubble.replace("\n", ""), degree=deg[nid]))
    with open(OUT_CSV, "w", newline="", encoding="utf-8-sig") as fh:
        w = csv.DictWriter(fh, fieldnames=["id", "label", "身份", "sect", "specialty", "bubble", "degree"])
        w.writeheader()
        for r in sorted(rows_out, key=lambda x: (x["bubble"], -x["degree"])):
            w.writerow(r)
    cnt = Counter(r["bubble"] for r in rows_out)
    if sum(cnt.values()) != EXPECT_NEIGH:
        fail(f"模块归属合计 {sum(cnt.values())} ≠ {EXPECT_NEIGH}")
    print("\n【六大模块人数】")
    for name, _, _ in BUBBLES:
        print(f"  {name.replace(chr(10), '')}: {cnt[name.replace(chr(10), '')]}")
    print(f"  已写出逐节点归属表：{OUT_CSV}")

    # 每模块代表人物：模块内度最高的 4 人（澄观之外）
    reps = {}
    for name, _, _ in BUBBLES:
        key = name.replace("\n", "")
        members = [r for r in rows_out if r["bubble"] == key]
        members.sort(key=lambda x: -x["degree"])
        reps[name] = members[:4]

    # ---- 6. 绘图 -----------------------------------------------------------
    fig = plt.figure(figsize=(13.89, 11.74), dpi=300)
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set_xlim(0, 1); ax.set_ylim(0, 1); ax.axis("off")

    # 标题
    ax.text(0.5, 0.955, "澄观 Ego-Network 结构示意图", ha="center", va="center",
            fontsize=31, fontweight="bold", family="Microsoft YaHei", color="#111111")
    ax.text(0.5, 0.918, "——帝网“一珠映多珠”的社会学显现", ha="center", va="center",
            fontsize=15.5, color="#333333")

    # 右上角三句颂词
    for i, txt in enumerate(["一珠为主，余珠为伴", "主伴相印，重重无尽", "珠珠交映，光色互照"]):
        y = 0.862 - i * 0.028
        ax.add_patch(Rectangle((0.688, y - 0.0105), 0.185, 0.0205, facecolor="white",
                               edgecolor="#b01818", lw=1.1, zorder=3))
        ax.add_patch(Circle((0.6995, y), 0.0052, facecolor="#b01818", edgecolor="none", zorder=4))
        ax.text(0.7105, y, txt, ha="left", va="center", fontsize=11.5, color="#7a1010", zorder=5)

    cx, cy, cr = 0.5, 0.44, 0.026
    # 模块圆心（椭圆六方：横向拉开、纵向压缩，为上下留白）
    RX, RY, BR = 0.265 * 1.18, 0.212, 0.102
    centers, angles = {}, {}
    for (name, face, line), ang in zip(BUBBLES, ANGLES):
        a = np.deg2rad(ang)
        centers[name] = (cx + RX * np.cos(a), cy + RY * np.sin(a))
        angles[name] = a

    # 先画中心→模块的粗连线（澄观与类别直接连接）
    for name, face, line in BUBBLES:
        bx, by = centers[name]
        ax.plot([cx, bx], [cy, by], color=line, lw=5.0, alpha=0.65, zorder=1,
                solid_capstyle="round")

    # 模块圆
    for name, face, line in BUBBLES:
        bx, by = centers[name]
        ax.add_patch(Circle((bx, by), BR, facecolor=face, edgecolor=line, lw=1.6,
                            alpha=0.55, zorder=2))

    # 模块标题：沿半径向外，规避与邻圆、图例框压字
    for name, face, line in BUBBLES:
        bx, by = centers[name]
        a = angles[name]
        off = BR + 0.022
        tx, ty = bx + off * np.cos(a), by + off * np.sin(a)
        ha = "left" if np.cos(a) > 0.2 else ("right" if np.cos(a) < -0.2 else "center")
        va = "bottom" if np.sin(a) > 0 else "top"
        ax.text(tx, ty, name, ha=ha, va=va, fontsize=13.5,
                color="#222222", linespacing=1.35, zorder=6)

    # 模块内代表节点：环状排布 + 细连线（自圆心辐射）
    for name, face, line in BUBBLES:
        bx, by = centers[name]
        items = reps[name]
        if not items:
            continue
        n = len(items)
        ring = 0.056 if n >= 3 else 0.040
        for i, item in enumerate(items):
            ang_i = np.deg2rad(90 - 360.0 / n * i + 18)
            px, py = bx + ring * np.cos(ang_i), by + ring * np.sin(ang_i)
            ax.plot([bx, px], [by, py], color=line, lw=1.0, alpha=0.55, zorder=3)
            ax.add_patch(Circle((px, py), 0.0165, facecolor=face, edgecolor="none",
                                alpha=0.95, zorder=4))
            ax.add_patch(Circle((px, py), 0.0165, facecolor="none", edgecolor=line,
                                lw=1.0, zorder=5))
            ax.text(px, py, item["label"], ha="center", va="center", fontsize=8.2,
                    color="#1b1b1b", zorder=6)

    # 中心节点
    ax.add_patch(Circle((cx, cy), cr, facecolor="#c31620", edgecolor="#7d0d14", lw=2.2, zorder=7))
    ax.add_patch(Circle((cx, cy), cr, facecolor="#e04a52", edgecolor="none", alpha=0.35, zorder=8))
    ax.text(cx, cy + 0.008, "澄观", ha="center", va="center", fontsize=17, color="white",
            fontweight="bold", family="Microsoft YaHei", zorder=9)
    ax.text(cx, cy - 0.013, f"({EGO})", ha="center", va="top", fontsize=10.5, color="white", zorder=9)

    # 左下角统计（全部由数据算出）
    stat_lines = [
        f"度中心性：{d_cb}（第{r_d}位）",
        f"中介中心性：{b_cb:,.0f}（第{r_b}位）",
        f"邻居数：{len(neigh)}个直接连接",
        f"跨模块桥梁：{len(BUBBLES)}大类别",
    ]
    for i, s in enumerate(stat_lines):
        ax.text(0.028, 0.148 - i * 0.030, s, ha="left", va="center", fontsize=11.5, color="#333333")

    # 右下角图例说明框（下移避让六方中的右下模块）
    ax.add_patch(FancyBboxPatch((0.723, 0.055), 0.243, 0.140,
                                boxstyle="round,pad=0.004,rounding_size=0.004",
                                facecolor="white", edgecolor="#555555", lw=1.4, zorder=6))
    ax.text(0.736, 0.186, "图例说明：", ha="left", va="center", fontsize=11,
            color="#222222", zorder=7)
    legend_txt = [
        "中心红色大圆：澄观（MO00 / A001755）",
        "彩色模块圆：六大部落类别（帝网“六方互映”）",
        "小圆节点：各类别代表人物",
        "粗连线：澄观与各类别的直接连接",
        "细连线：类别内部关系",
    ]
    for i, s in enumerate(legend_txt):
        ax.text(0.736, 0.163 - i * 0.0205, "• " + s, ha="left", va="center",
                fontsize=9.4, color="#222222", zorder=7)

    fig.savefig(OUT_PNG, dpi=300, facecolor="white")
    plt.close(fig)

    print("\n【输出】")
    print(f"  {OUT_PNG}")
    print(f"  {OUT_CSV}")
    print(f"  度={d_cb}（第{r_d}位）；中介={b_cb:,.0f}（第{r_b}位）；邻居={len(neigh)}")


if __name__ == "__main__":
    main()

# -*- coding: utf-8 -*-
"""重画 澄观 ego-network（84 位直接邻居）的宗派与身份分布图。

数据源：D:/cgsc_dissertation/_code chapter/ch01/_input/DW_CGSC_多版本数据库_v5_746.xlsx
        A2_节点表（身份、宗派）、R3_352_节点对去重（352 条无重复关系）
口径：85 节点（澄观 + 84 位邻居）、352 条边；邻居即 1 阶。
输出：output/fig_neighbors_identity.png（并复制到 images/ 与 _output_single/images/）
"""
import os
import shutil
from collections import Counter

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import networkx as nx
import openpyxl

DB = r"D:\cgsc_dissertation\_code chapter\ch01\_input\DW_CGSC_多版本数据库_v5_746.xlsx"
OUT_DIR = os.path.dirname(os.path.abspath(__file__))
OUT_PNG = os.path.join(OUT_DIR, "output", "fig_neighbors_identity.png")
COPY_TO = [
    r"D:\cgsc_dissertation\images\fig_neighbors_identity.png",
    r"D:\cgsc_dissertation\_output_single\images\fig_neighbors_identity.png",
]

# 宗派名称归一
SECT_MAP = {
    "禪宗": "禅宗",
    "华严宗": "华严宗",
    "广学诸宗": "广学诸宗",
    "律宗": "律宗",
    "禅宗": "禅宗",
    "牛头宗": "牛头宗",
    "荷泽宗": "荷泽宗",
    "天台宗": "天台宗",
    "其它": "其它",
    "起信论": "起信论",
    "三论宗": "三论宗",
    "密宗": "密宗",
    "净土宗": "净土宗",
    "净众宗": "净众宗",
}

plt.rcParams["font.sans-serif"] = ["Microsoft YaHei", "SimHei", "SimSun"]
plt.rcParams["axes.unicode_minus"] = False


def load_graph():
    wb = openpyxl.load_workbook(DB, read_only=True, data_only=True)
    nodes = {}
    for r in wb["A2_节点表"].iter_rows(min_row=2, values_only=True):
        if r[0]:
            nodes[r[0]] = {"label": r[1], "identity": r[3], "sect": r[10]}
    edges = [(r[0], r[1]) for r in wb["R3_352_节点对去重"].iter_rows(min_row=2, values_only=True)
             if r[0] and r[1]]
    wb.close()
    g = nx.Graph()
    g.add_edges_from(edges)
    return g, nodes


def main():
    g, nodes = load_graph()
    neighbors = [k for k in g.neighbors("MO00")]
    assert len(neighbors) == 84, len(neighbors)

    ident = Counter(nodes[k]["identity"] for k in neighbors)
    monks = [k for k in neighbors if nodes[k]["identity"] == "僧人"]
    sect = Counter(SECT_MAP.get(str(nodes[k]["sect"]), "未详") for k in monks)

    print("邻居 %d 人；身份：%s" % (len(neighbors), dict(ident)))
    print("僧人 %d 人；宗派：%s" % (len(monks), dict(sect)))

    # 宗派：占比 <3% 的合并为“其余诸宗”
    main_sects = [(k, v) for k, v in sect.most_common() if v >= 2]
    rest = sum(v for k, v in sect.items() if v < 2)
    if rest:
        main_sects.append(("其余诸宗", rest))

    fig, axes = plt.subplots(1, 2, figsize=(15, 7.2))
    colors = ["#4C72B0", "#DD8452", "#55A868", "#C44E52", "#8172B3",
              "#937860", "#DA8BC3", "#8C8C8C", "#CCB974"]

    # (a) 僧人宗派
    ax = axes[0]
    labels = [k for k, _ in main_sects]
    vals = [v for _, v in main_sects]
    wedges, _, autotexts = ax.pie(
        vals, labels=labels, autopct=lambda p: "%.1f%%" % p,
        colors=colors[:len(vals)], startangle=95, counterclock=False,
        textprops={"fontsize": 11}, pctdistance=0.72, labeldistance=1.06)
    for t in autotexts:
        t.set_color("white")
        t.set_fontsize(11)
    ax.set_title("(a) 僧人邻居的宗派分布（%d 人）" % len(monks), fontsize=14, pad=14)

    # (b) 身份
    ax = axes[1]
    order = [("僧人", ident.get("僧人", 0)), ("官员", ident.get("官员", 0)),
             ("皇帝", ident.get("皇帝", 0))]
    wedges, _, autotexts = ax.pie(
        [v for _, v in order], labels=[k for k, _ in order],
        autopct=lambda p: "%.1f%%" % p,
        colors=["#4C72B0", "#DD8452", "#C44E52"], startangle=95, counterclock=False,
        textprops={"fontsize": 12}, pctdistance=0.72, labeldistance=1.06)
    for t in autotexts:
        t.set_color("white")
        t.set_fontsize(12)
    ax.set_title("(b) 邻居的身份分布（%d 人）" % len(neighbors), fontsize=14, pad=14)

    fig.suptitle("澄观 ego-network：84 位直接邻居的宗派与身份构成", fontsize=17, y=0.98)
    fig.tight_layout(rect=[0, 0, 1, 0.94])
    fig.savefig(OUT_PNG, dpi=220, facecolor="white")
    plt.close(fig)
    print("已写出", OUT_PNG)

    for dst in COPY_TO:
        os.makedirs(os.path.dirname(dst), exist_ok=True)
        shutil.copyfile(OUT_PNG, dst)
        print("已复制", dst)


if __name__ == "__main__":
    main()

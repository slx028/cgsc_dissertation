# -*- coding: utf-8 -*-
"""
四期网络指标复算（352 唯一边口径、累积分期）
------------------------------------------------
数据源：D:/cgsc_dissertation/_code chapter/ch01/_input/DW_CGSC_多版本数据库_v5_746.xlsx
        · A2_节点表            85 人（含澄观 MO00）
        · T5_352_P1_无向 … T8_352_P4_无向   按期分表的 352 条唯一边

口径
----
1. 累积：Pk 的图 = P1…Pk 各期边叠加（末期为 352 条，即全网）。
2. 节点集固定为节点表 85 人；"有边节点"另计，仅作参看。
3. 密度 = 2E / (N(N-1))，N = 85。
4. 平均聚类 = nx.average_clustering(G)；全局传递性 = nx.transitivity(G)。
5. 澄观的度 = 邻居数；中介 = betweenness_centrality(normalized=False, weight=None)。

输出：_code chapter/ch01/output/four_period_metrics.csv（UTF-8 BOM，供 qmd 直接读取）
用法：python "compute_four_period_metrics.py"
"""
import io
import os

import networkx as nx
import openpyxl

XLSX = r"D:/cgsc_dissertation/_code chapter/ch01/_input/DW_CGSC_多版本数据库_v5_746.xlsx"
OUT_CSV = r"D:/cgsc_dissertation/_code chapter/ch01/output/four_period_metrics.csv"
EGO = "MO00"

PERIODS = [
    ("P1", "P1（738—768）", "求学游历期", "T5_352_P1_无向"),
    ("P2", "P2（769—799）", "政教建立期", "T6_352_P2_无向"),
    ("P3", "P3（800—810）", "权威巅峰期", "T7_352_P3_无向"),
    ("P4", "P4（811—839）", "圆融扩散期", "T8_352_P4_无向"),
]


def main():
    if not os.path.exists(XLSX):
        raise SystemExit("数据文件不存在：%s" % XLSX)

    wb = openpyxl.load_workbook(XLSX, read_only=True, data_only=True)
    rows = list(wb["A2_节点表"].iter_rows(values_only=True))
    ids = [r[0] for r in rows[1:] if r[0]]
    if EGO not in ids:
        raise SystemExit("节点表缺少澄观 %s" % EGO)
    N = len(ids)

    cum, out = [], []
    for k, label, name, sheet in PERIODS:
        rows = list(wb[sheet].iter_rows(values_only=True))
        es = [(r[0], r[1]) for r in rows[1:] if r[0] and r[1]]
        for a, b in es:
            if a not in ids or b not in ids:
                raise SystemExit("%s 边端点不在节点表：%s-%s" % (k, a, b))
        cum += es
        G = nx.Graph()
        G.add_nodes_from(ids)
        G.add_edges_from(cum)
        e = G.number_of_edges()
        used = sum(1 for v in G.nodes if G.degree(v) > 0)
        dens = 2 * e / (N * (N - 1))
        avcl = nx.average_clustering(G)
        glob = nx.transitivity(G)
        deg = G.degree(EGO)
        bt = nx.betweenness_centrality(G, normalized=False, weight=None)[EGO]
        out.append(dict(期=k, 时期=label, 期名=name, 本期边=len(es), 累积边=e,
                        有边节点=used, 密度=dens, 平均聚类=avcl, 全局传递性=glob,
                        澄观度=deg, 澄观中介=bt))
        print("%s %s: 本期边%3d 累积边%3d 有边节点%2d 密度%.4f 平均聚类%.4f "
              "传递性%.4f 度%2d 中介%.2f"
              % (k, label, len(es), e, used, dens, avcl, glob, deg, bt))

    if out[-1]["累积边"] != 352 or out[-1]["澄观度"] != 84:
        raise SystemExit("末期累积口径与 352 口径不符：边%d 度%d"
                         % (out[-1]["累积边"], out[-1]["澄观度"]))

    cols = ["期", "时期", "期名", "本期边", "累积边", "有边节点",
            "密度", "平均聚类", "全局传递性", "澄观度", "澄观中介"]
    with io.open(OUT_CSV, "w", encoding="utf-8-sig", newline="") as f:
        f.write(",".join(cols) + "\n")
        for r in out:
            f.write(",".join(
                ("%.4f" % r[c]) if isinstance(r[c], float) else str(r[c])
                for c in cols) + "\n")
    print("\n【输出】%s" % OUT_CSV)


if __name__ == "__main__":
    main()

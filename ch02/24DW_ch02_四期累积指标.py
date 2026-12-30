# -*- coding: utf-8 -*-
"""
24DW_ch02_四期累积指标.py
ch02 表4 用的是“逐期活跃子网”口径（1帝网即法界.R 产出，密度偏高、聚类偏低）；
书稿表1-6 与正文“低密度高聚类”的论断，用的是本文的“累积口径”。
两种口径并存，此前累积口径的算法只存在于 ch01，本脚本补入 ch02，便于正文与表4 对读。

口径：
  1. 第 k 期网络 = 边表 period 字段中含 P1…Pk 任一者的全部边。
     该字段可为多值（如 "P2,P3"），须按“包含”取并集，不能精确匹配，
     否则 P1 只得 14 条边、密度 0.0039，与书稿的 0.0118 不符。
  2. 密度 = 2m/(n(n-1))，n 固定为全书 85 节点；聚类 = average_clustering。
  3. 澄观（MO00）的“中介中心性”取未归一化介数；归一化值另列一栏备查。

输入：ch02/nodes85+edges(p1-p4).xlsx 之 edges_352、nodes_total
输出：1帝网即法界/表4b_四期累积指标.csv
"""
import os
import pandas as pd
import networkx as nx

HERE = os.path.dirname(os.path.abspath(__file__))
XLSX = os.path.join(HERE, 'nodes85+edges(p1-p4).xlsx')
OUT = os.path.join(HERE, '1帝网即法界', '表4b_四期累积指标.csv')
PERIODS = ['P1', 'P2', 'P3', 'P4']
LABEL = {'P1': 'P1（738—768）', 'P2': 'P2（769—799）',
         'P3': 'P3（800—810）', 'P4': 'P4（811—839）'}
CORE = 'MO00'


def psets(s):
    return {x.strip() for x in str(s).split(',') if x.strip()}


def main():
    e = pd.read_excel(XLSX, sheet_name='edges_352')
    n = pd.read_excel(XLSX, sheet_name='nodes_total')
    rows = []
    for k, p in enumerate(PERIODS):
        keep = set(PERIODS[:k + 1])
        sub = e[e['period'].apply(lambda s: bool(psets(s) & keep))]
        G = nx.Graph()
        G.add_nodes_from(n['id'])
        G.add_edges_from(zip(sub['source'], sub['target']))
        rows.append({
            '时期': LABEL[p],
            '密度': round(nx.density(G), 4),
            '聚类系数': round(nx.average_clustering(G), 4),
            '边数': G.number_of_edges(),
            '有边节点数': sum(1 for x in G if G.degree(x) > 0),
            '澄观度': G.degree(CORE),
            '澄观介数': round(nx.betweenness_centrality(G, normalized=False)[CORE], 2),
            '澄观介数_归一化': round(nx.betweenness_centrality(G, normalized=True)[CORE], 4),
        })
    df = pd.DataFrame(rows)
    df.to_csv(OUT, index=False, encoding='utf-8-sig')
    print(df.to_string(index=False))


if __name__ == '__main__':
    main()
